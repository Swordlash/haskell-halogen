module Halogen.VDom.Driver
  ( runUI
  , runUIListening
  , hydrateUI
  , hydrateUIListening
  , renderSpec
  , RenderState
  , MonadUI
  , module Halogen.IO.Driver
  )
where

import Data.Coerce
import Data.Foreign
import Data.Text qualified as T
import HPrelude
import Halogen.Component
import Halogen.HTML.Core (HTML (..))
import Halogen.IO.Driver (HalogenSocket)
import Halogen.IO.Driver qualified as AD
import Halogen.IO.Driver.State
import Halogen.Query.Input
import Halogen.VDom qualified as V
import Halogen.VDom.DOM.Monad qualified as DOM
import Halogen.VDom.DOM.Prop
import Halogen.VDom.DOM.Prop.Internal (Holding (..), buildPropWith)
import Halogen.VDom.Thunk (Thunk)
import Halogen.VDom.Thunk qualified as Thunk
import UnliftIO.Exception (tryAny)
import Web.DOM.Internal.Types
import Web.DOM.Internal.Types qualified as DOM

-- Specialisations live with each backend now that the class is no longer
-- pinned to IO; the unfoldings have to be exported for them to fire.
{-# INLINEABLE runUI #-}

{-# INLINEABLE runUIListening #-}

{-# INLINEABLE hydrateUI #-}

{-# INLINEABLE hydrateUIListening #-}

{-# INLINEABLE hydrateWith #-}

{-# INLINEABLE renderSpec #-}

{-# INLINEABLE mkSpec #-}

-- | What 'runUI' asks of a component monad: the browser's DOM, and a way
-- into 'IO' and back for the driver's loop.
type MonadUI m = (DOM.MonadBrowserDOM m, MonadUnliftIO m)

type VHTML m action slots =
  V.VDom [Prop (Input action)] (ComponentSlot slots m action)

type ChildRenderer m action slots = AD.ChildSlots slots m action (RenderState m)

-- | The child slots met in the render of a memoized node that ran, its
-- nested memoized nodes' included, kept with the node so that a render
-- that skips it can tell the driver those children are still there; and
-- whether the node's HTML is that one slot, in which case the node stands
-- for whatever the child shows now.
data Kept m slots action = Kept
  { slots :: [ComponentSlotBox slots m action]
  , atRoot :: Bool
  }

-- | Where the slots met while a memoized node renders are collected: the
-- innermost such node that is running has a list here, and nothing does
-- outside one.
type Collecting m slots action = IORef (Maybe [ComponentSlotBox slots m action])

data RenderState m state action slots output
  = RenderState
  { machine :: V.Step m (VHTML m action slots) DOM.Node
  , renderChildRef :: IORef (ChildRenderer m action slots)
  , shown :: IORef DOM.Node
  -- ^ What stands for the component on the page, and to its parent (which
  -- moves and removes it): the root of its HTML, or, while it is broken, a
  -- placeholder.
  , broken :: IORef Bool
  -- ^ A patch failed part way. What it left was taken off the page, an
  -- empty text node was put in its place, and the next render builds the
  -- HTML afresh there rather than patch a machine that no longer says what
  -- the page holds.
  }

type HTMLThunk m slots action =
  Thunk (HTML (ComponentSlot slots m action)) action

type WidgetState m slots action =
  Maybe (V.Step m (HTMLThunk m slots action) DOM.Node)

-- | What the next component to render for the first time adopts: the root,
-- in its container, or a child, in the slot its parent is hydrating. Kept
-- in one cell for the whole tree, written just before that render and
-- taken by it, which is sound because the first build of a tree, children
-- and all, is one piece of work on the tree's loop: nothing else renders
-- in between.
data Adopting
  = -- | The root adopts this node, the first one of its container's that
    -- is not a comment or blank, and is put first in the container, with
    -- whatever the container holds after it taken out.
    AdoptRoot (Maybe DOM.Node)
  | -- | A child adopts the node in its slot, if the parent's page has one
    -- there, and is left for the parent to put in its place.
    AdoptChild (Maybe DOM.Node)

-- | The cell 'Adopting' is kept in, for a tree that is hydrated.
type Adoption = Maybe (IORef (Maybe Adopting))

mkSpec
  :: forall m action slots
   . (DOM.MonadBrowserDOM m, MonadUnliftIO m)
  => Adoption
  -> (m () -> IO ())
  -> (Input action -> m ())
  -> IORef (ChildRenderer m action slots)
  -> Collecting m slots action
  -> DOM.Document
  -> V.VDomSpec m [Prop (Input action)] (ComponentSlot slots m action)
mkSpec adoption runner handler renderChildRef collecting document =
  V.VDomSpec {buildWidget = render, hydrateWidget, buildAttributes, document}
  where
    buildAttributes
      :: DOM.Element
      -> V.Machine m [Prop (Input action)] ()
    buildAttributes = buildPropWith (Just Holding {run = runner, wrap = carry}) handler

    -- An action of an element that renders @value@ goes to the driver with
    -- the element's calls ('FieldAction'); a ref's update holds nothing.
    carry :: IO () -> IO () -> Input action -> Maybe (Input action)
    carry started putBack = \case
      Action act -> Just (FieldAction FieldRelease {started, putBack} act)
      _ -> Nothing

    render :: Spec m action slots -> V.Machine m (ComponentSlot slots m action) DOM.Node
    render spec = \case
      ComponentSlot cs ->
        renderComponentSlot spec cs
      ThunkSlot t ->
        thunk spec <$> Thunk.buildThunkWith watch coerce spec t

    -- A child component is told the node to adopt through the tree's cell,
    -- which its first render takes; it is emptied again in case the child
    -- never got that far, so that no later child adopts a node meant for
    -- this one.
    hydrateWidget :: Spec m action slots -> DOM.Node -> V.Machine m (ComponentSlot slots m action) DOM.Node
    hydrateWidget spec candidate = \case
      ComponentSlot cs -> case adoption of
        Nothing -> renderComponentSlot spec cs
        Just cell -> do
          writeIORef cell (Just (AdoptChild (Just candidate)))
          renderComponentSlot spec cs `finally` writeIORef cell Nothing
      ThunkSlot t ->
        thunk spec <$> Thunk.hydrateThunkWith watch coerce spec candidate t

    -- A memoized node that runs collects the slots met in its render, its
    -- nested nodes' with them, and adds them to the node it is in, if any.
    -- One that is skipped hands them to the render pass as kept (its
    -- children are not rendered, so nothing else would tell the pass they
    -- are still there, and it would take them for gone), and adds them to
    -- the node it is in in turn: a node skipped later, around it, keeps
    -- them too.
    watch :: Thunk.ThunkWatch m [Prop (Input action)] (ComponentSlot slots m action) (Kept m slots action)
    watch = Thunk.ThunkWatch {running, skipped}
      where
        running :: forall x. V.VDom [Prop (Input action)] (ComponentSlot slots m action) -> m x -> m (x, Kept m slots action)
        running vdom act = do
          outer <- readIORef collecting
          writeIORef collecting (Just [])
          x <- act `onException` writeIORef collecting outer
          met <- fromMaybe [] <$> readIORef collecting
          writeIORef collecting ((met <>) <$> outer)
          pure (x, Kept {slots = met, atRoot = isSlot vdom})
        skipped Kept {slots, atRoot} = do
          modifyIORef' collecting (fmap (slots <>))
          AD.ChildSlots {keepSlot} <- readIORef renderChildRef
          nodes <- traverse (getNode <=< keepSlot) slots
          -- What the child shows may not be the node it showed when the
          -- memoized node ran (its root changed since, or it broke).
          pure $ if atRoot then listToMaybe nodes else Nothing
        isSlot = \case
          V.Widget (ComponentSlot _) -> True
          V.Grafted g -> isSlot (V.runGraft g)
          _ -> False

    thunk
      :: Spec m action slots
      -> V.Step m (HTMLThunk m slots action) DOM.Node
      -> V.Step m (ComponentSlot slots m action) DOM.Node
    thunk spec step = V.Step (V.extract step) (Just step) (patch spec) done

    patch
      :: Spec m action slots
      -> WidgetState m slots action
      -> ComponentSlot slots m action
      -> m (V.Step m (ComponentSlot slots m action) DOM.Node)
    patch spec st slot =
      case st of
        Just step -> case slot of
          ComponentSlot cs -> do
            V.halt step
            renderComponentSlot spec cs
          ThunkSlot t ->
            thunk spec <$> V.step step t
        _ -> render spec slot

    renderComponentSlot
      :: Spec m action slots
      -> ComponentSlotBox slots m action
      -> m (V.Step m (ComponentSlot slots m action) DOM.Node)
    renderComponentSlot spec cs = do
      modifyIORef' collecting (fmap (cs :))
      AD.ChildSlots {renderSlot} <- readIORef renderChildRef
      node <- getNode =<< renderSlot cs
      pure $ V.Step node Nothing (patch spec) done

    done :: WidgetState m slots action -> m ()
    done = traverse_ V.halt

    getNode :: RenderStateX (RenderState m) -> m DOM.Node
    getNode (RenderStateX (RenderState {shown})) = readIORef shown

-- | The spec a component's HTML is rendered with.
type Spec m action slots = V.VDomSpec m [Prop (Input action)] (ComponentSlot slots m action)

-- | Run a component against the DOM its own monad speaks.
--
-- The component monad /is/ the DOM monad. An application with effects of its
-- own stacks them on a backend — @newtype AppM a = AppM (ReaderT Config
-- BrowserDOM a)@ deriving the classes through — rather than handing the
-- driver a pair of natural transformations to get between two of them.
runUI
  :: forall m query input output
   . (DOM.MonadBrowserDOM m, MonadUnliftIO m)
  => Component query input output m
  -> input
  -> DOM.HTMLElement
  -> m (HalogenSocket query output m)
runUI component i element = do
  document <- toDocument <$> (DOM.document =<< DOM.window)
  AD.runUI (renderSpec document element) component i

-- | 'runUI', with a listener on the tree's outputs from before any of its
-- code runs, as 'Halogen.IO.Driver.runUIListening': it hears what the
-- component raises while it is being mounted, which a subscription to the
-- socket's 'Halogen.IO.Driver.messages' misses.
runUIListening
  :: forall m query input output
   . (DOM.MonadBrowserDOM m, MonadUnliftIO m)
  => (output -> m ())
  -> Component query input output m
  -> input
  -> DOM.HTMLElement
  -> m (HalogenSocket query output m)
runUIListening listener component i element = do
  document <- toDocument <$> (DOM.document =<< DOM.window)
  AD.runUIListening listener (renderSpec document element) component i

-- | 'runUI' for a container that already holds the component's HTML, as a
-- page rendered ahead of the program by "Halogen.Static" does: the
-- component adopts the nodes it finds there rather than building its own,
-- so what the page shows stays on the page, focus, selection and scroll
-- position with it, and the program only attaches its listeners and sets
-- the properties HTML cannot carry. Child components adopt what is in
-- their slots in turn.
--
-- Whatever the container holds, the tree ends as the component's (see
-- 'Halogen.VDom.DOM.hydrateVDom' for how a node is matched): what does not
-- match is built afresh in its place, what the component does not render
-- is taken out, and a slot the page has nothing in has its child built
-- there, so a page that left a part out, or a container that is empty,
-- costs a build of that part and nothing worse. Comments and blank text
-- around the HTML in the container, which a page template leaves, go.
--
-- The component's state when it adopts the page is its 'initialState',
-- and its first render is of that state, as in 'runUI'. "Halogen.Static"
-- renders a page after the component's @Initialize@ has run, so if that
-- changed the state, the first render here briefly takes the page back to
-- what the initial state renders, and the client's own initializer then
-- renders it forward again, patching the adopted nodes. To start from
-- where the server ended instead, the server writes that state into the
-- page ('Halogen.Static.embed') and 'initialState', which runs in the
-- component's monad, reads it back from there
-- ('Halogen.IO.Util.readEmbedded').
--
-- Initializers run afterwards as they do in 'runUI', and their renders are
-- patches of the adopted tree.
hydrateUI
  :: forall m query input output
   . (DOM.MonadBrowserDOM m, MonadUnliftIO m)
  => Component query input output m
  -> input
  -> DOM.HTMLElement
  -> m (HalogenSocket query output m)
hydrateUI = hydrateWith AD.runUI

-- | 'hydrateUI', with a listener on the tree's outputs from before any of
-- its code runs, as 'runUIListening'.
hydrateUIListening
  :: forall m query input output
   . (DOM.MonadBrowserDOM m, MonadUnliftIO m)
  => (output -> m ())
  -> Component query input output m
  -> input
  -> DOM.HTMLElement
  -> m (HalogenSocket query output m)
hydrateUIListening listener = hydrateWith (AD.runUIListening listener)

-- | Adopt what the container holds with the spec, mounting the component
-- with this function of the driver's.
hydrateWith
  :: forall m query input output
   . (DOM.MonadBrowserDOM m, MonadUnliftIO m)
  => (AD.RenderSpec m (RenderState m) -> Component query input output m -> input -> m (HalogenSocket query output m))
  -> Component query input output m
  -> input
  -> DOM.HTMLElement
  -> m (HalogenSocket query output m)
hydrateWith mountWith component i element = do
  document <- toDocument <$> (DOM.document =<< DOM.window)
  start <- firstContent (toNode element)
  cell <- newIORef (Just (AdoptRoot start))
  mountWith (renderSpecWith (Just cell) document element) component i
  where
    -- The first child that is neither a comment nor blank text, those
    -- before it removed.
    firstContent container = DOM.firstChild container >>= skip
      where
        skip = \case
          Nothing -> pure Nothing
          Just node ->
            ignorable node >>= \case
              False -> pure (Just node)
              True -> do
                next <- DOM.nextSibling node
                DOM.removeChild node container
                skip next
    ignorable node =
      DOM.nodeKind node <&> \case
        DOM.CommentKind -> True
        DOM.TextKind txt -> T.all isSpace txt
        _ -> False

-- | How 'runUI' renders: each component's HTML into a document, the root
-- component's appended to the container. 'Halogen.IO.Driver.runUI' takes
-- it with the component, which is how "Halogen.Static" renders a page into
-- a document of its own rather than the window's. Disposing of the root
-- takes its HTML out of the container again.
renderSpec
  :: forall m
   . (DOM.MonadBrowserDOM m, MonadUnliftIO m)
  => DOM.Document
  -> DOM.HTMLElement
  -> AD.RenderSpec m (RenderState m)
renderSpec = renderSpecWith Nothing

-- | 'renderSpec', adopting what the cell says when there is one.
renderSpecWith
  :: forall m
   . (DOM.MonadBrowserDOM m, MonadUnliftIO m)
  => Adoption
  -> DOM.Document
  -> DOM.HTMLElement
  -> AD.RenderSpec m (RenderState m)
renderSpecWith adoption document container =
  AD.RenderSpec
    { render
    , renderChild = identity
    , removeChild
    , dispose = removeChild
    , sameElement = \a b -> join (DOM.sameNode <$> DOM.elementToNode a <*> DOM.elementToNode b)
    , rootNode = \RenderState {shown} -> Just <$> readIORef shown
    }
  where
    render
      :: forall state action slots output
       . (Input action -> m ())
      -> AD.ChildSlots slots m action (RenderState m)
      -> HTML (ComponentSlot slots m action) action
      -> Maybe (RenderState m state action slots output)
      -> m (RenderState m state action slots output)
    render handler child (HTML vdom) =
      \case
        Nothing -> do
          adopting <- maybe (pure Nothing) (\cell -> atomicModifyIORef' cell (Nothing,)) adoption
          (machine, renderChildRef) <- case adopting of
            Nothing -> do
              built <- build
              void $ DOM.appendChild (V.extract (fst built)) $ toNode container
              pure built
            Just (AdoptRoot candidate) -> do
              adopted <- hydrate candidate
              putFirst (V.extract (fst adopted))
              pure adopted
            -- The parent puts it in the slot, as it puts any child.
            Just (AdoptChild candidate) -> hydrate candidate
          let node = V.extract machine
          shown <- newIORef node
          broken <- newIORef False
          pure $ RenderState {machine, renderChildRef, shown, broken}
        Just st@(RenderState {machine, renderChildRef, shown, broken}) -> do
          node <- readIORef shown
          parent <- DOM.parentNode node
          nextSib <- DOM.nextSibling node
          readIORef broken >>= \case
            False -> do
              atomicWriteIORef renderChildRef child
              machine' <- V.step machine vdom `onException` tearDown st node parent nextSib
              let newNode = V.extract machine'
              unless (node `unsafeRefEq` newNode) $ do
                substInParent newNode nextSib parent
                writeIORef shown newNode
              pure st {machine = machine'}
            True -> do
              -- Built where the placeholder is, which the parent may have
              -- moved meanwhile; until a build succeeds it stays.
              (machine', renderChildRef') <- build
              let newNode = V.extract machine'
              for_ parent $ \pn -> do
                DOM.insertBefore newNode node pn
                DOM.removeChild node pn
              writeIORef shown newNode
              writeIORef broken False
              pure $ RenderState {machine = machine', renderChildRef = renderChildRef', shown, broken}
      where
        -- A patch that failed has changed part of the page already. What it
        -- left goes (the old machine is halted, which lets its refs go, and
        -- its root is taken off the page if the patch had not), and an
        -- empty text node holds the place where the root was before it.
        tearDown RenderState {machine, shown, broken} node parent nextSib = do
          placeholder <- DOM.createTextNode "" document
          substInParent placeholder nextSib parent
          void $ tryAny (V.halt machine)
          DOM.parentNode node >>= traverse_ (DOM.removeChild node)
          writeIORef shown placeholder
          writeIORef broken True
        build = do
          renderChildRef <- newIORef child
          collecting <- newIORef Nothing
          -- For a field's value a render skipped, written later by the
          -- driver (see 'FieldAction').
          u <- askUnliftIO
          let runner = unliftIO u
          let spec = mkSpec adoption runner handler renderChildRef collecting document
          machine <- V.buildVDom spec vdom
          pure (machine, renderChildRef)
        hydrate candidate = do
          renderChildRef <- newIORef child
          collecting <- newIORef Nothing
          -- The same as for 'build'.
          u <- askUnliftIO
          let runner = unliftIO u
          let spec = mkSpec adoption runner handler renderChildRef collecting document
          machine <- V.hydrateVDom spec candidate vdom
          pure (machine, renderChildRef)

    -- The root's node first in the container (where the node it adopted
    -- is, unless that was replaced or left for a node after it), and
    -- nothing after it: what the page had there that the component does
    -- not render.
    putFirst :: DOM.Node -> m ()
    putFirst node = do
      let parent = toNode container
      DOM.insertChildIx 0 node parent
      let removeFrom = \case
            Nothing -> pass
            Just next -> do
              after <- DOM.nextSibling next
              DOM.removeChild next parent
              removeFrom after
      removeFrom =<< DOM.nextSibling node

removeChild
  :: forall m state action slots output
   . (DOM.MonadBrowserDOM m, MonadIO m)
  => RenderState m state action slots output
  -> m ()
removeChild (RenderState {shown}) = do
  node <- readIORef shown
  npn <- DOM.parentNode node
  traverse_ (DOM.removeChild node) npn

substInParent :: (DOM.MonadBrowserDOM m) => DOM.Node -> Maybe DOM.Node -> Maybe DOM.Node -> m ()
substInParent newNode (Just sib) (Just pn) = void $ DOM.insertBefore newNode sib pn
substInParent newNode Nothing (Just pn) = void $ DOM.appendChild newNode pn
substInParent _ _ _ = pass
