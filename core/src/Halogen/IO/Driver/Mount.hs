{-# LANGUAGE MultiWayIf #-}

-- | The driver, with what only this package uses besides 'runUI'
-- ('runUIInitialized', for "Halogen.Static"). Not exposed: the public face
-- is "Halogen.IO.Driver".
module Halogen.IO.Driver.Mount
  ( RenderSpec (..)
  , ChildSlots (..)
  , runUI
  , runUIListening
  , runUIInitialized
  , HalogenSocket (..)
  )
where

import Control.Exception (onException, throwIO, try)
import Data.Dynamic (Dynamic (..))
import Data.Map.Strict qualified as M
import Data.NT
import Data.Row
import GHC.Clock (getMonotonicTime)
import HPrelude hiding (get, onException, throwIO, try)
import Halogen.Activity.Control.Internal (controlFor)
import Halogen.Activity.Internal qualified as Activity
import Halogen.Component
import Halogen.Data.Slot qualified as Slot
import Halogen.HTML.Core qualified as HC
import Halogen.IO.Driver.Eval
import Halogen.IO.Driver.Runtime
import Halogen.IO.Driver.State
import Halogen.Query.HalogenQ qualified as HQ
import Halogen.Query.Input
import Halogen.Query.Input qualified as Input
import Halogen.Subscription qualified as HS
import Halogen.Trace.Internal qualified as Trace
import Halogen.VDom.DOM.Prop (ElemRef (..))
import Type.Reflection (eqTypeRep, (:~~:) (..))
import UnliftIO.Exception (tryAny)
import Unsafe.Coerce (unsafeCoerce)
import Web.DOM.Element (Element)
import Web.DOM.Internal.Types (Node)

data HalogenSocket query output m = HalogenSocket
  { query :: forall a. query a -> m (Maybe a)
  -- ^ Waits for the answer: not to be called from a component's
  -- 'Halogen.Query.HalogenM.sync' in the same tree, which would wait
  -- for itself.
  , messages :: HS.Emitter m output
  , dispose :: m ()
  -- ^ Finalize the tree and take it off the page. When it returns, every
  -- component's @Finalize@ has run its synchronous part (whichever thread
  -- runs the tree's loop, and however many callers dispose of it at once);
  -- what a finalizer waits for in a 'liftIO', and what follows that wait,
  -- goes on afterwards, and 'waitActivity' with
  -- 'Halogen.Activity.quiet' waits for it. Disposing of a tree twice does
  -- nothing more.
  , activity :: m Activity.Activity
  -- ^ What this tree alone is doing, as "Halogen.Activity" reads every
  -- tree: one tree until it is disposed of, running or not, and its fibers
  -- waiting in a 'liftIO'. For a program that runs several trees and has to
  -- know about one (a server with a tree per connection, a test beside
  -- others). Once the tree is disposed of, no tree, and what of it is still
  -- at work: its finalizers' fibers that wait, and what follows their
  -- waits, until they end ("Halogen.Activity"'s 'Halogen.Activity.activity'
  -- does not count those).
  , waitActivity :: (Activity.Activity -> Bool) -> m ()
  -- ^ Return once 'activity' satisfies the predicate, woken by every change
  -- of what readings are made of, never by a clock, as
  -- 'Halogen.Activity.waitActivity' (whose haddock says which predicate to
  -- wait for). No deadline of its own. On a tree that has been disposed of
  -- and has nothing left at work, a predicate that its last reading does
  -- not satisfy throws 'Halogen.Activity.ActivityEnded' instead of waiting
  -- for ever; after 'dispose', @waitActivity quiet@ returns once every
  -- finalizer has ended.
  , waitActivityWith :: forall s. (Eq s) => STM s -> (Activity.Activity -> s -> Bool) -> m ()
  -- ^ 'waitActivity' with a predicate that also sees a value of the
  -- caller's, read in 'STM', as in 'Halogen.Activity.waitActivityWith'. A
  -- change of the value wakes the wait. The field is polymorphic, so
  -- @socket.waitActivityWith@ does not work: take it out with a pattern, as
  -- for 'query'.
  }

data RenderSpec (m :: Type -> Type) (r :: Type -> Type -> Row Type -> Type -> Type) = RenderSpec
  { render
      :: forall s act ps o
       . (Input act -> m ())
      -> ChildSlots ps m act r
      -> HC.HTML (ComponentSlot ps m act) act
      -> Maybe (r s act ps o)
      -> m (r s act ps o)
  , renderChild :: forall s act ps o. r s act ps o -> r s act ps o
  , removeChild :: forall s act ps o. r s act ps o -> m ()
  , dispose :: forall s act ps o. r s act ps o -> m ()
  , sameElement :: Element -> Element -> m Bool
  -- ^ Whether two handles are the one element. Only the renderer knows
  -- what its elements are (on wasm two handles for one element need not be
  -- equal), and the driver asks when a @ref@'s element is removed: see
  -- 'Input.RefUpdate'. A renderer that makes no elements is never asked.
  , rootNode :: forall s act ps o. r s act ps o -> m (Maybe Node)
  -- ^ The DOM node that stands for a component's rendering on the page,
  -- for "Halogen.Trace"'s 'Halogen.Trace.rootNode' (a panel outlines it).
  -- 'Nothing' from a renderer whose output is not the DOM's.
  }

-- | What a render pass hands the renderer for the child components in the
-- HTML. Every slot the renderer meets goes to one of the two, or the child
-- in it is taken for gone once the render is over: it is taken off the
-- page and finalized.
data ChildSlots ps m act r = ChildSlots
  { renderSlot :: ComponentSlotBox ps m act -> m (RenderStateX r)
  -- ^ A slot the render reached: the child already there, which gets the
  -- slot's input as its @Receive@, or a new one, rendered and initialized
  -- after the render.
  , keepSlot :: ComponentSlotBox ps m act -> m (RenderStateX r)
  -- ^ A slot of what the render left as it was (a memoized node it
  -- skipped, its input being equal): the child already there, left as it
  -- is, with no @Receive@ (its input cannot have changed). A slot with no
  -- child there yet is rendered as 'renderSlot' would.
  }

-- | Mount a component. The tree runs on a loop of its own (see
-- "Halogen.IO.Driver.Runtime"): the component's state, children, renders
-- and lifecycle are only ever touched there, one piece of work at a time,
-- and its programs wait only in 'Halogen.Query.HalogenM.Async' ('async').
--
-- The tree is handed over once it has rendered and its components have
-- run the synchronous part of their @Initialize@: what an @Initialize@
-- waits for in 'async' goes on afterwards, and holds up only its own
-- component (see 'Halogen.Query.HalogenQ.Initialize').
--
-- All the driver asks of the component monad is a way into 'IO' and back:
-- the loop, the fibers and their workers are the runtime's own threads.
runUI
  :: forall m r f i o
   . (MonadUnliftIO m)
  => RenderSpec m r
  -> Component f i o m
  -> i
  -> m (HalogenSocket f o m)
runUI = mount False Nothing

-- | 'runUI', with a listener on the tree's outputs that is subscribed
-- before any of the components' code runs, so it hears every output the
-- root raises: those its @Initialize@ raises, and those of the work that
-- @Initialize@ starts, included. A subscription to 'messages' can only be
-- made once 'runUI' has returned, and the outputs raised before then reach
-- no listener. The listener stays subscribed as long as the tree is there;
-- it runs on the tree's loop, as every listener to 'messages' does.
runUIListening
  :: forall m r f i o
   . (MonadUnliftIO m)
  => (o -> m ())
  -> RenderSpec m r
  -> Component f i o m
  -> i
  -> m (HalogenSocket f o m)
runUIListening listener = mount False (Just listener)

-- | 'runUI', handed over only once every @Initialize@ the tree has started
-- has ended, what it waited for included, and the components those made
-- have ended theirs. Nothing in a running tree waits for that; a page
-- rendered ahead of its program does ("Halogen.Static"), so that it shows
-- what the components load when they start.
runUIInitialized
  :: forall m r f i o
   . (MonadUnliftIO m)
  => RenderSpec m r
  -> Component f i o m
  -> i
  -> m (HalogenSocket f o m)
runUIInitialized = mount True Nothing

mount
  :: forall m r f i o
   . (MonadUnliftIO m)
  => Bool
  -> Maybe (o -> m ())
  -> RenderSpec m r
  -> Component f i o m
  -> i
  -> m (HalogenSocket f o m)
mount toTheEnd listener spec@RenderSpec {dispose} c i = withRunInIO $ \runInIO -> do
  loop <- newLoop
  -- On the thread that mounts: a test's bracket open there controls the
  -- tree ("Halogen.Activity.Control"). With none open anywhere, one read.
  control <- controlFor loop
  batch <- newIORef Nothing
  initializing <- newIORef (0, [])
  let tree = Tree {loop, runM = runInIO, batch, render = renderComponent tree spec, initializing, control}
  sio <- runInIO HS.create
  -- Before the tree's first piece of work, where its components' code
  -- starts (their 'initialState' first): nothing the root raises can come
  -- before this listener.
  for_ listener (runInIO . void . HS.subscribe sio.emitter)
  mounted <- newEmptyMVar
  -- The tree's outputs reach its listeners at once, on the tree's loop, as
  -- in purescript-halogen: a listener must not wait for the tree itself.
  let emit o = runInIO (HS.notify sio.listener o)
  enter loop $ do
    -- Counted for "Halogen.Activity" from inside its first piece of work,
    -- so that the tree is never seen idle before it has rendered and
    -- initialized; a mount that fails takes it out again.
    registration <- Activity.register loop
    ( do
        -- The initializers have run their synchronous parts when this returns.
        root <- withBatch tree (runComponent tree spec Nothing emit i c)
        if toTheEnd
          then whenInitialized tree (putMVar mounted (registration, root))
          else putMVar mounted (registration, root)
      )
      `onException` Activity.deregister registration
  (registration, root) <- takeMVar mounted
  disposed <- newIORef False
  pure
    $ HalogenSocket
      { query = liftIO . askRoot tree root
      , messages = sio.emitter
      , dispose = liftIO (disposeRoot tree disposed registration root)
      , activity = liftIO (fst <$> Activity.treeReading registration loop)
      , waitActivity = liftIO . Activity.waitReading (pure ()) (Activity.treeReading registration loop)
      , waitActivityWith = \extra -> liftIO . Activity.waitReadingWith extra (Activity.treeReading registration loop)
      }
  where
    askRoot :: forall a. Tree m r -> DriverStateRef m r f o -> f a -> IO (Maybe a)
    askRoot tree (DriverStateRef var) q = do
      answer <- newEmptyMVar
      enter tree.loop $ do
        ds <- readIORef var
        life <- readIORef ds.life
        if life /= Alive
          then putMVar answer (Done Nothing)
          else launchOwned var False (const pass) (evalQ var q) (putMVar answer)
      takeMVar answer >>= \case
        Done a -> pure a
        Failed e -> throwIO e
        Cancelled -> pure Nothing

    disposeRoot :: Tree m r -> IORef Bool -> Int -> DriverStateRef m r f o -> IO ()
    disposeRoot tree disposed registration (DriverStateRef var) = do
      done <- newEmptyMVar
      -- Whichever thread runs this, a failure goes back to the caller.
      enter tree.loop $ putMVar done <=< (try :: IO () -> IO (Either SomeException ())) $ do
        wasDisposed <- atomicModifyIORef' disposed (True,)
        unless wasDisposed $ do
          let finalizeAll = withBatch tree $ do
                ds <- readIORef var
                finalize tree (DriverStateX ds)
                for_ ds.rendering (treeRunM tree . dispose)
          -- Uncounted once its finalizers have run their synchronous
          -- parts, even if one of them failed: the tree is gone either way.
          finalizeAll `finally` Activity.deregister registration
      takeMVar done >>= either throwIO pure

-- | Run the lifecycle work that a render transaction collects once the
-- outermost one is over: finalizers, then initializers (a parent's after
-- its children's). Also when it fails: what it did before failing stays
-- done. Neither is waited for past its synchronous part, so when this
-- returns every @Initialize@ the transaction started has reached its first
-- wait or ended; a nested transaction leaves its own to the outermost one.
withBatch :: Tree m r -> IO a -> IO a
withBatch tree act =
  readIORef tree.batch >>= \case
    Just _ -> act
    Nothing -> do
      b <- Batch <$> newIORef [] <*> newIORef []
      writeIORef tree.batch (Just b)
      result <- act `onException` carryOut b
      result <$ carryOut b
  where
    carryOut b = do
      writeIORef tree.batch Nothing
      sequence_ . reverse =<< readIORef b.finalizers
      traverse_ (launchFree tree.loop . sync) . reverse =<< readIORef b.initializers

-- | Run this (on the loop) once none of the tree's @Initialize@ programs is
-- left running: now, if none is.
whenInitialized :: Tree m r -> IO () -> IO ()
whenInitialized tree k = do
  now <- atomicModifyIORef' tree.initializing $ \(n, ks) ->
    if n == 0 then ((n, ks), True) else ((n, k : ks), False)
  when now k

-- | Create a component, render it, and have the render transaction
-- initialize it after its children.
runComponent
  :: forall m r f' i' o'
   . (MonadIO m)
  => Tree m r
  -> RenderSpec m r
  -> Maybe Int
  -> (o' -> IO ())
  -> i'
  -> Component f' i' o' m
  -> IO (DriverStateRef m r f' o')
runComponent tree spec parent handler input (Component info cs) = do
  initial <- treeRunM tree (cs.initialState input)
  ds <- initDriverState info cs initial handler tree parent
  Trace.emit ds.tag Trace.Mounted
  Trace.register
    ds.tag.id
    Trace.Entry
      { restore = restoreWith tree spec ds.selfRef
      , node = readIORef ds.selfRef >>= \d -> join <$> traverse (treeRunM tree . specRootNode spec) d.rendering
      }
  b <- currentBatch tree
  before <- atomicModifyIORef' b.initializers ([],)
  -- A first render that fails leaves nothing of the component behind: the
  -- parent takes back only the children it was handed, which this one is
  -- not yet, so the registration above is taken out here, and the trace
  -- hears the component end as it hears any other.
  let abandon = do
        writeIORef ds.life Dead
        Trace.deregister ds.tag.id
        Trace.emit ds.tag Trace.Finalized
  renderComponent tree spec ds.selfRef `onException` abandon
  children <- readIORef b.initializers
  let var = ds.selfRef
      initializer = do
        -- None for a component a failed render pass took back.
        life <- readIORef ds.life
        when (life == Alive) $ do
          -- The children's initializers, then this one's @Initialize@, then
          -- what the component was sent before it was ready for it. Each
          -- @Initialize@ is a fiber of its component, which runs until it
          -- first waits before 'launchOwned' returns, and no more is waited
          -- for: unlike purescript-halogen, where a component's initializer
          -- waits for its children's to end, one that waits (for what it
          -- loads, say) holds up nothing but the rest of itself. Its
          -- ancestors, the program whose render made it, and the queries and
          -- outputs that pass through them would otherwise all wait for the
          -- slowest @Initialize@ below them.
          sequence_ (reverse children)
          atomicModifyIORef' tree.initializing (\(n, ks) -> ((n + 1, ks), ()))
          launchOwned var False (const pass) (evalM var (runNT cs.eval (HQ.Initialize ()))) $ \outcome -> do
            report "A lifecycle handler" outcome
            ks <- atomicModifyIORef' tree.initializing $ \(n, ks) ->
              if n == 1 then ((0, []), ks) else ((n - 1, ks), [])
            sequence_ (reverse ks)
          Trace.emit ds.tag Trace.Initialized
          handlePending ds.pendingQueries >> handlePending ds.pendingOuts
  writeIORef b.initializers (initializer : before)
  pure (DriverStateRef var)

currentBatch :: Tree m r -> IO Batch
currentBatch tree =
  readIORef tree.batch
    >>= maybe (throwIO (ErrorCall "Halogen internal error: no render transaction")) pure

-- | Render a component (if it is alive), in a render transaction: the
-- actions raised meanwhile start once it is over.
renderComponent :: (MonadIO m) => Tree m r -> RenderSpec m r -> IORef (DriverState m r s f act ps i o) -> IO ()
renderComponent tree spec var = do
  ds <- readIORef var
  life <- readIORef ds.life
  inPass <- readIORef ds.inPass
  if
    | life /= Alive -> pure ()
    | inPass -> writeIORef ds.renderAgain True
    | otherwise -> withBatch tree $ do
        outermost <- isNothing <$> readIORef ds.pendingHandlers
        when outermost $ writeIORef ds.pendingHandlers (Just [])
        let passes = do
              writeIORef ds.renderAgain False
              timed (renderPass tree spec var)
              again <- readIORef ds.renderAgain
              when again passes
            -- The clock is read only for a listener.
            timed pass' =
              Trace.listening >>= \case
                False -> pass'
                True -> do
                  start <- getMonotonicTime
                  pass'
                  end <- getMonotonicTime
                  Trace.emit ds.tag (Trace.Rendered ((end - start) * 1000))
            -- The actions raised during the transaction, run in order once
            -- it is over, and those they raise in turn. The queue is taken
            -- whole, so if the thread draining it is killed in one of them
            -- (it runs the loop, and the kill goes on to the loop), the rest
            -- would be lost: a field's action among them would never count
            -- its field's hold out, and the field would never be written
            -- again. So the drain hands the one it was in, what it has not
            -- run yet, and what was queued meanwhile, to the loop, for the
            -- thread the loop goes to next, and closes the queue. Under one
            -- mask, as the loop's other hand-overs are. Each piece of work
            -- runs once however often it is called ('once'): the one the
            -- kill cut short may not have begun (the kill can arrive as the
            -- drain lets it run), and then it runs on the next thread.
            handlers = mask $ \restore -> drain restore
            drain restore = do
              pending <- readIORef ds.pendingHandlers
              case pending of
                Just hs@(_ : _) -> do
                  writeIORef ds.pendingHandlers (Just [])
                  runEach restore (reverse hs)
                  drain restore
                _ -> writeIORef ds.pendingHandlers Nothing
            runEach restore = \case
              [] -> pass
              h : rest -> do
                restore h `onException` handOn (h : rest)
                runEach restore rest
            handOn rest = do
              later <- atomicModifyIORef' ds.pendingHandlers (Nothing,)
              for_ (rest <> maybe [] reverse later) $ \h -> post tree.loop (runHandler var h)
        writeIORef ds.inPass True
        (passes >> writeIORef ds.inPass False)
          `onException` (writeIORef ds.inPass False >> when outermost handlers)
        when outermost handlers

-- | Work that runs at most once, however often it is called. It is
-- claimed under a mask, as its first step, and the body is given the
-- mask's @restore@: a kill that arrives before the claim leaves it to run
-- when called again, and one after the claim reaches the body, masked or
-- not as the body chooses. Each action the component's HTML raises is
-- such work, so that the drain of the queue of handlers can hand on the
-- one a kill cut short without running it twice.
once :: ((forall a. IO a -> IO a) -> IO ()) -> IO (IO ())
once body = do
  taken <- newIORef False
  pure $ mask $ \restore -> do
    already <- atomicModifyIORef' taken (True,)
    unless already (body restore)

-- | One walk of the component's HTML against what it rendered last.
--
-- A walk that fails commits nothing: the component keeps the children and
-- rendering it had, and the children this walk created are removed (none
-- of their code has run: they go without a finalizer, and their
-- initializers do nothing). That holds up to the commit, taking the
-- children the walk dropped off the page included. It is not tried again
-- by itself; the next state change renders again (and the renderer, which
-- may have changed part of the page before failing, has to cope: see
-- "Halogen.VDom.Driver").
renderPass :: forall m r s f act ps i o. (MonadIO m) => Tree m r -> RenderSpec m r -> IORef (DriverState m r s f act ps i o) -> IO ()
renderPass tree spec var = do
  ds <- readIORef var
  childrenIn <- newIORef ds.children
  childrenOut <- newIORef Slot.empty
  created <- newIORef []
  let handler :: Input act -> IO ()
      handler = \case
        -- A ref is recorded as soon as its element is created or removed:
        -- initializers, which run after the render, may look it up.
        Input.RefUpdate (Input.RefLabel p) (Created el) -> modifyIORef' var $ \d -> d {refs = M.insert p el d.refs}
        -- A removal clears the label only if it still holds the element
        -- that goes. When a keyed element is replaced by one under a new
        -- key with the same label, the reconciler builds the children under
        -- new keys before it halts those whose keys went
        -- ('Halogen.VDom.Utils.diffWithKeyAndIxE'), so the removal comes
        -- second and would otherwise take away the element just recorded.
        Input.RefUpdate (Input.RefLabel p) (Removed el) -> do
          held <- M.lookup p . (.refs) <$> readIORef var
          for_ held $ \current -> do
            same <- treeRunM tree (specSameElement spec current el)
            when same $ modifyIORef' var $ \d -> d {refs = M.delete p d.refs}
        Input.Action act -> do
          work <- once (\restore -> restore (launchAction var act))
          enterCallback tree.loop (runHandler var work)
        -- An action of a form field that renders @value@: the field leaves
        -- its @value@ alone until the action starts, which may be later, on
        -- the loop, after renders of a state that has not seen the event
        -- ('Input.FieldAction'). It is told just before the action runs, so
        -- the action's own render writes the value. A write a render
        -- skipped meanwhile, which no render has made since, is made once
        -- the action's synchronous part has run, however it ended: the
        -- field counts the actions under way, and one that never told it
        -- it ended would keep its owed writes from ever being made.
        --
        -- @started@ and the cleanup are installed under one mask, as the
        -- loop's other hand-overs are: the kill of the loop's thread cannot
        -- come after the action is counted as running and before what
        -- counts it out is in place. The cleanup runs masked, after the
        -- action; a kill that arrives meanwhile is delivered after it, and
        -- goes on to the loop. (A synchronous failure of the write goes to
        -- the console, as a failed action's does: it is not the work's to
        -- fail, which would leave the component's queue of handlers open.)
        --
        -- A component that has closed runs no action, and its field makes
        -- no write: a component taken out of the page leaves its nodes'
        -- machines as they were, and a write would land on a node no
        -- longer shown. Its action is abandoned, which counts it out all
        -- the same, whether the component closed before the action or
        -- during it.
        --
        -- The work is queued on the loop, and kept in the component's
        -- queue of handlers while a render transaction is under way; it
        -- runs unless the tree is disposed of first, and then the element
        -- goes with it, so no count is left that matters.
        --
        -- The work runs once however often it is called ('once'), so that
        -- a drain of the queue cut short can hand it on whether or not it
        -- had begun.
        Input.FieldAction release act -> do
          work <- once $ \restore -> do
            let alive = readIORef var >>= \d -> (== Alive) <$> readIORef d.life
                end =
                  alive >>= \case
                    False -> release.abandon
                    True ->
                      tryAny release.putBack >>= \case
                        Left e -> hPutStrLn stderr ("Halogen: putting back a field's value failed: " <> show e :: Text)
                        Right () -> pass
            alive >>= \case
              False -> release.abandon
              True -> do
                release.started
                restore (launchAction var act) `onException` end
                end
          enterCallback tree.loop (runHandler var work)
      childHandler :: act -> IO ()
      childHandler act = do
        work <- once (\restore -> restore (launchAction var act))
        queueOrRun ds.pendingQueries (runHandler var work)
  (rendering, children, gone) <-
    ( do
        rendering <-
          treeRunM tree
            $ specRender
              spec
              (liftIO . handler)
              ChildSlots
                { renderSlot = liftIO . slotChild tree spec ds.tag.id childHandler childrenIn childrenOut created
                , keepSlot = liftIO . keepChild tree spec ds.tag.id childHandler childrenIn childrenOut created
                }
              (ds.component.render ds.state)
              ds.rendering
        children <- readIORef childrenOut
        gone <- readIORef childrenIn
        Slot.foreachSlot gone $ \(DriverStateRef child) -> do
          cds <- readIORef child
          for_ cds.rendering (treeRunM tree . specRemove spec)
        pure (rendering, children, gone)
    )
      `onException` (sequence_ . reverse =<< readIORef created)
  modifyIORef' var $ \d -> d {rendering = Just rendering, children}
  Slot.foreachSlot gone $ \(DriverStateRef child) ->
    readIORef child >>= finalize tree . DriverStateX

-- | A child slot of a render pass: the child already there (which gets its
-- new input), or a new one.
slotChild
  :: forall m r ps act
   . (MonadIO m)
  => Tree m r
  -> RenderSpec m r
  -> Int
  -> (act -> IO ())
  -> IORef (Slot.SlotStorage ps (DriverStateRef m r))
  -> IORef (Slot.SlotStorage ps (DriverStateRef m r))
  -> IORef [IO ()]
  -> ComponentSlotBox ps m act
  -> IO (RenderStateX r)
slotChild tree spec parent handler childrenIn childrenOut created ComponentSlotBox {..} = do
  ref <-
    pop <$> readIORef childrenIn >>= \case
      Just (existing@(DriverStateRef child), rest) -> do
        writeIORef childrenIn rest
        cds <- readIORef child
        writeIORef cds.handlerRef (maybe pass handler . output)
        -- A fiber of the child's: it runs until it suspends, and the render
        -- goes on then. (Awaited here, a Receive that waits for its parent
        -- would wait for this render, which would wait for it.)
        launchOwned child False (const pass) (evalM child (runNT (unsafeCoerce cds.component.eval) (HQ.Receive input ()))) (report "A child's Receive")
        pure existing
      Nothing -> do
        new@(DriverStateRef child) <- runComponent tree spec (Just parent) (maybe pass handler . output) input component
        -- Taken back if the pass fails.
        modifyIORef' created ((readIORef child >>= discard tree spec . DriverStateX) :)
        pure new
  isDuplicate <- isJust . get <$> readIORef childrenOut
  when isDuplicate
    $ hPutStrLn stderr ("Halogen: Duplicate slot address was detected during rendering, unexpected results may occur" :: Text)
  modifyIORef' childrenOut (set ref)
  childRendering spec ref

-- | A child slot the render left as it was: the child already there goes on
-- as it is, without a @Receive@, and is not taken for gone. Its output is
-- handled through this pass's handler, as a rendered child's is; that
-- handler closes over nothing that changes from one pass to the next (the
-- component's own state and queue), and the slot's mapping of the output
-- is the one the last render that ran the memoized node gave, which the
-- node, being skipped, would give again, so the handler is the same either
-- way, and set here only so that a kept child is handled exactly as a
-- rendered one.
keepChild
  :: forall m r ps act
   . (MonadIO m)
  => Tree m r
  -> RenderSpec m r
  -> Int
  -> (act -> IO ())
  -> IORef (Slot.SlotStorage ps (DriverStateRef m r))
  -> IORef (Slot.SlotStorage ps (DriverStateRef m r))
  -> IORef [IO ()]
  -> ComponentSlotBox ps m act
  -> IO (RenderStateX r)
keepChild tree spec parent handler childrenIn childrenOut created box@ComponentSlotBox {pop, set, output} =
  pop <$> readIORef childrenIn >>= \case
    Just (existing@(DriverStateRef child), rest) -> do
      writeIORef childrenIn rest
      cds <- readIORef child
      writeIORef cds.handlerRef (maybe pass handler . output)
      modifyIORef' childrenOut (set existing)
      childRendering spec existing
    -- Not among the children the pass started with (a slot address used
    -- twice, one of the uses already taken): rendered, as it would be if
    -- the memoized node had run.
    Nothing -> slotChild tree spec parent handler childrenIn childrenOut created box

childRendering :: RenderSpec m r -> DriverStateRef m r f o -> IO (RenderStateX r)
childRendering spec ref =
  readRef ref >>= \(DriverStateX cds) -> case cds.rendering of
    Nothing -> throwIO (ErrorCall "Halogen internal error: child was not initialized in renderChild")
    Just r -> pure (RenderStateX (specChild spec r))

-- | A component made by a render pass that failed: no program of it has run
-- (its initializer waits for the render transaction), so it goes without
-- one, its children with it.
discard :: Tree m r -> RenderSpec m r -> DriverStateX m r f o -> IO ()
discard tree spec (DriverStateX ds0) = do
  ds <- readIORef ds0.selfRef
  writeIORef ds.life Dead
  Trace.deregister ds.tag.id
  Trace.emit ds.tag Trace.Finalized
  traverse_ cancelFiber =<< readIORef ds.fibers
  traverse_ HS.unsubscribe =<< atomicModifyIORef' ds.subscriptions (mempty,)
  Slot.foreachSlot ds.children $ \(DriverStateRef child) ->
    readIORef child >>= discard tree spec . DriverStateX
  -- Taking it off the page may fail too (it does in the pass it is taken
  -- back from, maybe): that is reported, and the rest is taken back still.
  for_ ds.rendering $ \rendering ->
    (try (treeRunM tree (specRemove spec rendering)) :: IO (Either SomeException ())) >>= \case
      Left e -> hPutStrLn stderr ("Halogen: removing a component a failed render made failed: " <> show e :: Text)
      Right () -> pass

-- | A component goes away, with its children: it is closed to everything
-- but its finalizer (its programs are cancelled, its subscriptions ended),
-- and the render transaction runs the finalizer. Once that is over the
-- component is dead, and whatever of it still runs is cancelled.
finalize :: Tree m r -> DriverStateX m r f o -> IO ()
finalize tree (DriverStateX ds0) = withBatch tree $ do
  let var = ds0.selfRef
  ds <- readIORef var
  life <- readIORef ds.life
  when (life == Alive) $ do
    writeIORef ds.life Closing
    Trace.deregister ds.tag.id
    Trace.emit ds.tag Trace.Finalized
    traverse_ cancelFiber =<< readIORef ds.fibers
    writeIORef ds.forks mempty
    traverse_ HS.unsubscribe =<< atomicModifyIORef' ds.subscriptions (mempty,)
    b <- currentBatch tree
    let finalizer =
          launchOwned var True (const pass) (evalM var (runNT ds.component.eval (HQ.Finalize ()))) $ \outcome -> do
            report "A finalizer" outcome
            writeIORef ds.life Dead
            traverse_ cancelFiber =<< readIORef ds.fibers
    modifyIORef' b.finalizers (finalizer :)
    Slot.foreachSlot ds.children $ \(DriverStateRef child) ->
      readIORef child >>= finalize tree . DriverStateX

-- | 'Halogen.Trace.restoreState' for one component: through its tree's
-- loop, as any of the tree's work, the state is put in and rendered, as a
-- program's 'Control.Monad.State.put' would be. A component that has gone,
-- or whose state's type is not this or is not known, is left alone.
restoreWith :: (MonadIO m) => Tree m r -> RenderSpec m r -> IORef (DriverState m r s f act ps i o) -> Dynamic -> IO Bool
restoreWith tree spec var (Dynamic given value) = do
  ds0 <- readIORef var
  case ds0.info.stateType of
    Just stateType
      | Just HRefl <- eqTypeRep given stateType -> do
          done <- newEmptyMVar
          -- Whichever thread runs this, a failure goes back to the caller.
          enter tree.loop $ putMVar done <=< (try :: IO Bool -> IO (Either SomeException Bool)) $ do
            ds <- readIORef var
            life <- readIORef ds.life
            if life /= Alive
              then pure False
              else do
                writeIORef var ds {state = value}
                Trace.emit ds.tag (Trace.StateChanged (Just (Dynamic stateType value)))
                renderComponent tree spec var
                pure True
          takeMVar done >>= either throwIO pure
    _ -> pure False

readRef :: DriverStateRef m r f o -> IO (DriverStateX m r f o)
readRef (DriverStateRef var) = DriverStateX <$> readIORef var

-- The fields are polymorphic, so not reached with a dot.
specRender
  :: RenderSpec m r
  -> (Input act -> m ())
  -> ChildSlots ps m act r
  -> HC.HTML (ComponentSlot ps m act) act
  -> Maybe (r s act ps o)
  -> m (r s act ps o)
specRender RenderSpec {render} = render

specRemove :: RenderSpec m r -> r s act ps o -> m ()
specRemove RenderSpec {removeChild} = removeChild

specSameElement :: RenderSpec m r -> Element -> Element -> m Bool
specSameElement RenderSpec {sameElement} = sameElement

specChild :: RenderSpec m r -> r s act ps o -> r s act ps o
specChild RenderSpec {renderChild = child} = child

specRootNode :: RenderSpec m r -> r s act ps o -> m (Maybe Node)
specRootNode RenderSpec {rootNode} = rootNode
