{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Redundant <$>" #-}

-- | The properties of an element and the machine that keeps them applied:
-- what "Halogen.VDom.DOM.Prop" exports, and 'buildPropWith', which only
-- the library's own renderer ("Halogen.VDom.Driver") calls.
--
-- A form field (an @input@, a @textarea@, a @select@) that renders
-- @value@ holds it while an action of its own listeners waits to start
-- (see 'diffProp'). What that takes, who keeps it, and what ends it:
--
-- +--------------------+--------------------------+-------------------------------------------------+
-- | What               | Kept by, for how long    | Changed by                                      |
-- +====================+==========================+=================================================+
-- | the count of held  | the backend, on the      | one up when a listener raises an action; one    |
-- | actions            | element, as long as the  | down when that action leaves 'Waiting' (it      |
-- |                    | element                  | starts, or is abandoned)                        |
-- +--------------------+--------------------------+-------------------------------------------------+
-- | an action's        | its 'FieldRelease', as   | 'Waiting' at the raise; 'Running' at @started@; |
-- | 'Phase'            | long as the action       | 'Done' at @putBack@, or at @abandon@ from       |
-- |                    |                          | either                                          |
-- +--------------------+--------------------------+-------------------------------------------------+
-- | the field's        | 'ValueHold', as long as  | one up at @started@, one down when a running    |
-- | running actions    | the element              | action is done                                  |
-- +--------------------+--------------------------+-------------------------------------------------+
-- | the owed write     | 'ValueHold', as long as  | set by a patch the count held, a @value@        |
-- |                    | the element              | dropped (the empty text) included; replaced by  |
-- |                    |                          | the next one held; cleared by a patch that      |
-- |                    |                          | writes or finds the value; made by the          |
-- |                    |                          | outermost @putBack@; dropped when the element's |
-- |                    |                          | machine halts                                   |
-- +--------------------+--------------------------+-------------------------------------------------+
--
-- Every field action the driver takes out of a component's queue of
-- handlers is run or abandoned: if the thread draining the queue is
-- killed, the action it was in and what it had not run yet go back to
-- the loop, for the thread the loop goes to next, and each runs once
-- (@renderComponent@ and @once@ in "Halogen.IO.Driver.Mount"). One seam
-- is left, in the loop itself ("Halogen.IO.Driver.Runtime"'s @runLoop@):
-- work it has taken off its queue and is about to run is lost if the kill
-- arrives just then, and a field's action queued behind a busy loop is
-- such work. The loop would have to hand that work on too, which it can
-- do only for work that runs once.
--
-- The driver (@renderPass@ in "Halogen.IO.Driver.Mount") calls @started@
-- and installs what ends the action under one mask, so the kill of the
-- loop's thread cannot come between them. It ends the action with
-- @putBack@, or with @abandon@ once the component has closed: a component
-- taken out of the page leaves its nodes' machines unhalted, and a write
-- to them would land on a node no longer shown. The listener abandons the
-- action if its handler throws. So every action leaves 'Waiting' and
-- 'Running' once, and the count and the running actions come back down,
-- whichever way the action ends.
module Halogen.VDom.DOM.Prop.Internal
  ( Prop (..)
  , ElemRef (..)
  , Holding (..)
  , buildPropWith
  )
where

import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.Map.Strict qualified as M
import Data.Primitive.MutVar
import Data.Text qualified as T
import HPrelude hiding (state)
import Halogen.VDom.DOM.HandlerOptions
import Halogen.VDom.DOM.Monad
import Halogen.VDom.Machine qualified as V
import Halogen.VDom.Types
import Halogen.VDom.Utils qualified as Util
import Web.DOM.Element (Element)
import Web.DOM.Internal.Types qualified as DOM
import Web.Event.Event hiding (defaultPrevented, target, type_)
import Web.Event.Event qualified as DOM
import Web.HTML.Common

data Prop msg
  = Attribute (Maybe Namespace) AttrName Text
  | forall val. Property (PropName val) (PropValue val)
  | -- | A listener for events of a type: the function says, while the event
    -- is being dispatched, what message it makes, if any, and the options
    -- which events it is asked about and what the listener does to the
    -- event itself ('HandlerOptions').
    Handler EventType HandlerOptions (Event -> Maybe msg)
  | Ref (ElemRef Element -> Maybe msg)

deriving instance Functor Prop

data ElemRef a
  = Created a
  | Removed a
  deriving (Functor)

type EventMap m a = Map Text (DomEventListener m, MutVar (PrimState m) (HandlerOptions, Event -> Maybe a))

data PropState m a = PropState
  { events :: MutVar (PrimState m) (EventMap m a)
  , props :: Map Text (Prop a)
  , hold :: IORef HoldCell
  -- ^ Whether the element holds its @value@ ('HoldCell'). Made with the
  -- element's machine and kept across patches, as the listeners are: a
  -- listener reads it when its event is dispatched.
  }

-- | Whether an element holds its @value@ while an action of its listeners
-- waits to start.
data HoldCell
  = -- | It has not rendered @value@ yet, or the renderer gave no
    -- 'Holding'.
    NoHold
  | -- | It renders @value@ but is not a form field (a @button@, say): its
    -- @value@ is written as before, and its listeners hold nothing. Kept so
    -- that the element's name is read once.
    NotAField
  | -- | A form field that has rendered @value@. Kept for as long as the
    -- element, even while it renders no @value@: an action raised before
    -- @value@ was dropped and rendered again is released into the same
    -- 'ValueHold' as the write it held.
    Held ValueHold

-- | How the library's renderer ("Halogen.VDom.Driver") has an element
-- hold its @value@ while an action of its listeners waits to start (see
-- 'diffProp').
data Holding m a = Holding
  { run :: forall x. m x -> IO x
  -- ^ Runs the component monad from 'IO', at any time later: for a write
  -- of @value@ a patch skipped, for the element's count of held actions,
  -- and for a listener's handler, which runs in 'IO' so that the count is
  -- released whichever way it ends.
  , wrap :: IO () -> IO () -> IO () -> a -> Maybe a
  -- ^ The message that carries a listener's message to the driver with
  -- the three calls the driver makes: the first just before the action
  -- starts, the second once its synchronous part has run, the third
  -- instead of both when the action will not run or its component has
  -- closed ('Halogen.Query.Input.FieldAction'). 'Nothing' for a message
  -- that is not an action, which is handed on as it is and holds nothing.
  }

-- | What a form field keeps while it renders @value@, besides the count of
-- held actions, which the backend keeps with the element
-- ('countHeldActions', see 'diffProp'). Made when the element first
-- renders @value@, and kept as long as the element.
data ValueHold = ValueHold
  { owed :: IORef (Maybe (IO Bool))
  -- ^ The write of @value@ a patch skipped while actions were held, if no
  -- patch has written or compared the value since. It is made once the
  -- element's actions have run, unless a render made it first; 'False'
  -- from it means another action is held, and the write is still owed.
  -- Read and written only on the tree's loop: by patches and by the
  -- driver's calls.
  , running :: IORef Int
  -- ^ How many of the element's actions have started and not finished
  -- their synchronous part. More than one when an action dispatches an
  -- event on its own field (from an 'H.sync'), whose action runs nested
  -- inside it. The owed write waits for the outermost: made by a nested
  -- one, it would put back the old text while the outer action has not
  -- stored the reader's edit yet, and the outer action's render would then
  -- write the edit again, which moves the caret.
  }

-- | Where one action of a form field's listener is: waiting to start,
-- running its synchronous part, or done (run, or abandoned).
data Phase = Waiting | Running | Done
  deriving (Eq)

propToStrKey :: Prop i -> Text
propToStrKey = \case
  Attribute (Just (Namespace ns)) (AttrName attr) _ -> "attr/" <> ns <> ":" <> attr
  Attribute _ (AttrName attr) _ -> "attr/:" <> attr
  Property (PropName prop) _ -> "prop/" <> prop
  Handler (DOM.EventType ty) _ _ -> "handler/" <> ty
  Ref _ -> "ref"

{-# INLINEABLE buildPropWith #-}
#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))
{-# SPECIALISE buildPropWith :: Maybe (Holding BrowserDOM a) -> (a -> BrowserDOM ()) -> DOM.Element -> V.Machine BrowserDOM [Prop a] () #-}
#else
{-# SPECIALISE buildPropWith :: Maybe (Holding MemDOM a) -> (a -> MemDOM ()) -> DOM.Element -> V.Machine MemDOM [Prop a] () #-}
#endif

-- | Apply a property list to an element, and keep applying it across
-- patches. With a 'Holding', an element that renders @value@ leaves it
-- alone at a patch while an action of the element's listeners waits to
-- start, and a write it skipped is made once the action has run, if no
-- render made it (see 'diffProp'); the driver makes the calls, on the
-- tree's loop (@renderPass@ in "Halogen.IO.Driver.Mount"). Without one
-- ('Halogen.VDom.DOM.Prop.buildProp'), @value@ is written at every patch
-- that finds the element holding another, as it always was.
buildPropWith
  :: forall m a
   . (MonadAttributes m, MonadIO m, DomElement m ~ DOM.Element)
  => Maybe (Holding m a)
  -> (a -> m ())
  -> DOM.Element
  -> V.Machine m [Prop a] ()
buildPropWith holding emit el = renderProp
  where
    renderProp :: V.Machine m [Prop a] ()
    renderProp ps1 = do
      events <- newMutVar mempty
      hold <- liftIO (newIORef NoHold)
      ps1' <- Util.strMapWithIxE ps1 propToStrKey (applyProp hold ps1 events)
      let state =
            PropState
              { events
              , props = ps1'
              , hold
              }
      pure $ V.Step () state patchProp haltProp

    patchProp :: PropState m a -> [Prop a] -> m (V.Step m [Prop a] ())
    patchProp state ps2 = do
      events <- newMutVar mempty
      let PropState {events = prevEvents, props = ps1, hold} = state
          onThese = diffProp hold ps2 prevEvents events
          onThis = removeProp hold prevEvents
          onThat = applyProp hold ps2 events
      props <- Util.diffWithKeyAndIxE ps1 ps2 propToStrKey onThese onThis onThat
      let nextState =
            PropState
              { events
              , props
              , hold
              }
      pure $ V.Step () nextState patchProp haltProp

    -- An element that goes owes nothing any more: a write of its @value@
    -- still owed would be made to a node no longer in the page.
    haltProp state = do
      liftIO (dropOwed state.hold)
      case M.lookup "ref" state.props of
        Just (Ref f) ->
          mbEmit (f (Removed el))
        _ -> pass

    mbEmit :: Maybe a -> m ()
    mbEmit = traverse_ emit

    -- A listener's message. The action it makes may only be queued, behind
    -- work that renders a state that has not seen the event, so the
    -- element's @value@ is left alone until the action starts (see
    -- 'diffProp'). The action goes to the driver as a 'FieldAction', with
    -- the calls that end the wait and make a write skipped meanwhile
    -- ('Holding''s @wrap@).
    --
    -- Only a form field that has rendered @value@ is 'Held', and it stays
    -- so while it renders none, so that a @value@ rendered again is held
    -- for the actions raised meanwhile. Any other element's listener (a
    -- button's click, a @mousemove@, a field that never rendered @value@)
    -- reads that it is not and hands its message on as it is, as before:
    -- no count, no cell, no mask. So does a listener when the renderer gave no
    -- 'Holding' ('Halogen.VDom.DOM.Prop.buildProp'): nothing could make a
    -- skipped write later, so nothing is held.
    raise :: IORef HoldCell -> a -> m ()
    raise cell msg = case holding of
      Nothing -> emit msg
      Just h ->
        liftIO (readIORef cell) >>= \case
          Held hold -> liftIO (raiseHeld h hold msg)
          _ -> emit msg

    -- The action is counted on the element before the driver has it, and
    -- counted out by the driver's @started@, just before it runs. Its
    -- 'Phase' makes each of the driver's calls count once, in order.
    --
    -- @abandon@ settles the action from whatever phase it reached, with no
    -- write: the driver calls it for an action whose component has
    -- closed, and the listener when its handler throws, since the driver
    -- may then not have the message and nobody would end the wait. A write
    -- still owed is left to the next render or action; the listener's
    -- thread may not be the loop's, and only the loop touches 'owed'.
    raiseHeld :: Holding m a -> ValueHold -> a -> IO ()
    raiseHeld h hold msg = mask $ \restore -> do
      at <- newIORef Waiting
      let move before after = atomicModifyIORef' at (\p -> (if p == before then after else p, p == before))
          started = do
            moved <- move Waiting Running
            when moved $ do
              atomicModifyIORef' hold.running (\n -> (n + 1, ()))
              runIn h (countHeldActions (-1) el)
          putBack = do
            moved <- move Running Done
            when moved $ do
              outermost <- atomicModifyIORef' hold.running (\n -> (n - 1, n == 1))
              when outermost (makeOwed hold)
          abandon =
            atomicModifyIORef' at (Done,) >>= \case
              Waiting -> runIn h (countHeldActions (-1) el)
              Running -> atomicModifyIORef' hold.running (\n -> (n - 1, ()))
              Done -> pass
      case h.wrap started putBack abandon msg of
        Nothing -> restore (runIn h (emit msg))
        Just carried -> do
          runIn h (countHeldActions 1 el)
          restore (runIn h (emit carried)) `onException` abandon

    -- The write of @value@ a patch skipped, if no patch has made it since.
    -- The backend makes it in one step with the check of the count: if
    -- another action of the element is held by then, it is still owed.
    makeOwed :: ValueHold -> IO ()
    makeOwed hold =
      readIORef hold.owed >>= traverse_ (\write -> write >>= \written -> when written (writeIORef hold.owed Nothing))

    -- The element's 'ValueHold', made when it first renders @value@, if
    -- the renderer gave a 'Holding' and the element is a field whose
    -- @value@ the reader edits or picks, so that a key typed or a choice
    -- made can be written over: a @textarea@, a @select@, and an @input@
    -- of any type but those whose @value@ is a label, a constant or
    -- nothing the reader sets (@button@, @submit@, @reset@, @image@,
    -- @checkbox@, @radio@, @hidden@, @file@). Another element's @value@
    -- (a @button@'s, an @\<input type=button>@'s) is written at every
    -- patch as before, so that an action reads what the last render set.
    --
    -- The element's name and its @type@, as the properties rendered with
    -- the @value@ give it, are read once, when the hold would be made: a
    -- later change of @type@ is not followed.
    valueHold :: IORef HoldCell -> [Prop a] -> m (Maybe ValueHold)
    valueHold cell ps = case holding of
      Nothing -> pure Nothing
      Just _ ->
        liftIO (readIORef cell) >>= \case
          Held hold -> pure (Just hold)
          NotAField -> pure Nothing
          NoHold ->
            formField ps >>= \case
              False -> Nothing <$ liftIO (writeIORef cell NotAField)
              True -> liftIO $ do
                hold <- ValueHold <$> newIORef Nothing <*> newIORef 0
                writeIORef cell (Held hold)
                pure (Just hold)

    -- Write a form field's @value@ in the backend's step, which leaves it
    -- alone while an action of the field is held, and keep a write so
    -- skipped as owed. Any other element's @value@ is written by @plain@,
    -- as it always was.
    writeValue :: IORef HoldCell -> [Prop a] -> PropValue x -> m () -> m ()
    writeValue cell ps val plain = case holding of
      Nothing -> plain
      Just h ->
        valueHold cell ps >>= \case
          Nothing -> plain
          Just vh -> owe h vh (setValueUnlessHeld val el)

    -- Make a write of a field's @value@ through the backend's step, and
    -- keep it as owed if the count held it: it replaces whatever was owed.
    owe :: Holding m a -> ValueHold -> m Bool -> m ()
    owe h vh step = do
      written <- step
      liftIO (writeIORef vh.owed (if written then Nothing else Just (runIn h step)))

    formField :: [Prop a] -> m Bool
    formField ps =
      (elementToNode el >>= nodeKind) <&> \case
        ElementKind ns (ElemName name)
          | html ns -> case T.toLower name of
              "textarea" -> True
              "select" -> True
              "input" -> inputType `notElem` ["button", "submit", "reset", "image", "checkbox", "radio", "hidden", "file"]
              _ -> False
        _ -> False
      where
        html = maybe True (== Namespace "http://www.w3.org/1999/xhtml")
        -- The last @type@ the list renders, as a property or an
        -- attribute; an input without one is a text field.
        inputType = T.toLower (fromMaybe "text" (lastOf (mapMaybe declaredType ps)))
        declaredType = \case
          Property (PropName "type") v | ScalarText t <- propScalar v -> Just t
          Attribute Nothing (AttrName "type") t -> Just t
          _ -> Nothing
        lastOf = foldl' (\_ x -> Just x) Nothing

    applyProp :: IORef HoldCell -> [Prop a] -> MutVar (PrimState m) (EventMap m a) -> Text -> Int -> Prop a -> m (Prop a)
    applyProp hold ps events _ _ v =
      case v of
        Attribute ns attr val -> do
          setAttribute ns attr val el
          pure v
        Property prop@(PropName name) val -> do
          if name == "value"
            then writeValue hold ps val (setProperty prop val el)
            else setProperty prop val el
          pure v
        Handler evty@(DOM.EventType ty) options f -> do
          M.lookup ty
            <$> readMutVar events
            >>= \case
              Just handler -> do
                replaceHandler evty handler options f
                pure v
              _ -> do
                ref <- newMutVar (options, f)
                -- The options are acted on here, in the listener, while the
                -- event is being dispatched: 'emit' may only queue the
                -- message for later (see 'HandlerOptions'). A handler with
                -- no match declared, the usual kind, costs nothing more
                -- than the test of its 'matching'.
                listener <- mkEventListener $ \ev -> do
                  (options', f') <- readMutVar ref
                  case options'.matching of
                    Nothing -> for_ (f' ev) $ \msg -> do
                      actOn options' ev
                      raise hold msg
                    -- The function decides before the listener acts, as
                    -- it does with no match: one that reads the event in
                    -- the listener ('Web.Event.Event.defaultPreventedNow')
                    -- sees it as the page dispatched it, not as this
                    -- handler's own 'preventDefault' left it.
                    Just match -> when (matchesEvent match ev) $ do
                      let message = f' ev
                      message `seq` actOn options' ev
                      traverse_ (raise hold) message
                atomicModifyMutVar'_ events (M.insert ty (listener, ref))
                target <- elementToEventTarget el
                addEventListener evty listener target
                when (options /= handlerOptions) $ setListenerOptions evty options listener target
                pure v
        Ref f -> do
          mbEmit (f (Created el))
          pure v

    diffProp
      :: IORef HoldCell
      -> [Prop a]
      -> MutVar (PrimState m) (EventMap m a)
      -> MutVar (PrimState m) (EventMap m a)
      -> Text
      -> Int
      -> Prop a
      -> Prop a
      -> m (Prop a)
    diffProp hold ps prevEvents events _ _ v1 v2 = do
      case (v1, v2) of
        (Attribute _ _ val1, Attribute ns2 attr2 val2) ->
          if val1 == val2
            then pure v2
            else do
              setAttribute ns2 attr2 val2 el
              pure v2
        -- A property is written only when its value changes, compared as the
        -- value the element would hold, which is what purescript-halogen-vdom's
        -- refEq decides for JavaScript scalars. Writing it on every patch would
        -- undo whatever the page changed in between: classes a JavaScript
        -- widget added, or a checkbox the user ticked.
        --
        -- @value@ is the exception, compared against the element itself on
        -- every patch: the user edits it, so an unchanged rendered value is not
        -- evidence that the element still holds it, and a component that turns
        -- an edit down expects its value put back.
        --
        -- But not while an action this element's listeners raised waits to
        -- start. The listener runs as the event is dispatched, and the action
        -- runs later, on the component's loop, when the loop is busy. Another
        -- action queued before it may render in between, and that render is of
        -- a state that has not seen the event: writing its value would take
        -- the reader's edit off the field, and the next keys would be typed on
        -- the old text. The render the action itself makes (or any later one)
        -- writes the value as above, so an edit the component turns down is
        -- still put back then. A skipped write is owed: if no render makes it
        -- (the action renders nothing, or a memoized node above the element
        -- skips it), it is made once the action has run
        -- (@renderPass@ in "Halogen.IO.Driver.Mount"), so that a value the
        -- program set in between still reaches the element.
        --
        -- The count is the element's, and the backend checks it and writes
        -- in one step ('setValueUnlessHeld'): a key typed between a check
        -- and a write would be counted, and still written over.
        (Property _ val1, Property prop2 val2)
          | prop2 == "value" -> do
              writeValue hold ps val2 $ do
                isEqual <- propertyEquals "value" val2 el
                unless isEqual $ setProperty prop2 val2 el
              pure v2
          | propScalar val1 == propScalar val2 ->
              pure v2
          | otherwise -> do
              setProperty prop2 val2 el
              pure v2
        (Handler {}, Handler evty@(DOM.EventType ty) options f) -> do
          handler <- (M.! ty) <$> readMutVar prevEvents
          replaceHandler evty handler options f
          atomicModifyMutVar'_ events (M.insert ty handler)
          pure v2
        -- A ref kept across a patch is told the element went from the old
        -- function and came to the new one. A ref holds a function, not a
        -- label, so the patch cannot tell whether the label changed; when
        -- it did, the old label has to stop holding the element and the
        -- new one has to start. The driver clears a label on 'Removed'
        -- only while it holds this very element (see @renderPass@ in
        -- "Halogen.IO.Driver.Mount"), so 'Removed' first and 'Created'
        -- second leave the element under the new label and nothing of it
        -- under the old one, and an unchanged label is cleared and written
        -- again with the same element. The other order would lose it: the
        -- 'Removed' after the 'Created' would find the element it removes
        -- and take the label away.
        (Ref f1, Ref f2) -> do
          mbEmit (f1 (Removed el))
          mbEmit (f2 (Created el))
          pure v2
        (_, _) ->
          pure v2

    -- Give a listener that stays the options and the function it uses
    -- next, and tell the backend when the options changed.
    replaceHandler :: DOM.EventType -> (DomEventListener m, MutVar (PrimState m) (HandlerOptions, Event -> Maybe a)) -> HandlerOptions -> (Event -> Maybe a) -> m ()
    replaceHandler evty (listener, ref) options f = do
      (previous, _) <- readMutVar ref
      writeMutVar ref (options, f)
      when (previous /= options)
        $ elementToEventTarget el
        >>= setListenerOptions evty options listener

    actOn :: HandlerOptions -> Event -> m ()
    actOn options ev = do
      when options.preventDefault $ DOM.preventDefault ev
      when options.stopPropagation $ DOM.stopPropagation ev

    removeProp hold prevEvents _ v =
      case v of
        Attribute ns attr _ ->
          removeAttribute ns attr el
        Property prop@(PropName name) _ -> do
          -- A form field's @value@ no longer rendered is reset like any
          -- other write of it: at once when nothing is held, and otherwise
          -- owed, so that the field keeps what the reader typed until the
          -- held actions have run. A @value@ rendered again before then
          -- replaces the owed reset. The reset is the empty text, written
          -- through the backend's step, which is what removing @value@
          -- leaves in a browser's field. The rest of the hold stays with
          -- the element.
          held <- if name == "value" then liftIO (readIORef hold) else pure NoHold
          case (holding, held) of
            (Just h, Held vh) -> owe h vh (setValueUnlessHeld (TxtProp "") el)
            _ -> removeProperty prop el
        Handler evty@(DOM.EventType ty) _ _ -> do
          handler <- (M.! ty) <$> readMutVar prevEvents
          elementToEventTarget el >>= removeEventListener evty (fst handler)
        -- A ref that a patch drops lets go of the element, which stays: no
        -- halt is coming to say so while the element is there, and when it
        -- comes, 'haltProp' finds no ref among the props to tell.
        Ref f ->
          mbEmit (f (Removed el))

-- | 'atomicModifyMutVar'' with the result discarded.
atomicModifyMutVar'_ :: (PrimMonad m) => MutVar (PrimState m) a -> (a -> a) -> m ()
atomicModifyMutVar'_ ref f = atomicModifyMutVar' ref ((,()) . f)

-- | 'Holding''s @run@, which a field selection cannot give at every type.
runIn :: Holding m a -> m x -> IO x
runIn Holding {run} = run

-- | Forget a write of an element's @value@ that a patch skipped: for a
-- @value@ the element no longer renders, and for an element that goes.
dropOwed :: IORef HoldCell -> IO ()
dropOwed cell =
  readIORef cell >>= \case
    Held hold -> writeIORef hold.owed Nothing
    _ -> pass
