{-# LANGUAGE CPP #-}

-- | A controlled text field: its @value@ is the component's state, and its
-- @input@ handler puts what the reader typed into the state. The listener
-- runs as the event is dispatched, and the action it raises runs later, on
-- the component's loop, when the loop is busy. A render of another
-- action's state in between must leave the reader's edit in the field.
--
-- These tests are native only. They render into the in-memory DOM
-- ("Halogen.Test.Native"), which is built only natively, and the suite runs
-- under Node on the browser backends, where there is no DOM. They also hold
-- the loop with an 'H.sync' that blocks while the test types, so that a key
-- comes after the render of an older state and before its action; a page's
-- program does not do that. In a browser, hspec-halogen's Caret tests make
-- the render of an older state the two ways a page can: a render that
-- types into the field itself (both backends), and a key while a long
-- render is preempted (WebAssembly only). They check the caret, and a write
-- skipped while a key the component ignores waited. The cases of an edit
-- the component turns down could be made the same way, and are left here.
-- A second key between that render and the action, as 'typedAround' types,
-- cannot be made in a browser: on WebAssembly the key's dispatch waits for
-- both, and on the JavaScript backend it needs the loop's thread preempted
-- across the page's tasks, which a test cannot arrange.
module Test.TypedValue (spec) where

import Prelude

#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))

import Test.Hspec (Spec, xdescribe)

spec :: Spec
spec = xdescribe "a controlled text field" $ pure ()

#else

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), SomeException, finally, throwIO, try)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.State.Class (get, gets, modify, put)
import Control.Monad.UUID (MonadUUID)
import Data.Foldable (for_)
import Data.Aeson qualified as Aeson
import Data.Foldable (traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Control.Monad (when)
import Data.Map.Strict qualified as M
import Data.Row (Empty, type (.==))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void, absurd)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import DOM.HTML.Indexed qualified as I
import Halogen.HTML.Properties qualified as HP
import Halogen.IO.Driver (ChildSlots (..), RenderSpec (..))
import Halogen.Query.Input (FieldRelease (..), Input (..))
import Halogen.Test.Native qualified as T
import Halogen.VDom.DOM.Monad (MemDOM, MirroredProps (..), MonadAttributes (..), PropValue (..), countMirrored, noProps, runMemDOM, setMirroredValue)
import Web.DOM.Internal.Types (Element)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Halogen.VDom.Driver (renderSpec)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldReturn)

-- | The field's text, and a count other actions change.
data Form = Form {text :: Text, other :: Int}

data FormAction = Typed Text | Pressed | Bump

-- | Where the test holds the 'Bump' action, which keeps the component's
-- loop busy while the test acts: 'holding' is filled once 'Bump' has
-- started, and 'Bump' then waits for 'goOn'; 'rendered' is filled once it
-- has changed its state (and so rendered), and it then waits for 'finish'.
data Gates = Gates
  { holding :: MVar ()
  , goOn :: MVar ()
  , rendered :: MVar ()
  , finish :: MVar ()
  }

newGates :: IO Gates
newGates = Gates <$> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar

-- | A form whose field shows the state's text. The handler of the field's
-- @input@ makes the next state with @accept@, or leaves the state alone
-- (and so renders nothing) when @accept@ gives 'Nothing'; 'Bump' makes the
-- next state with @bump@. A key pressed in the field raises 'Pressed',
-- which changes nothing.
form :: forall m. (MonadUnliftIO m) => Gates -> (Form -> Text -> Maybe Form) -> (Form -> Form) -> H.Component H.VoidF () Void m
form = formWith False

-- | 'form', with the field under a memoized node of the text when the
-- first argument says so: a render of an unchanged text skips the field.
formWith :: forall m. (MonadUnliftIO m) => Bool -> Gates -> (Form -> Text -> Maybe Form) -> (Form -> Form) -> H.Component H.VoidF () Void m
formWith memo gates accept bump =
  H.component
    (\() -> pure Form {text = "", other = 0})
    render
    [H.onAction act]
  where
    render :: Form -> H.ComponentHTML FormAction Empty m
    render s =
      HH.div_
        [ if memo then memoField s.text else field s.text
        , HH.span [HP.class_ (HH.ClassName "text")] [HH.text s.text]
        , HH.span [HP.class_ (HH.ClassName "other")] [HH.text (Text.pack (show s.other))]
        , HH.button [HP.class_ (HH.ClassName "bump"), HE.onClick (const Bump)] [HH.text "bump"]
        ]
    field :: Text -> H.ComponentHTML FormAction Empty m
    field t = HH.input [HP.class_ (HH.ClassName "field"), HP.value t, HE.onValueInput Typed, HE.onKeyDown (const Pressed)]
    memoField :: Text -> H.ComponentHTML FormAction Empty m
    memoField = HH.memoized (==) field
    act = \case
      Typed t -> get >>= \s -> for_ (accept s t) put
      Pressed -> pure ()
      -- Waits on the loop, as a long piece of work does: the tree runs
      -- nothing else meanwhile, and an event the test dispatches from its
      -- own thread is queued behind it.
      Bump -> do
        H.sync (liftIO (putMVar gates.holding () >> takeMVar gates.goOn))
        modify bump
        H.sync (liftIO (putMVar gates.rendered () >> takeMVar gates.finish))

-- | Every edit kept, and counted.
keep :: Form -> Text -> Maybe Form
keep s t = Just s {text = t, other = s.other + 1}

-- | Another action's change: the count, not the text.
count :: Form -> Form
count s = s {other = s.other + 1}

-- | What the field holds.
fieldValue :: T.View q i o -> IO Text
fieldValue view =
  (T.property "value" =<< T.element view ".field") >>= \case
    Just (T.ScalarText t) -> pure t
    Just other -> fail ("the field's value is not text: " <> show other)
    Nothing -> pure ""

-- | The reader types a character at the end of what the field shows.
typeAtEnd :: T.View q i o -> Text -> IO ()
typeAtEnd view c = do
  shown <- fieldValue view
  T.typeInto view ".field" (shown <> c)

-- | The reader presses a button that starts 'Bump'. While 'Bump' holds the
-- loop, the reader does @before@ in the field, whose action is queued
-- behind 'Bump'. 'Bump' renders its state, which has not seen that, and
-- holds the loop again, while the reader does @after@. Then everything
-- runs.
raced :: T.View q i o -> Gates -> IO () -> IO () -> IO ()
raced view gates before after = do
  let wait gate = T.within (("the test waited for Bump; the view: " <>) <$> T.html view) (takeMVar gate)
  clicked <- newEmptyMVar
  void (forkIO (T.click view ".bump" `finally` putMVar clicked ()))
  wait gates.holding
  before
  putMVar gates.goOn ()
  wait gates.rendered
  after
  putMVar gates.finish ()
  wait clicked
  T.settle view

-- | 'raced', with a character typed in the field before and after.
typedAround :: T.View q i o -> Gates -> Text -> Text -> IO ()
typedAround view gates second third = raced view gates (typeAtEnd view second) (typeAtEnd view third)

spec :: Spec
spec = describe "a controlled text field" $ do
  it "keeps what the reader typed through a render of a state that has not seen it" $ do
    gates <- newGates
    T.withView id (form gates keep count) () $ \view -> do
      typeAtEnd view "a"
      typedAround view gates "b" "c"
      fieldValue view `shouldReturn` "abc"
      T.textOf view ".text" `shouldReturn` "abc"
      -- Three edits and the bump.
      T.textOf view ".other" `shouldReturn` "4"

  it "shows a text the program sets while an action of the field that changes nothing waits" $ do
    gates <- newGates
    T.withView id (form gates keep (\s -> s {text = "set"})) () $ \view -> do
      typeAtEnd view "a"
      raced view gates (T.press view ".field" "Shift") (pure ())
      fieldValue view `shouldReturn` "set"
      T.textOf view ".text" `shouldReturn` "set"

  it "shows a text the program sets while an action of the field that changes nothing waits, under a memoized node" $ do
    gates <- newGates
    T.withView id (formWith True gates keep (\s -> s {text = "set"})) () $ \view -> do
      typeAtEnd view "a"
      raced view gates (T.press view ".field" "Shift") (pure ())
      fieldValue view `shouldReturn` "set"
      T.textOf view ".text" `shouldReturn` "set"

  describe "puts back an edit the component turns down" $ do
    -- No 'x' is kept.
    let noX s t = if Text.any (== 'x') t then Just s {other = s.other + 1} else keep s t
        noXQuietly s t = if Text.any (== 'x') t then Nothing else keep s t
    it "when nothing renders in between" $ do
      gates <- newGates
      T.withView id (form gates noX count) () $ \view -> do
        typeAtEnd view "a"
        typeAtEnd view "x"
        T.settle view
        fieldValue view `shouldReturn` "a"
        T.textOf view ".text" `shouldReturn` "a"

    it "when a render of a state that has not seen the edit comes before it" $ do
      gates <- newGates
      T.withView id (form gates noX count) () $ \view -> do
        typeAtEnd view "a"
        typedAround view gates "x" "b"
        -- The 'x' was turned down when its action ran, and the field put
        -- back to "a"; the 'b' was typed onto "ax", as the field showed it
        -- then, and turned down too.
        fieldValue view `shouldReturn` "a"
        T.textOf view ".text" `shouldReturn` "a"

    it "when the handler leaves the state as it was, so that it renders nothing" $ do
      gates <- newGates
      T.withView id (form gates noXQuietly count) () $ \view -> do
        typeAtEnd view "a"
        raced view gates (typeAtEnd view "x") (pure ())
        fieldValue view `shouldReturn` "a"
        T.textOf view ".text" `shouldReturn` "a"

    it "with another text of its own" $ do
      gates <- newGates
      T.withView id (form gates (\s t -> keep s (Text.toUpper t)) count) () $ \view -> do
        typeAtEnd view "a"
        typedAround view gates "b" "c"
        fieldValue view `shouldReturn` "ABC"
        T.textOf view ".text" `shouldReturn` "ABC"

  it "makes a write it skipped only once the field's outermost action has run, not from an action nested in it" $ do
    gates <- newGates
    seen <- newIORef []
    T.withView id (probe gates seen EditNested) () $ \view -> do
      typeAtEnd view "a"
      typeAtEnd view "b"
      raced view gates (typeAtEnd view "X") (pure ())
      -- The action dispatched a key on its own field before it stored the
      -- edit: the key's action, nested in it, left the field as the reader
      -- typed it.
      readIORef seen `shouldReturn` ["a", "ab", "abX"]
      fieldValue view `shouldReturn` "abX"
      T.textOf view ".text" `shouldReturn` "abX"

  it "writes a button's value while a click's action is queued" $ do
    gates <- newGates
    seen <- newIORef []
    T.withView id (probe gates seen EditKeeps) () $ \view -> do
      raced view gates (T.click view ".push") (pure ())
      -- The click's action read the button after the render that set it.
      readIORef seen `shouldReturn` ["new"]

  it "makes no write to a field that its own action removed" $ do
    gates <- newGates
    seen <- newIORef []
    T.withView id (probe gates seen EditRemoves) () $ \view -> do
      typeAtEnd view "a"
      typeAtEnd view "b"
      field <- T.element view ".field"
      raced view gates (typeAtEnd view "X") (pure ())
      (null <$> T.find view ".field") `shouldReturn` True
      T.textOf view ".text" `shouldReturn` "abX"
      -- The node is out of the page, holding what the reader typed.
      T.property "value" field `shouldReturn` Just (T.ScalarText "abX")

  it "makes a field's skipped write when the thread running its action is killed" $ do
    gates <- newGates
    seen <- newIORef []
    entered <- newEmptyMVar
    never <- newEmptyMVar
    T.withView id (probe gates seen (EditBlocks entered never)) () $ \view -> do
      let wait gate = T.within (("the test waited; the view: " <>) <$> T.html view) (takeMVar gate)
      typeAtEnd view "a"
      -- Another thread holds the loop while the reader types a K, and
      -- renders, skipping the write; then it runs the K's action, which
      -- waits on the loop until the thread is killed.
      runner <- forkIO (T.click view ".bump")
      wait gates.holding
      typeAtEnd view "K"
      putMVar gates.goOn ()
      wait gates.rendered
      putMVar gates.finish ()
      wait entered
      killThread runner
      T.settle view
      -- The action never kept the K. The write the render skipped is made
      -- all the same, when the kill ends the action: the field counts the
      -- actions under way, and one never counted out would keep the
      -- field's skipped writes from ever being made.
      fieldValue view `shouldReturn` "a"
      T.textOf view ".text" `shouldReturn` "a"
    putMVar never ()

  it "makes a write held while value was dropped and rendered again, once the waiting action has run" $ do
    gates <- newGates
    seen <- newIORef []
    T.withView id (probe gates seen ReAdds) () $ \view -> do
      typeAtEnd view "a"
      typeAtEnd view "b"
      -- While the key the component ignores waits, a render drops the
      -- field's value and another renders it again, with a new text.
      raced view gates (T.press view ".field" "Shift") (pure ())
      -- The field kept its text while the value was dropped.
      readIORef seen `shouldReturn` ["ab"]
      fieldValue view `shouldReturn` "set"

  it "keeps what the reader typed in a field whose value is dropped while the key's action waits" $ do
    gates <- newGates
    seen <- newIORef []
    T.withView id (probe gates seen ReAdds) () $ \view -> do
      typeAtEnd view "a"
      typeAtEnd view "b"
      raced view gates (typeAtEnd view "X") (pure ())
      -- The reset the dropped value owed was replaced by the value
      -- rendered again, and that by the X's own render.
      readIORef seen `shouldReturn` ["abX"]
      fieldValue view `shouldReturn` "abX"

  it "writes the value of an input that is a button while a click's action is queued" $ do
    gates <- newGates
    seen <- newIORef []
    T.withView id (probe gates seen EditKeeps) () $ \view -> do
      raced view gates (T.click view ".push-input") (pure ())
      readIORef seen `shouldReturn` ["new"]

  it "makes no write to the field of a component taken out of the page while the field's action waited" $ do
    gates <- newGates
    T.withView id (outer gates) () $ \view -> do
      typeAtEnd view "a"
      typeAtEnd view "b"
      field <- T.element view ".field"
      raced view gates (typeAtEnd view "X") (pure ())
      (null <$> T.find view ".field") `shouldReturn` True
      -- The node is out of the page, holding what the reader typed, and
      -- its action, abandoned, is counted out of it.
      T.property "value" field `shouldReturn` Just (T.ScalarText "abX")
      (.held) <$> readIORef field.props `shouldReturn` 0

  it "runs or hands on every field action of a render's queue when the thread draining it is killed" $ do
    target <- newIORef Nothing
    entered <- newEmptyMVar
    never <- newEmptyMVar
    T.withView id (drained target entered never) () $ \view -> do
      field <- T.element view ".field"
      writeIORef target (Just field)
      -- The thread that shows the typist runs the render, and then the two
      -- edits it typed; the first waits on the loop until the thread is
      -- killed.
      runner <- forkIO (T.click view ".show")
      T.within (pure "the test waited for the K's action") (takeMVar entered)
      killThread runner
      T.settle view
      -- The second edit ran on the loop's next thread, and the field
      -- holds nothing any more.
      (.held) <$> readIORef field.props `shouldReturn` 0
      T.click view ".reset"
      T.settle view
      fieldValue view `shouldReturn` "set"
    putMVar never ()

  describe "what a listener hands the driver" $ do
    it "is an Action for an element that renders no value, and carries the field's calls for one that does" $ do
      seen <- newIORef []
      withRendered (\i -> modifyIORef' seen (<> [heard i])) listeners $ \container _ -> do
        click container ".button"
        typeIn container ".unheld" "u"
        typeIn container ".field" "ab"
      readIORef seen `shouldReturn` ["Action Clicked", "Action (Entered u)", "FieldAction (Entered ab)"]

    it "leaves the field's value alone while the action waits, until the driver says it started" $ do
      held <- newIORef []
      withRendered (\i -> for_ (released i) (\r -> modifyIORef' held (<> [r]))) listeners $ \container rerender -> do
        typeIn container ".field" "ab"
        -- A render of a state that has not seen the edit leaves it.
        rerender "a"
        valueOf container `shouldReturn` "ab"
        -- Once the action has started, a render writes the value.
        readIORef held >>= traverse_ (.started)
        rerender "a"
        valueOf container `shouldReturn` "a"

    it "releases the field when the driver's handler throws before it has the action" $ do
      withRendered (\i -> for_ (released i) (\_ -> throwIO (ErrorCall "the handler failed"))) listeners $ \container rerender -> do
        typed <- try (typeIn container ".field" "ab")
        case typed of
          Left (_ :: SomeException) -> pure ()
          Right () -> expectationFailure "the handler's exception did not reach the dispatch"
        rerender "a"
        valueOf container `shouldReturn` "a"

    it "leaves the value to the element's count, which the backend checks in the step that writes" $ do
      withRendered (const (pure ())) listeners $ \container rerender -> do
        field <- N.querySelector ".field" container >>= maybe (fail "no field") pure
        let el = N.fromNative field :: Element
        -- A count the element holds, from wherever it came, keeps a render
        -- from writing the value: the renderer keeps no count of its own.
        runMemDOM (countHeldActions 1 el)
        rerender "b"
        valueOf container `shouldReturn` "a"
        runMemDOM (setValueUnlessHeld (TxtProp "c") el) `shouldReturn` False
        runMemDOM (countHeldActions (-1) el)
        rerender "b"
        valueOf container `shouldReturn` "b"
        runMemDOM (setValueUnlessHeld (TxtProp "c") el) `shouldReturn` True
        valueOf container `shouldReturn` "c"

    it "says in the in-memory step whether the count held the value, it was written, or the element held it" $ do
      props <- newIORef noProps {values = M.singleton "value" (N.ScalarText "a")}
      let value = M.lookup "value" . (.values) <$> readIORef props
      setMirroredValue props (N.ScalarText "a") `shouldReturn` Just False
      setMirroredValue props (N.ScalarText "b") `shouldReturn` Just True
      value `shouldReturn` Just (N.ScalarText "b")
      countMirrored props 1
      setMirroredValue props (N.ScalarText "c") `shouldReturn` Nothing
      value `shouldReturn` Just (N.ScalarText "b")

    it "counts an action released twice, by the driver and by the listener, once" $ do
      held <- newIORef []
      let handler i = for_ (released i) $ \r -> do
            n <- length <$> readIORef held
            modifyIORef' held (<> [r])
            -- The first action: started by the driver, which then throws,
            -- so the listener releases it again.
            when (n == 0) $ r.started >> throwIO (ErrorCall "the action failed")
      withRendered handler listeners $ \container rerender -> do
        _ <- try @SomeException (typeIn container ".field" "ab")
        -- The second action waits: the field is held by it alone.
        typeIn container ".field" "abc"
        rerender "a"
        valueOf container `shouldReturn` "abc"

-- | The state of 'probe': the field's text, whether the field is shown,
-- whether it renders its @value@, a button's value, and the refs of the
-- field and the button.
data Probe = Probe
  { typed :: Text
  , shown :: Bool
  , controlled :: Bool
  , label :: Text
  , fieldRef :: H.RefLabel
  , buttonRef :: H.RefLabel
  , inputButtonRef :: H.RefLabel
  }

data ProbeAction = Edited Text | Ignored | Pushed | PushedInput | Hold

-- | What 'probe' does with an edit of its field.
data Editing
  = -- | Keeps it.
    EditKeeps
  | -- | Dispatches a key on its own field first (a key the component
    -- ignores), notes what the field holds after it, then keeps the edit.
    EditNested
  | -- | Keeps it, and takes the field out of the page once it has an X.
    EditRemoves
  | -- | Keeps it, but an edit with a K fills the first variable and waits
    -- on the second, on the loop.
    EditBlocks (MVar ()) (MVar ())
  | -- | Keeps it; and 'Hold' renders the field without its @value@, notes
    -- what the field holds then, and renders it with the text @set@, in
    -- place of setting the label.
    ReAdds

-- | A field, and a button whose @value@ is the state's label. 'Hold' (the
-- @.bump@ button) holds the loop as 'Bump' does, and sets the label to
-- @new@. A click of the @.push@ button notes the button's @value@ as the
-- action reads it, through its ref.
probe :: forall m. (MonadUnliftIO m, MonadUUID m) => Gates -> IORef [Text] -> Editing -> H.Component H.VoidF () Void m
probe gates seen editing =
  H.component
    ( \() -> do
        fieldRef <- H.newRefLabel "field"
        buttonRef <- H.newRefLabel "button"
        inputButtonRef <- H.newRefLabel "input-button"
        pure Probe {typed = "", shown = True, controlled = True, label = "old", fieldRef, buttonRef, inputButtonRef}
    )
    render
    [H.onAction act]
  where
    render :: Probe -> H.ComponentHTML ProbeAction Empty m
    render s =
      HH.div_
        $ [ HH.input ([HP.class_ (HH.ClassName "field"), HP.ref s.fieldRef, HE.onValueInput Edited, HE.onKeyDown (const Ignored)] <> [HP.value s.typed | s.controlled])
          | s.shown
          ]
        <> [ HH.span [HP.class_ (HH.ClassName "text")] [HH.text s.typed]
           , HH.button [HP.class_ (HH.ClassName "push"), HP.ref s.buttonRef, HP.value s.label, HE.onClick (const Pushed)] [HH.text "push"]
           , HH.input [HP.class_ (HH.ClassName "push-input"), HP.type_ I.InputButton, HP.ref s.inputButtonRef, HP.value s.label, HE.onClick (const PushedInput)]
           , HH.button [HP.class_ (HH.ClassName "bump"), HE.onClick (const Hold)] [HH.text "bump"]
           ]
    note :: H.RefLabel -> H.HalogenM Probe ProbeAction Empty Void m ()
    note ref = do
      el <- H.getRef ref
      for_ el $ \e -> H.sync $ liftIO $ do
        value <- T.property "value" (N.toNative e)
        for_ value $ \case
          T.ScalarText t -> modifyIORef' seen (<> [t])
          _ -> pure ()
    act = \case
      Edited t -> case editing of
        EditKeeps -> modify (\s -> s {typed = t})
        EditNested -> do
          ref <- gets (.fieldRef)
          el <- H.getRef ref
          for_ el $ \e -> H.sync (liftIO (N.dispatch "keydown" (Aeson.object ["key" Aeson..= ("Shift" :: Text)]) (N.toNative e)))
          note ref
          modify (\s -> s {typed = t})
        EditRemoves -> modify (\s -> s {typed = t, shown = not (Text.any (== 'X') t)})
        EditBlocks entered never
          | Text.any (== 'K') t -> H.sync (liftIO (putMVar entered () >> takeMVar never))
          | otherwise -> modify (\s -> s {typed = t})
        ReAdds -> modify (\s -> s {typed = t})
      Ignored -> pure ()
      Pushed -> gets (.buttonRef) >>= note
      PushedInput -> gets (.inputButtonRef) >>= note
      Hold -> do
        H.sync (liftIO (putMVar gates.holding () >> takeMVar gates.goOn))
        case editing of
          ReAdds -> do
            modify (\s -> s {controlled = False})
            gets (.fieldRef) >>= note
            modify (\s -> s {controlled = True, typed = "set"})
          _ -> modify (\s -> s {label = "new"})
        H.sync (liftIO (putMVar gates.rendered () >> takeMVar gates.finish))

-- | The state of 'inner': its field's text, and a label from its input.
data Inner = Inner {innerText :: Text, given :: Text}

data InnerAction = InnerEdited Text

-- | A field whose text is the component's, and a label its parent gives.
inner :: forall m. (MonadUnliftIO m) => H.Component H.VoidF Text Void m
inner =
  H.component
    (\l -> pure Inner {innerText = "", given = l})
    render
    [ H.onAction (\(InnerEdited t) -> modify (\s -> s {innerText = t}))
    , H.onReceive (\l -> modify (\s -> s {given = l}))
    ]
  where
    render :: Inner -> H.ComponentHTML InnerAction Empty m
    render s =
      HH.div_
        [ HH.input [HP.class_ (HH.ClassName "field"), HP.value s.innerText, HE.onValueInput InnerEdited]
        , HH.span [HP.class_ (HH.ClassName "label")] [HH.text s.given]
        ]

-- | Whether 'outer' shows 'inner', and the label it gives it.
data Outer = Outer {showInner :: Bool, toInner :: Text}

-- | 'inner', under a button that holds the loop as 'Bump' does: it gives
-- 'inner' a new label, which renders it, and then takes it out of the
-- page.
outer :: forall m. (MonadUnliftIO m) => Gates -> H.Component H.VoidF () Void m
outer gates =
  H.component
    (\() -> pure Outer {showInner = True, toInner = "old"})
    render
    [H.onAction act]
  where
    render :: Outer -> H.ComponentHTML () ("inner" .== H.Slot H.VoidF Void ()) m
    render s =
      HH.div_
        $ [HH.slot "inner" () inner s.toInner absurd | s.showInner]
        <> [HH.button [HP.class_ (HH.ClassName "bump"), HE.onClick (const ())] [HH.text "bump"]]
    act () = do
      H.sync (liftIO (putMVar gates.holding () >> takeMVar gates.goOn))
      modify (\s -> s {toInner = "new"})
      modify (\s -> s {showInner = False})
      H.sync (liftIO (putMVar gates.rendered () >> takeMVar gates.finish))

-- | The state of 'drained': the field's text, and whether 'typist' is
-- shown.
data Drained = Drained {drainedText :: Text, typing :: Bool}

data DrainedAction = DrainedEdited Text | ShowTypist | Reset

-- | A field, and a button that shows 'typist', which types twice into the
-- field while it is made: during this component's render, so that both
-- actions wait in its queue of handlers until the render is over. An edit
-- with a K fills the first variable and waits on the second, on the loop;
-- @.reset@ sets the text to @set@.
drained :: forall m. (MonadUnliftIO m) => IORef (Maybe N.NativeNode) -> MVar () -> MVar () -> H.Component H.VoidF () Void m
drained target entered never =
  H.component
    (\() -> pure Drained {drainedText = "", typing = False})
    render
    [H.onAction act]
  where
    render :: Drained -> H.ComponentHTML DrainedAction ("typist" .== H.Slot H.VoidF Void ()) m
    render s =
      HH.div_
        $ [ HH.input [HP.class_ (HH.ClassName "field"), HP.value s.drainedText, HE.onValueInput DrainedEdited]
          , HH.button [HP.class_ (HH.ClassName "show"), HE.onClick (const ShowTypist)] [HH.text "show"]
          , HH.button [HP.class_ (HH.ClassName "reset"), HE.onClick (const Reset)] [HH.text "reset"]
          ]
        <> [HH.slot "typist" () (typist target) () absurd | s.typing]
    act = \case
      DrainedEdited t
        | Text.any (== 'K') t -> H.sync (liftIO (putMVar entered () >> takeMVar never))
        | otherwise -> modify (\s -> s {drainedText = t})
      ShowTypist -> modify (\s -> s {typing = True})
      Reset -> modify (\s -> s {drainedText = "set"})

-- | A component that, as it is made, types @K@ and then @b@ into the
-- field the variable holds.
typist :: forall m. (MonadUnliftIO m) => IORef (Maybe N.NativeNode) -> H.Component H.VoidF () Void m
typist target =
  H.component
    ( \() -> liftIO $ do
        readIORef target >>= traverse_ (\field -> T.typeIntoNode field "K" >> T.typeIntoNode field "b")
        pure ()
    )
    (\() -> HH.text "")
    []

-- | The actions of 'listeners'.
data Listened = Clicked | Entered Text

-- | What the driver hears, by constructor.
heard :: Input Listened -> Text
heard = \case
  Action a -> "Action " <> shown a
  FieldAction _ a -> "FieldAction " <> shown a
  RefUpdate _ _ -> "RefUpdate"
  where
    shown = \case
      Clicked -> "Clicked"
      Entered t -> "(Entered " <> t <> ")"

-- | The calls a field's action carries, if it is one.
released :: Input Listened -> Maybe FieldRelease
released = \case
  FieldAction r _ -> Just r
  _ -> Nothing

-- | A button, a text field that renders no @value@, and a field that
-- renders the text given.
listeners :: Text -> H.ComponentHTML Listened Empty MemDOM
listeners t =
  HH.div_
    [ HH.button [HP.class_ (HH.ClassName "button"), HE.onClick (const Clicked)] [HH.text "press"]
    , HH.input [HP.class_ (HH.ClassName "unheld"), HE.onValueInput Entered]
    , HH.input [HP.class_ (HH.ClassName "field"), HP.value t, HE.onValueInput Entered]
    ]

-- | Render HTML with the library's renderer ('renderSpec') into a new
-- container, with the test's handler of what the listeners hand on in
-- place of the driver's. The test gets the container and a function that
-- renders the HTML again for another text.
withRendered :: (Input Listened -> IO ()) -> (Text -> H.ComponentHTML Listened Empty MemDOM) -> (N.NativeNode -> (Text -> IO ()) -> IO a) -> IO a
withRendered handler html test = do
  container <- N.newContainer
  let RenderSpec {render} = renderSpec (N.fromNative N.ambientDocument) (N.fromNative container)
      slots = ChildSlots {renderSlot = \_ -> liftIO (fail "no slots"), keepSlot = \_ -> liftIO (fail "no slots")}
      handle = liftIO . handler
  first <- runMemDOM (render handle slots (html "a") Nothing)
  current <- newIORef first
  test container $ \t -> do
    previous <- readIORef current
    next <- runMemDOM (render handle slots (html t) (Just previous))
    modifyIORef' current (const next)

-- | Click the element the selector finds.
click :: N.NativeNode -> Text -> IO ()
click container selector = N.querySelector selector container >>= traverse_ (N.dispatch "click" (Aeson.object []))

-- | Type a text into the field the selector finds.
typeIn :: N.NativeNode -> Text -> Text -> IO ()
typeIn container selector text = N.querySelector selector container >>= traverse_ (`T.typeIntoNode` text)

-- | What the field that renders a value holds.
valueOf :: N.NativeNode -> IO Text
valueOf container =
  N.querySelector ".field" container >>= \case
    Nothing -> fail "no field"
    Just f ->
      T.property "value" f >>= \case
        Just (N.ScalarText t) -> pure t
        _ -> pure ""

#endif
