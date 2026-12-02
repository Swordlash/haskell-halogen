{-# LANGUAGE CPP #-}

-- | A controlled text field: its @value@ is the component's state, and its
-- @input@ handler puts what the reader typed into the state. The listener
-- runs as the event is dispatched, and the action it raises runs later, on
-- the component's loop, when the loop is busy. A render that comes before
-- the action is of a state that has not seen the edit.
--
-- A patch writes a field's @value@ only when the rendered value differs
-- from the one rendered last, and then only when the element does not hold
-- it already ("Halogen.VDom.DOM.Prop"). These tests show what that keeps
-- (the reader's edit through a render of an older state), what it writes
-- (a value the program changes), and what it gives up on purpose (an edit
-- the component turns down while rendering the same value stays).
--
-- They are native only. They render into the in-memory DOM
-- ("Halogen.Test.Native"), which is built only natively, and they hold the
-- loop with an 'H.sync' that blocks while the test types, so that a key
-- comes after another action has started and before its own action. In a
-- browser, hspec-halogen's Caret tests check the caret through the same
-- case.
module Test.TypedValue (spec) where

import Prelude

#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))

import Test.Hspec (Spec, xdescribe)

spec :: Spec
spec = xdescribe "a controlled text field" $ pure ()

#else

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryPutMVar)
import Control.Exception (finally)
import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Primitive (PrimMonad (..))
import Control.Monad.Reader (ReaderT (..), ask)
import Control.Monad.State.Class (get, modify, put)
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Row (Empty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Halogen.Test.Native qualified as T
import Halogen.VDom.DOM.Monad (MemDOM, MonadAttributes (..), MonadDOM (..), PropScalar (..), ValueKind (..), Written (..), propScalar, runMemDOM, textInputTypes, valueKind)
import Halogen.VDom.DOM.Monad.Native qualified as N
import Halogen.VDom.DOM.Prop (Prop (..), PropValue (..), buildProp)
import Halogen.VDom.Machine qualified as M
import Halogen.VDom.Types (ElemName (..), Namespace (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import Web.DOM.Internal.Types (Element)
import Web.HTML.Common (AttrName (..), PropName (..))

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
form :: forall m. (MonadIO m) => Gates -> (Form -> Text -> Maybe Form) -> (Form -> Form) -> H.Component H.VoidF () Void m
form gates accept bump =
  H.component
    (\() -> pure Form {text = "", other = 0})
    render
    [H.onAction act]
  where
    render :: Form -> H.ComponentHTML FormAction Empty m
    render s =
      HH.div_
        [ HH.input [HP.class_ (HH.ClassName "field"), HP.value s.text, HE.onValueInput Typed, HE.onKeyDown (const Pressed)]
        , HH.span [HP.class_ (HH.ClassName "text")] [HH.text s.text]
        , HH.span [HP.class_ (HH.ClassName "other")] [HH.text (Text.pack (show s.other))]
        , HH.button [HP.class_ (HH.ClassName "bump"), HE.onClick (const Bump)] [HH.text "bump"]
        ]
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
-- holds the loop again, while the test does @after@. Then everything runs.
--
-- Both of Bump's gates are opened when this ends, however it ends. Bump
-- holds the tree's loop while it waits on a gate, so a @before@ or @after@
-- that throws would otherwise leave the loop held, and the view's disposal
-- would wait for it instead of reporting the failure.
raced :: T.View q i o -> Gates -> IO () -> IO () -> IO ()
raced view gates before after = do
  let wait gate = T.within (("the test waited for Bump; the view: " <>) <$> T.html view) (takeMVar gate)
      letBumpGo = void (tryPutMVar gates.goOn ()) >> void (tryPutMVar gates.finish ())
  clicked <- newEmptyMVar
  void (forkIO (T.click view ".bump" `finally` putMVar clicked ()))
  flip finally letBumpGo $ do
    wait gates.holding
    before
    putMVar gates.goOn ()
    wait gates.rendered
    after
  wait clicked
  T.settle view

spec :: Spec
spec = describe "a controlled text field" $ do
  it "keeps what the reader typed through a render of a state that has not seen it" $ do
    gates <- newGates
    during <- newIORef ""
    T.withView id (form gates keep count) () $ \view -> do
      typeAtEnd view "a"
      raced view gates (typeAtEnd view "b") (fieldValue view >>= writeIORef during)
      -- Bump's render was of the state "a", the value rendered last.
      readIORef during `shouldReturn` "ab"
      fieldValue view `shouldReturn` "ab"
      T.textOf view ".text" `shouldReturn` "ab"
      -- Two edits and the bump.
      T.textOf view ".other" `shouldReturn` "3"

  it "writes a text the program sets while an action of the field that changes nothing waits" $ do
    gates <- newGates
    T.withView id (form gates keep (\s -> s {text = "set"})) () $ \view -> do
      typeAtEnd view "a"
      raced view gates (T.press view ".field" "Shift") (pure ())
      fieldValue view `shouldReturn` "set"
      T.textOf view ".text" `shouldReturn` "set"

  -- Not covered by the rule: the program's render writes over the key,
  -- and the key's action, which then stores the text read at its dispatch,
  -- writes that text over the program's.
  it "writes a text the program sets over a key whose action waits, and then the key's text over it (not covered)" $ do
    gates <- newGates
    during <- newIORef ""
    T.withView id (form gates keep (\s -> s {text = "set"})) () $ \view -> do
      typeAtEnd view "a"
      raced view gates (typeAtEnd view "b") (fieldValue view >>= writeIORef during)
      readIORef during `shouldReturn` "set"
      fieldValue view `shouldReturn` "ab"
      T.textOf view ".text" `shouldReturn` "ab"

  describe "an edit the component turns down" $ do
    -- No 'x' is kept; the turned-down edit is counted, so the component
    -- renders again, with the same text.
    let noX s t = if Text.any (== 'x') t then Just s {other = s.other + 1} else keep s t
    it "stays in the field when the component renders the same text (deliberate: no put-back)" $ do
      gates <- newGates
      T.withView id (form gates noX count) () $ \view -> do
        typeAtEnd view "a"
        typeAtEnd view "x"
        T.settle view
        T.textOf view ".other" `shouldReturn` "2"
        T.textOf view ".text" `shouldReturn` "a"
        -- The render's value is "a", the one rendered last: nothing is
        -- written, and the field keeps the reader's "ax".
        fieldValue view `shouldReturn` "ax"

    it "is put back when the component renders another text" $ do
      gates <- newGates
      -- An 'x' empties the field.
      let clearOnX s t = if Text.any (== 'x') t then Just s {text = ""} else keep s t
      T.withView id (form gates clearOnX count) () $ \view -> do
        typeAtEnd view "a"
        typeAtEnd view "x"
        T.settle view
        fieldValue view `shouldReturn` ""
        T.textOf view ".text" `shouldReturn` ""

    it "is replaced by the component's own text of it" $ do
      gates <- newGates
      T.withView id (form gates (\s t -> keep s (Text.toUpper t)) count) () $ \view -> do
        typeAtEnd view "a"
        raced view gates (typeAtEnd view "b") (pure ())
        fieldValue view `shouldReturn` "AB"
        T.textOf view ".text" `shouldReturn` "AB"

  describe "a patch of value, write by write" $ do
    it "writes nothing while the rendered value is unchanged, whatever the element holds" $ do
      (el, writes, steps) <- propMachine "input" "a"
      setValue el "ab"
      steps "a"
      readIORef writes `shouldReturn` []
      valueOf el `shouldReturn` Just (ScalarText "ab")

    it "writes nothing when the value changes to what the element already holds" $ do
      (el, writes, steps) <- propMachine "input" "a"
      -- The reader typed "ab", and the action's render catches up with it.
      setValue el "ab"
      steps "ab"
      readIORef writes `shouldReturn` []
      valueOf el `shouldReturn` Just (ScalarText "ab")

    it "writes a changed value the element does not hold, over the reader's edit" $ do
      (el, writes, steps) <- propMachine "input" "a"
      -- Two keys: the field holds "abc" when the first key's action
      -- renders "ab". That render writes, and the second key's render
      -- writes "abc" again; each write puts the caret at the end (not
      -- covered by the rule).
      setValue el "abc"
      steps "ab"
      steps "abc"
      readIORef writes `shouldReturn` [("value", ScalarText "ab"), ("value", ScalarText "abc")]
      valueOf el `shouldReturn` Just (ScalarText "abc")

  describe "the kind of an element's value" $
    for_ valueKinds $ \(what, ns, tag, written, kind) ->
      it (what <> " is a " <> show kind) $
        valueKind ns (ElemName tag) written `shouldBe` kind

  -- Which elements the rule covers: a field the reader types text into
  -- keeps what it holds through a render of an unchanged value; any other
  -- element has its rendered value put back, since the page moves it
  -- without the reader typing (hspec-halogen's Choice and Controls examples
  -- show a select and a range in a browser).
  describe "a patch of an unchanged value" $ do
    for_ textFields $ \(what, ns, tag, typed) ->
      it ("writes nothing to " <> what <> " that holds another") $ do
        (el, writes, steps) <- propMachineIn ns tag typed "a"
        setValue el "ab"
        steps "a"
        readIORef writes `shouldReturn` []
        valueOf el `shouldReturn` Just (ScalarText "ab")
    for_ otherElements $ \(what, ns, tag, typed) -> do
      it ("puts the value back in " <> what <> " that holds another") $ do
        (el, writes, steps) <- propMachineIn ns tag typed "a"
        setValue el "ab"
        steps "a"
        readIORef writes `shouldReturn` [("value", ScalarText "a")]
        valueOf el `shouldReturn` Just (ScalarText "a")
      it ("writes nothing to " <> what <> " that holds it") $ do
        (_, writes, steps) <- propMachineIn ns tag typed "a"
        steps "a"
        readIORef writes `shouldReturn` []

-- | Fields the reader types text into: what each is, its namespace, its
-- tag and the props that give its type.
textFields :: [(String, Maybe Namespace, Text, [Prop ()])]
textFields =
  [ ("an input of no type", Nothing, "input", [])
  , ("an input of type text", Nothing, "input", [typeProp "text"])
  , ("an input of type search, given as an attribute", Nothing, "input", [Attribute Nothing (AttrName "type") "search"])
  , ("an input of type EMAIL", Nothing, "input", [typeProp "EMAIL"])
  , ("an input of type number", Nothing, "input", [typeProp "number"])
  , ("an input of a type the browser does not know", Nothing, "input", [typeProp "no-such-type"])
  , ("an INPUT", Nothing, "INPUT", [])
  , ("an input in the XHTML namespace", Just (Namespace "http://www.w3.org/1999/xhtml"), "input", [])
  , ("an input with a property named TYPE, which is not its type", Nothing, "input", [Property (PropName "TYPE") (TxtProp "range")])
  , ("an input with a type attribute in a namespace, which is not its type", Nothing, "input", [Attribute (Just (Namespace "urn:x")) (AttrName "type") "range"])
  , ("a textarea", Nothing, "textarea", [])
  ]

-- | Elements whose value the page can move, or that have no text to type.
otherElements :: [(String, Maybe Namespace, Text, [Prop ()])]
otherElements =
  [ ("a select", Nothing, "select", [])
  , ("a SELECT", Nothing, "SELECT", [])
  , ("an input of type range", Nothing, "input", [typeProp "range"])
  , ("an input whose TYPE attribute is Range", Nothing, "input", [Attribute Nothing (AttrName "TYPE") "Range"])
  , ("an option", Nothing, "option", [])
  , ("an input of type file", Nothing, "input", [typeProp "file"])
  , ("an input of type checkbox", Nothing, "input", [typeProp "checkbox"])
  , ("an input of type date", Nothing, "input", [typeProp "date"])
  , ("an input of type hidden", Nothing, "input", [typeProp "hidden"])
  , ("a button", Nothing, "button", [])
  , ("a textarea in another namespace", Just (Namespace "http://www.w3.org/2000/svg"), "textarea", [])
  ]

-- | Every input 'valueKind' takes, and the kind it gives: the namespace,
-- the tag, and what the element is written with.
valueKinds :: [(String, Maybe Namespace, Text, [Written], ValueKind)]
valueKinds =
  [ ("a textarea", Nothing, "textarea", [], TextField)
  , ("a TEXTAREA", Nothing, "TEXTAREA", [], TextField)
  , ("an input of no type", Nothing, "input", [], TextField)
  , ("an Input", Nothing, "Input", [], TextField)
  , ("an input in the XHTML namespace", Just xhtml, "input", [], TextField)
  , ("an input of a type the browser does not know", Nothing, "input", [WrittenProperty "type" "no-such-type"], TextField)
  , ("an input whose property TYPE is range (not its type)", Nothing, "input", [WrittenProperty "TYPE" "range"], TextField)
  , ("a select", Nothing, "select", [], LiveValue)
  , ("a SELECT", Nothing, "SELECT", [], LiveValue)
  , ("an input whose attribute TYPE is RANGE", Nothing, "input", [WrittenAttribute "TYPE" "RANGE"], LiveValue)
  , ("an input whose attribute Type is file", Nothing, "input", [WrittenAttribute "Type" "file"], LiveValue)
  , ("an input whose last type wins: text, then date", Nothing, "input", [WrittenAttribute "type" "text", WrittenProperty "type" "date"], LiveValue)
  , ("an input whose last type wins: date, then text", Nothing, "input", [WrittenProperty "type" "date", WrittenAttribute "type" "text"], TextField)
  , ("an option", Nothing, "option", [], PlainValue)
  , ("a button", Nothing, "button", [], PlainValue)
  , ("an input of type checkbox", Nothing, "input", [WrittenProperty "type" "checkbox"], PlainValue)
  , ("an input of type HIDDEN", Nothing, "input", [WrittenProperty "type" "HIDDEN"], PlainValue)
  , ("an input of type submit", Nothing, "input", [WrittenAttribute "type" "submit"], PlainValue)
  , ("a textarea in the SVG namespace", Just (Namespace "http://www.w3.org/2000/svg"), "textarea", [], PlainValue)
  , ("a select in the MathML namespace", Just (Namespace "http://www.w3.org/1998/Math/MathML"), "select", [], PlainValue)
  ]
  <> [("an input of type " <> Text.unpack t, Nothing, "input", [WrittenProperty "type" t], TextField) | t <- textInputTypes]
  where
    xhtml = Namespace "http://www.w3.org/1999/xhtml"

typeProp :: Text -> Prop ()
typeProp t = Property (PropName "type") (TxtProp t)

-- | 'buildProp' over an element of the tag in the in-memory DOM, rendered
-- with a @value@ of the text, its writes logged: the element, the log, and
-- a function that patches it with a @value@ of another text.
propMachine :: Text -> Text -> IO (Element, IORef [(Text, PropScalar)], Text -> IO ())
propMachine tag = propMachineIn Nothing tag []

-- | 'propMachine' for an element in a namespace, with props rendered
-- before the @value@ every time (its @type@).
propMachineIn :: Maybe Namespace -> Text -> [Prop ()] -> Text -> IO (Element, IORef [(Text, PropScalar)], Text -> IO ())
propMachineIn ns tag extra first = do
  doc <- N.newDocument
  node <- runMemDOM (createElement ns (ElemName tag) (N.fromNative doc))
  writes <- newIORef []
  let run :: LoggedT MemDOM a -> IO a
      run (LoggedT r) = runMemDOM (runReaderT r writes)
      props t = extra <> [Property (PropName "value") (TxtProp t)] :: [Prop ()]
  s0 <- run (buildProp (\() -> pure ()) node (props first))
  writeIORef writes []
  current <- newIORef s0
  let steps t = do
        s <- readIORef current
        s' <- run (M.step s (props t))
        writeIORef current s'
  pure (node, writes, steps)

-- | The reader's edit: the element's value set from outside the program.
setValue :: Element -> Text -> IO ()
setValue el t = runMemDOM (setProperty (PropName "value") (TxtProp t) el)

valueOf :: Element -> IO (Maybe PropScalar)
valueOf el = T.property "value" (N.toNative el)

-- | The in-memory DOM with every 'setProperty' logged, so that a test sees
-- a write of a value the element already holds, which leaves no trace in
-- the tree.
newtype LoggedT m a = LoggedT (ReaderT (IORef [(Text, PropScalar)]) m a)
  deriving newtype (Functor, Applicative, Monad, MonadIO)

instance MonadTrans LoggedT where
  lift = LoggedT . lift

instance (PrimMonad m) => PrimMonad (LoggedT m) where
  type PrimState (LoggedT m) = PrimState m
  primitive = lift . primitive

instance (MonadDOM m) => MonadDOM (LoggedT m) where
  type DomNode (LoggedT m) = DomNode m
  type DomElement (LoggedT m) = DomElement m
  type DomDocument (LoggedT m) = DomDocument m
  type DomEventListener (LoggedT m) = DomEventListener m
  type DomEventTarget (LoggedT m) = DomEventTarget m

  mkEventListener f = LoggedT $ ReaderT $ \r -> mkEventListener (\ev -> let LoggedT g = f ev in runReaderT g r)
  setListenerOptions ty options listener target = lift (setListenerOptions ty options listener target)

instance (MonadAttributes m, MonadIO m) => MonadAttributes (LoggedT m) where
  setProperty name@(PropName n) value el = do
    writes <- LoggedT ask
    liftIO (modifyIORef' writes (<> [(n, propScalar value)]))
    lift (setProperty name value el)

#endif
