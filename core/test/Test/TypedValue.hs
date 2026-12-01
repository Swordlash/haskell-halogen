{-# LANGUAGE CPP #-}

-- | A controlled text field: its @value@ is the component's state, and its
-- @input@ handler puts what the reader typed into the state. The listener
-- runs as the event is dispatched, and the action it raises runs later, on
-- the component's loop, when the loop is busy. A render of another
-- action's state in between must leave the reader's edit in the field.
module Test.TypedValue (spec) where

import Prelude

#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))

import Test.Hspec (Spec, xdescribe)

spec :: Spec
spec = xdescribe "a controlled text field" $ pure ()

#else

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.State.Class (get, modify, put)
import Data.Foldable (for_)
import Data.Row (Empty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Void (Void)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Halogen.Test.Native qualified as T
import Test.Hspec (Spec, describe, it, shouldReturn)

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

#endif
