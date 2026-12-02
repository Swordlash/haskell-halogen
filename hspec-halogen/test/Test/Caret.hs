{-# LANGUAGE CPP #-}

module Test.Caret (spec) where

import Example.Caret qualified as Caret
import Protolude hiding (find)
import Test.Hspec.Halogen

spec :: forall m -> (MonadBrowserTest m) => Spec
spec m = do
  it "keeps the caret where the reader typed through a render of a state that has not seen the key" $ runPage $ do
    ui <- mount m Caret.component ()
    find ui ".caret-during-render" >>= click
    field <- find ui ".caret-field"
    getProperty field "value" `shouldReturn` "abXcd"
    find ui ".caret-text" >>= (`shouldHaveText` "abXcd")
    -- After the X, not at the end, where a write of the field's value
    -- puts it.
    getProperty field "selectionStart" `shouldReturn` "3"

  it "writes a text the program sets while a key the component ignores waits" $ runPage $ do
    ui <- mount m Caret.component ()
    find ui ".caret-press-during-render" >>= click
    find ui ".caret-text" >>= (`shouldHaveText` "set")
    find ui ".caret-field" >>= (`getProperty` "value") >>= (`shouldBe` "set")

  -- Only on WebAssembly: there the listener lets a preempted render finish
  -- inside the dispatch. The JavaScript backend's listener cannot, and
  -- the release this needs returns there before the render has begun.
  onWasm "keeps the caret where the reader typed when the key comes while a long render is preempted (WebAssembly only)" $ runPage $ do
    ui <- mount m Caret.component ()
    find ui ".caret-while-preempted" >>= click
    -- The X was typed while the render was under way: fewer filler rows
    -- than it makes were on the page.
    rows <- find ui ".caret-rows" >>= (`getProperty` "textContent")
    case readMaybe rows :: Maybe Int of
      Just n | n < Caret.fillerRows -> pass
      _ -> expectationFailure ("the X was not typed during the long render: " <> rows <> " filler rows")
    field <- find ui ".caret-field"
    getProperty field "value" `shouldReturn` "abXcd"
    find ui ".caret-text" >>= (`shouldHaveText` "abXcd")
    getProperty field "selectionStart" `shouldReturn` "3"

onWasm :: [Char] -> IO () -> Spec
#if defined(javascript_HOST_ARCH)
onWasm = xit
#else
onWasm = it
#endif
