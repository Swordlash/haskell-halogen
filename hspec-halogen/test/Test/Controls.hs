module Test.Controls (spec) where

import Example.Controls qualified as Controls
import Protolude hiding (find)
import Test.Hspec.Halogen

spec :: forall m -> (MonadBrowserTest m) => Spec
spec m = do
  it "shows a range's rendered value once a raised max lets it through" $ runPage $ do
    ui <- mount m Controls.component ()
    range <- find ui ".range"
    -- Clamped to the max.
    getProperty range "value" `shouldReturn` "40"
    find ui ".raise" >>= click
    getProperty range "value" `shouldReturn` "80"

  it "leaves what the reader typed in an input of no type through a render of the same value" $ runPage $ do
    ui <- mount m Controls.component ()
    field <- find ui ".untyped"
    clear field
    typeText field "typed"
    find ui ".rerender" >>= click
    find ui ".renders" >>= (`shouldHaveText` "1")
    getProperty field "value" `shouldReturn` "typed"
