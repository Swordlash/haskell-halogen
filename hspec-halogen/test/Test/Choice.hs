module Test.Choice (spec) where

import Example.Choice qualified as Choice
import Protolude hiding (find)
import Test.Hspec.Halogen

spec :: forall m -> (MonadBrowserTest m) => Spec
spec m = do
  it "shows the rendered choice once its options are built" $ runPage $ do
    ui <- mount m Choice.component ()
    find ui ".choice" >>= (`getProperty` "value") >>= (`shouldBe` "b")

  it "keeps the rendered choice when its options are reordered under it" $ runPage $ do
    ui <- mount m Choice.component ()
    find ui ".reorder" >>= click
    find ui ".choice" >>= (`getProperty` "value") >>= (`shouldBe` "b")

  it "chooses nothing while the rendered choice has no option, and chooses it again when it comes back" $ runPage $ do
    ui <- mount m Choice.component ()
    find ui ".drop" >>= click
    find ui ".choice" >>= (`getProperty` "value") >>= (`shouldBe` "")
    find ui ".restore" >>= click
    find ui ".choice" >>= (`getProperty` "value") >>= (`shouldBe` "b")
