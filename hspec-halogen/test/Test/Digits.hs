module Test.Digits (spec) where

import Control.Monad.UUID (MonadUUID)
import Example.Digits qualified as Digits
import Protolude hiding (find)
import Test.Hspec.Halogen

spec :: forall m -> (MonadBrowserTest m, MonadUUID m) => Spec
spec m = do
  it "keeps only the digits typed" $ runPage $ do
    ui <- mount m Digits.component ()
    input <- find ui ".digits"
    typeText input "a1b2"
    getProperty input "value" `shouldReturn` "12"

  -- The last key is turned down, and the digits stay the same: their
  -- render writes nothing, so the component writes the field itself.
  it "takes a letter typed after the digits back out of the field" $ runPage $ do
    ui <- mount m Digits.component ()
    input <- find ui ".digits"
    typeText input "1a"
    getProperty input "value" `shouldReturn` "1"

  it "raises the digits after every keystroke" $ runPage $ do
    ui <- mount m Digits.component ()
    find ui ".digits" >>= (`typeText` "a1b2")
    outputs ui `shouldReturn` ["", "1", "1", "12"]
