-- | An input that keeps only the digits typed into it, and raises them.
--
-- The component renders its own value. A render writes an input's value
-- only when it differs from the value rendered last, so that a render of a
-- state that has not seen the reader's key yet leaves the key in the field.
-- An edit the component turns down by keeping the digits it had renders
-- the same value, and that render writes nothing: the component writes the
-- digits into the element itself, through its ref.
module Example.Digits (component) where

import Control.Monad.UUID (MonadUUID)
import Data.Row (Empty)
import Data.Text qualified as T
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Protolude hiding (State)
import Web.HTML.HTMLInputElement qualified as HTMLInputElement

data State = State {digits :: Text, field :: H.RefLabel}

newtype Action = Edit Text

component :: forall q i m. (MonadIO m, MonadUUID m) => H.Component q i Text m
component =
  H.component initialState render [H.onAction handleAction]
  where
    initialState _ = do
      field <- H.newRefLabel "digits"
      pure State {digits = "", field}

    render :: State -> H.ComponentHTML Action Empty m
    render model = HH.input [HP.class_ (HH.ClassName "digits"), HP.ref model.field, HP.value model.digits, HE.onValueInput Edit]

    handleAction :: Action -> H.HalogenM State Action Empty Text m ()
    handleAction (Edit typed) = do
      let digits = T.filter isDigit typed
      when (digits /= typed) $ do
        element <- H.getRef =<< gets (.field)
        for_ (element >>= HTMLInputElement.fromElement) $ \input ->
          H.sync (liftIO (input.value_set digits))
      modify $ \model -> model {digits}
      H.raise digits
