-- | A @select@ whose rendered value stays the same while its options change.
--
-- The component always renders @value "b"@ and the options its state holds,
-- unkeyed, so a patch reuses the option elements by position. When the
-- options are reordered from @a, b, c@ to @a, c, b@, the second option
-- element stays the selected one, and its text, and so its value, becomes
-- @c@: the browser's choice moves with no input from the reader. Only a
-- comparison of the rendered value with the element puts @b@ back, which is
-- why a patch compares the @value@ of a select, as of any element that is
-- not a field the reader types text into, with the element every time
-- ("Halogen.VDom.DOM.Prop"), while a text field's is compared with the
-- value rendered last.
module Example.Choice (component) where

import Data.Row (Empty)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Protolude

component :: forall q i o m. (Monad m) => H.Component q i o m
component =
  H.component (\_ -> pure ["a", "b", "c"]) render [H.onAction put]
  where
    render :: [Text] -> H.ComponentHTML [Text] Empty m
    render options =
      HH.div_
        [ HH.select [HP.class_ (HH.ClassName "choice"), HP.value "b"] [HH.option_ [HH.text o] | o <- options]
        , HH.button [HP.class_ (HH.ClassName "reorder"), HE.onClick (const ["a", "c", "b"])] [HH.text "reorder"]
        , HH.button [HP.class_ (HH.ClassName "drop"), HE.onClick (const ["a", "c"])] [HH.text "drop b"]
        , HH.button [HP.class_ (HH.ClassName "restore"), HE.onClick (const ["a", "b", "c"])] [HH.text "restore"]
        ]
