-- | Inputs whose rendered value stays the same while the page or the
-- program changes what they show.
--
-- A range rendered with @value "80"@ and @max 40@ shows 40: the browser
-- clamps it. Raising @max@ to 100 lets 80 through again only if the patch
-- writes the value, which it does for any element that is not a field the
-- reader types text into: such a value is compared with the element on
-- every patch ("Halogen.VDom.DOM.Prop"). The range renders @max@ first, so
-- the new @max@ is on the element when its value is compared.
--
-- An input with no @type@ is a text field for that rule: a render of the
-- same value leaves what the reader typed in it.
module Example.Controls (component) where

import DOM.HTML.Indexed (InputType (..))
import Data.Row (Empty)
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Protolude hiding (State, max)

data State = State {max :: Double, renders :: Int}

data Action = RaiseMax | Rerender

component :: forall q i o m. (Monad m) => H.Component q i o m
component =
  H.component (\_ -> pure State {max = 40, renders = 0}) render [H.onAction handleAction]
  where
    render :: State -> H.ComponentHTML Action Empty m
    render st =
      HH.div_
        [ HH.input [HP.class_ (HH.ClassName "range"), HP.type_ InputRange, HP.max st.max, HP.value "80"]
        , HH.button [HP.class_ (HH.ClassName "raise"), HE.onClick (const RaiseMax)] [HH.text "raise max"]
        , HH.input [HP.class_ (HH.ClassName "untyped"), HP.value "fixed"]
        , HH.button [HP.class_ (HH.ClassName "rerender"), HE.onClick (const Rerender)] [HH.text "render again"]
        , HH.p [HP.class_ (HH.ClassName "renders")] [HH.text (show st.renders)]
        ]

    handleAction :: Action -> H.HalogenM State Action Empty o m ()
    handleAction = \case
      RaiseMax -> modify $ \st -> st {max = 100}
      Rerender -> modify $ \st -> st {renders = st.renders + 1}
