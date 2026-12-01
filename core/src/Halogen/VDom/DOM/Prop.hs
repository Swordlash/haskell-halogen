-- | The properties of an element (attributes, properties, event handlers
-- and refs), and the machine that applies them and keeps them applied
-- across patches.
module Halogen.VDom.DOM.Prop
  ( Prop (..)
  , HandlerOptions (..)
  , handlerOptions
  , EventMatch (..)
  , KeyMatch (..)
  , keyMatch
  , ElemRef (..)
  , PropValue (..)
  , buildProp
  )
where

import HPrelude
import Halogen.VDom.DOM.HandlerOptions
import Halogen.VDom.DOM.Monad
import Halogen.VDom.DOM.Prop.Internal
import Halogen.VDom.Machine qualified as V
import Web.DOM.Internal.Types qualified as DOM

{-# INLINEABLE buildProp #-}
#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))
{-# SPECIALISE buildProp :: (a -> BrowserDOM ()) -> DOM.Element -> V.Machine BrowserDOM [Prop a] () #-}
#else
{-# SPECIALISE buildProp :: (a -> MemDOM ()) -> DOM.Element -> V.Machine MemDOM [Prop a] () #-}
#endif

-- | Apply a property list to an element, and keep applying it across patches.
buildProp
  :: forall m a
   . (MonadAttributes m, MonadIO m, DomElement m ~ DOM.Element)
  => (a -> m ())
  -> DOM.Element
  -> V.Machine m [Prop a] ()
buildProp = buildPropWith Nothing
