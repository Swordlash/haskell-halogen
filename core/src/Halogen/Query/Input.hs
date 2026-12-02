module Halogen.Query.Input where

import HPrelude
import Halogen.VDom.DOM.Prop (ElemRef)
import Web.DOM.Element (Element)

newtype RefLabel = RefLabel Text

-- | What a component's rendered HTML hands the driver: an action, or what
-- happened to a ref's element.
data Input msg
  = Action msg
  | -- | An action raised by a listener of a form field (an @input@, a
    -- @textarea@, a @select@) that has rendered a @value@ (and may render
    -- it again). The action may run
    -- later than the listener, on the component's loop, after renders of
    -- states that have not seen the event; until it starts, those renders
    -- leave the field's @value@ alone, so that they do not take what the
    -- reader typed off the field. The driver calls 'FieldRelease''s
    -- @started@ just before the action runs, and its @putBack@ once the
    -- action's synchronous part has run, or only its @abandon@ when the
    -- component has closed. "Halogen.VDom.Driver" makes these
    -- from an 'Action'; a renderer of its own that never makes one need
    -- not handle it.
    FieldAction FieldRelease msg
  | -- | The element a @ref@ property is on was created or removed. A
    -- removal carries the element that goes, because it can come after the
    -- creation of the element that takes its place under the same label:
    -- among keyed children, those under new keys are built before those
    -- whose keys went are removed. The driver clears the label only if it
    -- still holds the element that goes.
    RefUpdate RefLabel (ElemRef Element)
  deriving (Functor)

-- | The calls a 'FieldAction' carries to the driver. Each counts once,
-- however often it is called, @putBack@ only after @started@, and none
-- after @abandon@.
data FieldRelease = FieldRelease
  { started :: IO ()
  -- ^ Ends the field's wait for this action: its renders write its
  -- @value@ again, unless another of its actions still waits.
  , putBack :: IO ()
  -- ^ Says the action's synchronous part has run. If it was the outermost
  -- of the field's actions under way (an action that dispatches an event
  -- on its own field runs that event's action inside it), the field's
  -- @value@ is written as the last render had it, if a render skipped the
  -- write while an action waited, no render has made it since, and none
  -- of the field's actions still waits.
  , abandon :: IO ()
  -- ^ Ends the action's part in the hold without writing, whether it
  -- waited or ran: for an action whose component has closed, whose field
  -- may no longer be in the page.
  }
