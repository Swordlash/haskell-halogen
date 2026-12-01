{-# LANGUAGE TemplateHaskell #-}

module Test.GHCJS (spec) where

import Prelude

#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))

import DOM.HTML.Indexed qualified as I
import Data.Foreign
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Halogen.HTML.Events qualified as HE
import Halogen.JSBits (declarations)
import Halogen.JSBits.Fields (inlineJS)
import Halogen.HTML.Properties qualified as HP
import Halogen.Query.Input qualified as Input
import Halogen.VDom.DOM.Prop (Prop (..))
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad.IO.Class (liftIO)
import Halogen.VDom.DOM.Monad qualified as DOM
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it)
import Test.Utils (assertEqual, assertWith)
import Web.DOM.Internal.Types (Node (..), EventListener (..))
import Web.DOM.ParentNode (ParentNode (..))
import Web.Event.Internal.Types (Event (..), EventTarget (..))
import Web.Event.Event qualified as Event

data DOMFixture

#if defined(javascript_HOST_ARCH)
foreign import javascript unsafe "(() => ({target: {name: 'child'}, currentTarget: {name: 'parent'}}))" js_bubbling_event :: Event
foreign import javascript unsafe "(() => { return true; })" js_true :: Foreign Bool
foreign import javascript unsafe "(() => { return false; })" js_false :: Foreign Bool
foreign import javascript unsafe "(() => { return 'hello'; })" js_string :: Foreign String
foreign import javascript unsafe "(() => { return 42; })" js_int :: Foreign Int
foreign import javascript unsafe "(() => { return { answer: 42 }; })" js_object :: Foreign ()
foreign import javascript unsafe "(() => { return null; })" js_nullish :: Nullable ()
foreign import javascript unsafe "(() => { const child = {}; const sibling = { previousSibling: child }; return { child, sibling, parent: { lastChild: child, appendChild() { throw new Error('unexpected appendChild'); }, insertBefore() { throw new Error('unexpected insertBefore'); } } }; })" js_dom_fixture :: Foreign DOMFixture
foreign import javascript unsafe "((x) => x.child)" js_fixture_child_foreign :: Foreign DOMFixture -> Foreign Node
foreign import javascript unsafe "((x) => x.sibling)" js_fixture_sibling_foreign :: Foreign DOMFixture -> Foreign Node
foreign import javascript unsafe "((x) => x.parent)" js_fixture_parent_foreign :: Foreign DOMFixture -> Foreign ParentNode
foreign import javascript unsafe "((cb) => { const t = new EventTarget(); t.addEventListener('submit', cb); return !t.dispatchEvent(new Event('submit', {cancelable:true})); })" js_cancelled :: EventListener -> IO Bool
foreign import javascript unsafe "((cb) => { const t = new EventTarget(); let reached = false; t.addEventListener('click', cb); t.addEventListener('click', () => { reached = true; }); t.dispatchEvent(new Event('click')); return !reached; })" js_stopped :: EventListener -> IO Bool
#else
foreign import javascript unsafe "({target: {name: 'child'}, currentTarget: {name: 'parent'}})" js_bubbling_event :: Event
foreign import javascript unsafe "true" js_true :: Foreign Bool
foreign import javascript unsafe "false" js_false :: Foreign Bool
foreign import javascript unsafe "'hello'" js_string :: Foreign String
foreign import javascript unsafe "42" js_int :: Foreign Int
foreign import javascript unsafe "({ answer: 42 })" js_object :: Foreign ()
foreign import javascript unsafe "null" js_nullish :: Nullable ()
foreign import javascript unsafe "const child = {}; const sibling = { previousSibling: child }; return { child, sibling, parent: { lastChild: child, appendChild() { throw new Error('unexpected appendChild'); }, insertBefore() { throw new Error('unexpected insertBefore'); } } }" js_dom_fixture :: Foreign DOMFixture
foreign import javascript unsafe "$1.child" js_fixture_child_foreign :: Foreign DOMFixture -> Foreign Node
foreign import javascript unsafe "$1.sibling" js_fixture_sibling_foreign :: Foreign DOMFixture -> Foreign Node
foreign import javascript unsafe "$1.parent" js_fixture_parent_foreign :: Foreign DOMFixture -> Foreign ParentNode
foreign import javascript unsafe "const t = new EventTarget(); t.addEventListener('submit', $1); return !t.dispatchEvent(new Event('submit', {cancelable:true}));" js_cancelled :: EventListener -> IO Bool
foreign import javascript unsafe "const t = new EventTarget(); let reached = false; t.addEventListener('click', $1); t.addEventListener('click', () => { reached = true; }); t.dispatchEvent(new Event('click')); return !reached;" js_stopped :: EventListener -> IO Bool
#endif

-- The fixtures of the tests of a value handler: a field and an event whose
-- target is a field, each changed afterwards, and an event whose target has
-- no value at all. One declaration serves both backends.
$( declarations
     [ inlineJS "js_field" "({ value: 'typed' })" [t|IO (Foreign ())|]
     , inlineJS "js_change_field" "$1.value = 'later'" [t|Foreign () -> IO ()|]
     , inlineJS "js_input_event" "({ currentTarget: { value: 'typed' } })" [t|IO Event|]
     , inlineJS "js_change_target" "$1.currentTarget.value = 'later'" [t|Event -> IO ()|]
     , inlineJS "js_event_without_value" "({ currentTarget: {} })" [t|IO Event|]
     ]
 )

-- | The function 'HE.onValueInput' gives its listener: what an event makes.
valueInput :: Event -> Maybe (Input.Input Text)
valueInput = case (HE.onValueInput id :: HP.IProp I.HTMLinput Text) of
  HP.IProp (Handler _ _ f) -> f
  _ -> const Nothing

-- | What 'HE.onValueInput' makes of an event when its action ignores the
-- value.
ignoringValueInput :: Event -> Maybe (Input.Input ())
ignoringValueInput = case (HE.onValueInput (const ()) :: HP.IProp I.HTMLinput ()) of
  HP.IProp (Handler _ _ f) -> f
  _ -> const Nothing

-- | What 'HE.onInputValueChange' makes of an event when its action ignores
-- the value.
ignoringInputValueChange :: Event -> Maybe (Input.Input ())
ignoringInputValueChange = case (HE.onInputValueChange (const (Just ())) :: HP.IProp I.HTMLinput ()) of
  HP.IProp (Handler _ _ f) -> f
  _ -> const Nothing

-- | Whether a handler made an action.
madeAction :: Maybe (Input.Input a) -> Bool
madeAction = \case
  Just (Input.Action _) -> True
  _ -> False

-- | Whether a value handler raises its action for a target with no such
-- property. On wasm 'readProp' does not tell an absent property from a
-- present one, and hands @undefined@ on; the JavaScript backend reads it as
-- 'Nothing', and no action is made.
raisesForAbsentProperty :: Bool
#if defined(wasm32_HOST_ARCH)
raisesForAbsentProperty = True
#else
raisesForAbsentProperty = False
#endif

-- | The text an input carries, if it is an action.
typedText :: Input.Input Text -> Maybe Text
typedText = \case
  Input.Action t -> Just t
  _ -> Nothing

js_fixture_child :: Foreign DOMFixture -> Node
js_fixture_child = Node . js_fixture_child_foreign

js_fixture_sibling :: Foreign DOMFixture -> Node
js_fixture_sibling = Node . js_fixture_sibling_foreign

js_fixture_parent :: Foreign DOMFixture -> Node
js_fixture_parent = Node . js_fixture_parent_foreign

spec :: Spec
spec = describe "GHCJS FFI" $ do
  it "reads the handler's currentTarget rather than the event's original target" $ do
    let name = Event.currentTarget js_bubbling_event >>= \(EventTarget target) -> readProp "name" (Just . foreignToString) target
    assertEqual "currentTarget" (Just "parent") name
  it "cancels the default action before dispatch returns" $ do
    listener <- DOM.runBrowserDOM $ DOM.mkEventListener Event.preventDefault
    assertEqual "canceled" True =<< js_cancelled listener
  it "stops later listeners during the same dispatch" $ do
    listener <- DOM.runBrowserDOM $ DOM.mkEventListener Event.stopImmediatePropagation
    assertEqual "stopped" True =<< js_stopped listener
  it "continues a blocking event handler after canceling the event" $ do
    finished <- newEmptyMVar
    listener <- DOM.runBrowserDOM $ DOM.mkEventListener $ \event -> do
      Event.preventDefault event
      liftIO $ threadDelay 10_000
      liftIO $ putMVar finished ()
    assertEqual "canceled before blocking" True =<< js_cancelled listener
    -- A generous bound, so a loaded machine is not mistaken for a handler
    -- that never resumed.
    assertEqual "handler resumed" (Just ()) =<< timeout 5_000_000 (takeMVar finished)
  it "converts true to True" $
    assertWith "foreignToBool should convert true to True" (foreignToBool js_true)
  it "converts false to False" $
    assertWith "foreignToBool should convert false to False" (not (foreignToBool js_false))
  it "converts strings" $
    assertEqual "foreignToString" "hello" (foreignToString js_string)
  it "converts integers" $
    assertEqual "foreignToInt" 42 (foreignToInt js_int)
  it "reads object properties" $
    assertEqual "readProp" (Just 42) (readProp "answer" (Just . foreignToInt) js_object)
  -- A listener forces its handler's Maybe while the event is dispatched;
  -- the action that carries the value may run later, when the field holds
  -- something else.
  it "reads a property when its Maybe is evaluated, not when the value is used" $ do
    field <- js_field
    let value = readProp "value" (Just . foreignToString) field
    assertWith "readProp found the property" (isJust value)
    js_change_field field
    assertEqual "readProp" (Just "typed") value
  it "reads the field's value in onValueInput while the event is dispatched" $ do
    event <- js_input_event
    let made = valueInput event
    assertWith "onValueInput made an action" (isJust made)
    js_change_target event
    assertEqual "the action's text" (Just "typed") (made >>= typedText)
  -- The handlers read the property while the event is dispatched, but do
  -- not decode it: on wasm @undefined@ decoded as a string throws a
  -- TypeError, which would end the program for an action that never looks
  -- at the value.
  it "raises a value handler's action that ignores the value when the property is absent" $ do
    event <- js_event_without_value
    assertEqual "onValueInput made an action" raisesForAbsentProperty (madeAction (ignoringValueInput event))
    assertEqual "onInputValueChange made an action" raisesForAbsentProperty (madeAction (ignoringInputValueChange event))
  it "recognizes null" $
    assertWith "nullableToMaybe should recognize null" (isNothing $ nullableToMaybe js_nullish)
  it "does not append a child already in the final position"
    $ DOM.runBrowserDOM
    $ DOM.appendChild (js_fixture_child js_dom_fixture) (js_fixture_parent js_dom_fixture)
  it "does not insert a child already before the reference node"
    $ DOM.runBrowserDOM
    $ DOM.insertBefore (js_fixture_child js_dom_fixture) (js_fixture_sibling js_dom_fixture) (js_fixture_parent js_dom_fixture)

#else

import Test.Hspec (Spec, xdescribe)

spec :: Spec
spec = xdescribe "GHCJS FFI" $ pure ()

#endif
