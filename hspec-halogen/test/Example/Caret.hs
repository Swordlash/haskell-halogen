{-# LANGUAGE TemplateHaskell #-}

-- | A controlled text field typed into while a render of an older state is
-- under way.
--
-- The field shows the component's text, and its @input@ handler puts what
-- the reader typed into the state. The listener runs while the event is
-- dispatched; the action it raises runs on the component's loop, and when
-- the loop is busy, after the work in front of it. That work's render is of
-- a state that has not seen the edit. Writing that state's text into the
-- field would take the edit off it, and the action's own render would then
-- write the new text again: the text comes out right, but each write puts
-- the caret at the end, so a reader typing in the middle of the text goes
-- on typing at the end. The library leaves a field's @value@ alone while
-- an action of the field's own listeners waits to start.
--
-- The example makes that case two ways. Both type an X between the second
-- and third characters of @abcd@, with the page's own JavaScript
-- (test/jsbits/caret.js), as a reader's key would: the value changes, the
-- caret goes after the X, an @input@ event is dispatched.
--
-- * During a render: a button renders a child component whose
--   'initialState' types into the field. It runs while the render walks the
--   tree, before the walk reaches the field, which comes after it. The
--   loop's own thread is then under the event's listener on the JavaScript
--   stack, so the action is queued, and the rest of the render (the field
--   included) is of the state without the X. This is the same on both
--   browser backends.
--
-- * While a long render is preempted (WebAssembly only): a button starts an
--   action that waits until the page lets it go on, from a call the page
--   makes in a task of its own. That call returns once the action's long
--   render (thousands of rows of filler, before the field) has begun and
--   been preempted, and the page types into the field in the same task.
--   This is how a reader's key meets a busy loop on WebAssembly: the
--   listener lets the preempted render finish inside the dispatch, and the
--   action runs after it, still inside the dispatch. The number of filler
--   rows on the page when the X was typed is shown, so that a test can see
--   the render was under way.
module Example.Caret
  ( component
  , fillerRows
  )
where

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Row (type (.==))
import Halogen qualified as H
import Halogen.HTML qualified as HH
import Halogen.HTML.Events qualified as HE
import Halogen.HTML.Properties qualified as HP
import Halogen.JSBits (Callback, JSVal, Safety (..), browserJS, freeCallback, jsValInt, mkSyncCallback)
import Halogen.JSBits.Promise (Promise (..), waitCatch)
import Protolude hiding (State, waitCatch)

$( browserJS
     ["test/jsbits/caret.js"]
     [ ("js_type", "halogen_caret_type", Safe, [t|IO Int|])
     , ("js_release_then_type", "halogen_caret_release_then_type", Safe, [t|Callback -> IO (Promise JSVal)|])
     ]
 )

-- | How many rows of filler the long render makes.
fillerRows :: Int
fillerRows = 3000

data State = State
  { text :: Text
  , typing :: Bool
  -- ^ Whether the child that types into the field during a render is
  -- rendered.
  , filler :: Int
  , rows :: Text
  -- ^ The filler rows on the page when the X was typed while the long
  -- render was preempted, once known.
  }

data Action
  = Typed Text
  | TypeDuringRender
  | TypeWhilePreempted

type Slots = ("typist" .== H.Slot (Const Void) Void ())

component :: forall q i o m. (MonadIO m) => H.Component q i o m
component =
  H.component
    (\_ -> pure State {text = "abcd", typing = False, filler = 0, rows = "pending"})
    render
    [H.onAction handleAction]
  where
    -- The filler and the child's wrapper are always rendered, so the field
    -- stays the same element, and both come before it, so the walk reaches
    -- the field after them.
    render :: State -> H.ComponentHTML Action Slots m
    render st =
      HH.div_
        [ HH.button [HP.class_ (HH.ClassName "caret-during-render"), HE.onClick (const TypeDuringRender)] [HH.text "type during a render"]
        , HH.button [HP.class_ (HH.ClassName "caret-while-preempted"), HE.onClick (const TypeWhilePreempted)] [HH.text "type while a long render is preempted"]
        , HH.p [HP.class_ (HH.ClassName "caret-rows")] [HH.text st.rows]
        , HH.ul [HP.class_ (HH.ClassName "caret-filler")] [HH.li_ [HH.text (show n)] | n <- [1 .. st.filler]]
        , HH.div_ [HH.slot_ "typist" () typist () | st.typing]
        , HH.input [HP.class_ (HH.ClassName "caret-field"), HP.value st.text, HE.onValueInput Typed]
        , HH.p [HP.class_ (HH.ClassName "caret-text")] [HH.text st.text]
        ]

    handleAction :: Action -> H.HalogenM State Action Slots o m ()
    handleAction = \case
      Typed t -> modify $ \st -> st {text = t}
      TypeDuringRender -> modify $ \st -> st {typing = True}
      TypeWhilePreempted -> do
        gate <- H.sync (liftIO newEmptyMVar)
        started <- H.sync (liftIO (newIORef False))
        -- The page's call that lets this action go on. A synchronous call
        -- returns with the threads it woke still runnable, so it waits
        -- until the long render below has begun: the worker woken here has
        -- then handed the rest of this action to a new runner of the loop,
        -- inside the call, and that runner has been preempted, its render
        -- unfinished, for this thread to see the flag. The X the page types
        -- next, in the same task, finds the loop held that way.
        release <- H.sync $ liftIO $ mkSyncCallback $ \_ -> do
          putMVar gate ()
          let untilStarted = readIORef started >>= \s -> unless s (yield >> untilStarted)
          untilStarted
        typed <- H.sync (liftIO (js_release_then_type release))
        H.async (liftIO (takeMVar gate))
        H.sync (liftIO (writeIORef started True))
        modify $ \st -> st {filler = fillerRows}
        outcome <- H.async (waitCatch typed)
        H.sync (liftIO (freeCallback release))
        modify $ \st -> st {rows = either (const "failed") (show . jsValInt) outcome}

-- | Types the X into the field as it is created, while its parent renders.
typist :: forall q o m. (MonadIO m) => H.Component q () o m
typist =
  H.component
    (\() -> liftIO js_type)
    (\_ -> HH.span_ [])
    []
