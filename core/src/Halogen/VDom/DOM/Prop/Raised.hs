-- | How an element's listener hears that the action it raised has started
-- to run.
--
-- A listener raises its action through the renderer's handler, which may
-- only queue it: the tree's loop can be busy, and then the action runs
-- later, after what is queued before it. Until then a render of the
-- component is of a state that has not seen the event. Such a render must
-- not write the element's @value@: the element holds what the reader
-- typed, and the state does not have it yet
-- ("Halogen.VDom.DOM.Prop.Internal" counts the actions its element's
-- listeners raised that have not started).
--
-- A render that skipped the write owes it. The action's own render, or
-- any later one, makes it. If none has once the action's synchronous part
-- has run (the action left the state as it was, or a memoized node above
-- the element skipped it), the driver has the element make the write then
-- ('putBack'), so that the element shows the state again.
--
-- The handler and the listener are on two sides of the renderer
-- ('Halogen.IO.Driver.RenderSpec' hands the renderer a handler of
-- messages and nothing else), so the listener leaves a 'Raised' here, for
-- its own thread, while the handler runs ('raising'). The driver's handler
-- takes it first thing ('takeRaised'), on the same thread. A 'Raised'
-- nobody took has its 'started' run when the handler returns, so a
-- renderer that does not take it (a test's, which records the messages)
-- ends the wait at once.
module Halogen.VDom.DOM.Prop.Raised
  ( Raised (..)
  , raising
  , takeRaised
  )
where

import HPrelude
import System.IO.Unsafe (unsafePerformIO)

-- | What the driver is told about an action an element's listener raised.
data Raised = Raised
  { started :: IO ()
  -- ^ Run just before the action starts: the element's renders write its
  -- @value@ again (unless another of its actions still waits).
  , putBack :: IO ()
  -- ^ Run on the tree's loop once the action's synchronous part has run:
  -- writes the element's @value@ as the last render had it, if a render
  -- skipped the write while the action waited, no render has made it
  -- since, and none of the element's actions still waits.
  }

-- | The 'Raised' listeners left while their handler runs, the innermost
-- first, each with the thread of its listener. A thread has more than one
-- when a listener's action dispatches another event (an effect that
-- clicks), whose listener runs inside it.
raised :: IORef [(ThreadId, IORef (Maybe Raised))]
raised = unsafePerformIO (newIORef [])
{-# NOINLINE raised #-}

-- | Run a listener's handler with a 'Raised' left for it to take: first
-- @counted@ (the element counts the action as waiting), then the handler.
-- When the handler returns, by any exit, its entry is taken out of the
-- list, and the 'started' of a 'Raised' it did not take is run. A handler
-- that throws, or a thread killed in it, so leaves no action counted that
-- nobody will start.
raising :: IO () -> Raised -> IO a -> IO a
raising counted left handler = mask $ \restore -> do
  me <- myThreadId
  cell <- newIORef (Just left)
  counted
  atomicModifyIORef' raised (\cells -> ((me, cell) : cells, ()))
  restore handler `finally` do
    atomicModifyIORef' raised (\cells -> (filter ((/= cell) . snd) cells, ()))
    untaken <- atomicModifyIORef' cell (Nothing,)
    for_ untaken (.started)

-- | Take what the innermost listener of this thread left, if it is still
-- there. 'Nothing' when no listener of this thread is raising an action
-- (the action comes from elsewhere, or was taken already).
takeRaised :: IO (Maybe Raised)
takeRaised = do
  me <- myThreadId
  cells <- readIORef raised
  -- 'compare', not '==': GHC's JavaScript runtime has the @cmp_thread@
  -- that 'Ord' 'ThreadId' calls, but not the @eq_thread@ that 'Eq' calls.
  case [cell | (t, cell) <- cells, compare t me == EQ] of
    cell : _ -> atomicModifyIORef' cell (Nothing,)
    [] -> pure Nothing
