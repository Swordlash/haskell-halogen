{-# LANGUAGE CPP #-}

-- | hspec-halogen's own suite, which is also its examples: each Example
-- module is a component, and the Test module beside it shows how it is
-- tested. They cover the harness and, through it, what haskell-halogen-core
-- does in a real browser: events, properties the page changes, keyed
-- elements, child components, refs, forks and subscriptions.
module Main (main) where

import Halogen.VDom.DOM.Monad (BrowserDOM)
import Protolude
import Test.Agreement qualified
import Test.Async qualified
#if defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH)
import Test.Busy qualified
import Test.Caret qualified
import Test.Fields qualified
import Test.Islands qualified
import Test.Late qualified
import Test.Window qualified
#endif
import Test.Choice qualified
import Test.Controls qualified
import Test.Counter qualified
import Test.Delegated qualified
import Test.Digits qualified
import Test.Dispatch qualified
import Test.Drag qualified
import Test.Editing qualified
import Test.Family qualified
import Test.Hspec.Halogen (describe, parallel, runBrowserTests)
import Test.Hydrate qualified
import Test.InPage qualified
import Test.IndexedDB qualified
import Test.Probe qualified
import Test.Promised qualified
import Test.Raising qualified
import Test.ReadsOnce qualified
import Test.Reconcile qualified
import Test.Settings qualified
import Test.Timeline qualified
import Test.Todo qualified
import Test.Waiting qualified
import Test.Worker qualified

-- Natively BrowserDOM has no MonadBrowserDOM, which this spec asks for.
#if defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH)
import Test.LastRun qualified
#endif

main :: IO ()
main = runBrowserTests $ parallel $ do
  describe "Counter" (Test.Counter.spec BrowserDOM)
  describe "Outputs from the start" (Test.Raising.spec BrowserDOM)
  describe "Agreement" (Test.Agreement.spec BrowserDOM)
  describe "Digits" (Test.Digits.spec BrowserDOM)
  describe "Todo" (Test.Todo.spec BrowserDOM)
  describe "Family" (Test.Family.spec BrowserDOM)
  describe "Async" (Test.Async.spec BrowserDOM)
  describe "Reconciliation" (Test.Reconcile.spec BrowserDOM)
  describe "A select's choice" (Test.Choice.spec BrowserDOM)
  describe "Controls the page moves" (Test.Controls.spec BrowserDOM)
  describe "Dispatch" (Test.Dispatch.spec BrowserDOM)
  describe "Drag" (Test.Drag.spec BrowserDOM)
  describe "Editing" (Test.Editing.spec BrowserDOM)
  describe "Delegated" (Test.Delegated.spec BrowserDOM)
  describe "Hydration" (Test.Hydrate.spec BrowserDOM)
  describe "IndexedDB" (Test.IndexedDB.spec BrowserDOM)
  describe "Promised" (Test.Promised.spec BrowserDOM)
  describe "The activity probe" (Test.Probe.spec BrowserDOM)
  describe "Without the runner" (Test.InPage.spec BrowserDOM)
  describe "A failure's timeline" (Test.Timeline.spec BrowserDOM)
  describe "Waiting for the program" (Test.Waiting.spec BrowserDOM)
  describe "The runner's settings" (Test.Settings.spec BrowserDOM)
  describe "Reading once" (Test.ReadsOnce.spec BrowserDOM)
  describe "In a worker" Test.Worker.spec
#if defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH)
  -- These need the browser's DOM ('MonadBrowserDOM'), which 'BrowserDOM'
  -- has only in a browser.
  describe "Busy" (Test.Busy.spec BrowserDOM)
  describe "Caret" (Test.Caret.spec BrowserDOM)
  describe "Islands" (Test.Islands.spec BrowserDOM)
  describe "Embedded state" (Test.Hydrate.embedSpec BrowserDOM)
  describe "Refs across a replacement" (Test.Reconcile.refSpec BrowserDOM)
  describe "Running again" (Test.LastRun.spec BrowserDOM)
  describe "Window" (Test.Window.spec BrowserDOM)
  describe "Fields of Web types" (Test.Fields.spec BrowserDOM)
  describe "Dispatch to a subscription" (Test.Dispatch.subscribedSpec BrowserDOM)
  describe "Late events" (Test.Late.spec BrowserDOM)
  describe "Late events without the runner" (Test.InPage.withoutRunner (Test.Late.inPageSpec BrowserDOM))
#endif

#if defined(wasm32_HOST_ARCH) && !defined(INTERACTIVE)
foreign export javascript "hs_start" main :: IO ()
#endif
