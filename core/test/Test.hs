{-# LANGUAGE CPP #-}

module Main (main) where

import Prelude

#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))
import Test.GHCJS qualified as GHCJS
#endif
import Test.Activity qualified as Activity
import Test.Canvas qualified as Canvas
import Test.CanvasMachine qualified as CanvasMachine
import Test.Control qualified as Control
import Test.Cookie qualified as Cookie
import Test.DriverContract qualified as DriverContract
import Test.DriverLifecycleRaces qualified as DriverLifecycleRaces
import Test.DriverReentrancy qualified as DriverReentrancy
import Test.Fork qualified as Fork
import Test.HTML qualified as HTML
import Test.Harness qualified as Harness
import Test.Hashable qualified as Hashable
import Test.Hspec (hspec)
import Test.Hydrate qualified as Hydrate
import Test.IndexedDB qualified as IndexedDB
import Test.IndexedRows qualified as IndexedRows
import Test.Latest qualified as Latest
import Test.Listening qualified as Listening
import Test.Machine qualified as Machine
import Test.NativeAnswers qualified as NativeAnswers
import Test.NativeDispatch qualified as NativeDispatch
import Test.NativeDom qualified as NativeDom
import Test.NativeEvents qualified as NativeEvents
import Test.OldNames qualified as OldNames
import Test.Pages qualified as Pages
import Test.Refs qualified as Refs
import Test.RenderRecovery qualified as RenderRecovery
import Test.Runtime qualified as Runtime
import Test.Static qualified as Static
import Test.Storage qualified as Storage
import Test.SvgAttributes qualified as SvgAttributes
import Test.Sync qualified as Sync
import Test.ThunkSlots qualified as ThunkSlots
import Test.Trace qualified as Trace
import Test.TypedValue qualified as TypedValue
import Test.WebFields qualified as WebFields
import Test.WindowEvents qualified as WindowEvents

main :: IO ()
main = hspec $ do
  -- First: it reads the program's trees, and expects none mounted yet.
  Activity.spec
#if !defined(HALOGEN_WASI) && (defined(javascript_HOST_ARCH) || defined(wasm32_HOST_ARCH))
  GHCJS.spec
#endif
  Canvas.spec
  CanvasMachine.spec
  Control.spec
  Cookie.spec
  DriverContract.spec
  DriverReentrancy.spec
  DriverLifecycleRaces.spec
  Fork.spec
  Harness.spec
  Hashable.spec
  HTML.spec
  Hydrate.spec
  IndexedDB.spec
  IndexedRows.spec
  Latest.spec
  Listening.spec
  Machine.spec
  NativeAnswers.spec
  NativeDispatch.spec
  NativeDom.spec
  NativeEvents.spec
  OldNames.spec
  Pages.spec
  Refs.spec
  RenderRecovery.spec
  Runtime.spec
  Static.spec
  Storage.spec
  SvgAttributes.spec
  Sync.spec
  ThunkSlots.spec
  Trace.spec
  TypedValue.spec
  WebFields.spec
  WindowEvents.spec
