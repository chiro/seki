{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.RuntimeTest (tests) where

import Control.Concurrent (forkFinally, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (ErrorCall (..), IOException, finally, onException, throwIO, try)
import Control.Monad (forM_, replicateM_)
import Data.Binary.Get qualified as Get
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as Lazy
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Word (Word16, Word32)
import Foreign.C.Error (Errno (..), eAGAIN, eWOULDBLOCK)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOException (..))
import Seki.Internal.Core.Geometry (GeometryError (..), Point (..), mkRect, mkSize)
import Seki.Internal.Input
import Seki.Protocol.RiverLayerShellV1 qualified as LayerShell
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.RiverXkbBindingsV1 qualified as Xkb
import Seki.Protocol.Viewporter qualified as Viewporter
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.Backdrop (RiverOutputBackdrop (..))
import Seki.Run.External qualified as External
import Seki.Run.Input qualified as InputState
import Seki.Run.Inventory (
  RiverInventoryError (..),
  RiverOutputState (..),
  RiverSize (..),
  RiverWindowState (..),
  riverInventoryOutputs,
  riverInventoryWindows,
 )
import Seki.Run.Latency
import Seki.Run.LayerShell (RiverLayerShellBootstrapError (..))
import Seki.Run.Libinput
import Seki.Run.MockRiver (
  FrameReader,
  awaitInputWake,
  callbackDoneFrame,
  decodeNewId,
  encodedFrame,
  encodedPayload,
  expectMockSuccess,
  expectNoBootstrapBind,
  expectRight,
  handshake,
  newFrameReader,
  receiveExpectedRequest,
  receiveFrame,
  receiveGlobalBind,
  receiveKeyBindingRequest,
  receiveLayerShellOutputRequest,
  receiveLayerShellSeatRequest,
  receiveNewIdRequest,
  receivePointerBindingRequest,
  receiveRuntimeBinds,
  receiveRuntimeBindsAtManagerVersion,
  receiveSequenceCompletion,
  receiveStartupRequests,
  recordInputWakes,
  registryGlobalFrame,
  requireObjectId,
  runMock,
  sendFrames,
  withRuntimePair,
 )
import Seki.Run.Phase (disableKeyBinding, setWindowDimensionBounds)
import Seki.Run.Pointer (RiverPointerBinding (..))
import Seki.Run.River (RiverBootstrapError (..), RiverWindowManagerHandlers (..))
import Seki.Run.Runtime (
  ManageOutcome (..),
  PointerBindingEvent (..),
  RenderOutcome (..),
  RiverExit (..),
  RiverInputSnapshot (..),
  RiverKeyBindingState (..),
  RiverLayerFocus (..),
  RiverPointerBindingState (..),
  RiverRuntimeError (..),
  RiverRuntimeHandlers (..),
  RiverRuntimeSnapshot (..),
  RiverSeatBindings (..),
  RiverSession,
  closeRiverSession,
  openRiverSessionAt,
  readRiverInputSnapshot,
  readRiverInventory,
  readRiverSeatBindings,
  riverLayerShell,
  riverWaylandSession,
  riverWindowManager,
  riverXkbBindings,
  runRiverSession,
 )
import Seki.Run.Sequence (
  RiverSequenceError (..),
  RiverSequenceOperation (..),
  RiverSequencePhase (..),
 )
import Seki.Run.Startup (waylandConnection)
import Seki.Run.Xkb (RiverKeyBinding (..), RiverXkbBootstrapError (..))
import Seki.Run.XkbConfig
import Seki.Wire.Arguments (fixedFromRaw, putArray, putFixed, putInt, putNewId, putObject, putString, putUint)
import Seki.Wire.Arguments qualified as SekiArguments
import Seki.Wire.Binding (Interface, RequestEncoder (..))
import Seki.Wire.Connection (ConnectionError (..), dispatchNextEvent, submitRequest)
import Seki.Wire.Connection.ObjectTable (Object, ObjectTableError (..), defaultObjectLimit, makeObjectLimit, objectId)
import Seki.Wire.Connection.Registry (RegistryError (..), globalNameFromWord)
import Seki.Wire.Connection.Request (RequestPreparationError (..))
import Seki.Wire.Transport (ConnectionTarget (..), OwnedFd, ReceivedChunk (..), Transport, closeTransport, receiveChunk)
import Seki.Wire.Types (ObjectId, Opcode (..), RawFrame (..))
import System.Posix.IO.ByteString (fdWrite)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
  testGroup
    "river runtime"
    [ testCase "callback cancellation closes a blocked runtime sender before connection state" testBlockedCallbackCancellation
    , testCase "abort joins a wake blocked on a full real socket" testBlockedWakeAbort
    , testCase "finished optional input manager remains unavailable with core live" testInputFinished
    , testCase "libinput custom curves success rejection removal v1/v2" (mapM_ (\v -> mapM_ (testCustomLibinput v) [0, 1, 2, 3, 4]) [1, 2])
    , testCase "retired libinput requests do not exhaust admission (device removal)" (testRetiredLibinputRequests False 257)
    , testCase "retired libinput requests do not exhaust admission (facet removal)" (testRetiredLibinputRequests True 257)
    , testCase "a device removal survives river's libinput removal that follows it" testDeviceRemovalWithLibinputRemoval
    , testCase "libinput settings with unknown support are sent and settled by river" testUnknownLibinputSupport
    , testCase "a custom curve whose config cannot be allocated is unavailable" testCurveAllocationFailure
    , testCase "XKB retains two distinct keyboards with empty rules" testTwoXkbKeyboards
    , testCase "XKB synthetic v1/v2/v3 batching, feedback and scrolllock gate" (mapM_ testXkbConfig [1, 2, 3])
    , testCase "libinput full synthetic peer surface and acknowledgements v1/v2" (mapM_ (\v -> mapM_ (testLibinput False v) [0, 1, 2]) [1, 2])
    , testCase "finished libinput manager clears values v1" (testLibinput True 1 0)
    , testCase "finished libinput manager clears values v2" (testLibinput True 2 0)
    , testCase "requested generic rules report unavailable without optional global" testInputUnavailable
    , testCase "v1 transport callbacks only ready their captured cohort" testInputCohort
    , testCase "generic input v1 uses a creation sync and v2 uses done" (testInput 1 >> testInput 2)
    , testCase "bounded external batches finish before re-wake and close on EOF" testExternalBatches
    , testCase "opens, binds, dispatches, and closes an owned runtime" testOwnedRuntime
    , testCase "counts and rethrows sequence handler exceptions" testHandlerException
    , testCase "retires removed inventory objects and their nodes" testInventoryRemoval
    , testCase "does not finish a sequence after a phase-plan failure" testPhasePlanFailure
    , testCase "rejects window interactions for untracked windows" testUnknownInteraction
    , testCase "promotes inventory failures before user event delivery" testInventoryFailure
    , testCase "promotes window-node acquisition failures" testNodeAcquisitionFailure
    , testCase "withholds the creation callback when any child request fails" testFailedCreation
    , testCase "a failed destructor ends the runtime and leaves the rest of the teardown unsent" testFailedTeardown
    , testCase "a failed wl_output release ends the runtime after the output's own destructors" testFailedOutputRelease
    , testCase "owns per-seat XKB binding objects" testSeatBindingLifecycle
    , testCase "owns per-seat pointer bindings and passes the hovered window with a press" testPointerBindingLifecycle
    , testCase "owns one layer-shell output per output and plans with its usable area" testOutputLayerShellLifecycle
    , testCase "promotes invalid usable areas to inventory errors" testInvalidUsableArea
    , testCase "owns one layer-shell seat per seat and tracks its keyboard owner" testSeatLayerShellLifecycle
    , testCase "rejects an out-of-order manager sequence event" testSequenceOrderError
    , testCase "M2-D08: answers a render sequence that comes before the first manage sequence" testRenderBeforeFirstManage
    , testCase "a manage plan that asks to stop sends stop once after manage_finish, then destroy on finished" testStopLifecycle
    , testCase "a finished seki did not ask for is destroyed and ends the session" testUnrequestedFinished
    , testCase "a manage plan that ends the session sends exit_session after manage_finish" testEndSession
    , testCase "a manager older than version 4 sends no exit_session and keeps managing" testEndSessionUnsupported
    , testCase "fails when river reports window management unavailable" testManagerUnavailable
    , testCase "closes startup when the manager global is missing" testMissingManager
    , testCase "closes startup when the XKB bindings global is missing" testMissingXkb
    , testCase "closes startup when the layer-shell global is missing" testMissingLayerShell
    , testCase "closes startup when the layer-shell global announces version 0" testZeroVersionLayerShell
    , testCase "closes startup when the layer-shell bind fails" testLayerShellBindFailure
    , testCase "promotes live registry failures from the event loop" testLiveRegistryFailure
    ]

testBlockedWakeAbort :: Assertion
testBlockedWakeAbort = withRuntimePair $ \target peer -> do
  queue <- External.newExternalIngress
  booted <- newEmptyMVar
  mockDone <- runMock $ do
    reader <- newFrameReader
    manager <- bootManager reader peer
    putMVar booted manager
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (const (pure ()))){riverExternalIngress = Just (External.ingressHandle queue)})
  flip finally (closeRiverSession session) $ do
    _ <- takeMVar booted
    expectMockSuccess mockDone
    fillRuntimeSocket target
    External.submitExternal queue () >>= assertEqual "admission does not wait for the full socket" External.Accepted
    awaitRuntimeWakeBlocked session
    timeout 2000000 (closeRiverSession session) >>= assertEqual "abort cancels and joins before connection close" (Just ())
    External.submitExternal queue () >>= assertEqual "retained producer closed" External.IngressClosed
    timeout 2000000 (closeRiverSession session) >>= assertEqual "repeated close joins safely" (Just ())

testBlockedCallbackCancellation :: Assertion
testBlockedCallbackCancellation = withRuntimePair $ \target peer -> do
  queue <- External.newExternalIngress
  planEntered <- newEmptyMVar
  releasePlan <- newEmptyMVar
  mockDone <- runMock $ do
    reader <- newFrameReader
    manager <- bootManager reader peer
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
  let handlers =
        (runtimeHandlers (const (pure ())))
          { riverExternalIngress = Just (External.ingressHandle queue)
          , prepareRiverManagePlan = \_ -> putMVar planEntered () >> takeMVar releasePlan >> pure (pure KeepManaging)
          }
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
  ownerDone <- newEmptyMVar
  owner <- forkFinally (runRiverSession session) (putMVar ownerDone)
  let cleanup = do
        closeRiverSession session
        timeout 2000000 (readMVar ownerDone) >>= maybe (assertFailure "runtime owner leaked after cleanup") (const (pure ()))
  flip finally cleanup $ do
    timeout 2000000 (takeMVar planEntered) >>= assertEqual "callback entered before sender blocks" (Just ())
    expectMockSuccess mockDone
    fillRuntimeSocket target
    External.submitExternal queue () >>= assertEqual "wake admitted while callback runs" External.Accepted
    awaitRuntimeWakeBlocked session
    cancelled <- newEmptyMVar
    _ <- forkFinally (killThread owner) (putMVar cancelled)
    timeout 2000000 (readMVar ownerDone) >>= maybe (assertFailure "callback cancellation waited for blocked sender") (const (pure ()))
    timeout 2000000 (takeMVar cancelled) >>= maybe (assertFailure "canceller did not join") (either (assertFailure . show) pure)
    External.submitExternal queue () >>= assertEqual "cancelled session closed admission" External.IngressClosed

fillRuntimeSocket :: ConnectionTarget -> IO ()
fillRuntimeSocket target = timeout 2000000 (fill 4096 >> fill 1) >>= maybe (assertFailure "socket did not fill") pure
 where
  fill size = case target of
    InheritedSocket fd -> do
      result <- try @IOException (fdWrite fd (BS.replicate size 0))
      case result of
        Right _ -> fill size
        Left e | fmap Errno (ioe_errno e) `elem` [Just eAGAIN, Just eWOULDBLOCK] -> pure ()
        Left e -> throwIO e
    _ -> assertFailure "expected inherited runtime socket"

awaitRuntimeWakeBlocked :: RiverSession -> IO ()
awaitRuntimeWakeBlocked session = timeout 2000000 awaitBlocked >>= maybe (assertFailure "wake sender never held the send lock") pure
 where
  connection = waylandConnection (riverWaylandSession session)
  manager = riverWindowManager session
  probe = submitRequest connection River.riverWindowManagerV1Interface manager (RequestEncoder "probe" (Opcode 0) 999 False (pure ()))
  awaitBlocked =
    timeout 10000 probe >>= \case
      Nothing -> pure ()
      Just _ -> threadDelay 1000 >> awaitBlocked

testOwnedRuntime :: Assertion
testOwnedRuntime =
  withRuntimePair $ \target peer -> do
    recorder <- newRecorder 10
    callbackTimes <- newIORef []
    managerEvents <- newIORef []
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 91
        ]
      (managerId, xkbBindingsId, layerShellId) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      closeTransport peer
      pure (managerId, xkbBindingsId, layerShellId)
    session <-
      expectRight
        =<< openRiverSessionAt
          target
          defaultObjectLimit
          ( ( runtimeHandlers
                ( \event -> do
                    now <- getMonotonicTimeNSec
                    modifyIORef' callbackTimes (<> [now])
                    modifyIORef' managerEvents (<> [event])
                )
            )
              { riverSequenceRecorder = Just recorder
              }
          )
    assertEqual "clean event-loop EOF" (Right RiverEnded) =<< runRiverSession session
    (managerId, xkbBindingsId, layerShellId) <- expectMockSuccess mockDone
    assertEqual "bound manager object" managerId (objectId (riverWindowManager session))
    assertEqual "bound XKB object" xkbBindingsId (objectId (riverXkbBindings session))
    assertEqual "bound layer-shell object" layerShellId (objectId (riverLayerShell session))
    assertEqual
      "typed manager events"
      [ River.RiverWindowManagerV1ManageStart
      , River.RiverWindowManagerV1RenderStart
      , River.RiverWindowManagerV1RenderStart
      , River.RiverWindowManagerV1ManageStart
      , River.RiverWindowManagerV1RenderStart
      ]
      =<< readIORef managerEvents
    assertEqual
      "runtime owns session close"
      (Left ConnectionClosed)
      =<< dispatchNextEvent (waylandConnection (riverWaylandSession session))
    assertEqual
      "event loop is one-shot"
      (Left RiverRuntimeEventLoopAlreadyOwned)
      =<< runRiverSession session
    recording <- readRecording recorder
    times <- readIORef callbackTimes
    assertEqual "successful measured kinds" [ManageSequence, RenderSequence, RenderSequence, ManageSequence, RenderSequence] (map sampleKind (recordingSamples recording))
    assertEqual "entry brackets handler and submission" True (and (zipWith (\sample now -> sampleStartedNS sample <= now && now <= sampleSubmittedNS sample) (recordingSamples recording) times))
    assertEqual "no measurement failures" (5, 0, 0) (recordingSuccessful recording, recordingFailed recording, recordingDropped recording)
    assertEqual "optional input absent" (InputUnavailable []) =<< readRiverInputSnapshot session
    closeRiverSession session

testHandlerException :: Assertion
testHandlerException = withRuntimePair $ \target peer -> do
  recorder <- newRecorder 10
  mockDone <- runMock $ do
    reader <- newFrameReader
    (registryId, callbackId) <- receiveStartupRequests reader peer
    sendFrames
      peer
      [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
      , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
      , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
      , callbackDoneFrame callbackId 91
      ]
    (managerId, _, _) <- receiveRuntimeBinds reader peer
    sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
    receiveChunk peer 8 >>= \case
      Right Nothing -> pure ()
      _ -> assertFailure "handler exception sent a successful finish"
  let handlers = (runtimeHandlers (\_ -> throwIO (ErrorCall "latency exception sentinel"))){riverSequenceRecorder = Just recorder}
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
  result <- try @ErrorCall (runRiverSession session)
  case result of
    Left exception -> assertEqual "original exception" "latency exception sentinel" (show exception)
    Right value -> assertFailure ("exception swallowed: " <> show value)
  expectMockSuccess mockDone
  recording <- readRecording recorder
  assertEqual "exception has no successful sample" (0, 1, []) (recordingSuccessful recording, recordingFailed recording, recordingSamples recording)

testInventoryRemoval :: Assertion
testInventoryRemoval =
  withRuntimePair $ \target peer -> do
    deliveredRemovals <- newIORef (0 :: Int)
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 97
        ]
      (managerId, _, layerShellId) <- receiveRuntimeBinds reader peer
      windowId <- requireObjectId 0xff000005
      outputId <- requireObjectId 0xff000006
      sendFrames
        peer
        [ encodedFrame managerId (Opcode 6) (putNewId windowId)
        , encodedFrame managerId (Opcode 7) (putNewId outputId)
        ]
      nodeId <- receiveNewIdRequest reader peer windowId (Opcode 2)
      layerShellOutputId <- receiveLayerShellOutputRequest reader peer layerShellId outputId
      sendFrames
        peer
        [ encodedFrame windowId (Opcode 0) (pure ())
        , encodedFrame outputId (Opcode 0) (pure ())
        , encodedFrame managerId (Opcode 2) (pure ())
        ]
      receiveExpectedRequest reader peer nodeId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer windowId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer layerShellOutputId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer outputId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer managerId (Opcode 2) (pure ())
      closeTransport peer
    let handlers =
          RiverRuntimeHandlers
            { riverInputRules = []
            , riverExternalIngress = Nothing
            , riverProtocolHandlers =
                (protocolHandlers (\_ -> pure ()))
                  { handleRiverWindowEvent =
                      \_ event -> case event of
                        River.RiverWindowV1Closed -> modifyIORef' deliveredRemovals (+ 1)
                        _ -> pure ()
                  , handleRiverOutputEvent =
                      \_ event -> case event of
                        River.RiverOutputV1Removed -> modifyIORef' deliveredRemovals (+ 1)
                        _ -> pure ()
                  }
            , riverKeyBindings = []
            , riverPointerBindings = []
            , handleRiverPointerBindingEvent = \_ _ _ -> pure ()
            , handleRiverKeyBindingEvent = \_ _ _ -> pure ()
            , riverSequenceRecorder = Nothing
            , prepareRiverManagePlan = \_ -> pure (pure KeepManaging)
            , prepareRiverRenderPlan = \_ -> pure (pure (RenderOutcome False))
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    assertEqual "removal lifecycle" (Right RiverEnded) =<< runRiverSession session
    expectMockSuccess mockDone
    assertEqual "removal callbacks" 2 =<< readIORef deliveredRemovals
    inventory <- readRiverInventory session
    assertEqual "no live windows" [] (riverInventoryWindows inventory)
    assertEqual "no live outputs" [] (riverInventoryOutputs inventory)

testPhasePlanFailure :: Assertion
testPhasePlanFailure =
  withRuntimePair $ \target peer -> do
    recorder <- newRecorder 10
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 3
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 94
        ]
      (managerId, _, _) <- receiveRuntimeBindsAtManagerVersion reader peer 3
      windowId <- requireObjectId 0xff000002
      sendFrames
        peer
        [ encodedFrame managerId (Opcode 6) (putNewId windowId)
        , encodedFrame managerId (Opcode 2) (pure ())
        ]
      _ <- receiveNewIdRequest reader peer windowId (Opcode 2)
      receiveChunk peer 8 >>= \case
        Right Nothing -> pure ()
        _ -> do
          closeTransport peer
          assertFailure "sequence finish was sent after a failed phase plan"
    let handlers =
          RiverRuntimeHandlers
            { riverInputRules = []
            , riverExternalIngress = Nothing
            , riverProtocolHandlers = protocolHandlers (\_ -> pure ())
            , riverKeyBindings = []
            , riverPointerBindings = []
            , handleRiverPointerBindingEvent = \_ _ _ -> pure ()
            , handleRiverKeyBindingEvent = \_ _ _ -> pure ()
            , riverSequenceRecorder = Just recorder
            , prepareRiverManagePlan = \snapshot ->
                pure $ case riverInventoryWindows (riverRuntimeInventory snapshot) of
                  window : _ -> setWindowDimensionBounds (riverWindowObject window) 1920 1080 >> pure KeepManaging
                  [] -> pure KeepManaging
            , prepareRiverRenderPlan = \_ -> pure (pure (RenderOutcome False))
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    runRiverSession session >>= \case
      Left (RiverRuntimeConnectionError _) -> pure ()
      result -> assertFailure ("expected phase-plan connection error, got: " <> show result)
    expectMockSuccess mockDone
    recording <- readRecording recorder
    assertEqual "failed phase has no successful sample" (0, 1, []) (recordingSuccessful recording, recordingFailed recording, recordingSamples recording)

testInventoryFailure :: Assertion
testInventoryFailure =
  withRuntimePair $ \target peer -> do
    deliveredWindowEvents <- newIORef (0 :: Int)
    windowId <- requireObjectId 0xff000003
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 95
        ]
      (managerId, _, _) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 6) (putNewId windowId)]
      _ <- receiveNewIdRequest reader peer windowId (Opcode 2)
      sendFrames peer [encodedFrame windowId (Opcode 2) (putInt 0 >> putInt 100)]
      receiveChunk peer 8 >>= \case
        Right Nothing -> pure ()
        _ -> do
          closeTransport peer
          assertFailure "runtime remained open after an inventory failure"
    let handlers =
          RiverRuntimeHandlers
            { riverInputRules = []
            , riverExternalIngress = Nothing
            , riverProtocolHandlers =
                (protocolHandlers (\_ -> pure ()))
                  { handleRiverWindowEvent =
                      \_ _ -> modifyIORef' deliveredWindowEvents (+ 1)
                  }
            , riverKeyBindings = []
            , riverPointerBindings = []
            , handleRiverPointerBindingEvent = \_ _ _ -> pure ()
            , handleRiverKeyBindingEvent = \_ _ _ -> pure ()
            , riverSequenceRecorder = Nothing
            , prepareRiverManagePlan = \_ -> pure (pure KeepManaging)
            , prepareRiverRenderPlan = \_ -> pure (pure (RenderOutcome False))
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    assertEqual
      "inventory error"
      ( Left
          ( RiverRuntimeInventoryError
              (RiverInventoryInvalidWindowDimensions windowId (RiverSize 0 100))
          )
      )
      =<< runRiverSession session
    assertEqual "invalid event withheld" 0 =<< readIORef deliveredWindowEvents
    expectMockSuccess mockDone

testUnknownInteraction :: Assertion
testUnknownInteraction =
  withRuntimePair $ \target peer -> do
    seatId <- requireObjectId 0xff000070
    unknownId <- requireObjectId 0xff000071
    delivered <- newIORef (0 :: Int)
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 99
        ]
      (managerId, _, layerShellId) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 8) (putNewId seatId)]
      _ <- receiveLayerShellSeatRequest reader peer layerShellId seatId
      sendFrames peer [encodedFrame seatId (Opcode 4) (putObject unknownId)]
      receiveChunk peer 8 >>= \case
        Right Nothing -> pure ()
        _ -> assertFailure "runtime remained open after an unknown interaction"
    let handlers =
          (runtimeHandlers (\_ -> pure ()))
            { riverInputRules = []
            , riverExternalIngress = Nothing
            , riverProtocolHandlers =
                (protocolHandlers (\_ -> pure ()))
                  { handleRiverSeatEvent = \_ _ -> modifyIORef' delivered (+ 1)
                  }
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    assertEqual "unknown interaction" (Left (RiverRuntimeInventoryError (RiverInventoryWindowNotTracked unknownId))) =<< runRiverSession session
    assertEqual "invalid interaction withheld" 0 =<< readIORef delivered
    expectMockSuccess mockDone

testNodeAcquisitionFailure :: Assertion
testNodeAcquisitionFailure =
  withRuntimePair $ \target peer -> do
    deliveredCreations <- newIORef (0 :: Int)
    limit <- expectRight (makeObjectLimit 6)
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 96
        ]
      (managerId, _, _) <- receiveRuntimeBinds reader peer
      windowId <- requireObjectId 0xff000004
      sendFrames peer [encodedFrame managerId (Opcode 6) (putNewId windowId)]
      receiveChunk peer 8 >>= \case
        Right Nothing -> pure ()
        _ -> do
          closeTransport peer
          assertFailure "node request was sent despite the object limit"
    let handlers =
          RiverRuntimeHandlers
            { riverInputRules = []
            , riverExternalIngress = Nothing
            , riverProtocolHandlers =
                (protocolHandlers (\_ -> pure ()))
                  { handleRiverWindowCreated =
                      \_ -> modifyIORef' deliveredCreations (+ 1)
                  }
            , riverKeyBindings = []
            , riverPointerBindings = []
            , handleRiverPointerBindingEvent = \_ _ _ -> pure ()
            , handleRiverKeyBindingEvent = \_ _ _ -> pure ()
            , riverSequenceRecorder = Nothing
            , prepareRiverManagePlan = \_ -> pure (pure KeepManaging)
            , prepareRiverRenderPlan = \_ -> pure (pure (RenderOutcome False))
            }
    session <- expectRight =<< openRiverSessionAt target limit handlers
    runRiverSession session >>= \case
      Left (RiverRuntimeConnectionError _) -> pure ()
      result -> assertFailure ("expected node-acquisition error, got: " <> show result)
    assertEqual "failed creation withheld" 0 =<< readIORef deliveredCreations
    expectMockSuccess mockDone

-- | Boot with the globals that give every output a backdrop.
bootWithBackdrop :: FrameReader -> Transport -> IO ObjectId
bootWithBackdrop reader peer = do
  (registryId, callbackId) <- receiveStartupRequests reader peer
  sendFrames
    peer
    [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
    , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
    , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
    , registryGlobalFrame registryId 10 "wl_compositor" 4
    , registryGlobalFrame registryId 11 "wp_viewporter" 1
    , registryGlobalFrame registryId 12 "wp_single_pixel_buffer_manager_v1" 1
    , callbackDoneFrame callbackId 97
    ]
  (managerId, _, _) <- receiveRuntimeBinds reader peer
  -- Three backdrop binds and the transparent buffer.
  replicateM_ 4 (receiveFrame reader peer)
  pure managerId

-- | Two key bindings and one pointer binding, so a seat has four children with its layer-shell seat.
boundHandlers :: RiverWindowManagerHandlers -> RiverRuntimeHandlers
boundHandlers protocol =
  (runtimeHandlers (\_ -> pure ()))
    { riverProtocolHandlers = protocol
    , riverKeyBindings = [RiverKeyBinding keysym (River.RiverSeatV1ModifiersFlags 64) Nothing | keysym <- [0x71, 0x72]]
    , riverPointerBindings = [RiverPointerBinding 0x110 (River.RiverSeatV1ModifiersFlags 64)]
    }

{- | Each limit admits the bootstrap objects, the new object, and a prefix of
its children, so every child request fails in turn.
-}
testFailedCreation :: Assertion
testFailedCreation =
  forM_ [("window", 6, 1), ("output", 7, 5), ("seat", 8, 4)] $ \(label, newOpcode, children) ->
    forM_ [0 .. children - 1] $ \admitted ->
      withRuntimePair $ \target peer -> do
        let context = label <> " with " <> show admitted <> " children"
        created <- newIORef (0 :: Int)
        limit <- expectRight (makeObjectLimit (11 + admitted))
        mockDone <- runMock $ flip onException (closeTransport peer) $ do
          reader <- newFrameReader
          managerId <- bootWithBackdrop reader peer
          object <- requireObjectId 0xff000090
          sendFrames peer [encodedFrame managerId (Opcode newOpcode) (putNewId object)]
          replicateM_ admitted (receiveFrame reader peer)
          expectClosed peer
        let count _ = modifyIORef' created (+ 1)
            handlers =
              boundHandlers
                (protocolHandlers (\_ -> pure ()))
                  { handleRiverWindowCreated = count
                  , handleRiverOutputCreated = count
                  , handleRiverSeatCreated = count
                  }
        session <- expectRight =<< openRiverSessionAt target limit handlers
        expectRequestFailure context =<< runRiverSession session
        expectMockSuccess mockDone
        assertEqual (context <> ": creation callbacks") 0 =<< readIORef created

{- | The creation callback destroys one child early, so the runtime's own
destructor for it fails when river removes the parent.
-}
testFailedTeardown :: Assertion
testFailedTeardown = do
  failedTeardown "window node" 6 1 $ \session -> do
    windows <- riverInventoryWindows <$> readRiverInventory session
    pure [([], destroy session River.riverNodeV1Interface node River.encodeRiverNodeV1Destroy) | Just node <- map riverWindowNode windows]
  failedTeardown "output backdrop" 7 5 $ \session -> do
    outputs <- riverInventoryOutputs <$> readRiverInventory session
    pure [([], destroy session Viewporter.wpViewportInterface (backdropViewport backdrop) Viewporter.encodeWpViewportDestroy) | Just backdrop <- map riverOutputBackdrop outputs]
  failedTeardown "output layer shell" 7 5 $ \session -> do
    outputs <- riverInventoryOutputs <$> readRiverInventory session
    pure
      [ ( [objectId (backdropViewport backdrop), objectId (backdropNode backdrop), objectId (backdropShellSurface backdrop), objectId (backdropSurface backdrop)]
        , destroy session LayerShell.riverLayerShellOutputV1Interface layerShell LayerShell.encodeRiverLayerShellOutputV1Destroy
        )
      | output <- outputs
      , Just backdrop <- [riverOutputBackdrop output]
      , Just layerShell <- [riverOutputLayerShell output]
      ]
  forM_ [0 .. 3] $ \child ->
    failedTeardown ("seat child " <> show child) 8 4 $ \session -> do
      seats <- readRiverSeatBindings session
      pure
        [ (map fst (take child children), snd (children !! child))
        | seat <- seats
        , let children =
                [(objectId key, destroy session Xkb.riverXkbBindingV1Interface key Xkb.encodeRiverXkbBindingV1Destroy) | key <- map riverKeyBindingObject (riverSeatKeyBindings seat)]
                  <> [(objectId pointer, destroy session River.riverPointerBindingV1Interface pointer River.encodeRiverPointerBindingV1Destroy) | pointer <- map riverPointerBindingObject (riverSeatPointerBindings seat)]
                  <> [(objectId (riverSeatLayerShell seat), destroy session LayerShell.riverLayerShellSeatV1Interface (riverSeatLayerShell seat) LayerShell.encodeRiverLayerShellSeatV1Destroy)]
        ]
 where
  destroy :: RiverSession -> Interface interface -> Object interface -> RequestEncoder OwnedFd -> IO ()
  destroy session interface object request =
    expectRight =<< submitRequest (waylandConnection (riverWaylandSession session)) interface object request

-- | The chosen child is destroyed early; the listed objects are the ones whose destructors still precede it.
failedTeardown :: String -> Word16 -> Int -> (RiverSession -> IO [([ObjectId], IO ())]) -> Assertion
failedTeardown label newOpcode children choose =
  withRuntimePair $ \target peer -> do
    opened <- newEmptyMVar
    preceding <- newEmptyMVar
    mockDone <- runMock $ flip onException (closeTransport peer) $ do
      reader <- newFrameReader
      managerId <- bootWithBackdrop reader peer
      object <- requireObjectId 0xff000090
      sendFrames peer [encodedFrame managerId (Opcode newOpcode) (putNewId object)]
      -- The children, then the early destructor.
      replicateM_ (children + 1) (receiveFrame reader peer)
      sendFrames peer [encodedFrame object (Opcode 0) (pure ())]
      expected <- takeMVar preceding
      forM_ expected $ \sender -> receiveExpectedRequest reader peer sender (Opcode 0) (pure ())
      expectClosed peer
    let destroyEarly _ =
          readMVar opened >>= choose >>= \case
            [(expected, early)] -> putMVar preceding expected >> early
            _ -> assertFailure (label <> ": expected one child to destroy")
        handlers =
          boundHandlers
            (protocolHandlers (\_ -> pure ()))
              { handleRiverWindowCreated = destroyEarly
              , handleRiverOutputCreated = destroyEarly
              , handleRiverSeatCreated = destroyEarly
              }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    putMVar opened session
    expectRequestFailure label =<< runRiverSession session
    expectMockSuccess mockDone

{- | The position event's callback releases the @wl_output@ early, so the
runtime's own release fails when river removes the output.
-}
testFailedOutputRelease :: Assertion
testFailedOutputRelease =
  withRuntimePair $ \target peer -> do
    opened <- newEmptyMVar
    outputId <- requireObjectId 0xff000090
    mockDone <- runMock $ flip onException (closeTransport peer) $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , registryGlobalFrame registryId 56 "wl_output" 4
        , callbackDoneFrame callbackId 97
        ]
      (managerId, _, layerShellId) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 7) (putNewId outputId)]
      layerShellOutputId <- receiveLayerShellOutputRequest reader peer layerShellId outputId
      sendFrames peer [encodedFrame outputId (Opcode 1) (putUint 56)]
      wlOutputId <- receiveGlobalBind reader peer "wl_output" 56 "wl_output" 4
      sendFrames peer [encodedFrame outputId (Opcode 2) (putInt 0 >> putInt 0)]
      receiveExpectedRequest reader peer wlOutputId (Opcode 0) (pure ())
      sendFrames peer [encodedFrame outputId (Opcode 0) (pure ())]
      receiveExpectedRequest reader peer layerShellOutputId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer outputId (Opcode 0) (pure ())
      expectClosed peer
    let releaseEarly _ = \case
          River.RiverOutputV1Position _ _ -> do
            session <- readMVar opened
            outputs <- riverInventoryOutputs <$> readRiverInventory session
            forM_ (mapMaybe riverOutputWlOutput outputs) $ \wlOutput ->
              expectRight =<< submitRequest (waylandConnection (riverWaylandSession session)) Wayland.wlOutputInterface wlOutput Wayland.encodeWlOutputRelease
          _ -> pure ()
        handlers = (runtimeHandlers (\_ -> pure ())){riverProtocolHandlers = (protocolHandlers (\_ -> pure ())){handleRiverOutputEvent = releaseEarly}}
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    putMVar opened session
    expectRequestFailure "wl_output release" =<< runRiverSession session
    expectMockSuccess mockDone

expectRequestFailure :: String -> Either RiverRuntimeError RiverExit -> Assertion
expectRequestFailure label = \case
  Left (RiverRuntimeConnectionError (ConnectionRequestError _)) -> pure ()
  result -> assertFailure (label <> ": expected a request failure, got " <> show result)

testSeatBindingLifecycle :: Assertion
testSeatBindingLifecycle =
  withRuntimePair $ \target peer -> do
    seatCallbacks <- newIORef (0 :: Int)
    bindingPresses <- newIORef []
    disabledBindings <- newIORef []
    let terminalBinding =
          RiverKeyBinding
            { riverKeyBindingKeysym = 0xff0d
            , riverKeyBindingModifiers = River.RiverSeatV1ModifiersFlags 64
            , riverKeyBindingLayoutOverride = Just 0
            }
        closeBinding =
          RiverKeyBinding
            { riverKeyBindingKeysym = 0x71
            , riverKeyBindingModifiers = River.RiverSeatV1ModifiersFlags 64
            , riverKeyBindingLayoutOverride = Nothing
            }
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 98
        ]
      (managerId, xkbBindingsId, layerShellId) <- receiveRuntimeBinds reader peer
      seatId <- requireObjectId 0xff000007
      sendFrames peer [encodedFrame managerId (Opcode 8) (putNewId seatId)]
      layerShellSeatId <- receiveLayerShellSeatRequest reader peer layerShellId seatId
      terminalId <- receiveKeyBindingRequest reader peer xkbBindingsId seatId terminalBinding
      closeId <- receiveKeyBindingRequest reader peer xkbBindingsId seatId closeBinding
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveExpectedRequest reader peer terminalId (Opcode 1) (putUint 0)
      receiveExpectedRequest reader peer terminalId (Opcode 2) (pure ())
      receiveExpectedRequest reader peer closeId (Opcode 2) (pure ())
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames
        peer
        [ encodedFrame terminalId (Opcode 0) (pure ())
        , encodedFrame managerId (Opcode 2) (pure ())
        ]
      receiveExpectedRequest reader peer terminalId (Opcode 3) (pure ())
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames
        peer
        [ encodedFrame seatId (Opcode 0) (pure ())
        , encodedFrame managerId (Opcode 2) (pure ())
        ]
      receiveExpectedRequest reader peer terminalId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer closeId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer layerShellSeatId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer seatId (Opcode 0) (pure ())
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      closeTransport peer
    let handlers =
          RiverRuntimeHandlers
            { riverInputRules = []
            , riverExternalIngress = Nothing
            , riverProtocolHandlers =
                (protocolHandlers (\_ -> pure ()))
                  { handleRiverSeatCreated = \_ -> modifyIORef' seatCallbacks (+ 1)
                  , handleRiverSeatEvent =
                      \_ event -> case event of
                        River.RiverSeatV1Removed -> modifyIORef' seatCallbacks (+ 1)
                        _ -> pure ()
                  }
            , riverKeyBindings = [terminalBinding, closeBinding]
            , riverPointerBindings = []
            , handleRiverPointerBindingEvent = \_ _ _ -> pure ()
            , handleRiverKeyBindingEvent =
                \definition binding event -> case event of
                  Xkb.RiverXkbBindingV1Pressed -> do
                    modifyIORef' bindingPresses (<> [definition])
                    modifyIORef' disabledBindings (<> [binding])
                  _ -> pure ()
            , riverSequenceRecorder = Nothing
            , prepareRiverManagePlan = \_ -> do
                bindings <- readIORef disabledBindings
                modifyIORef' disabledBindings (const [])
                pure (mapM_ disableKeyBinding bindings >> pure KeepManaging)
            , prepareRiverRenderPlan = \_ -> pure (pure (RenderOutcome False))
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    assertEqual "seat binding lifecycle" (Right RiverEnded) =<< runRiverSession session
    expectMockSuccess mockDone
    assertEqual "seat creation and removal callbacks" 2 =<< readIORef seatCallbacks
    assertEqual "routed binding press" [terminalBinding] =<< readIORef bindingPresses
    assertEqual "removed seat bindings" [] =<< readRiverSeatBindings session

testPointerBindingLifecycle :: Assertion
testPointerBindingLifecycle =
  withRuntimePair $ \target peer -> do
    events <- newIORef []
    hovers <- newIORef []
    let moveBinding = RiverPointerBinding 0x110 (River.RiverSeatV1ModifiersFlags 64)
    windowId <- requireObjectId 0xff000005
    seatId <- requireObjectId 0xff000007
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 98
        ]
      (managerId, _, layerShellId) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 8) (putNewId seatId)]
      layerShellSeatId <- receiveLayerShellSeatRequest reader peer layerShellId seatId
      bindingId <- receivePointerBindingRequest reader peer seatId moveBinding
      sendFrames peer [encodedFrame managerId (Opcode 6) (putNewId windowId)]
      nodeId <- receiveNewIdRequest reader peer windowId (Opcode 2)
      let render = do
            sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
            receiveSequenceCompletion reader peer managerId (Opcode 4)
          manage frames = do
            sendFrames peer (frames ++ [encodedFrame managerId (Opcode 2) (pure ())])
            receiveSequenceCompletion reader peer managerId (Opcode 2)
            render
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveExpectedRequest reader peer bindingId (Opcode 1) (pure ())
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      render
      manage [encodedFrame seatId (Opcode 2) (putObject windowId), encodedFrame bindingId (Opcode 0) (pure ())]
      manage [encodedFrame seatId (Opcode 3) (pure ()), encodedFrame bindingId (Opcode 0) (pure ())]
      manage [encodedFrame bindingId (Opcode 1) (pure ())]
      sendFrames peer [encodedFrame seatId (Opcode 2) (putObject windowId), encodedFrame windowId (Opcode 0) (pure ())]
      receiveExpectedRequest reader peer nodeId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer windowId (Opcode 0) (pure ())
      manage [encodedFrame bindingId (Opcode 0) (pure ())]
      sendFrames peer [encodedFrame seatId (Opcode 0) (pure ()), encodedFrame managerId (Opcode 2) (pure ())]
      receiveExpectedRequest reader peer bindingId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer layerShellSeatId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer seatId (Opcode 0) (pure ())
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      closeTransport peer
    let handlers =
          (runtimeHandlers (\_ -> pure ()))
            { riverPointerBindings = [moveBinding]
            , handleRiverPointerBindingEvent = \definition seat event -> do
                assertEqual "pressed binding definition" moveBinding definition
                assertEqual "pressed binding seat" seatId (objectId seat)
                modifyIORef' events (<> [pressedOn event])
            , prepareRiverManagePlan = \snapshot -> do
                modifyIORef' hovers (<> [map (fmap objectId . riverSeatPointerWindow) (riverRuntimeSeatBindings snapshot)])
                pure (pure KeepManaging)
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    assertEqual "pointer binding lifecycle" (Right RiverEnded) =<< runRiverSession session
    expectMockSuccess mockDone
    assertEqual
      "a press carries the hovered window, a leave or close clears it, and a release carries none"
      [Just (Just windowId), Just Nothing, Nothing, Just Nothing]
      =<< readIORef events
    assertEqual "the seat's hovered window at each manage" [[Nothing], [Just windowId], [Nothing], [Nothing], [Nothing], []] =<< readIORef hovers
 where
  pressedOn = \case
    PointerPressed window -> Just (objectId <$> window)
    PointerReleased -> Nothing

testOutputLayerShellLifecycle :: Assertion
testOutputLayerShellLifecycle =
  withRuntimePair $ \target peer -> do
    plannedAreas <- newIORef []
    outputId <- requireObjectId 0xff000080
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 1
        ]
      (managerId, _, layerShellId) <- receiveRuntimeBinds reader peer
      sendFrames
        peer
        [ encodedFrame managerId (Opcode 7) (putNewId outputId)
        , encodedFrame outputId (Opcode 2) (putInt 0 >> putInt 0)
        , encodedFrame outputId (Opcode 3) (putInt 1920 >> putInt 1080)
        ]
      layerShellOutputId <- receiveLayerShellOutputRequest reader peer layerShellId outputId
      sendFrames
        peer
        [ encodedFrame layerShellOutputId (Opcode 0) (putInt 0 >> putInt 30 >> putInt 1920 >> putInt 1050)
        , encodedFrame managerId (Opcode 2) (pure ())
        ]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames
        peer
        [ encodedFrame layerShellOutputId (Opcode 0) (putInt 0 >> putInt 0 >> putInt 1920 >> putInt 1080)
        , encodedFrame managerId (Opcode 2) (pure ())
        ]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames
        peer
        [ encodedFrame outputId (Opcode 0) (pure ())
        , encodedFrame managerId (Opcode 2) (pure ())
        ]
      receiveExpectedRequest reader peer layerShellOutputId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer outputId (Opcode 0) (pure ())
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      closeTransport peer
    let handlers =
          (runtimeHandlers (\_ -> pure ()))
            { prepareRiverManagePlan = \snapshot -> do
                modifyIORef'
                  plannedAreas
                  (<> [map riverOutputUsableArea (riverInventoryOutputs (riverRuntimeInventory snapshot))])
                pure (pure KeepManaging)
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    assertEqual "layer-shell output lifecycle" (Right RiverEnded) =<< runRiverSession session
    expectMockSuccess mockDone
    firstArea <- expectRight (mkSize 1920 1050 >>= mkRect (Point 0 30))
    secondArea <- expectRight (mkSize 1920 1080 >>= mkRect (Point 0 0))
    assertEqual
      "usable area seen by each manage plan"
      [[Just firstArea], [Just secondArea], []]
      =<< readIORef plannedAreas

testInvalidUsableArea :: Assertion
testInvalidUsableArea =
  withRuntimePair $ \target peer -> do
    outputId <- requireObjectId 0xff000081
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 1
        ]
      (managerId, _, layerShellId) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 7) (putNewId outputId)]
      layerShellOutputId <- receiveLayerShellOutputRequest reader peer layerShellId outputId
      sendFrames peer [encodedFrame layerShellOutputId (Opcode 0) (putInt 0 >> putInt 0 >> putInt (-1) >> putInt 5)]
      expectNoBootstrapBind peer
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (runtimeHandlers (\_ -> pure ()))
    assertEqual
      "usable-area inventory error"
      (Left (RiverRuntimeInventoryError (RiverInventoryInvalidUsableArea outputId (NegativeSize (-1) 5))))
      =<< runRiverSession session
    expectMockSuccess mockDone

testSeatLayerShellLifecycle :: Assertion
testSeatLayerShellLifecycle =
  withRuntimePair $ \target peer -> do
    plannedFocus <- newIORef []
    seatId <- requireObjectId 0xff000090
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 1
        ]
      (managerId, _, layerShellId) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 8) (putNewId seatId)]
      layerShellSeatId <- receiveLayerShellSeatRequest reader peer layerShellId seatId
      let manageWith events = do
            sendFrames peer (events <> [encodedFrame managerId (Opcode 2) (pure ())])
            receiveSequenceCompletion reader peer managerId (Opcode 2)
            sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
            receiveSequenceCompletion reader peer managerId (Opcode 4)
      manageWith []
      manageWith [encodedFrame layerShellSeatId (Opcode 0) (pure ())]
      manageWith [encodedFrame layerShellSeatId (Opcode 1) (pure ())]
      manageWith [encodedFrame layerShellSeatId (Opcode 2) (pure ())]
      sendFrames
        peer
        [ encodedFrame seatId (Opcode 0) (pure ())
        , encodedFrame managerId (Opcode 2) (pure ())
        ]
      receiveExpectedRequest reader peer layerShellSeatId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer seatId (Opcode 0) (pure ())
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      closeTransport peer
    let handlers =
          (runtimeHandlers (\_ -> pure ()))
            { prepareRiverManagePlan = \snapshot -> do
                modifyIORef' plannedFocus (<> [map riverSeatLayerFocus (riverRuntimeSeatBindings snapshot)])
                pure (pure KeepManaging)
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    assertEqual "layer-shell seat lifecycle" (Right RiverEnded) =<< runRiverSession session
    expectMockSuccess mockDone
    assertEqual
      "keyboard owner seen by each manage plan"
      [ [RiverLayerFocusNone]
      , [RiverLayerFocusExclusive]
      , [RiverLayerFocusNonExclusive]
      , [RiverLayerFocusNone]
      , []
      ]
      =<< readIORef plannedFocus

testSequenceOrderError :: Assertion
testSequenceOrderError =
  withRuntimePair $ \target peer -> do
    recorder <- newRecorder 10
    managerEvents <- newIORef (0 :: Int)
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 92
        ]
      (managerId, _, _) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ()), encodedFrame managerId (Opcode 2) (pure ())]
    session <-
      expectRight
        =<< openRiverSessionAt
          target
          defaultObjectLimit
          ((runtimeHandlers (\_ -> modifyIORef' managerEvents (+ 1))){riverSequenceRecorder = Just recorder})
    expectMockSuccess mockDone
    assertEqual
      "sequence-order error"
      ( Left
          ( RiverRuntimeSequenceError
              ( InvalidRiverSequenceTransition
                  AwaitingRequiredRender
                  StartManageSequence
              )
          )
      )
      =<< runRiverSession session
    assertEqual "only the valid event is delivered" 1 =<< readIORef managerEvents
    recording <- readRecording recorder
    assertEqual "refused sequence counted as failure" (1, 1) (recordingSuccessful recording, recordingFailed recording)

{- | River keeps one sequence state across window managers, so a manager that
binds while its predecessor's render is pending gets render_start first.
-}
testRenderBeforeFirstManage :: Assertion
testRenderBeforeFirstManage =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ flip onException (closeTransport peer) $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 92
        ]
      (managerId, _, _) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      closeTransport peer
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (runtimeHandlers (const (pure ())))
    result <- runRiverSession session
    expectMockSuccess mockDone
    assertEqual "the early render and the first manage are answered" (Right RiverEnded) result

testManagerUnavailable :: Assertion
testManagerUnavailable =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 92
        ]
      (managerId, _, _) <- receiveRuntimeBinds reader peer
      sendFrames peer [encodedFrame managerId (Opcode 0) (pure ())]
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (runtimeHandlers (const (pure ())))
    expectMockSuccess mockDone
    assertEqual "unavailable ends the runtime" (Left RiverRuntimeWindowManagerUnavailable) =<< runRiverSession session

testMissingManager :: Assertion
testMissingManager =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 3 "wl_output" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 1
        ]
      expectNoBootstrapBind peer
    expectRuntimeLeft
      (RiverRuntimeBootstrapError RiverWindowManagerGlobalMissing)
      =<< openRiverSessionAt target defaultObjectLimit (runtimeHandlers (\_ -> pure ()))
    expectMockSuccess mockDone

testMissingXkb :: Assertion
testMissingXkb =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 1
        ]
      expectNoBootstrapBind peer
    expectRuntimeLeft
      (RiverRuntimeXkbBootstrapError RiverXkbBindingsGlobalMissing)
      =<< openRiverSessionAt target defaultObjectLimit (runtimeHandlers (\_ -> pure ()))
    expectMockSuccess mockDone

testMissingLayerShell :: Assertion
testMissingLayerShell =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , callbackDoneFrame callbackId 1
        ]
      expectNoBootstrapBind peer
    expectRuntimeLeft
      (RiverRuntimeLayerShellBootstrapError RiverLayerShellGlobalMissing)
      =<< openRiverSessionAt target defaultObjectLimit (runtimeHandlers (\_ -> pure ()))
    expectMockSuccess mockDone

-- | Version 1 is the lowest a registry can announce, so a lower one fails startup.
testZeroVersionLayerShell :: Assertion
testZeroVersionLayerShell =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 0
        , callbackDoneFrame callbackId 1
        ]
      expectNoBootstrapBind peer
    openRiverSessionAt target defaultObjectLimit (runtimeHandlers (\_ -> pure ())) >>= \case
      Left (RiverRuntimeStartupError _) -> pure ()
      Left other -> assertFailure ("expected a startup error, got: " <> show other)
      Right _ -> assertFailure "expected the version 0 global to fail startup"
    expectMockSuccess mockDone

testLayerShellBindFailure :: Assertion
testLayerShellBindFailure =
  withRuntimePair $ \target peer -> do
    limit <- expectRight (makeObjectLimit 5)
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 1
        ]
      _ <- receiveGlobalBind reader peer "manager" 7 "river_window_manager_v1" 4
      _ <- receiveGlobalBind reader peer "XKB" 8 "river_xkb_bindings_v1" 3
      expectNoBootstrapBind peer
    openRiverSessionAt target limit (runtimeHandlers (\_ -> pure ())) >>= \case
      Left (RiverRuntimeLayerShellBootstrapError (RiverLayerShellBindError _)) -> pure ()
      Left other -> assertFailure ("expected a layer-shell bind error, got: " <> show other)
      Right _ -> assertFailure "expected the layer-shell bind to fail"
    expectMockSuccess mockDone

testLiveRegistryFailure :: Assertion
testLiveRegistryFailure =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ do
      reader <- newFrameReader
      (registryId, callbackId) <- receiveStartupRequests reader peer
      sendFrames
        peer
        [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
        , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
        , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
        , callbackDoneFrame callbackId 2
        ]
      _ <- receiveRuntimeBinds reader peer
      sendFrames peer [registryGlobalFrame registryId 7 "river_window_manager_v1" 4]
    session <-
      expectRight
        =<< openRiverSessionAt
          target
          defaultObjectLimit
          (runtimeHandlers (\_ -> pure ()))
    expectMockSuccess mockDone
    let expectedRegistryError =
          DuplicateGlobalName
            (globalNameFromWord 7)
            "river_window_manager_v1"
            "river_window_manager_v1"
    assertEqual
      "live registry error"
      (Left (RiverRuntimeRegistryError expectedRegistryError))
      =<< runRiverSession session

runtimeHandlers ::
  (River.RiverWindowManagerV1Event OwnedFd -> IO ()) ->
  RiverRuntimeHandlers
runtimeHandlers managerHandler =
  RiverRuntimeHandlers
    { riverInputRules = []
    , riverExternalIngress = Nothing
    , riverProtocolHandlers = protocolHandlers managerHandler
    , riverKeyBindings = []
    , riverPointerBindings = []
    , handleRiverPointerBindingEvent = \_ _ _ -> pure ()
    , handleRiverKeyBindingEvent = \_ _ _ -> pure ()
    , riverSequenceRecorder = Nothing
    , prepareRiverManagePlan = \_ -> pure (pure KeepManaging)
    , prepareRiverRenderPlan = \_ -> pure (pure (RenderOutcome False))
    }

protocolHandlers ::
  (River.RiverWindowManagerV1Event OwnedFd -> IO ()) ->
  RiverWindowManagerHandlers
protocolHandlers managerHandler =
  RiverWindowManagerHandlers
    { handleRiverWindowManagerEvent = \_ event -> managerHandler event
    , handleRiverWindowCreated = \_ -> pure ()
    , handleRiverWindowEvent = \_ _ -> pure ()
    , handleRiverOutputCreated = \_ -> pure ()
    , handleRiverOutputEvent = \_ _ -> pure ()
    , handleRiverSeatCreated = \_ -> pure ()
    , handleRiverSeatEvent = \_ _ -> pure ()
    }

expectRuntimeLeft :: RiverRuntimeError -> Either RiverRuntimeError session -> Assertion
expectRuntimeLeft expected result = case result of
  Left actual -> assertEqual "runtime error" expected actual
  Right _ -> assertFailure "expected runtime error"

-- | Bind the runtime's globals and return the manager's object ID.
bootManager :: FrameReader -> Transport -> IO ObjectId
bootManager = bootManagerAt 4

bootManagerAt :: Word32 -> FrameReader -> Transport -> IO ObjectId
bootManagerAt version reader peer = do
  (registryId, callbackId) <- receiveStartupRequests reader peer
  sendFrames
    peer
    [ registryGlobalFrame registryId 7 "river_window_manager_v1" version
    , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
    , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
    , callbackDoneFrame callbackId 93
    ]
  (managerId, _, _) <- receiveRuntimeBindsAtManagerVersion reader peer version
  pure managerId

expectClosed :: Transport -> Assertion
expectClosed peer =
  receiveChunk peer 8 >>= \case
    Right Nothing -> pure ()
    other -> assertFailure ("expected the runtime to close the connection, got " <> show (fmap (fmap receivedBytes) other))

{- | River may send more sequences before it processes stop. They are answered
as usual, and a second stop request from the plan is not sent.
-}
testStopLifecycle :: Assertion
testStopLifecycle =
  withRuntimePair $ \target peer -> do
    queue <- External.newExternalIngress
    mockDone <- runMock $ flip onException (closeTransport peer) $ do
      reader <- newFrameReader
      managerId <- bootManager reader peer
      receiveSequenceCompletion reader peer managerId (Opcode 3)
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      let untilOpcode expected = do
            frame <- receiveFrame reader peer
            assertEqual "manager sender" managerId (rawFrameSender frame)
            if rawFrameOpcode frame == Opcode 3
              then untilOpcode expected
              else assertEqual "manager request before stop" expected (rawFrameOpcode frame)
      untilOpcode (Opcode 2)
      untilOpcode (Opcode 0)
      External.submitExternal queue () >>= assertEqual "stop closes admission" External.IngressClosed
      External.signalExternal queue
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      sendFrames peer [encodedFrame managerId (Opcode 1) (pure ())]
      receiveExpectedRequest reader peer managerId (Opcode 1) (pure ())
      External.signalExternal queue
      expectClosed peer
    let handlers =
          (runtimeHandlers (const (pure ())))
            { riverExternalIngress = Just (External.ingressHandle queue)
            , prepareRiverRenderPlan = \_ -> pure (pure (RenderOutcome True))
            , prepareRiverManagePlan = \_ -> do
                External.signalExternal queue
                _ <- External.drainExternal queue
                pure (pure StopManaging)
            }
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
    External.submitExternal queue () >>= assertEqual "initial input" External.Accepted
    result <- runRiverSession session
    expectMockSuccess mockDone
    assertEqual "a requested finish ends the session as stopped" (Right RiverStopped) result

testUnrequestedFinished :: Assertion
testUnrequestedFinished =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ flip onException (closeTransport peer) $ do
      reader <- newFrameReader
      managerId <- bootManager reader peer
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 1) (pure ())]
      receiveExpectedRequest reader peer managerId (Opcode 1) (pure ())
      expectClosed peer
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (runtimeHandlers (const (pure ())))
    result <- runRiverSession session
    expectMockSuccess mockDone
    assertEqual "an unrequested finish ends the session" (Right RiverEnded) result

testEndSession :: Assertion
testEndSession =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ flip onException (closeTransport peer) $ do
      reader <- newFrameReader
      managerId <- bootManager reader peer
      sendFrames peer [encodedFrame managerId (Opcode 2) (pure ())]
      receiveSequenceCompletion reader peer managerId (Opcode 2)
      sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
      receiveExpectedRequest reader peer managerId (Opcode 6) (pure ())
      receiveSequenceCompletion reader peer managerId (Opcode 4)
      closeTransport peer
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit endingHandlers
    result <- runRiverSession session
    expectMockSuccess mockDone
    assertEqual "river ends the session by closing the connection" (Right RiverEnded) result

testEndSessionUnsupported :: Assertion
testEndSessionUnsupported =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ flip onException (closeTransport peer) $ do
      reader <- newFrameReader
      managerId <- bootManagerAt 3 reader peer
      forM_ [(2, 2), (3, 4), (2, 2)] $ \(start, finish) -> do
        sendFrames peer [encodedFrame managerId (Opcode start) (pure ())]
        receiveSequenceCompletion reader peer managerId (Opcode finish)
      closeTransport peer
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit endingHandlers
    result <- runRiverSession session
    expectMockSuccess mockDone
    assertEqual "the session runs until river closes it" (Right RiverEnded) result

endingHandlers :: RiverRuntimeHandlers
endingHandlers = (runtimeHandlers (const (pure ()))){prepareRiverManagePlan = \_ -> pure (pure EndSession)}

testExternalBatches :: Assertion
testExternalBatches = withRuntimePair $ \target peer -> do
  queue <- External.newExternalIngress
  applied <- newIORef []
  mapM (External.submitExternal queue) [1 .. 65 :: Int] >>= assertEqual "admitted burst" (replicate 65 External.Accepted)
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registryId, callbackId) <- receiveStartupRequests reader peer
    sendFrames
      peer
      [ registryGlobalFrame registryId 7 "river_window_manager_v1" 4
      , registryGlobalFrame registryId 8 "river_xkb_bindings_v1" 3
      , registryGlobalFrame registryId 9 "river_layer_shell_v1" 1
      , callbackDoneFrame callbackId 91
      ]
    (manager, _, _) <- receiveRuntimeBinds reader peer
    receiveSequenceCompletion reader peer manager (Opcode 3)
    mapM_
      ( \index -> do
          sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
          if index < 3
            then do
              first <- receiveFrame reader peer
              second <- receiveFrame reader peer
              assertEqual "manage completion and re-wake senders" [manager, manager] [rawFrameSender first, rawFrameSender second]
              assertEqual "manage completion and re-wake payloads" [BS.empty, BS.empty] [rawFramePayload first, rawFramePayload second]
              assertEqual "manage_finish and manage_dirty in either order" [Opcode 2, Opcode 3] (sort [rawFrameOpcode first, rawFrameOpcode second])
            else receiveSequenceCompletion reader peer manager (Opcode 2)
          sendFrames peer [encodedFrame manager (Opcode 3) (pure ())]
          receiveSequenceCompletion reader peer manager (Opcode 4)
      )
      [1 .. 3 :: Int]
    closeTransport peer
  let handlers =
        (runtimeHandlers (\_ -> pure ()))
          { riverInputRules = []
          , riverExternalIngress = Just (External.ingressHandle queue)
          , prepareRiverManagePlan = \_ -> do
              batch <- External.drainExternal queue
              modifyIORef' applied (<> batch)
              pure (pure KeepManaging)
          }
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
  runRiverSession session >>= assertEqual "EOF" (Right RiverEnded)
  expectMockSuccess mockDone
  readIORef applied >>= assertEqual "all batches applied once in FIFO order" [1 .. 65]
  External.submitExternal queue 66 >>= assertEqual "EOF closed producer" External.IngressClosed

testInput :: Word32 -> Assertion
testInput version = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  mockDone <- runMock $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames
      peer
      [ registryGlobalFrame registry 7 "river_window_manager_v1" 4
      , registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3
      , registryGlobalFrame registry 9 "river_layer_shell_v1" 1
      , registryGlobalFrame registry 10 "river_input_manager_v1" version
      , callbackDoneFrame callback 1
      ]
    input <- receiveGlobalBind reader peer "input first" 10 "river_input_manager_v1" version
    (manager, _, _) <- receiveRuntimeBinds reader peer
    wakeCount <- recordInputWakes reader manager
    device <- requireObjectId 0xff000001
    sendFrames peer [encodedFrame input (Opcode 1) (putNewId device)]
    barrier <-
      if version == 1
        then do
          frame <- receiveFrame reader peer
          assertEqual "discovery sync" (Opcode 0) (rawFrameOpcode frame)
          Just <$> decodeNewId frame
        else pure Nothing
    sendFrames
      peer
      [ encodedFrame device (Opcode 1) (putUint 0)
      , encodedFrame device (Opcode 2) (putString "fixture")
      , encodedFrame manager (Opcode 2) (pure ())
      ]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    case barrier of
      Just cb -> sendFrames peer [callbackDoneFrame cb 2]
      Nothing -> sendFrames peer [encodedFrame device (Opcode 3) (pure ())]
    receiveExpectedRequest reader peer device (Opcode 2) (putInt 37 >> putInt 410)
    sendFrames peer [encodedFrame device (Opcode 0) (pure ())]
    receiveExpectedRequest reader peer device (Opcode 0) (pure ())
    pointer <- requireObjectId 0xff000002
    sendFrames peer [encodedFrame input (Opcode 1) (putNewId pointer)]
    pointerBarrier <- if version == 1 then Just <$> (receiveFrame reader peer >>= decodeNewId) else pure Nothing
    sendFrames peer [encodedFrame pointer (Opcode 1) (putUint 1), encodedFrame pointer (Opcode 2) (putString "pointer")]
    case pointerBarrier of
      Just cb -> sendFrames peer [callbackDoneFrame cb 3]
      Nothing -> sendFrames peer [encodedFrame pointer (Opcode 3) (pure ())]
    receiveExpectedRequest reader peer pointer (Opcode 3) (putFixed (fixedFromRaw 384))
    receiveExpectedRequest reader peer pointer (Opcode 4) (putUint 0)
    receiveExpectedRequest reader peer pointer (Opcode 5) (putInt (-10) >> putInt 20 >> putInt 100 >> putInt 200)
    sendFrames peer [encodedFrame pointer (Opcode 0) (pure ())]
    receiveExpectedRequest reader peer pointer (Opcode 0) (pure ())
    awaitInputWake reader peer
    wakeCount >>= \count -> assertBool "input changes request owner publication" (count > 0)
    closeTransport peer
  let handlers = (runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing [RepeatInfo 37 410, ScrollFactor 1.5, MapOutput Nothing, MapRectangle (Just (InputRectangle (-10) 20 100 200))]]}
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit handlers
  assertEqual "runtime clean EOF" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone
  readRiverInputSnapshot session >>= \case
    InputUnavailable _ -> assertFailure "input manager unexpectedly unavailable"
    InputAvailable inventory -> assertEqual "removed generations released" [] (map InputState.inputLifecycle (Map.elems (InputState.inputDevices inventory)))

testInputCohort :: Assertion
testInputCohort = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  mockDone <- runMock $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" 1, callbackDoneFrame callback 1]
    input <- receiveGlobalBind reader peer "input" 10 "river_input_manager_v1" 1
    (manager, _, _) <- receiveRuntimeBinds reader peer
    wakeCount <- recordInputWakes reader manager
    a <- requireObjectId 0xff000001
    b <- requireObjectId 0xff000002
    let announce device = sendFrames peer [encodedFrame input (Opcode 1) (putNewId device), encodedFrame device (Opcode 1) (putUint 0), encodedFrame device (Opcode 2) (putString "fixture")]
    announce a
    callbackA <- receiveFrame reader peer >>= decodeNewId
    announce b
    callbackB <- receiveFrame reader peer >>= decodeNewId
    sendFrames peer [encodedFrame a (Opcode 0) (pure ())]
    receiveExpectedRequest reader peer a (Opcode 0) (pure ())
    sendFrames peer [callbackDoneFrame callbackA 2, encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    sendFrames peer [callbackDoneFrame callbackB 3]
    receiveExpectedRequest reader peer b (Opcode 2) (putInt 37 >> putInt 410)
    awaitInputWake reader peer
    wakeCount >>= \count -> assertBool "input changes request owner publication" (count > 0)
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing [RepeatInfo 37 410]]})
  assertEqual "cohort EOF" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone

testInputUnavailable :: Assertion
testInputUnavailable = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  let rules = [InputRule patternValue Nothing [RepeatInfo 37 410]]
  mockDone <- runMock $ do
    reader <- newFrameReader
    (manager, _, _) <- handshake reader peer
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = rules})
  assertEqual "WM usable without input manager" (Right RiverEnded) =<< runRiverSession session
  assertEqual "requested policy unavailable" (InputUnavailable rules) =<< readRiverInputSnapshot session
  expectMockSuccess mockDone

testLibinput :: Bool -> Word32 -> Int -> Assertion
testLibinput finishManager version offset = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  let settings = [SendEvents EventsDisabled, Tap True, TapButtonMap LeftMiddleRight, Drag True, DragLock DragLockSticky, ThreeFingerDrag FourFingerDragEnabled, CalibrationMatrix [1, 0, 0, 0, 1, 0], Acceleration (AccelerationProfile AccelAdaptive), AccelSpeed 0.25, NaturalScroll True, LeftHanded True, ClickMethod ClickFinger, ClickfingerButtonMap LeftMiddleRight, MiddleEmulation True, ScrollMethod ScrollOnButton, ScrollButton 274, ScrollButtonLock True, DisableWhileTyping True, DisableWhileTrackpoint True, Rotation 90]
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" version, registryGlobalFrame registry 11 "river_libinput_config_v1" version, callbackDoneFrame callback 1]
    input <- receiveGlobalBind reader peer "generic first" 10 "river_input_manager_v1" version
    libinput <- receiveGlobalBind reader peer "libinput second" 11 "river_libinput_config_v1" version
    (manager, _, _) <- receiveRuntimeBinds reader peer
    wakeCount <- recordInputWakes reader manager
    generic <- requireObjectId 0xff000001
    device <- requireObjectId 0xff000002
    sendFrames peer [encodedFrame input (Opcode 1) (putNewId generic), encodedFrame generic (Opcode 1) (putUint 1), encodedFrame generic (Opcode 2) (putString "synthetic libinput peer"), encodedFrame libinput (Opcode 1) (putNewId device), encodedFrame device (Opcode 1) (putObject generic)]
    sendFrames peer [encodedFrame device (Opcode 2) (putUint 3)]
    sendFrames peer [encodedFrame device (Opcode 5) (putInt 3)]
    sendFrames peer [encodedFrame device (Opcode 14) (putInt 4)]
    sendFrames peer [encodedFrame device (Opcode 17) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 20) (putUint 7)]
    sendFrames peer [encodedFrame device (Opcode 25) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 28) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 31) (putUint 3)]
    sendFrames peer [encodedFrame device (Opcode 36) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 39) (putUint 7)]
    sendFrames peer [encodedFrame device (Opcode 46) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 49) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 52) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 6) (putUint 1)]
    absence <- receiveFrame reader peer >>= decodeNewId
    genericBarrier <- if version == 1 then Just <$> (receiveFrame reader peer >>= decodeNewId) else pure Nothing
    libBarrier <- if version == 1 then Just <$> (receiveFrame reader peer >>= decodeNewId) else pure Nothing
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    sendFrames peer [encodedFrame manager (Opcode 3) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 4)
    sendFrames peer [callbackDoneFrame absence 2]
    case genericBarrier of
      Just cb -> sendFrames peer [callbackDoneFrame cb 3]
      Nothing -> sendFrames peer [encodedFrame generic (Opcode 3) (pure ())]
    case libBarrier of
      Just cb -> sendFrames peer [callbackDoneFrame cb 4]
      Nothing -> sendFrames peer [encodedFrame device (Opcode 55) (pure ())]
    result0 <- receiveLibinputRequest reader peer device (Opcode 1) (putUint 1)
    sendFrames peer [encodedFrame result0 (Opcode (fromIntegral ((0 + offset) `mod` 3))) (pure ())]
    result1 <- receiveLibinputRequest reader peer device (Opcode 2) (putUint 1)
    sendFrames peer [encodedFrame result1 (Opcode (fromIntegral ((1 + offset) `mod` 3))) (pure ())]
    result2 <- receiveLibinputRequest reader peer device (Opcode 3) (putUint 1)
    sendFrames peer [encodedFrame result2 (Opcode (fromIntegral ((2 + offset) `mod` 3))) (pure ())]
    result3 <- receiveLibinputRequest reader peer device (Opcode 4) (putUint 1)
    sendFrames peer [encodedFrame result3 (Opcode (fromIntegral ((3 + offset) `mod` 3))) (pure ())]
    result4 <- receiveLibinputRequest reader peer device (Opcode 5) (putUint 2)
    sendFrames peer [encodedFrame result4 (Opcode (fromIntegral ((4 + offset) `mod` 3))) (pure ())]
    result5 <- receiveLibinputRequest reader peer device (Opcode 6) (putUint 2)
    sendFrames peer [encodedFrame result5 (Opcode (fromIntegral ((5 + offset) `mod` 3))) (pure ())]
    result6 <- receiveLibinputRequest reader peer device (Opcode 7) (putArray (encodeFloats [1, 0, 0, 0, 1, 0]))
    sendFrames peer [encodedFrame result6 (Opcode (fromIntegral ((6 + offset) `mod` 3))) (pure ())]
    result7 <- receiveLibinputRequest reader peer device (Opcode 8) (putUint 2)
    sendFrames peer [encodedFrame result7 (Opcode (fromIntegral ((7 + offset) `mod` 3))) (pure ())]
    result8 <- receiveLibinputRequest reader peer device (Opcode 9) (putArray (encodeDoubles [0.25]))
    sendFrames peer [encodedFrame result8 (Opcode (fromIntegral ((8 + offset) `mod` 3))) (pure ())]
    result9 <- receiveLibinputRequest reader peer device (Opcode 11) (putUint 1)
    sendFrames peer [encodedFrame result9 (Opcode (fromIntegral ((9 + offset) `mod` 3))) (pure ())]
    result10 <- receiveLibinputRequest reader peer device (Opcode 12) (putUint 1)
    sendFrames peer [encodedFrame result10 (Opcode (fromIntegral ((10 + offset) `mod` 3))) (pure ())]
    result11 <- receiveLibinputRequest reader peer device (Opcode 13) (putUint 2)
    sendFrames peer [encodedFrame result11 (Opcode (fromIntegral ((11 + offset) `mod` 3))) (pure ())]
    result12 <- receiveLibinputRequest reader peer device (Opcode 14) (putUint 1)
    sendFrames peer [encodedFrame result12 (Opcode (fromIntegral ((12 + offset) `mod` 3))) (pure ())]
    result13 <- receiveLibinputRequest reader peer device (Opcode 15) (putUint 1)
    sendFrames peer [encodedFrame result13 (Opcode (fromIntegral ((13 + offset) `mod` 3))) (pure ())]
    result14 <- receiveLibinputRequest reader peer device (Opcode 16) (putUint 4)
    sendFrames peer [encodedFrame result14 (Opcode (fromIntegral ((14 + offset) `mod` 3))) (pure ())]
    result15 <- receiveLibinputRequest reader peer device (Opcode 17) (putUint 274)
    sendFrames peer [encodedFrame result15 (Opcode (fromIntegral ((15 + offset) `mod` 3))) (pure ())]
    result16 <- receiveLibinputRequest reader peer device (Opcode 18) (putUint 1)
    sendFrames peer [encodedFrame result16 (Opcode (fromIntegral ((16 + offset) `mod` 3))) (pure ())]
    result17 <- receiveLibinputRequest reader peer device (Opcode 19) (putUint 1)
    sendFrames peer [encodedFrame result17 (Opcode (fromIntegral ((17 + offset) `mod` 3))) (pure ())]
    result18 <- receiveLibinputRequest reader peer device (Opcode 20) (putUint 1)
    sendFrames peer [encodedFrame result18 (Opcode (fromIntegral ((18 + offset) `mod` 3))) (pure ())]
    result19 <- receiveLibinputRequest reader peer device (Opcode 21) (putUint 90)
    sendFrames peer [encodedFrame result19 (Opcode (fromIntegral ((19 + offset) `mod` 3))) (pure ())]

    sendFrames peer [encodedFrame device (Opcode 7) (putUint 0)]
    if version == 2 then sendFrames peer [encodedFrame device (Opcode 55) (pure ())] else pure ()
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    if finishManager
      then do
        sendFrames peer [encodedFrame manager (Opcode 3) (pure ())]
        receiveSequenceCompletion reader peer manager (Opcode 4)
        sendFrames peer [encodedFrame libinput (Opcode 0) (pure ())]
        receiveExpectedRequest reader peer device (Opcode 0) (pure ())
        receiveExpectedRequest reader peer libinput (Opcode 1) (pure ())
        sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
        receiveSequenceCompletion reader peer manager (Opcode 2)
      else pure ()
    awaitInputWake reader peer
    wakeCount >>= \count -> assertBool "input changes request owner publication" (count > 0)
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing settings]})
  assertEqual "clean synthetic peer EOF" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone
  readRiverInputSnapshot session >>= \case
    InputUnavailable _ -> assertFailure "missing inventory"
    InputAvailable inventory -> case Map.elems (InputState.inputDevices inventory) of
      [device]
        | finishManager -> do
            assertEqual "finished libinput facet is unavailable" FacetUnavailable (facetLifecycle (InputState.inputLibinput device))
            assertEqual "finished libinput current is unknown" Nothing (Map.lookup TapKey (InputState.inputCurrent device))
            assertEqual "finished libinput defaults are unknown" Nothing (Map.lookup TapKey (InputState.inputDefaults device))
            assertBool "finished settings report unavailable" (all ((== InputState.SettingUnavailable) . InputState.settingOutcome) (Map.elems (InputState.inputResults device)))
        | otherwise -> do
            assertEqual "all result acknowledgements retained" [case (index + offset) `mod` 3 of { 0 -> InputState.SettingApplied; 1 -> InputState.SettingUnsupported; _ -> InputState.SettingRejectedInvalid } | index <- [0 .. 19]] (map InputState.settingOutcome (Map.elems (InputState.inputResults device)))
            assertEqual "feedback separate from desired" (Just (Tap False)) (Map.lookup TapKey (InputState.inputCurrent device))
            assertEqual "defaults separate from current" (Just (Tap True)) (Map.lookup TapKey (InputState.inputDefaults device))
      _ -> assertFailure "unexpected canonical devices"

receiveLibinputRequest :: FrameReader -> Transport -> ObjectId -> Opcode -> SekiArguments.ArgumentEncoder () () -> IO ObjectId
receiveLibinputRequest reader peer sender opcode arguments = do
  frame <- receiveFrame reader peer
  assertEqual "libinput setter sender" sender (rawFrameSender frame)
  assertEqual "libinput setter opcode" opcode (rawFrameOpcode frame)
  assertEqual "result id present" True (BS.length (rawFramePayload frame) >= 4)
  identifier <- requireObjectId (Get.runGet Get.getWord32host (Lazy.fromStrict (BS.take 4 (rawFramePayload frame))))
  payload <- encodedPayload (putNewId identifier >> arguments)
  assertEqual "exact libinput setter bytes" payload (rawFramePayload frame)
  pure identifier

testCustomLibinput :: Word32 -> Word32 -> Assertion
testCustomLibinput version outcome = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  let settings = [Acceleration (AccelerationCurves [AccelCurve CurveMotion 0.5 [0, 1, 2]])]
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" version, registryGlobalFrame registry 11 "river_libinput_config_v1" version, callbackDoneFrame callback 1]
    input <- receiveGlobalBind reader peer "generic first" 10 "river_input_manager_v1" version
    libinput <- receiveGlobalBind reader peer "libinput second" 11 "river_libinput_config_v1" version
    (manager, _, _) <- receiveRuntimeBinds reader peer
    wakeCount <- recordInputWakes reader manager
    generic <- requireObjectId 0xff000001
    device <- requireObjectId 0xff000002
    sendFrames peer [encodedFrame input (Opcode 1) (putNewId generic), encodedFrame generic (Opcode 1) (putUint 1), encodedFrame generic (Opcode 2) (putString "synthetic libinput peer"), encodedFrame libinput (Opcode 1) (putNewId device), encodedFrame device (Opcode 1) (putObject generic)]
    sendFrames peer [encodedFrame device (Opcode 2) (putUint 3)]
    sendFrames peer [encodedFrame device (Opcode 5) (putInt 3)]
    sendFrames peer [encodedFrame device (Opcode 14) (putInt 4)]
    sendFrames peer [encodedFrame device (Opcode 17) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 20) (putUint 7)]
    sendFrames peer [encodedFrame device (Opcode 25) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 28) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 31) (putUint 3)]
    sendFrames peer [encodedFrame device (Opcode 36) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 39) (putUint 7)]
    sendFrames peer [encodedFrame device (Opcode 46) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 49) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 52) (putInt 1)]
    sendFrames peer [encodedFrame device (Opcode 6) (putUint 1)]
    absence <- receiveFrame reader peer >>= decodeNewId
    genericBarrier <- if version == 1 then Just <$> (receiveFrame reader peer >>= decodeNewId) else pure Nothing
    libBarrier <- if version == 1 then Just <$> (receiveFrame reader peer >>= decodeNewId) else pure Nothing
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    sendFrames peer [encodedFrame manager (Opcode 3) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 4)
    sendFrames peer [callbackDoneFrame absence 2]
    case genericBarrier of
      Just cb -> sendFrames peer [callbackDoneFrame cb 3]
      Nothing -> sendFrames peer [encodedFrame generic (Opcode 3) (pure ())]
    case libBarrier of
      Just cb -> sendFrames peer [callbackDoneFrame cb 4]
      Nothing -> sendFrames peer [encodedFrame device (Opcode 55) (pure ())]
    config <- receiveLibinputRequest reader peer libinput (Opcode 2) (putUint 4)
    pointResult <- receiveLibinputRequest reader peer config (Opcode 1) (putUint 1 >> putArray (encodeDoubles [0.5]) >> putArray (encodeDoubles [0, 1, 2]))
    if outcome >= 3
      then do
        if outcome == 3 then sendFrames peer [encodedFrame generic (Opcode 0) (pure ())] else sendFrames peer [encodedFrame libinput (Opcode 0) (pure ())]
        receiveExpectedRequest reader peer device (Opcode 0) (pure ())
        if outcome == 3 then receiveExpectedRequest reader peer generic (Opcode 0) (pure ()) else receiveExpectedRequest reader peer libinput (Opcode 1) (pure ())
        sendFrames peer [encodedFrame pointResult (Opcode 0) (pure ())]
        receiveExpectedRequest reader peer config (Opcode 0) (pure ())
      else do
        sendFrames peer [encodedFrame pointResult (Opcode (fromIntegral outcome)) (pure ())]
        if outcome == 0
          then do
            applied <- receiveLibinputRequest reader peer device (Opcode 10) (putObject config)
            receiveExpectedRequest reader peer config (Opcode 0) (pure ())
            sendFrames peer [encodedFrame applied (Opcode 0) (pure ())]
          else receiveExpectedRequest reader peer config (Opcode 0) (pure ())
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    awaitInputWake reader peer
    wakeCount >>= \count -> assertBool "input changes request owner publication" (count > 0)
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing settings]})
  assertEqual "custom peer clean EOF" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone
  readRiverInputSnapshot session >>= \case
    InputUnavailable _ -> assertFailure "missing custom inventory"
    InputAvailable inventory ->
      if outcome == 3
        then assertEqual "removed generation released before late result" [] (Map.elems (InputState.inputDevices inventory))
        else assertEqual "only final acknowledgement applies custom configuration" [case outcome of { 0 -> InputState.SettingApplied; 1 -> InputState.SettingUnsupported; 4 -> InputState.SettingUnavailable; _ -> InputState.SettingRejectedInvalid }] [InputState.settingOutcome result | device <- Map.elems (InputState.inputDevices inventory), result <- Map.elems (InputState.inputResults device)]

-- | The device never reports tap support and reports a scroll method bit that seki does not know.
testUnknownLibinputSupport :: Assertion
testUnknownLibinputSupport = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (manager, device) <- announceLibinputDevice reader peer (Opcode 39) (putUint 15)
    tapResult <- receiveLibinputRequest reader peer device (Opcode 2) (putUint 1)
    scrollResult <- receiveLibinputRequest reader peer device (Opcode 16) (putUint 4)
    sendFrames peer [encodedFrame tapResult (Opcode 1) (pure ()), encodedFrame scrollResult (Opcode 0) (pure ()), encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing [Tap True, ScrollMethod ScrollOnButton]]})
  assertEqual "clean EOF" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone
  settingOutcomes session >>= assertEqual "river's results settle both settings" [(TapKey, InputState.SettingUnsupported), (ScrollMethodKey, InputState.SettingApplied)]

testCurveAllocationFailure :: Assertion
testCurveAllocationFailure = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  -- The device and its sync callback fill the table, so the curve config is one object too many.
  limit <- expectRight (makeObjectLimit 11)
  mockDone <- runMock $ do
    reader <- newFrameReader
    announceLibinputDevice reader peer (Opcode 20) (putUint 7)
  let settings = [Acceleration (AccelerationCurves [AccelCurve CurveMotion 0.5 [0, 1, 2]])]
  session <- expectRight =<< openRiverSessionAt target limit ((runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing settings]})
  assertEqual "the failed request ends the session" (Left (RiverRuntimeConnectionError (ConnectionRequestError (RequestObjectError (ObjectLimitExceeded 11))))) =<< runRiverSession session
  _ <- expectMockSuccess mockDone
  settingOutcomes session >>= assertEqual "the setting does not stay pending" [(AccelerationKey, InputState.SettingUnavailable)]

-- | Bring up one ready pointer that reports a single libinput support event.
announceLibinputDevice :: FrameReader -> Transport -> Opcode -> SekiArguments.ArgumentEncoder () () -> IO (ObjectId, ObjectId)
announceLibinputDevice reader peer supportEvent support = do
  (registry, callback) <- receiveStartupRequests reader peer
  sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" 2, registryGlobalFrame registry 11 "river_libinput_config_v1" 2, callbackDoneFrame callback 1]
  input <- receiveGlobalBind reader peer "generic first" 10 "river_input_manager_v1" 2
  libinput <- receiveGlobalBind reader peer "libinput second" 11 "river_libinput_config_v1" 2
  (manager, _, _) <- receiveRuntimeBinds reader peer
  _ <- recordInputWakes reader manager
  generic <- requireObjectId 0xff000001
  device <- requireObjectId 0xff000002
  sendFrames peer [encodedFrame input (Opcode 1) (putNewId generic), encodedFrame generic (Opcode 1) (putUint 1), encodedFrame generic (Opcode 2) (putString "touchpad"), encodedFrame generic (Opcode 3) (pure ()), encodedFrame libinput (Opcode 1) (putNewId device), encodedFrame device (Opcode 1) (putObject generic), encodedFrame device supportEvent support]
  absence <- receiveFrame reader peer >>= decodeNewId
  sendFrames peer [callbackDoneFrame absence 2, encodedFrame device (Opcode 55) (pure ())]
  pure (manager, device)

settingOutcomes :: RiverSession -> IO [(SettingKey, InputState.SettingOutcome)]
settingOutcomes session =
  readRiverInputSnapshot session >>= \case
    InputUnavailable _ -> assertFailure "missing inventory"
    InputAvailable inventory -> pure [(key, InputState.settingOutcome result) | device <- Map.elems (InputState.inputDevices inventory), (key, result) <- Map.toList (InputState.inputResults device)]

testXkbConfig :: Word32 -> Assertion
testXkbConfig version = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    let genericVersion = min version 2
    sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" genericVersion, registryGlobalFrame registry 11 "river_xkb_config_v1" version, callbackDoneFrame callback 1]
    input <- receiveGlobalBind reader peer "generic first" 10 "river_input_manager_v1" genericVersion
    xkb <- receiveGlobalBind reader peer "XKB config follows generic" 11 "river_xkb_config_v1" version
    (manager, _, _) <- receiveRuntimeBinds reader peer
    wakeCount <- recordInputWakes reader manager
    generic <- requireObjectId 0xff000001
    keyboard <- requireObjectId 0xff000002
    sendFrames peer [encodedFrame input (Opcode 1) (putNewId generic), encodedFrame generic (Opcode 1) (putUint 1), encodedFrame generic (Opcode 2) (putString "synthetic XKB peer"), encodedFrame xkb (Opcode 1) (putNewId keyboard), encodedFrame keyboard (Opcode 1) (putObject generic), encodedFrame keyboard (Opcode 2) (putUint 0 >> putString "English"), encodedFrame keyboard (Opcode 4) (pure ()), encodedFrame keyboard (Opcode 6) (pure ())]
    absence <- receiveFrame reader peer >>= decodeNewId
    genericBarrier <- if version == 1 then Just <$> (receiveFrame reader peer >>= decodeNewId) else pure Nothing
    xkbBarrier <- if version == 1 then Just <$> (receiveFrame reader peer >>= decodeNewId) else pure Nothing
    sendFrames peer [callbackDoneFrame absence 2]
    case genericBarrier of
      Just cb -> sendFrames peer [callbackDoneFrame cb 3]
      Nothing -> sendFrames peer [encodedFrame generic (Opcode 3) (pure ())]
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    sendFrames peer [encodedFrame manager (Opcode 3) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 4)
    case xkbBarrier of
      Just cb -> sendFrames peer [callbackDoneFrame cb 4]
      Nothing -> sendFrames peer [encodedFrame keyboard (Opcode 7) (pure ())]
    receiveExpectedRequest reader peer keyboard (Opcode 3) (putString "Japanese")
    receiveExpectedRequest reader peer keyboard (Opcode 4) (pure ())
    receiveExpectedRequest reader peer keyboard (Opcode 7) (pure ())
    if version == 3 then receiveExpectedRequest reader peer keyboard (Opcode 8) (pure ()) else pure ()
    sendFrames peer [encodedFrame keyboard (Opcode 2) (putUint 1 >> putString "Japanese"), encodedFrame keyboard (Opcode 3) (pure ()), encodedFrame keyboard (Opcode 6) (pure ())]
    if version >= 2 then sendFrames peer [encodedFrame keyboard (Opcode 7) (pure ())] else pure ()
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    awaitInputWake reader peer
    wakeCount >>= \count -> assertBool "input changes request owner publication" (count > 0)
    closeTransport peer
  let settings = [ActiveLayout (LayoutByName "Japanese"), CapsLock True, NumLock False, ScrollLock True]
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing settings]})
  assertEqual "mock EOF" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone
  readRiverInputSnapshot session >>= \case
    InputUnavailable _ -> assertFailure "missing mock inventory"
    InputAvailable inventory -> case Map.elems (InputState.inputDevices inventory) of
      [device] -> do
        assertEqual "layout is per device" (Just (1, Just "Japanese")) (xkbLayout (xkbCurrent (InputState.inputXkb device)))
        assertEqual "observed, never inferred applied" (Just InputState.SettingObserved) (InputState.settingOutcome <$> Map.lookup ActiveLayoutKey (InputState.inputResults device))
        assertEqual "version gate" (Just (if version == 3 then InputState.SettingSent else InputState.SettingUnsupported)) (InputState.settingOutcome <$> Map.lookup ScrollLockKey (InputState.inputResults device))
      _ -> assertFailure "wrong mock inventory"

testTwoXkbKeyboards :: Assertion
testTwoXkbKeyboards = withRuntimePair $ \target peer -> do
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" 2, registryGlobalFrame registry 11 "river_xkb_config_v1" 2, callbackDoneFrame callback 1]
    input <- receiveGlobalBind reader peer "generic" 10 "river_input_manager_v1" 2
    xkb <- receiveGlobalBind reader peer "XKB config" 11 "river_xkb_config_v1" 2
    (manager, _, _) <- receiveRuntimeBinds reader peer
    wakeCount <- recordInputWakes reader manager
    let announce number name layout = do
          generic <- requireObjectId number
          keyboard <- requireObjectId (number + 1)
          sendFrames peer [encodedFrame input (Opcode 1) (putNewId generic), encodedFrame generic (Opcode 1) (putUint 1), encodedFrame generic (Opcode 2) (putString name), encodedFrame generic (Opcode 3) (pure ()), encodedFrame xkb (Opcode 1) (putNewId keyboard), encodedFrame keyboard (Opcode 1) (putObject generic), encodedFrame keyboard (Opcode 2) (putUint layout >> putString name), encodedFrame keyboard (Opcode 7) (pure ())]
    announce 0xff000001 "English" 0
    announce 0xff000003 "Japanese" 1
    first <- receiveFrame reader peer >>= decodeNewId
    second <- receiveFrame reader peer >>= decodeNewId
    sendFrames peer [callbackDoneFrame first 2, callbackDoneFrame second 3, encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    awaitInputWake reader peer
    wakeCount >>= \count -> assertBool "input changes request owner publication" (count > 0)
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (runtimeHandlers (\_ -> pure ()))
  assertEqual "WM unchanged with empty rules" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone
  readRiverInputSnapshot session >>= \case
    InputUnavailable _ -> assertFailure "missing inventory"
    InputAvailable inventory -> do
      let devices = Map.elems (InputState.inputDevices inventory)
      assertEqual "each canonical generation retains its own state" [Just (0, Just "English"), Just (1, Just "Japanese")] (map (xkbLayout . xkbCurrent . InputState.inputXkb) devices)
      assertBool "no results invented for empty rules" (all (Map.null . InputState.inputResults) devices)

testInputFinished :: Assertion
testInputFinished = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  let rules = [InputRule patternValue Nothing [RepeatInfo 37 410]]
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" 2, callbackDoneFrame callback 1]
    input <- receiveGlobalBind reader peer "input" 10 "river_input_manager_v1" 2
    (manager, _, _) <- receiveRuntimeBinds reader peer
    _ <- recordInputWakes reader manager
    sendFrames peer [encodedFrame input (Opcode 0) (pure ())]
    receiveExpectedRequest reader peer input (Opcode 1) (pure ())
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = rules})
  assertEqual "core remains live" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone
  assertEqual "finished manager unavailable" (InputUnavailable rules) =<< readRiverInputSnapshot session

testDeviceRemovalWithLibinputRemoval :: Assertion
testDeviceRemovalWithLibinputRemoval = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" 2, registryGlobalFrame registry 11 "river_libinput_config_v1" 2, callbackDoneFrame callback 1]
    input <- receiveGlobalBind reader peer "generic first" 10 "river_input_manager_v1" 2
    libinput <- receiveGlobalBind reader peer "libinput second" 11 "river_libinput_config_v1" 2
    (manager, _, _) <- receiveRuntimeBinds reader peer
    _ <- recordInputWakes reader manager
    generic <- requireObjectId 0xff000001
    device <- requireObjectId 0xff000002
    sendFrames peer [encodedFrame input (Opcode 1) (putNewId generic), encodedFrame generic (Opcode 1) (putUint 1), encodedFrame generic (Opcode 2) (putString "receiver on a monitor hub"), encodedFrame libinput (Opcode 1) (putNewId device), encodedFrame device (Opcode 1) (putObject generic), encodedFrame device (Opcode 5) (putInt 3), encodedFrame generic (Opcode 3) (pure ()), encodedFrame device (Opcode 55) (pure ())]
    absence <- receiveFrame reader peer >>= decodeNewId
    sendFrames peer [callbackDoneFrame absence 2]
    _ <- receiveLibinputRequest reader peer device (Opcode 2) (putUint 1)
    sendFrames peer [encodedFrame generic (Opcode 0) (pure ()), encodedFrame device (Opcode 0) (pure ())]
    receiveExpectedRequest reader peer device (Opcode 0) (pure ())
    receiveExpectedRequest reader peer generic (Opcode 0) (pure ())
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    receiveSequenceCompletion reader peer manager (Opcode 2)
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing [Tap True]]})
  assertEqual "the session outlives the device" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone

testRetiredLibinputRequests :: Bool -> Int -> Assertion
testRetiredLibinputRequests facetOnly races = withRuntimePair $ \target peer -> do
  patternValue <- expectRight (compileDevicePattern "*")
  mockDone <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames peer [registryGlobalFrame registry 7 "river_window_manager_v1" 4, registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3, registryGlobalFrame registry 9 "river_layer_shell_v1" 1, registryGlobalFrame registry 10 "river_input_manager_v1" 2, registryGlobalFrame registry 11 "river_libinput_config_v1" 2, callbackDoneFrame callback 1]
    input <- receiveGlobalBind reader peer "generic first" 10 "river_input_manager_v1" 2
    libinput <- receiveGlobalBind reader peer "libinput second" 11 "river_libinput_config_v1" 2
    (manager, _, _) <- receiveRuntimeBinds reader peer
    _ <- recordInputWakes reader manager
    let announce index = do
          generic <- requireObjectId (0xff000001 + 2 * fromIntegral index)
          device <- requireObjectId (0xff000002 + 2 * fromIntegral index)
          sendFrames peer [encodedFrame input (Opcode 1) (putNewId generic), encodedFrame generic (Opcode 1) (putUint 1), encodedFrame generic (Opcode 2) (putString "flapping touchpad"), encodedFrame libinput (Opcode 1) (putNewId device), encodedFrame device (Opcode 1) (putObject generic), encodedFrame device (Opcode 5) (putInt 3), encodedFrame generic (Opcode 3) (pure ()), encodedFrame device (Opcode 55) (pure ())]
          absence <- receiveFrame reader peer >>= decodeNewId
          sendFrames peer [callbackDoneFrame absence (fromIntegral index + 2)]
          pure (generic, device)
    forM_ [0 .. races - 1] $ \index -> do
      (generic, device) <- announce index
      _ <- receiveLibinputRequest reader peer device (Opcode 2) (putUint 1)
      if facetOnly
        then do
          sendFrames peer [encodedFrame device (Opcode 0) (pure ())]
          receiveExpectedRequest reader peer device (Opcode 0) (pure ())
        else do
          sendFrames peer [encodedFrame generic (Opcode 0) (pure ())]
          receiveExpectedRequest reader peer device (Opcode 0) (pure ())
          receiveExpectedRequest reader peer generic (Opcode 0) (pure ())
    (_, device) <- announce races
    sendFrames peer [encodedFrame manager (Opcode 2) (pure ())]
    frame <- receiveFrame reader peer
    closeTransport peer
    pure (device, rawFrameSender frame, rawFrameOpcode frame)
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit ((runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule patternValue Nothing [Tap True]]})
  _ <- runRiverSession session
  (device, sender, opcode) <- expectMockSuccess mockDone
  assertEqual "fresh device receives its tap setter as the next request" (device, Opcode 2) (sender, opcode)
