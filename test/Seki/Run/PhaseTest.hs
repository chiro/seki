{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.PhaseTest (tests) where

import Control.Exception (bracket, onException)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Network.Socket (Family (AF_UNIX), Socket, SocketType (Stream), close, defaultProtocol, socketPair, withFdSocket)
import Seki.Protocol.RiverLayerShellV1 qualified as LayerShell
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.RiverXkbBindingsV1 qualified as Xkb
import Seki.Protocol.Viewporter qualified as Viewporter
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.MockRiver (objectWithId)
import Seki.Run.Phase (
  PhaseOp (..),
  attachSurfaceBuffer,
  clearFocus,
  closeWindow,
  commitSurface,
  disableKeyBinding,
  enableKeyBinding,
  enablePointerBinding,
  endPointerOp,
  exitWindowFullscreen,
  focusWindow,
  fullscreenWindow,
  hideWindow,
  informResizeEnd,
  informResizeStart,
  informWindowFullscreen,
  informWindowNotFullscreen,
  inspectPhaseM,
  placeNodeAbove,
  placeNodeBelow,
  placeNodeBottom,
  placeNodeTop,
  proposeWindowDimensions,
  runManageM,
  runRenderM,
  setDefaultLayerShellOutput,
  setKeyBindingLayoutOverride,
  setNodePosition,
  setViewportDestination,
  setWindowBorders,
  setWindowCapabilities,
  setWindowContentClipBox,
  setWindowDimensionBounds,
  setWindowTiled,
  showWindow,
  startPointerOp,
  syncShellSurfaceNextCommit,
  useWindowSsd,
 )
import Seki.Wire.Arguments (ArgumentEncoder, putInt, putNullableObject, putObject, putUint, runArgumentEncoder)
import Seki.Wire.Binding (Interface (..))
import Seki.Wire.Codec (decodeFrame)
import Seki.Wire.Connection (Connection, closeConnection, newConnection)
import Seki.Wire.Connection.ObjectTable (Object, defaultObjectLimit, objectId)
import Seki.Wire.Transport (
  ConnectionTarget (InheritedSocket),
  ReceivedChunk (..),
  Transport,
  closeTransport,
  openTransport,
  receiveChunk,
 )
import Seki.Wire.Types (FrameDecode (..), Opcode (..), RawFrame (..))
import System.Posix.IO (closeFd, dup)
import System.Posix.Types (Fd (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "river phase plans"
    [ testCase "submits manage requests in plan order" testManagePlan
    , testCase "submits XKB binding configuration in plan order" testKeyBindingManagePlan
    , testCase "submits the default layer-shell output in a manage plan" testLayerShellManagePlan
    , testCase "submits pointer op and binding requests in a manage plan" testPointerOpManagePlan
    , testCase "submits seat focus requests in a manage plan" testFocusManagePlan
    , testCase "submits window render requests in plan order" testWindowRenderPlan
    , testCase "submits node render requests in plan order" testNodeRenderPlan
    , testCase "submits shell-surface backdrop requests in a render plan" testBackdropRenderPlan
    , testCase "inspects plans and their results without a connection" testInspectPlans
    , testCase "stops a plan at the first request failure" testPlanFailure
    ]

testManagePlan :: Assertion
testManagePlan =
  withInterfaceConnection River.riverWindowV1Interface $ \connection window peer -> do
    output <- objectWithId 0xff000001 River.riverOutputV1Interface
    result <-
      runManageM connection $ do
        proposeWindowDimensions window 1920 1080
        setWindowDimensionBounds window 800 600
        fullscreenWindow window output
        useWindowSsd window
        setWindowTiled window (River.RiverWindowV1EdgesFlags 15)
        setWindowCapabilities window (River.RiverWindowV1CapabilitiesFlags 4)
        informWindowFullscreen window
        exitWindowFullscreen window
        informWindowNotFullscreen window
        closeWindow window
        pure (42 :: Int)
    assertEqual "plan result" (Right 42) result
    reader <- newFrameReader
    expectRequest reader peer window (Opcode 3) (putInt 1920 >> putInt 1080)
    expectRequest reader peer window (Opcode 23) (putInt 800 >> putInt 600)
    expectRequest reader peer window (Opcode 19) (putObject (objectId output))
    expectRequest reader peer window (Opcode 7) (pure ())
    expectRequest reader peer window (Opcode 9) (putUint 15)
    expectRequest reader peer window (Opcode 14) (putUint 4)
    expectRequest reader peer window (Opcode 17) (pure ())
    expectRequest reader peer window (Opcode 20) (pure ())
    expectRequest reader peer window (Opcode 18) (pure ())
    expectRequest reader peer window (Opcode 1) (pure ())

testKeyBindingManagePlan :: Assertion
testKeyBindingManagePlan =
  withInterfaceConnection Xkb.riverXkbBindingV1Interface $ \connection binding peer -> do
    result <-
      runManageM connection $ do
        setKeyBindingLayoutOverride binding 0
        enableKeyBinding binding
        disableKeyBinding binding
    assertEqual "binding plan" (Right ()) result
    reader <- newFrameReader
    expectRequest reader peer binding (Opcode 1) (putUint 0)
    expectRequest reader peer binding (Opcode 2) (pure ())
    expectRequest reader peer binding (Opcode 3) (pure ())

testPointerOpManagePlan :: Assertion
testPointerOpManagePlan = do
  withInterfaceConnection River.riverSeatV1Interface $ \connection seat peer -> do
    assertEqual "seat op plan" (Right ()) =<< runManageM connection (startPointerOp seat >> endPointerOp seat)
    reader <- newFrameReader
    expectRequest reader peer seat (Opcode 4) (pure ())
    expectRequest reader peer seat (Opcode 5) (pure ())
  withInterfaceConnection River.riverWindowV1Interface $ \connection window peer -> do
    assertEqual "window resize plan" (Right ()) =<< runManageM connection (informResizeStart window >> informResizeEnd window)
    reader <- newFrameReader
    expectRequest reader peer window (Opcode 12) (pure ())
    expectRequest reader peer window (Opcode 13) (pure ())
  withInterfaceConnection River.riverPointerBindingV1Interface $ \connection binding peer -> do
    assertEqual "pointer binding plan" (Right ()) =<< runManageM connection (enablePointerBinding binding)
    reader <- newFrameReader
    expectRequest reader peer binding (Opcode 1) (pure ())

testFocusManagePlan :: Assertion
testFocusManagePlan =
  withInterfaceConnection River.riverSeatV1Interface $ \connection seat peer -> do
    window <- objectWithId 0xff000001 River.riverWindowV1Interface
    assertEqual "focus plan" (Right ()) =<< runManageM connection (focusWindow seat window >> clearFocus seat)
    reader <- newFrameReader
    expectRequest reader peer seat (Opcode 1) (putObject (objectId window))
    expectRequest reader peer seat (Opcode 3) (pure ())

testLayerShellManagePlan :: Assertion
testLayerShellManagePlan =
  withInterfaceConnection LayerShell.riverLayerShellOutputV1Interface $ \connection layerShellOutput peer -> do
    assertEqual "layer-shell plan" (Right ()) =<< runManageM connection (setDefaultLayerShellOutput layerShellOutput)
    reader <- newFrameReader
    expectRequest reader peer layerShellOutput (Opcode 1) (pure ())

testWindowRenderPlan :: Assertion
testWindowRenderPlan =
  withInterfaceConnection River.riverWindowV1Interface $ \connection window peer -> do
    result <-
      runRenderM connection $ do
        hideWindow window
        setWindowBorders window (River.RiverWindowV1EdgesFlags 15) 2 1 2 3 4
        setWindowContentClipBox window 5 6 700 800
        showWindow window
    assertEqual "render plan" (Right ()) result
    reader <- newFrameReader
    expectRequest reader peer window (Opcode 4) (pure ())
    expectRequest reader peer window (Opcode 8) $ do
      putUint 15
      putInt 2
      putUint 1
      putUint 2
      putUint 3
      putUint 4
    expectRequest reader peer window (Opcode 22) $ do
      putInt 5
      putInt 6
      putInt 700
      putInt 800
    expectRequest reader peer window (Opcode 5) (pure ())

testNodeRenderPlan :: Assertion
testNodeRenderPlan =
  withInterfaceConnection River.riverNodeV1Interface $ \connection node peer -> do
    other <- objectWithId 0xff000001 River.riverNodeV1Interface
    result <-
      runRenderM connection $ do
        setNodePosition node (-20) 30
        placeNodeTop node
        placeNodeBottom node
        placeNodeAbove node other
        placeNodeBelow node other
    assertEqual "node plan" (Right ()) result
    reader <- newFrameReader
    expectRequest reader peer node (Opcode 1) (putInt (-20) >> putInt 30)
    expectRequest reader peer node (Opcode 2) (pure ())
    expectRequest reader peer node (Opcode 3) (pure ())
    expectRequest reader peer node (Opcode 4) (putObject (objectId other))
    expectRequest reader peer node (Opcode 5) (putObject (objectId other))

testBackdropRenderPlan :: Assertion
testBackdropRenderPlan = do
  withInterfaceConnection River.riverShellSurfaceV1Interface $ \connection shellSurface peer -> do
    assertEqual "shell-surface plan" (Right ()) =<< runRenderM connection (syncShellSurfaceNextCommit shellSurface)
    reader <- newFrameReader
    expectRequest reader peer shellSurface (Opcode 2) (pure ())
  withInterfaceConnection Wayland.wlSurfaceInterface $ \connection surface peer -> do
    buffer <- objectWithId 0xff000001 Wayland.wlBufferInterface
    result <-
      runRenderM connection $ do
        attachSurfaceBuffer surface (Just buffer) 3 4
        attachSurfaceBuffer surface Nothing 0 0
        commitSurface surface
    assertEqual "surface plan" (Right ()) result
    reader <- newFrameReader
    expectRequest reader peer surface (Opcode 1) (putNullableObject (Just (objectId buffer)) >> putInt 3 >> putInt 4)
    expectRequest reader peer surface (Opcode 1) (putNullableObject Nothing >> putInt 0 >> putInt 0)
    expectRequest reader peer surface (Opcode 6) (pure ())
  withInterfaceConnection Viewporter.wpViewportInterface $ \connection viewport peer -> do
    assertEqual "viewport plan" (Right ()) =<< runRenderM connection (setViewportDestination viewport 640 480)
    reader <- newFrameReader
    expectRequest reader peer viewport (Opcode 2) (putInt 640 >> putInt 480)

testInspectPlans :: Assertion
testInspectPlans = do
  window <- objectWithId 0xff000001 River.riverWindowV1Interface
  seat <- objectWithId 0xff000002 River.riverSeatV1Interface
  node <- objectWithId 0xff000003 River.riverNodeV1Interface
  other <- objectWithId 0xff000004 River.riverNodeV1Interface
  let managePlan = do
        width <- 640 <$ useWindowSsd window
        proposeWindowDimensions window width 480
        focusWindow seat window
        pure (width + 1)
  inspectPhaseM managePlan @?= ([UseWindowSsd window, ProposeWindowDimensions window 640 480, FocusWindow seat window], 641)
  inspectPhaseM (placeNodeAbove node other *> setNodePosition node 1 2)
    @?= ([PlaceNodeAbove node other, SetNodePosition node 1 2], ())
  assertBool "arguments distinguish requests" (SetNodePosition node 1 2 /= SetNodePosition node 2 1)

testPlanFailure :: Assertion
testPlanFailure =
  withInterfaceConnection lowVersionWindowInterface $ \connection window peer -> do
    failed <-
      runRenderM connection $ do
        setWindowContentClipBox window 0 0 100 100
        showWindow window
    case failed of
      Left _ -> pure ()
      Right () -> assertFailure "expected unsupported request version"

    assertEqual "connection remains usable" (Right ()) =<< runRenderM connection (hideWindow window)
    reader <- newFrameReader
    expectRequest reader peer window (Opcode 4) (pure ())
 where
  lowVersionWindowInterface =
    Interface
      { interfaceName = "river_window_v1"
      , interfaceMaximumVersion = 1
      }

expectRequest ::
  FrameReader ->
  Transport ->
  Object interface ->
  Opcode ->
  ArgumentEncoder () () ->
  Assertion
expectRequest reader peer sender opcode arguments = do
  frame <- receiveFrame reader peer
  assertEqual "request sender" (objectId sender) (rawFrameSender frame)
  assertEqual "request opcode" opcode (rawFrameOpcode frame)
  expectedPayload <- encodedPayload arguments
  assertEqual "request payload" expectedPayload (rawFramePayload frame)

newtype FrameReader = FrameReader (IORef ByteString)

newFrameReader :: IO FrameReader
newFrameReader = FrameReader <$> newIORef ByteString.empty

receiveFrame :: FrameReader -> Transport -> IO RawFrame
receiveFrame reader@(FrameReader buffered) peer = do
  bytes <- readIORef buffered
  case decodeFrame bytes of
    Right (DecodedFrame frame suffix) -> writeIORef buffered suffix >> pure frame
    Right (NeedMoreBytes needed) ->
      receiveChunk peer (max 8 needed) >>= \case
        Right (Just chunk)
          | null (receivedFds chunk) -> do
              writeIORef buffered (bytes <> receivedBytes chunk)
              receiveFrame reader peer
          | otherwise -> assertFailure "unexpected descriptors"
        _ -> assertFailure "unexpected receive result"
    Left errorValue -> assertFailure ("unexpected frame error: " <> show errorValue)

encodedPayload :: ArgumentEncoder () () -> IO ByteString
encodedPayload encoder = case runArgumentEncoder encoder of
  Left errorValue -> assertFailure ("unexpected argument error: " <> show errorValue)
  Right ((), payload, []) -> pure payload
  Right (_, _, descriptors) -> assertFailure ("unexpected descriptors: " <> show (length descriptors))

withInterfaceConnection ::
  Interface interface ->
  (Connection -> Object interface -> Transport -> IO value) ->
  IO value
withInterfaceConnection interface action =
  bracket (openConnectionPair interface) closeConnectionPair $ \(connection, object, peer) ->
    action connection object peer

openConnectionPair :: Interface interface -> IO (Connection, Object interface, Transport)
openConnectionPair interface = do
  (firstSocket, secondSocket) <- socketPair AF_UNIX Stream defaultProtocol
  firstDescriptor <- duplicateSocket firstSocket
  secondDescriptor <- duplicateSocket secondSocket `onException` closeFd firstDescriptor
  close firstSocket
  close secondSocket
  client <- expectTransport =<< openTransport (InheritedSocket firstDescriptor)
  peer <- (expectTransport =<< openTransport (InheritedSocket secondDescriptor)) `onException` closeTransport client
  (connection, object) <-
    (expectRight =<< newConnection client defaultObjectLimit interface)
      `onException` (closeTransport client >> closeTransport peer)
  pure (connection, object, peer)

closeConnectionPair :: (Connection, Object interface, Transport) -> IO ()
closeConnectionPair (connection, _, peer) = do
  closeConnection connection
  closeTransport peer

duplicateSocket :: Socket -> IO Fd
duplicateSocket connection = withFdSocket connection (dup . Fd)

expectTransport :: (Show errorValue) => Either errorValue value -> IO value
expectTransport = either (assertFailure . ("unexpected transport error: " <>) . show) pure

expectRight :: (Show errorValue) => Either errorValue value -> IO value
expectRight = either (assertFailure . ("unexpected error: " <>) . show) pure
