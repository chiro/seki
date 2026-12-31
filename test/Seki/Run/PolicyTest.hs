{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module Seki.Run.PolicyTest (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar)
import Control.Concurrent.STM (atomically, newEmptyTMVarIO, tryReadTMVar)
import Control.Exception (IOException, SomeException, bracket, onException, try)
import Control.Monad (join, replicateM_, void)
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int32)
import Data.List (isPrefixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Word (Word32)
import Foreign.C.Error (Errno (..), eCHILD)
import GHC.IO.Exception (IOException (..))
import Seki.Internal.Core.Action (Action, exitSession, kill, restart, screenWorkspace, spawn, spawnOnce, windows)
import Seki.Internal.Core.ManageHook (ManageHook, appId, doShift, idHook, (-->), (=?))
import Seki.Internal.Core.PointerOp (HEdge (..), OpKind (..), ResizeEdges (..), VEdge (..))
import Seki.Internal.Core.Restore (RestoreState (..))
import Seki.Internal.Core.Scene (BorderColor (..), SceneStyle (..), defaultSceneStyle)
import Seki.Internal.Core.StackSet (
  OutputId (..),
  Screen (..),
  Stack (..),
  StackSet (..),
  WindowId (..),
  Workspace (..),
  currentTag,
  greedyView,
  integrate',
  peek,
  view,
 )
import Seki.Internal.Core.State (CoreState (..), HeadlessWorkspaces (..), WorkspaceTagError (..), Workspaces (..), fromWorkspaces, newCoreState)
import Seki.Internal.Input (InputRectangle (..), InputRule (..), InputSetting (..), SettingError (..), SettingKey (..), compileDevicePattern)
import Seki.Internal.Layout.Full (Full (..))
import Seki.Protocol.RiverInputManagementV1 qualified as Input
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.External qualified as External
import Seki.Run.Input (InputDevice (..), InputGeneration (..), InputInventory (..), SettingOutcome (..), SettingResult (..), discoverInput, emptyInputInventory, updateInput)
import Seki.Run.Inventory (RiverWindowState (..), emptyRiverInventory, riverInventoryWindows)
import Seki.Run.MockRiver (
  FrameReader,
  encodedFrame,
  expectMockSuccess,
  expectRight,
  handshake,
  newFrameReader,
  receiveExpectedRequest,
  receiveFrame,
  receiveKeyBindingRequest,
  receiveLayerShellOutputRequest,
  receiveLayerShellSeatRequest,
  receiveNewIdRequest,
  requireObjectId,
  runMock,
  sendFrames,
  withRuntimePair,
 )
import Seki.Run.Pointer (RiverPointerBinding (..))
import Seki.Run.Policy (
  ExternalInput (..),
  Policy,
  PolicyConfig (..),
  PolicyError (..),
  launchDetached,
  newDetachedLauncher,
  newPolicy,
  parseResizeEdges,
  policyIngress,
  policyRuntimeHandlers,
  readPolicyState,
  readRestoreState,
 )
import Seki.Run.Restart (RestartRefusal (..), RestartTarget)
import Seki.Run.Runtime (
  RiverExit (..),
  RiverInputSnapshot (..),
  RiverRuntimeHandlers (..),
  RiverRuntimeSnapshot (..),
  openRiverSessionAt,
  runRiverSession,
 )
import Seki.Run.Xkb (RiverKeyBinding (..))
import Seki.Run.XkbConfig (XkbFacet (..), XkbState (..))
import Seki.TestSupport (ProcessLock, withProcessExclusive, withProcessShared)
import Seki.Wire.Arguments (putInt, putNewId, putNullableString, putObject)
import Seki.Wire.Connection.ObjectTable (allocateClientObject, defaultObjectLimit, newObjectTable, objectId)
import Seki.Wire.Transport (ConnectionTarget, Transport, closeTransport)
import Seki.Wire.Types (ObjectId, Opcode (..), RawFrame (..), objectIdValue)
import System.Directory (createDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createNamedPipe, fileExist, setFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, fdWrite, openFd)
import System.Posix.Process (getAnyProcessStatus, getProcessGroupID, getProcessID)
import System.Posix.Types (Fd (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

tests :: IO ProcessLock -> TestTree
tests lock =
  testGroup
    "runtime policy"
    [ testCase "external commands and completions run only during bounded manage drains" testExternalManage
    , testCase "a recorded-target restart applies commands queued behind its batch before it stops" testRestartQueuedCommand
    , testCase "a recorded-target restart applies a command accepted after its batch was taken before it stops" testRestartRacingCommand
    , testCase "a recorded-target restart refused while commands drain is not checked again" testRestartRefusedWhileDraining
    , testCase "ending the session drops a recorded-target restart whose commands still drain" testExitWhileDraining
    , testCase "input changes are logged once per change" testInputChangeLog
    , testCase "rejects configuration errors before connecting" testConfigErrors
    , testCase "applies river events at the next manage_start" testEventsAtManageStart
    , testCase "runs the manage hook on the properties river sent before manage_start" testManageHookProps
    , testCase "focuses on interaction and ignores pointer enter and leave" testSeatEvents
    , testCase "applies bindings pressed before one manage_start in press order" testBindingOrder
    , testCase "queues window events and bindings in one arrival order" testOneQueue
    , testCase "sends close requests only for windows still in inventory" testCloseRequests
    , testCase "sets the current output as the layer-shell default" testSetDefaultFollowsCurrentOutput
    , testCase "sets no layer-shell default while headless" testSetDefaultHeadless
    , testCase "counts screens from left to right by river's output positions" testScreenOrder
    , testCase "runs the startup hook once, after the first output attaches" testStartupHookOnce
    , testCase "launches a command without waiting for it" (withProcessShared lock testLaunchDetached)
    , testCase "a launched command is not left as seki's child" (withProcessShared lock testLaunchNotChild)
    , testCase "a launched command runs in its own session and process group" (withProcessShared lock testLaunchOwnSession)
    , testCase "a launched command closes extra non-CLOEXEC descriptors and reads stdin from /dev/null" (withProcessShared lock testLaunchClosesExtraFdsAndStdin)
    , testCase "a launched command invokes /bin/sh directly rather than resolving sh via PATH" (withProcessExclusive lock testLaunchIgnoresPathSh)
    , testCase "draining a detached launcher waits until its outer shell is reaped" (withProcessExclusive lock testDetachedLauncherDrain)
    , testCase "parses resize edges to one edge or a corner and drops none or opposite edges" $
        map (parseResizeEdges . River.RiverWindowV1EdgesFlags) [1, 2, 4, 8, 5, 6, 9, 10, 0, 3, 12, 16]
          @?= map Just [Vertical TopEdge, Vertical BottomEdge, Horizontal LeftEdge, Horizontal RightEdge, Corner LeftEdge TopEdge, Corner LeftEdge BottomEdge, Corner RightEdge TopEdge, Corner RightEdge BottomEdge] ++ replicate 4 Nothing
    ]

type TestPolicy = Policy Int Full

-- | What one manage plan preparation saw and did.
data Drain = Drain
  { drainBefore :: CoreState Int Full
  , drainAfter :: CoreState Int Full
  , drainLaunchesBefore :: [String]
  , drainNodeWindows :: [WindowId]
  }

testConfigErrors :: Assertion
testConfigErrors = do
  let binding = keyBinding 0x61
      config tags bindings = PolicyConfig [] [] Full tags bindings defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ())
  let invalidWidth = defaultSceneStyle{sceneBorderWidth = -1}
      invalidColor = defaultSceneStyle{sceneFocusedColor = BorderColor 2 0 0 1}
  assertError (PolicyInvalidSceneStyle invalidWidth) =<< newPolicy (config [1] []){policySceneStyle = invalidWidth}
  assertError (PolicyInvalidSceneStyle invalidColor) =<< newPolicy (config [1] []){policySceneStyle = invalidColor}
  assertError (PolicyTagError NoWorkspaceTags) =<< newPolicy (config [] [])
  assertError (PolicyTagError (DuplicateWorkspaceTag 2)) =<< newPolicy (config [1, 2, 2] [])
  assertError (PolicyBindingConflict binding)
    =<< newPolicy (config [1] [(binding, spawn "a"), (keyBinding 0x62, kill), (binding, kill)])
  let pointer = RiverPointerBinding 0x110 (River.RiverSeatV1ModifiersFlags 64)
      locked = RiverPointerBinding 0x110 (River.RiverSeatV1ModifiersFlags 16)
  assertError (PolicyPointerBindingConflict pointer) =<< newPolicy (config [1] []){policyPointerBindings = [(pointer, Move), (pointer, Move)]}
  assertError (PolicyInvalidPointerModifiers locked) =<< newPolicy (config [1] []){policyPointerBindings = [(locked, Move)]}
  let stringConfig tags = PolicyConfig [] [] Full tags [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ())
  assertStringError (PolicyTagError (InvalidWorkspaceTag "")) =<< newPolicy (stringConfig [""])
  assertStringError (PolicyTagError (InvalidWorkspaceTag "a\0b")) =<< newPolicy (stringConfig ["1", "a\0b"])
  patternValue <- either (assertFailure . show) pure (compileDevicePattern "*")
  assertError (PolicyInvalidInputSetting InvalidRectangle) =<< newPolicy (config [1] []){policyInputRules = [InputRule patternValue Nothing [MapRectangle (Just (InputRectangle 0 0 0 10))]]}
  assertError (PolicyInvalidInputSetting InvalidRectangle) =<< newPolicy (config [1] []){policyInputRules = [InputRule patternValue Nothing [MapRectangle (Just (InputRectangle maxBound 0 1 1))]]}
 where
  assertError :: PolicyError Int -> Either (PolicyError Int) TestPolicy -> Assertion
  assertError expected = either (@?= expected) (const (assertFailure "expected a configuration error"))
  assertStringError :: PolicyError String -> Either (PolicyError String) (Policy String Full) -> Assertion
  assertStringError expected = either (@?= expected) (const (assertFailure "expected a configuration error"))

testEventsAtManageStart :: Assertion
testEventsAtManageStart =
  withRuntimePair $ \target peer -> do
    w1 <- requireObjectId 0xff000030
    o1 <- requireObjectId 0xff000031
    w2 <- requireObjectId 0xff000032
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, _, layerShellId) <- handshake reader peer
      sendFrames peer [newWindow managerId w1, newOutput managerId o1, manageStart managerId]
      _ <- receiveNewIdRequest reader peer w1 (Opcode 2)
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      finishManageDefault reader peer managerId ls1
      sendFrames peer [newWindow managerId w2, manageStart managerId]
      _ <- receiveNewIdRequest reader peer w2 (Opcode 2)
      finishManageDefault reader peer managerId ls1
      closeTransport peer
    (_, drains) <- runPolicy target mockDone []
    case drains of
      [d0, d1] -> do
        assertEqual "nothing applied before the first manage_start" initialState (drainBefore d0)
        assertEqual
          "the first manage_start applies the window and output"
          (fromWorkspaces (AttachedState (StackSet (Screen (Workspace 1 Full (Just (Stack (wid w1) [] []))) (oid o1)) [] [empty 2, empty 3] Map.empty) []))
          (drainAfter d0)
        assertEqual "the second window waits for the next manage_start" (drainAfter d0) (drainBefore d1)
        assertEqual "the second manage_start manages it" (sort [wid w1, wid w2]) (managed (drainAfter d1))
      _ -> assertFailure ("expected two drains, got " <> show (length drains))
    mapM_ (\d -> assertEqual "every inventory window with a node is managed" (sort (drainNodeWindows d)) (managed (drainAfter d))) drains

testManageHookProps :: Assertion
testManageHookProps =
  withRuntimePair $ \target peer -> do
    w1 <- requireObjectId 0xff000038
    w2 <- requireObjectId 0xff000039
    o1 <- requireObjectId 0xff00003a
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, _, layerShellId) <- handshake reader peer
      sendFrames
        peer
        [ newWindow managerId w1
        , newWindow managerId w2
        , encodedFrame w1 (Opcode 3) (putNullableString (Just (Text.pack "mpv")))
        , newOutput managerId o1
        , manageStart managerId
        ]
      _ <- receiveNewIdRequest reader peer w1 (Opcode 2)
      _ <- receiveNewIdRequest reader peer w2 (Opcode 2)
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      finishManageDefault reader peer managerId ls1
      closeTransport peer
    (_, drains) <- runPolicyWith (appId =? "mpv" --> doShift 2) (pure ()) target mockDone []
    case drains of
      [d0] ->
        assertEqual
          "the app_id sent after the window event moves only that window, and w2 keeps focus"
          (fromWorkspaces (AttachedState (StackSet (Screen (Workspace 1 Full (Just (Stack (wid w2) [] []))) (oid o1)) [] [Workspace 2 Full (Just (Stack (wid w1) [] [])), empty 3] Map.empty) []))
          (drainAfter d0)
      _ -> assertFailure ("expected one drain, got " <> show (length drains))

testSeatEvents :: Assertion
testSeatEvents =
  withRuntimePair $ \target peer -> do
    w1 <- requireObjectId 0xff000040
    w2 <- requireObjectId 0xff000041
    o1 <- requireObjectId 0xff000042
    s1 <- requireObjectId 0xff000043
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, _, layerShellId) <- handshake reader peer
      sendFrames peer [newWindow managerId w1, newWindow managerId w2, newOutput managerId o1, newSeat managerId s1, manageStart managerId]
      _ <- receiveNewIdRequest reader peer w1 (Opcode 2)
      _ <- receiveNewIdRequest reader peer w2 (Opcode 2)
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      _ <- receiveLayerShellSeatRequest reader peer layerShellId s1
      finishManageDefault reader peer managerId ls1
      sendFrames
        peer
        [ encodedFrame s1 (Opcode 2) (putObject w1)
        , encodedFrame s1 (Opcode 3) (pure ())
        , manageStart managerId
        ]
      finishManageDefault reader peer managerId ls1
      sendFrames peer [encodedFrame s1 (Opcode 4) (putObject w1), manageStart managerId]
      finishManageDefault reader peer managerId ls1
      closeTransport peer
    (_, drains) <- runPolicy target mockDone []
    case map drainAfter drains of
      [afterCreate, afterPointer, afterInteraction] -> do
        assertEqual "the newest window starts focused" (Just (wid w2)) (focused afterCreate)
        assertEqual "pointer enter and leave change nothing" afterCreate afterPointer
        assertEqual "interaction focuses the window" (Just (wid w1)) (focused afterInteraction)
      _ -> assertFailure ("expected three drains, got " <> show (length drains))

testBindingOrder :: Assertion
testBindingOrder =
  withRuntimePair $ \target peer -> do
    o1 <- requireObjectId 0xff000050
    s1 <- requireObjectId 0xff000051
    let bindings =
          [ (keyBinding 0x32, windows (greedyView 2))
          , (keyBinding 0x33, windows (greedyView 3))
          , (keyBinding 0x61, spawn "one")
          , (keyBinding 0x62, spawn "two")
          ]
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, xkbBindingsId, layerShellId) <- handshake reader peer
      sendFrames peer [newOutput managerId o1, newSeat managerId s1]
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      _ <- receiveLayerShellSeatRequest reader peer layerShellId s1
      bindingIds <- mapM (receiveKeyBindingRequest reader peer xkbBindingsId s1 . fst) bindings
      sendFrames peer [manageStart managerId]
      mapM_ (\b -> receiveExpectedRequest reader peer b (Opcode 2) (pure ())) bindingIds
      finishManageDefault reader peer managerId ls1
      sendFrames peer (map pressed bindingIds ++ [manageStart managerId])
      finishManageDefault reader peer managerId ls1
      closeTransport peer
    (launches, drains) <- runPolicy target mockDone bindings
    case drains of
      [_, d1] -> do
        assertEqual "nothing launched before manage_start" [] (drainLaunchesBefore d1)
        assertEqual "the later view wins" (Just 3) (currentTagOf (drainAfter d1))
      _ -> assertFailure ("expected two drains, got " <> show (length drains))
    assertEqual "launches in press order" ["one", "two"] launches

testOneQueue :: Assertion
testOneQueue =
  withRuntimePair $ \target peer -> do
    w1 <- requireObjectId 0xff000060
    w2 <- requireObjectId 0xff000061
    o1 <- requireObjectId 0xff000062
    s1 <- requireObjectId 0xff000063
    let bindings = [(keyBinding 0x63, kill)]
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, xkbBindingsId, layerShellId) <- handshake reader peer
      sendFrames peer [newWindow managerId w1, newOutput managerId o1, newSeat managerId s1]
      _ <- receiveNewIdRequest reader peer w1 (Opcode 2)
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      _ <- receiveLayerShellSeatRequest reader peer layerShellId s1
      killId <- receiveKeyBindingRequest reader peer xkbBindingsId s1 (keyBinding 0x63)
      sendFrames peer [manageStart managerId]
      receiveExpectedRequest reader peer killId (Opcode 2) (pure ())
      finishManageDefault reader peer managerId ls1
      sendFrames peer [newWindow managerId w2, pressed killId, manageStart managerId]
      _ <- receiveNewIdRequest reader peer w2 (Opcode 2)
      receiveExpectedRequest reader peer w2 (Opcode 1) (pure ())
      finishManageDefault reader peer managerId ls1
      closeTransport peer
    _ <- runPolicy target mockDone bindings
    pure ()

testCloseRequests :: Assertion
testCloseRequests =
  withRuntimePair $ \target peer -> do
    w1 <- requireObjectId 0xff000070
    o1 <- requireObjectId 0xff000071
    s1 <- requireObjectId 0xff000072
    let bindings = [(keyBinding 0x63, kill)]
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, xkbBindingsId, layerShellId) <- handshake reader peer
      sendFrames peer [newWindow managerId w1, newOutput managerId o1, newSeat managerId s1]
      nodeId <- receiveNewIdRequest reader peer w1 (Opcode 2)
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      _ <- receiveLayerShellSeatRequest reader peer layerShellId s1
      killId <- receiveKeyBindingRequest reader peer xkbBindingsId s1 (keyBinding 0x63)
      sendFrames peer [manageStart managerId]
      receiveExpectedRequest reader peer killId (Opcode 2) (pure ())
      finishManageDefault reader peer managerId ls1
      sendFrames peer [pressed killId, manageStart managerId]
      receiveExpectedRequest reader peer w1 (Opcode 1) (pure ())
      finishManageDefault reader peer managerId ls1
      sendFrames peer [pressed killId, encodedFrame w1 (Opcode 0) (pure ()), manageStart managerId]
      receiveExpectedRequest reader peer nodeId (Opcode 0) (pure ())
      receiveExpectedRequest reader peer w1 (Opcode 0) (pure ())
      finishManageDefault reader peer managerId ls1
      closeTransport peer
    (_, drains) <- runPolicy target mockDone bindings
    assertEqual "the closed window is unmanaged" [] (maybe [] (managed . drainAfter) (lastMaybe drains))

testSetDefaultFollowsCurrentOutput :: Assertion
testSetDefaultFollowsCurrentOutput =
  withRuntimePair $ \target peer -> do
    o1 <- requireObjectId 0xff000080
    o2 <- requireObjectId 0xff000081
    s1 <- requireObjectId 0xff000082
    let bindings =
          [ (keyBinding 0x32, windows (view 2))
          , (keyBinding 0x31, windows (greedyView 1))
          ]
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, xkbBindingsId, layerShellId) <- handshake reader peer
      sendFrames peer [newOutput managerId o1, newOutput managerId o2, newSeat managerId s1]
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      ls2 <- receiveLayerShellOutputRequest reader peer layerShellId o2
      _ <- receiveLayerShellSeatRequest reader peer layerShellId s1
      [viewId, greedyViewId] <- mapM (receiveKeyBindingRequest reader peer xkbBindingsId s1 . fst) bindings
      sendFrames peer [manageStart managerId]
      mapM_ (\b -> receiveExpectedRequest reader peer b (Opcode 2) (pure ())) [viewId, greedyViewId]
      finishManageDefault reader peer managerId ls1
      sendFrames peer [pressed viewId, manageStart managerId]
      finishManageDefault reader peer managerId ls2
      sendFrames peer [pressed greedyViewId, manageStart managerId]
      finishManageDefault reader peer managerId ls2
      closeTransport peer
    (_, drains) <- runPolicy target mockDone bindings
    assertEqual
      "view moves to the second output; greedyView then pulls tag 1 onto it"
      [Just (1, oid o1), Just (2, oid o2), Just (1, oid o2)]
      (map (currentScreenOf . drainAfter) drains)

testScreenOrder :: Assertion
testScreenOrder =
  withRuntimePair $ \target peer -> do
    o1 <- requireObjectId 0xff000080
    o2 <- requireObjectId 0xff000081
    s1 <- requireObjectId 0xff000082
    let onScreen n = screenWorkspace n >>= mapM_ (windows . view)
        bindings = [(keyBinding 0x77, onScreen 0), (keyBinding 0x65, onScreen 1)]
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, xkbBindingsId, layerShellId) <- handshake reader peer
      sendFrames peer [newOutput managerId o1, newOutput managerId o2, newSeat managerId s1, outputPosition o1 800 0, outputPosition o2 0 0]
      mapM_ (receiveLayerShellOutputRequest reader peer layerShellId) [o1, o2]
      _ <- receiveLayerShellSeatRequest reader peer layerShellId s1
      [leftId, rightId] <- mapM (receiveKeyBindingRequest reader peer xkbBindingsId s1 . fst) bindings
      sendFrames peer [manageStart managerId]
      mapM_ (\b -> receiveExpectedRequest reader peer b (Opcode 2) (pure ())) [leftId, rightId]
      finishManage reader peer managerId
      sendFrames peer [pressed leftId, manageStart managerId]
      finishManage reader peer managerId
      sendFrames peer [pressed rightId, manageStart managerId]
      finishManage reader peer managerId
      closeTransport peer
    (_, drains) <- runPolicy target mockDone bindings
    assertEqual
      "screen 0 is o2, placed left of o1 although it arrived second"
      [Just (1, oid o1), Just (2, oid o2), Just (1, oid o1)]
      (map (currentScreenOf . drainAfter) drains)

testSetDefaultHeadless :: Assertion
testSetDefaultHeadless =
  withRuntimePair $ \target peer -> do
    w1 <- requireObjectId 0xff000090
    o1 <- requireObjectId 0xff000091
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, _, layerShellId) <- handshake reader peer
      sendFrames peer [newWindow managerId w1, manageStart managerId]
      _ <- receiveNewIdRequest reader peer w1 (Opcode 2)
      finishManage reader peer managerId
      sendFrames peer [newOutput managerId o1, manageStart managerId]
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      finishManageDefault reader peer managerId ls1
      sendFrames peer [encodedFrame o1 (Opcode 0) (pure ()), manageStart managerId]
      receiveExpectedRequest reader peer ls1 (Opcode 0) (pure ())
      receiveExpectedRequest reader peer o1 (Opcode 0) (pure ())
      finishManage reader peer managerId
      closeTransport peer
    (_, drains) <- runPolicy target mockDone []
    assertEqual
      "headless, attached, then headless again"
      [Nothing, Just (1, oid o1), Nothing]
      (map (currentScreenOf . drainAfter) drains)

testStartupHookOnce :: Assertion
testStartupHookOnce =
  withRuntimePair $ \target peer -> do
    o1 <- requireObjectId 0xff0000a0
    o2 <- requireObjectId 0xff0000a1
    mockDone <- runMock $ do
      reader <- newFrameReader
      (managerId, _, layerShellId) <- handshake reader peer
      sendFrames peer [manageStart managerId]
      finishManage reader peer managerId
      sendFrames peer [newOutput managerId o1, manageStart managerId]
      ls1 <- receiveLayerShellOutputRequest reader peer layerShellId o1
      finishManageDefault reader peer managerId ls1
      sendFrames peer [encodedFrame o1 (Opcode 0) (pure ()), manageStart managerId]
      receiveExpectedRequest reader peer ls1 (Opcode 0) (pure ())
      receiveExpectedRequest reader peer o1 (Opcode 0) (pure ())
      finishManage reader peer managerId
      sendFrames peer [newOutput managerId o2, manageStart managerId]
      ls2 <- receiveLayerShellOutputRequest reader peer layerShellId o2
      finishManageDefault reader peer managerId ls2
      closeTransport peer
    (launches, drains) <- runPolicyWith idHook (windows (greedyView 2) >> spawn "startup") target mockDone []
    assertEqual
      "headless start, the hook views tag 2 once attached, headless again, then tag 2 returns"
      [Nothing, Just (2, oid o1), Nothing, Just (2, oid o2)]
      (map (currentScreenOf . drainAfter) drains)
    assertEqual "launches seen before each drain" [[], [], ["startup"], ["startup"]] (map drainLaunchesBefore drains)
    assertEqual "the hook launched once across detach and reattach" ["startup"] launches

testLaunchDetached :: Assertion
testLaunchDetached =
  withSystemTempDirectory "seki-launch" $ \dir -> do
    let fifo = dir <> "/go"
        started = dir <> "/started"
        done = dir <> "/done"
    createNamedPipe fifo 0o600
    launchDetached
      ("exec 3<> " <> fifo <> "; touch " <> started <> "; timeout 10 head -n 1 <&3 > /dev/null && touch " <> done)
    assertBool "the command has not finished when launchDetached returns" . not =<< fileExist done
    waitFor "the command to start" started
    fd <- openFd fifo WriteOnly defaultFileFlags{nonBlock = True}
    _ <- fdWrite fd "go\n"
    closeFd fd
    waitFor "the command to finish" done

{- | After an exec the new image never reaps the old one's children, so a
launched command must belong to init or a subreaper, not to seki.
-}
testLaunchNotChild :: Assertion
testLaunchNotChild =
  withSystemTempDirectory "seki-launch" $ \dir -> do
    let parent = dir <> "/parent"
    self <- getProcessID
    launchDetached
      ( "for _ in $(seq 1 50); do "
          <> "p=$(awk -F') ' '{print $2}' /proc/$$/stat | awk '{print $2}'); "
          <> "gp=$(awk -F') ' '{print $2}' \"/proc/$p/stat\" 2>/dev/null | awk '{print $2}'); "
          <> "[ \"$p\" != "
          <> show self
          <> " ] && [ \"$gp\" != "
          <> show self
          <> " ] && break; "
          <> "sleep 0.01; "
          <> "done; "
          <> "awk -F') ' '{print $2}' /proc/$$/stat | awk '{print $2}' > "
          <> parent
          <> ".tmp && mv "
          <> parent
          <> ".tmp "
          <> parent
      )
    waitFor "the command to record its parent" parent
    recorded <- readFile parent
    assertBool ("the command's parent " <> recorded <> " is not seki " <> show self) (read recorded /= toInteger self)

testLaunchOwnSession :: Assertion
testLaunchOwnSession =
  withSystemTempDirectory "seki-launch-session" $ \dir -> do
    selfPgid <- getProcessGroupID
    (launch, drain) <- newDetachedLauncher
    let first = dir <> "/first"
        second = dir <> "/second"
        record out =
          "awk -F') ' '{print $2}' /proc/$$/stat | awk '{print $3, $4}' > "
            <> out
            <> ".tmp && mv "
            <> out
            <> ".tmp "
            <> out
        parsePair path =
          words <$> readFile path >>= \case
            [pgidText, sidText] -> pure (read @Integer pgidText, read @Integer sidText)
            other -> assertFailure ("expected pgid and sid, got " <> show other)
    launch (record first)
    launch (record second)
    drain 5000000
    waitFor "the first command to record its process group and session" first
    waitFor "the second command to record its process group and session" second
    (pgid1, sid1) <- parsePair first
    (pgid2, sid2) <- parsePair second
    assertBool ("first command pgid " <> show pgid1 <> " differs from seki " <> show selfPgid) (pgid1 /= toInteger selfPgid)
    assertBool ("second command pgid " <> show pgid2 <> " differs from seki " <> show selfPgid) (pgid2 /= toInteger selfPgid)
    assertBool ("commands do not share a process group: " <> show (pgid1, pgid2)) (pgid1 /= pgid2)
    assertBool ("commands do not share a session: " <> show (sid1, sid2)) (sid1 /= sid2)

testLaunchClosesExtraFdsAndStdin :: Assertion
testLaunchClosesExtraFdsAndStdin =
  withSystemTempDirectory "seki-launch-fds" $ \dir -> do
    let leakedPath = dir <> "/secret"
        report = dir <> "/report"
    (launch, drain) <- newDetachedLauncher
    bracket (openFd leakedPath WriteOnly defaultFileFlags{creat = Just 0o600, cloexec = False}) closeFd $ \(Fd rawFd) -> do
      launch
        ( "{ readlink /proc/$$/fd/0 2>/dev/null || echo missing; "
            <> "if [ -e /proc/$$/fd/"
            <> show rawFd
            <> " ]; then echo leaked; else echo closed; fi; } > "
            <> report
            <> ".tmp && mv "
            <> report
            <> ".tmp "
            <> report
        )
      drain 5000000
      waitFor "the command to report its stdin and extra descriptor" report
      lines <$> readFile report >>= (@?= ["/dev/null", "closed"])

testLaunchIgnoresPathSh :: Assertion
testLaunchIgnoresPathSh =
  withSystemTempDirectory "seki-launch-path" $ \dir ->
    bracket (lookupEnv "PATH") (maybe (unsetEnv "PATH") (setEnv "PATH")) $ \oldPath -> do
      let binDir = dir <> "/bin"
          decoy = binDir <> "/sh"
          decoyHit = dir <> "/decoy-hit"
          done = dir <> "/done"
      (launch, drain) <- newDetachedLauncher
      createDirectory binDir
      writeFile decoy ("#!/bin/sh\ntouch '" <> decoyHit <> "'\nexit 1\n")
      setFileMode decoy 0o700
      setEnv "PATH" (binDir <> maybe "" (":" <>) oldPath)
      launch ("touch '" <> done <> "'")
      drain 5000000
      waitFor "the command to finish without using PATH sh" done
      fileExist decoyHit >>= assertBool "PATH sh decoy was not invoked" . not

testDetachedLauncherDrain :: Assertion
testDetachedLauncherDrain =
  withSystemTempDirectory "seki-launch-drain" $ \dir -> do
    let done = dir <> "/done"
    (launch, drain) <- newDetachedLauncher
    launch ("touch '" <> done <> "'")
    drain 5000000
    status <- try @IOException (getAnyProcessStatus False False)
    case status of
      Left e -> assertBool ("expected ECHILD after drain, got " <> show e) (fmap Errno (ioe_errno e) == Just eCHILD)
      Right other -> assertFailure ("expected outer shell to be reaped before drain returned, got " <> show other)
    waitFor "the detached command to finish" done

waitFor :: String -> FilePath -> Assertion
waitFor label path = go (2500 :: Int)
 where
  go 0 = assertFailure ("timed out waiting for " <> label)
  go n = fileExist path >>= \exists -> if exists then pure () else threadDelay 2000 >> go (n - 1)

{- | Run a policy over tags 1 to 3 against the mock, recording each manage
plan preparation and every launched command.
-}
runPolicy ::
  ConnectionTarget ->
  MVar (Either SomeException ()) ->
  [(RiverKeyBinding, Action Int Full ())] ->
  IO ([String], [Drain])
runPolicy = runPolicyWith idHook (pure ())

-- | 'runPolicy' with a manage hook and a startup hook.
runPolicyWith ::
  ManageHook Int Full ->
  Action Int Full () ->
  ConnectionTarget ->
  MVar (Either SomeException ()) ->
  [(RiverKeyBinding, Action Int Full ())] ->
  IO ([String], [Drain])
runPolicyWith hook startup target mockDone bindings = do
  launches <- newIORef []
  drains <- newIORef []
  policy <- expectRight =<< newPolicy (PolicyConfig [] [] Full [1, 2, 3] bindings defaultSceneStyle (record launches) hook startup [] Nothing (const (pure (Right ()))) (\_ -> pure ()))
  let handlers = policyRuntimeHandlers policy
      observed =
        handlers
          { prepareRiverManagePlan = \snapshot -> do
              before <- readPolicyState policy
              launchedBefore <- readIORef launches
              plan <- prepareRiverManagePlan handlers snapshot
              after <- readPolicyState policy
              record drains (Drain before after launchedBefore (nodeWindows snapshot))
              pure plan
          }
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit observed
  assertEqual "policy session lifecycle" (Right RiverEnded) =<< runRiverSession session
  expectMockSuccess mockDone
  (,) <$> readIORef launches <*> readIORef drains
 where
  record ref x = modifyIORef' ref (<> [x])

nodeWindows :: RiverRuntimeSnapshot -> [WindowId]
nodeWindows snapshot =
  [ wid (objectId (riverWindowObject w))
  | w <- riverInventoryWindows (riverRuntimeInventory snapshot)
  , isJust (riverWindowNode w)
  ]

-- | Complete a manage sequence and the render sequence river requires after it.
finishManage :: FrameReader -> Transport -> ObjectId -> IO ()
finishManage reader peer managerId = do
  consumeUntil reader peer managerId (Opcode 2)
  sendFrames peer [encodedFrame managerId (Opcode 3) (pure ())]
  consumeUntil reader peer managerId (Opcode 4)

finishManageDefault :: FrameReader -> Transport -> ObjectId -> ObjectId -> IO ()
finishManageDefault reader peer managerId layerShellOutput = do
  consumeUntil reader peer layerShellOutput (Opcode 1)
  finishManage reader peer managerId

consumeUntil :: FrameReader -> Transport -> ObjectId -> Opcode -> IO ()
consumeUntil reader peer sender opcode = do
  frame <- receiveFrame reader peer
  if rawFrameSender frame == sender && rawFrameOpcode frame == opcode
    then pure ()
    else do
      assertBool "scene requests belong to windows, nodes, or seats" (rawFrameSender frame /= sender)
      consumeUntil reader peer sender opcode

newWindow, newOutput, newSeat :: ObjectId -> ObjectId -> IO Char8.ByteString
newWindow managerId w = encodedFrame managerId (Opcode 6) (putNewId w)
newOutput managerId o = encodedFrame managerId (Opcode 7) (putNewId o)
newSeat managerId s = encodedFrame managerId (Opcode 8) (putNewId s)

outputPosition :: ObjectId -> Int32 -> Int32 -> IO Char8.ByteString
outputPosition o x y = encodedFrame o (Opcode 2) (putInt x >> putInt y)

manageStart :: ObjectId -> IO Char8.ByteString
manageStart managerId = encodedFrame managerId (Opcode 2) (pure ())

pressed :: ObjectId -> IO Char8.ByteString
pressed binding = encodedFrame binding (Opcode 0) (pure ())

keyBinding :: Word32 -> RiverKeyBinding
keyBinding keysym =
  RiverKeyBinding
    { riverKeyBindingKeysym = keysym
    , riverKeyBindingModifiers = River.RiverSeatV1ModifiersFlags 64
    , riverKeyBindingLayoutOverride = Nothing
    }

initialState :: CoreState Int Full
initialState = either (error . show) id (newCoreState Full [1, 2, 3])

empty :: Int -> Workspace Int Full
empty t = Workspace t Full Nothing

wid :: ObjectId -> WindowId
wid = WindowId . objectIdValue

oid :: ObjectId -> OutputId
oid = OutputId . objectIdValue

managed :: CoreState i l -> [WindowId]
managed st = sort (concatMap (integrate' . stack) allWs)
 where
  allWs = case coreWorkspaces st of
    HeadlessState hw -> headlessCurrent hw : headlessHidden hw
    AttachedState ss _ -> workspace (current ss) : map workspace (visible ss) ++ hidden ss

focused :: CoreState i l -> Maybe WindowId
focused st = case coreWorkspaces st of
  AttachedState ss _ -> peek ss
  HeadlessState{} -> Nothing

currentScreenOf :: CoreState i l -> Maybe (i, OutputId)
currentScreenOf st = case coreWorkspaces st of
  AttachedState ss _ -> Just (currentTag ss, output (current ss))
  HeadlessState{} -> Nothing

currentTagOf :: CoreState i l -> Maybe i
currentTagOf st = case coreWorkspaces st of
  AttachedState ss _ -> Just (currentTag ss)
  HeadlessState{} -> Nothing

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe xs = Just (last xs)

testInputChangeLog :: Assertion
testInputChangeLog = do
  logs <- newIORef []
  patternValue <- either (assertFailure . show) pure (compileDevicePattern "*")
  let rules = [InputRule patternValue Nothing [RepeatInfo 25 600]]
      config = PolicyConfig [] rules Full [1 :: Int] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\line -> modifyIORef' logs (<> [line]))
  policy <- expectRight =<< newPolicy config
  let manage input = void (prepareRiverManagePlan (policyRuntimeHandlers policy) (RiverRuntimeSnapshot emptyRiverInventory input []))
      inputLines = length . filter ("input: " `isPrefixOf`) <$> readIORef logs
  manage (InputUnavailable rules)
  manage (InputUnavailable rules)
  inputLines >>= assertEqual "unchanged input logs once" 1
  manage (InputAvailable emptyInputInventory)
  manage (InputAvailable emptyInputInventory)
  inputLines >>= assertEqual "a change logs once more" 2
  keyboard <- readyKeyboard
  let withKeyboard change = InputAvailable emptyInputInventory{inputDevices = Map.singleton (inputGeneration keyboard) (change keyboard)}
      feedback change = withKeyboard (\d -> d{inputXkb = (inputXkb d){xkbCurrent = change (xkbCurrent (inputXkb d))}})
  manage (withKeyboard id)
  inputLines >>= assertEqual "a new device logs" 3
  manage (feedback (\current -> current{xkbLayout = Just (1, Just "Japanese")}))
  manage (feedback (\current -> current{xkbCapsLock = Just True}))
  inputLines >>= assertEqual "layout and lock feedback does not log" 3
  manage (withKeyboard (\d -> d{inputResults = Map.singleton RepeatInfoKey (SettingResult (RepeatInfo 25 600) 0 Nothing Nothing SettingSent)}))
  inputLines >>= assertEqual "a setting result logs" 4
 where
  readyKeyboard = do
    (table, _) <- expectRight (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
    (_, object) <- expectRight (allocateClientObject Input.riverInputDeviceV1Interface 2 table)
    let device = InputGeneration 0
        events = [Input.RiverInputDeviceV1Name "keyboard", Input.RiverInputDeviceV1Type Input.RiverInputDeviceV1TypeEnumKeyboard, Input.RiverInputDeviceV1Done]
    maybe (assertFailure "missing device") pure (Map.lookup device (inputDevices (foldl (flip (updateInput device)) (discoverInput object emptyInputInventory) events)))

testExternalManage :: Assertion
testExternalManage = do
  launches <- newIORef []
  let config = PolicyConfig [] [] Full [1 :: Int] [] defaultSceneStyle (\marker -> modifyIORef' launches (<> [marker])) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ())
  policy <- expectRight =<< newPolicy config
  let handlers = policyRuntimeHandlers policy
      producer = policyIngress policy
      snapshot = RiverRuntimeSnapshot emptyRiverInventory (InputUnavailable []) []
  mapM_ (\n -> External.submitExternal producer (ExternalInput (spawn (show n)) Nothing) >>= assertEqual "accepted" External.Accepted) [1 .. 33 :: Int]
  receipt <- newEmptyTMVarIO
  External.submitExternal producer (ExternalInput (pure ()) (Just receipt)) >>= assertEqual "receipt command accepted" External.Accepted
  atomically (tryReadTMVar receipt) >>= assertEqual "acceptance is not application" Nothing
  readIORef launches >>= assertEqual "producer did not run actions" []
  _ <- prepareRiverRenderPlan handlers snapshot
  readIORef launches >>= assertEqual "render did not drain commands" []
  _ <- prepareRiverManagePlan handlers snapshot
  readIORef launches >>= assertEqual "first manage batch" (map show [1 .. 32 :: Int])
  atomically (tryReadTMVar receipt) >>= assertEqual "later batch still pending" Nothing
  _ <- prepareRiverManagePlan handlers snapshot
  readIORef launches >>= assertEqual "next manage completes finite burst" (map show [1 .. 33 :: Int])
  atomically (tryReadTMVar receipt) >>= assertEqual "applied no-op has monotonic revision" (Just 2)

testRestartQueuedCommand, testRestartRacingCommand :: Assertion
testRestartQueuedCommand = restartHandover (\filler late -> replicateM_ 31 filler >> late) (const (pure ()))
testRestartRacingCommand = restartHandover (\_ _ -> pure ()) id

{- | Restart a direct runtime while one more accepted command waits, either
queued behind the restart's batch or submitted from the target check, which
runs once the batch has been taken. River must see no stop until a later
manage sequence has applied that command.
-}
restartHandover :: (IO () -> IO () -> IO ()) -> (IO () -> IO ()) -> Assertion
restartHandover queued duringCheck =
  withRuntimePair $ \target peer -> do
    mockDone <- runMock $ flip onException (closeTransport peer) $ do
      reader <- newFrameReader
      (managerId, _, _) <- handshake reader peer
      let send opcode = sendFrames peer [encodedFrame managerId (Opcode opcode) (pure ())]
          expectRequest label opcode = do
            frame <- receiveFrame reader peer
            assertEqual "manager sender" managerId (rawFrameSender frame)
            if rawFrameOpcode frame == manageDirty then expectRequest label opcode else assertEqual label (Opcode opcode) (rawFrameOpcode frame)
      send 2
      expectRequest "the restart's manage sequence finishes" 2
      send 3
      expectRequest "no stop while an accepted command waits" 4
      send 2
      expectRequest "the next manage sequence finishes" 2
      expectRequest "stop follows once the queue is empty" 0
      send 1
      expectRequest "the finished manager is destroyed" 1
    checking <- newIORef (pure ())
    policy <- expectRight =<< newPolicy (recordedTargetConfig (\_ -> join (atomicModifyIORef' checking (pure (),)) >> pure (Right ())) (\_ -> pure ()))
    receipt <- newEmptyTMVarIO
    let submit input = External.submitExternal (policyIngress policy) input >>= assertEqual "accepted" External.Accepted
        late = submit (ExternalInput (spawnOnce "late") (Just receipt))
    writeIORef checking (duringCheck late)
    session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (policyRuntimeHandlers policy)
    submit (ExternalInput restart Nothing)
    queued (submit (ExternalInput (pure ()) Nothing)) late
    result <- runRiverSession session
    expectMockSuccess mockDone
    assertEqual "the session stopped for the restart" (Right RiverStopped) result
    atomically (tryReadTMVar receipt) >>= assertEqual "the waiting command's receipt" (Just 2)
    saved <- readRestoreState policy
    assertEqual "the waiting command's saved effect" (Set.singleton "late") (savedSpawnedOnce saved)
    External.submitExternal (policyIngress policy) (ExternalInput (pure ()) Nothing) >>= assertEqual "admission after the stop" External.IngressClosed
 where
  manageDirty = Opcode 3

testRestartRefusedWhileDraining :: Assertion
testRestartRefusedWhileDraining = do
  answers <- newIORef [Right (), Left TargetUnrecorded]
  logs <- newIORef []
  let check _ =
        atomicModifyIORef' answers (\case answer : rest -> (rest, Just answer); [] -> ([], Nothing))
          >>= maybe (assertFailure "the refused target was checked again") pure
  policy <- expectRight =<< newPolicy (recordedTargetConfig check (\line -> modifyIORef' logs (<> [line])))
  submitAll policy (restart : replicate 32 (pure ()))
  replicateM_ 4 (manageHeadless policy)
  readIORef answers >>= assertEqual "both checks ran" []
  readIORef logs >>= assertEqual "one refusal is logged" ["restart refused: no executable path was recorded at startup"]
  submitAll policy [pure ()]

testExitWhileDraining :: Assertion
testExitWhileDraining = do
  checks <- newIORef (0 :: Int)
  policy <- expectRight =<< newPolicy (recordedTargetConfig (\_ -> modifyIORef' checks (+ 1) >> pure (Right ())) (\_ -> pure ()))
  submitAll policy (restart : replicate 31 (pure ()) <> [exitSession])
  replicateM_ 3 (manageHeadless policy)
  readIORef checks >>= assertEqual "the target is checked only before the exit" 1
  submitAll policy [pure ()]

recordedTargetConfig :: (RestartTarget -> IO (Either RestartRefusal ())) -> (String -> IO ()) -> PolicyConfig Int Full
recordedTargetConfig = PolicyConfig [] [] Full [1, 2, 3] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing

submitAll :: Policy Int Full -> [Action Int Full ()] -> Assertion
submitAll policy = mapM_ (\action -> External.submitExternal (policyIngress policy) (ExternalInput action Nothing) >>= assertEqual "accepted" External.Accepted)

manageHeadless :: Policy Int Full -> IO ()
manageHeadless policy = void (prepareRiverManagePlan (policyRuntimeHandlers policy) (RiverRuntimeSnapshot emptyRiverInventory (InputUnavailable []) []))
