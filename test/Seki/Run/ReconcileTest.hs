{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.ReconcileTest (tests) where

import Control.Exception (onException)
import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Seki.Internal.Core.Action (sendMessage, windows)
import Seki.Internal.Core.Geometry (Point (..), mkRect, mkSize)
import Seki.Internal.Core.Layout (ChangeLayout (..), SizePolicy (..), (|||))
import Seki.Internal.Core.ManageHook (idHook)
import Seki.Internal.Core.Scene (DesiredScene (..), Placement (..), defaultSceneStyle)
import Seki.Internal.Core.StackSet (OutputId (..), Screen (..), StackSet (..), WindowId (..), view)
import Seki.Internal.Core.State (CoreState (..), Workspaces (..))
import Seki.Internal.Layout.Full (Full (..))
import Seki.Internal.Layout.Tall (Tall (..))
import Seki.Protocol.RiverLayerShellV1 qualified as LayerShell
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Run.Inventory (RiverDimensionsHint (..), addRiverWindow, applyRiverWindowEvent, attachRiverWindowNode, emptyRiverInventory)
import Seki.Run.MockRiver (callbackDoneFrame, encodedFrame, expectMockSuccess, expectRight, handshake, newFrameReader, objectWithId, receiveExpectedRequest, receiveFrame, receiveGlobalBind, receiveKeyBindingRequest, receiveLayerShellOutputRequest, receiveLayerShellSeatRequest, receiveNewIdRequest, receiveRuntimeBinds, receiveStartupRequests, registryGlobalFrame, requireObjectId, runMock, sendFrames, withRuntimePair)
import Seki.Run.Phase (PhaseOp (..), inspectPhaseM)
import Seki.Run.Policy (PolicyConfig (..), newPolicy, policyRuntimeHandlers, readPolicyState)
import Seki.Run.Reconcile (clampToHint, emptyReconcileState, reconcileManage, reconcileRender)
import Seki.Run.Runtime (RenderOutcome (..), RiverExit (..), RiverInputSnapshot (..), RiverLayerFocus (..), RiverRuntimeSnapshot (..), RiverSeatBindings (..), openRiverSessionAt, runRiverSession)
import Seki.Run.Xkb (RiverKeyBinding (..))
import Seki.Wire.Arguments (DecodeResult (..), getNewId, getObject, getUint, putInt, putNewId, putNullableObject, putObject, putUint, runCompleteArgumentDecoder)
import Seki.Wire.Connection.ObjectTable (defaultObjectLimit)
import Seki.Wire.Transport (closeTransport)
import Seki.Wire.Types (Opcode (..), RawFrame (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "scene protocol reconciliation"
    [ testCase "serializes proposals, restores focus, accepts client size mismatch, and honors fullscreen but not maximize or minimize requests" testSettlement
    , testCase "retains omitted dimensions across layouts, clips an oversized commit while its proposal is pending, and prunes a pending close" testLayouts
    , testCase "respects layer focus and recovers on every focus_none report" testLayerFocus
    , testCase "focuses the window again after river unlocks the session" testUnlockFocus
    , testCase "flags a single Tall window tiled on every edge" testSingleTall
    , testCase "reconciles per-output backdrops, handles shell-surface clicks, resets cursor shape, and tears down cleanly" testOutputBackdrop
    , testCase "plans a new tile's proposal, reveal, and focus without a connection" testPurePlans
    , testGroup
        "Tolerate proposals"
        [ testCase "no hint, or a hint of zeros, leaves the tile size" $ do
            clampToHint Nothing (size 300 200) @?= size 300 200
            clampToHint (Just (RiverDimensionsHint 0 0 0 0)) (size 300 200) @?= size 300 200
        , testCase "each axis grows to its minimum" $
            clampToHint (Just (RiverDimensionsHint 400 0 0 0)) (size 300 200) @?= size 400 200
        , testCase "each axis shrinks to a nonzero maximum" $
            clampToHint (Just (RiverDimensionsHint 0 0 0 150)) (size 300 200) @?= size 300 150
        , testCase "a size inside the bounds stays" $
            clampToHint (Just (RiverDimensionsHint 100 100 500 500)) (size 300 200) @?= size 300 200
        , testCase "both bounds apply on different axes at once" $
            clampToHint (Just (RiverDimensionsHint 350 10 600 120)) (size 300 200) @?= size 350 120
        ]
    ]
 where
  size w h = either (error . show) id (mkSize w h)

testPurePlans :: Assertion
testPurePlans = do
  window <- objectWithId 0xff000030 River.riverWindowV1Interface
  node <- objectWithId 0xff000031 River.riverNodeV1Interface
  seat <- objectWithId 0xff000032 River.riverSeatV1Interface
  layerSeat <- objectWithId 0xff000033 LayerShell.riverLayerShellSeatV1Interface
  tile <- expectRight (mkSize 96 76 >>= mkRect (Point 2 22))
  unsettled <- expectRight (addRiverWindow window emptyRiverInventory >>= attachRiverWindowNode window node)
  settled <- expectRight (applyRiverWindowEvent window (River.RiverWindowV1Dimensions 96 76) unsettled)
  let windowId = WindowId 0xff000030
      scene =
        DesiredScene
          { sceneWindows = Map.singleton windowId (Placed Crop tile)
          , sceneWindowOrder = [windowId]
          , sceneRaiseOrder = []
          , sceneStacking = [windowId]
          , sceneFocus = Just windowId
          , sceneOutput = Nothing
          , scenePointerOp = Nothing
          }
      snapshot inventory = RiverRuntimeSnapshot inventory (InputUnavailable []) [RiverSeatBindings seat layerSeat 0 RiverLayerFocusNone [] [] Nothing]
      (proposed, firstManage) = reconcileManage False scene (snapshot unsettled) emptyReconcileState
      (hidden, firstRender) = reconcileRender defaultSceneStyle scene (snapshot unsettled) proposed
      (shown, secondRender) = reconcileRender defaultSceneStyle scene (snapshot settled) hidden
      (_, secondManage) = reconcileManage False scene (snapshot settled) shown
  inspectPhaseM firstManage
    @?= (
          [ UseWindowSsd window
          , SetWindowCapabilities window River.RiverWindowV1CapabilitiesFlagsFullscreen
          , SetWindowTiled window (River.RiverWindowV1EdgesFlags 15)
          , ProposeWindowDimensions window 96 76
          , ClearFocus seat
          ]
        , ()
        )
  inspectPhaseM firstRender @?= ([PlaceNodeTop node, HideWindow window], RenderOutcome False)
  inspectPhaseM secondRender
    @?= (
          [ SetNodePosition node 2 22
          , SetWindowContentClipBox window 0 0 96 76
          , SetWindowBorders window (River.RiverWindowV1EdgesFlags 15) 2 0 0x80000000 0xffffffff 0xffffffff
          , ShowWindow window
          ]
        , RenderOutcome True
        )
  inspectPhaseM secondManage @?= ([FocusWindow seat window], ())

testSettlement :: Assertion
testSettlement = withRuntimePair $ \target peer -> do
  window <- requireObjectId 0xff000030
  output <- requireObjectId 0xff000031
  seat <- requireObjectId 0xff000032
  policy <- expectRight =<< newPolicy (PolicyConfig [] [] Full [1 :: Int] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ()))
  done <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (manager, _, layerShell) <- handshake reader peer
    let request sender opcode args = receiveExpectedRequest reader peer sender (Opcode opcode) args
        event sender opcode args = encodedFrame sender (Opcode opcode) args
        start = sendFrames peer [event manager 2 (pure ())]
        render = sendFrames peer [event manager 3 (pure ())]
        area ls width = event ls 0 (putInt (-100) >> putInt 20 >> putInt width >> putInt 80)
        dimensions width = event window 2 (putInt width >> putInt 76)
        clip width = request window 22 (putInt 0 >> putInt 0 >> putInt width >> putInt 76)
        manageEnd ls = request ls 1 (pure ()) >> request manager 2 (pure ())
        dirty = request manager 3 (pure ())
        border = request window 8 (putUint 15 >> putInt 2 >> putUint 0 >> putUint 0x80000000 >> putUint 0xffffffff >> putUint 0xffffffff)
    sendFrames peer [event manager 6 (putNewId window), event manager 7 (putNewId output), event manager 8 (putNewId seat)]
    node <- receiveNewIdRequest reader peer window (Opcode 2)
    ls <- receiveLayerShellOutputRequest reader peer layerShell output
    sendFrames peer [event output 2 (putInt 0 >> putInt 0), event output 3 (putInt 1000 >> putInt 1000)]
    _ <- receiveLayerShellSeatRequest reader peer layerShell seat
    let stack = request node 2 (pure ())
        position = request node 1 (putInt (-98) >> putInt 22)
    sendFrames peer [dimensions 96, area ls 100]
    start
    request window 7 (pure ())
    request window 14 (putUint 4)
    request window 9 (putUint 15)
    request window 3 (putInt 96 >> putInt 76)
    request ls 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    render
    stack
    request window 4 (pure ())
    request manager 4 (pure ())
    sendFrames peer [area ls 120]
    start
    manageEnd ls
    render

    request manager 4 (pure ())
    sendFrames peer [dimensions 96]
    render
    position
    clip 116

    border
    request window 5 (pure ())
    request manager 4 (pure ())
    dirty
    start
    request window 3 (putInt 116 >> putInt 76)
    request ls 1 (pure ())
    request seat 1 (putObject window)
    request manager 2 (pure ())
    render

    request manager 4 (pure ())
    sendFrames peer [dimensions 116]
    render
    position

    request manager 4 (pure ())
    sendFrames peer [area ls 140]
    start
    request window 3 (putInt 136 >> putInt 76)
    manageEnd ls
    render
    clip 136

    request manager 4 (pure ())
    sendFrames peer [dimensions 130]
    render
    position

    request manager 4 (pure ())
    start
    manageEnd ls
    render

    request manager 4 (pure ())
    sendFrames peer [area ls 200]
    start
    request window 3 (putInt 196 >> putInt 76)
    manageEnd ls
    render
    clip 196
    request manager 4 (pure ())
    sendFrames peer [area ls 220]
    start
    manageEnd ls
    render
    clip 216
    request manager 4 (pure ())
    sendFrames peer [area ls 200]
    start
    manageEnd ls
    render
    clip 196
    request manager 4 (pure ())
    sendFrames peer [area ls 0]
    start
    request ls 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    render
    request window 4 (pure ())
    request manager 4 (pure ())
    sendFrames peer [dimensions 196]
    render
    request manager 4 (pure ())
    sendFrames peer [area ls 200]
    start
    manageEnd ls
    render
    position
    request window 5 (pure ())
    request manager 4 (pure ())
    dirty
    start
    request ls 1 (pure ())
    request seat 1 (putObject window)
    request manager 2 (pure ())
    render
    request manager 4 (pure ())
    unsupportedBefore <- readPolicyState policy
    sendFrames
      peer
      [ event window 7 (putObject seat)
      , event window 8 (putObject seat >> putUint 15)
      , event window 9 (putInt 4 >> putInt 5)
      , event window 10 (pure ())
      , event window 11 (pure ())
      , event window 14 (pure ())
      ]
    start
    manageEnd ls
    unsupportedAfter <- readPolicyState policy
    unsupportedAfter @?= unsupportedBefore
    render
    request manager 4 (pure ())
    sendFrames peer [event window 12 (putNullableObject Nothing)]
    start
    request window 19 (putObject output)
    request window 17 (pure ())
    manageEnd ls
    fullscreen <- readPolicyState policy
    coreFullscreen fullscreen @?= Set.singleton (WindowId 0xff000030)
    render
    request manager 4 (pure ())
    sendFrames peer [event window 13 (pure ())]
    start
    request window 20 (pure ())
    request window 18 (pure ())
    request window 3 (putInt 196 >> putInt 76)
    request ls 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    sendFrames peer [dimensions 196]
    render
    position
    request manager 4 (pure ())
    dirty
    start
    request ls 1 (pure ())
    request seat 1 (putObject window)
    request manager 2 (pure ())
    render
    request manager 4 (pure ())
    sendFrames peer [event window 0 (pure ()), event manager 6 (putNewId window)]
    request node 0 (pure ())
    request window 0 (pure ())
    replacementNode <- receiveNewIdRequest reader peer window (Opcode 2)
    start
    request window 7 (pure ())
    request window 14 (putUint 4)
    request window 9 (putUint 15)
    request window 3 (putInt 196 >> putInt 76)
    request ls 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    render
    request replacementNode 2 (pure ())
    request window 4 (pure ())
    request manager 4 (pure ())
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (policyRuntimeHandlers policy)
  result <- runRiverSession session
  expectMockSuccess done
  result @?= Right RiverEnded

testLayerFocus :: Assertion
testLayerFocus = withRuntimePair $ \target peer -> do
  window <- requireObjectId 0xff000040
  output <- requireObjectId 0xff000041
  seat <- requireObjectId 0xff000042
  done <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (manager, xkb, layerShell) <- handshake reader peer
    let request sender opcode args = receiveExpectedRequest reader peer sender (Opcode opcode) args
        event sender opcode args = encodedFrame sender (Opcode opcode) args
        start = sendFrames peer [event manager 2 (pure ())]
        render = sendFrames peer [event manager 3 (pure ())]
        border focused = request window 8 (putUint 15 >> putInt 2 >> mapM_ putUint (if focused then [0, 0x80000000, 0xffffffff, 0xffffffff] else [0x40000000, 0x40000000, 0x40000000, 0xffffffff]))
    sendFrames peer [event manager 6 (putNewId window), event manager 7 (putNewId output), event manager 8 (putNewId seat)]
    node <- receiveNewIdRequest reader peer window (Opcode 2)
    ls <- receiveLayerShellOutputRequest reader peer layerShell output
    sendFrames peer [event output 2 (putInt 0 >> putInt 0), event output 3 (putInt 1000 >> putInt 1000)]
    layerSeat <- receiveLayerShellSeatRequest reader peer layerShell seat
    layoutBinding <- receiveKeyBindingRequest reader peer xkb seat layoutKey
    focusBinding <- receiveKeyBindingRequest reader peer xkb seat focusKey
    let stack = request node 2 (pure ())
        manageEnd = request ls 1 (pure ()) >> request manager 2 (pure ())
        renderEnd = request manager 4 (pure ())
        layer opcode = sendFrames peer [event layerSeat opcode (pure ())]
        focusedManage = request ls 1 (pure ()) >> request seat 1 (putObject window) >> request manager 2 (pure ())
    sendFrames peer [event ls 0 (putInt 0 >> putInt 0 >> putInt 100 >> putInt 80)]
    start
    request layoutBinding 2 (pure ())
    request focusBinding 2 (pure ())
    request window 7 (pure ())
    request window 14 (putUint 4)
    request window 9 (putUint 15)
    request window 3 (putInt 96 >> putInt 76)
    request ls 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    sendFrames peer [event window 2 (putInt 96 >> putInt 76)]
    render
    request node 1 (putInt 2 >> putInt 2)
    request window 22 (putInt 0 >> putInt 0 >> putInt 96 >> putInt 76)
    stack
    border True
    request window 5 (pure ())
    request manager 4 (pure ())
    request manager 3 (pure ())
    start
    focusedManage
    render
    renderEnd
    layer 0
    start
    manageEnd
    render

    border False
    request manager 4 (pure ())
    sendFrames peer [event focusBinding 0 (pure ())]
    start
    manageEnd
    render
    renderEnd
    sendFrames peer [event seat 4 (putObject window)]
    start
    manageEnd
    render
    renderEnd
    layer 2
    start
    focusedManage
    render

    border True
    request manager 4 (pure ())
    layer 2
    start
    focusedManage
    render
    renderEnd
    layer 1
    start
    manageEnd
    render

    border False
    request manager 4 (pure ())
    sendFrames peer [event layoutBinding 0 (pure ())]
    start
    manageEnd
    render
    renderEnd
    sendFrames peer [event focusBinding 0 (pure ())]
    start
    focusedManage
    render

    border True
    request manager 4 (pure ())
    layer 2
    start
    focusedManage
    render
    renderEnd
    closeTransport peer
  policy <- expectRight =<< newPolicy (PolicyConfig [] [] Full [1 :: Int] [(layoutKey, sendMessage NextLayout), (focusKey, windows id)] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ()))
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (policyRuntimeHandlers policy)
  result <- runRiverSession session
  expectMockSuccess done
  result @?= Right RiverEnded
 where
  layoutKey = RiverKeyBinding 0x61 (River.RiverSeatV1ModifiersFlags 0) Nothing
  focusKey = RiverKeyBinding 0x62 (River.RiverSeatV1ModifiersFlags 0) Nothing

testLayouts :: Assertion
testLayouts = withRuntimePair $ \target peer -> do
  w1 <- requireObjectId 0xff000050
  w2 <- requireObjectId 0xff000051
  output <- requireObjectId 0xff000052
  seat <- requireObjectId 0xff000053
  done <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (manager, xkb, layerShell) <- handshake reader peer
    let request sender opcode args = receiveExpectedRequest reader peer sender (Opcode opcode) args
        event sender opcode args = encodedFrame sender (Opcode opcode) args
        start = sendFrames peer [event manager 2 (pure ())]
        render = sendFrames peer [event manager 3 (pure ())]
        end = request manager 4 (pure ())
        dirty = request manager 3 (pure ())
        dimensions w width = event w 2 (putInt width >> putInt 96)
        proposal w width = request w 3 (putInt width >> putInt 96)
        border w focused = request w 8 (putUint 15 >> putInt 2 >> mapM_ putUint (if focused then [0, 0x80000000, 0xffffffff, 0xffffffff] else [0x40000000, 0x40000000, 0x40000000, 0xffffffff]))
    sendFrames peer [event manager 6 (putNewId w1), event manager 6 (putNewId w2), event manager 7 (putNewId output), event manager 8 (putNewId seat)]
    n1 <- receiveNewIdRequest reader peer w1 (Opcode 2)
    n2 <- receiveNewIdRequest reader peer w2 (Opcode 2)
    ls <- receiveLayerShellOutputRequest reader peer layerShell output
    sendFrames peer [event output 2 (putInt 0 >> putInt 0), event output 3 (putInt 1000 >> putInt 1000)]
    _ <- receiveLayerShellSeatRequest reader peer layerShell seat
    [cycleBinding, hideBinding, showBinding] <- mapM (receiveKeyBindingRequest reader peer xkb seat) keys
    let manageEnd = request ls 1 (pure ()) >> request manager 2 (pure ())
        focusedManage w = request ls 1 (pure ()) >> request seat 1 (putObject w) >> request manager 2 (pure ())
        clearedManage = request ls 1 (pure ()) >> request seat 3 (pure ()) >> request manager 2 (pure ())
        position n x = request n 1 (putInt x >> putInt 2)
        clip w width = request w 22 (putInt 0 >> putInt 0 >> putInt width >> putInt 96)
        top n = request n 2 (pure ())
        press binding = sendFrames peer [event binding 0 (pure ())]
    sendFrames peer [event ls 0 (putInt 0 >> putInt 0 >> putInt 200 >> putInt 100)]
    start
    mapM_ (\binding -> request binding 2 (pure ())) [cycleBinding, hideBinding, showBinding]
    mapM_ (\w -> request w 7 (pure ()) >> request w 14 (putUint 4)) [w1, w2]
    mapM_ (\w -> request w 9 (putUint 15)) [w1, w2]
    mapM_ (\w -> proposal w 96) [w1, w2]
    clearedManage
    render
    top n2
    top n1
    mapM_ (\w -> request w 4 (pure ())) [w1, w2]
    end
    sendFrames peer [dimensions w1 96, dimensions w2 96]
    render
    position n1 102
    position n2 2
    clip w1 96
    clip w2 96
    top n1
    top n2
    border w1 False
    border w2 True
    mapM_ (\w -> request w 5 (pure ())) [w1, w2]
    end
    dirty
    start
    focusedManage w2
    render
    end
    press cycleBinding
    start
    proposal w2 196
    manageEnd
    render
    clip w2 196
    request w1 4 (pure ())
    end
    sendFrames peer [dimensions w2 196]
    render
    position n2 2
    end
    press cycleBinding
    start
    proposal w2 96
    manageEnd
    render
    position n1 102
    clip w2 96
    request w1 5 (pure ())
    end
    sendFrames peer [event w2 0 (pure ())]
    request n2 0 (pure ())
    request w2 0 (pure ())
    start
    proposal w1 196
    focusedManage w1
    render
    position n1 2
    clip w1 196
    top n1
    border w1 True
    end
    sendFrames peer [dimensions w1 196]
    render
    position n1 2
    end
    press hideBinding
    start
    clearedManage
    render
    request w1 4 (pure ())
    end
    press showBinding
    start
    manageEnd
    render
    position n1 2
    request w1 5 (pure ())
    end
    dirty
    start
    focusedManage w1
    render
    end
    closeTransport peer
  let actions = zip keys [sendMessage NextLayout, windows (view 2), windows (view 1)]
  policy <- expectRight =<< newPolicy (PolicyConfig [] [] (Tall 1 0.03 0.5 ||| Full) [1 :: Int, 2] actions defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ()))
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (policyRuntimeHandlers policy)
  result <- runRiverSession session
  expectMockSuccess done
  result @?= Right RiverEnded
 where
  keys = [RiverKeyBinding key (River.RiverSeatV1ModifiersFlags 0) Nothing | key <- [0x61, 0x62, 0x63]]

{- | River clears every seat's keyboard focus when the session unlocks, then
sends @session_unlocked@ and a manage sequence. Keyboard input reaches no
window until the window manager focuses one again.
-}
testUnlockFocus :: Assertion
testUnlockFocus = withRuntimePair $ \target peer -> do
  window <- requireObjectId 0xff000050
  output <- requireObjectId 0xff000051
  seat <- requireObjectId 0xff000052
  done <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (manager, _, layerShell) <- handshake reader peer
    let request sender opcode args = receiveExpectedRequest reader peer sender (Opcode opcode) args
        event sender opcode args = encodedFrame sender (Opcode opcode) args
        start = sendFrames peer [event manager 2 (pure ())]
        render = sendFrames peer [event manager 3 (pure ())]
    sendFrames peer [event manager 6 (putNewId window), event manager 7 (putNewId output), event manager 8 (putNewId seat)]
    node <- receiveNewIdRequest reader peer window (Opcode 2)
    ls <- receiveLayerShellOutputRequest reader peer layerShell output
    sendFrames peer [event output 2 (putInt 0 >> putInt 0), event output 3 (putInt 1000 >> putInt 1000)]
    _ <- receiveLayerShellSeatRequest reader peer layerShell seat
    let manageEnd = request ls 1 (pure ()) >> request manager 2 (pure ())
        focusedManage = request ls 1 (pure ()) >> request seat 1 (putObject window) >> request manager 2 (pure ())
        renderEnd = request manager 4 (pure ())
    sendFrames peer [event ls 0 (putInt 0 >> putInt 0 >> putInt 100 >> putInt 80)]
    start
    request window 7 (pure ())
    request window 14 (putUint 4)
    request window 9 (putUint 15)
    request window 3 (putInt 96 >> putInt 76)
    request ls 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    sendFrames peer [event window 2 (putInt 96 >> putInt 76)]
    render
    request node 1 (putInt 2 >> putInt 2)
    request window 22 (putInt 0 >> putInt 0 >> putInt 96 >> putInt 76)
    request node 2 (pure ())
    request window 8 (putUint 15 >> putInt 2 >> mapM_ putUint [0, 0x80000000, 0xffffffff, 0xffffffff])
    request window 5 (pure ())
    request manager 4 (pure ())
    request manager 3 (pure ())
    start
    focusedManage
    render
    renderEnd
    sendFrames peer [event manager 4 (pure ())]
    start
    manageEnd
    render
    renderEnd
    sendFrames peer [event manager 5 (pure ())]
    start
    focusedManage
    render
    renderEnd
    closeTransport peer
  policy <- expectRight =<< newPolicy (PolicyConfig [] [] Full [1 :: Int] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ()))
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (policyRuntimeHandlers policy)
  result <- runRiverSession session
  expectMockSuccess done
  result @?= Right RiverEnded

testSingleTall :: Assertion
testSingleTall = withRuntimePair $ \target peer -> do
  window <- requireObjectId 0xff000060
  output <- requireObjectId 0xff000061
  seat <- requireObjectId 0xff000062
  done <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (manager, _, layerShell) <- handshake reader peer
    let request sender opcode args = receiveExpectedRequest reader peer sender (Opcode opcode) args
        event sender opcode args = encodedFrame sender (Opcode opcode) args
    sendFrames peer [event manager 6 (putNewId window), event manager 7 (putNewId output), event manager 8 (putNewId seat)]
    node <- receiveNewIdRequest reader peer window (Opcode 2)
    ls <- receiveLayerShellOutputRequest reader peer layerShell output
    sendFrames peer [event output 2 (putInt 0 >> putInt 0), event output 3 (putInt 1000 >> putInt 1000)]
    _ <- receiveLayerShellSeatRequest reader peer layerShell seat
    sendFrames peer [event ls 0 (putInt 0 >> putInt 0 >> putInt 200 >> putInt 100), event manager 2 (pure ())]
    request window 7 (pure ())
    request window 14 (putUint 4)
    request window 9 (putUint 15)
    request window 3 (putInt 196 >> putInt 96)
    request ls 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    sendFrames peer [event manager 3 (pure ())]
    request node 2 (pure ())
    request window 4 (pure ())
    request manager 4 (pure ())
    closeTransport peer
  policy <- expectRight =<< newPolicy (PolicyConfig [] [] (Tall 1 0.03 0.5) [1 :: Int] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ()))
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (policyRuntimeHandlers policy)
  result <- runRiverSession session
  expectMockSuccess done
  result @?= Right RiverEnded

testOutputBackdrop :: Assertion
testOutputBackdrop = withRuntimePair $ \target peer -> do
  window <- requireObjectId 0xff000070
  out1 <- requireObjectId 0xff000071
  out2 <- requireObjectId 0xff000072
  seat <- requireObjectId 0xff000073
  staleShell <- requireObjectId 0x00009999
  policy <- expectRight =<< newPolicy (PolicyConfig [] [] Full [1 :: Int, 2] [] defaultSceneStyle (\_ -> pure ()) idHook (pure ()) [] Nothing (const (pure (Right ()))) (\_ -> pure ()))
  done <- runMock $ flip onException (closeTransport peer) $ do
    reader <- newFrameReader
    (registry, callback) <- receiveStartupRequests reader peer
    sendFrames
      peer
      [ registryGlobalFrame registry 7 "river_window_manager_v1" 4
      , registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3
      , registryGlobalFrame registry 9 "river_layer_shell_v1" 1
      , registryGlobalFrame registry 10 "wl_compositor" 6
      , registryGlobalFrame registry 11 "wp_viewporter" 1
      , registryGlobalFrame registry 12 "wp_single_pixel_buffer_manager_v1" 1
      , registryGlobalFrame registry 13 "wp_cursor_shape_manager_v1" 2
      , registryGlobalFrame registry 14 "wl_seat" 9
      , callbackDoneFrame callback 1
      ]
    (manager, _, layerShell) <- receiveRuntimeBinds reader peer
    compositor <- receiveGlobalBind reader peer "compositor" 10 "wl_compositor" 4
    viewporter <- receiveGlobalBind reader peer "viewporter" 11 "wp_viewporter" 1
    singlePixel <- receiveGlobalBind reader peer "single pixel" 12 "wp_single_pixel_buffer_manager_v1" 1
    transparentBuf <- receiveNewIdAndUints reader peer singlePixel (Opcode 1) [0, 0, 0, 0]
    cursorMgr <- receiveGlobalBind reader peer "cursor shape" 13 "wp_cursor_shape_manager_v1" 1
    let request sender opcode args = receiveExpectedRequest reader peer sender (Opcode opcode) args
        event sender opcode args = encodedFrame sender (Opcode opcode) args
        start = sendFrames peer [event manager 2 (pure ())]
        render = sendFrames peer [event manager 3 (pure ())]
        border focused = request window 8 (putUint 15 >> putInt 2 >> mapM_ putUint (if focused then [0, 0x80000000, 0xffffffff, 0xffffffff] else [0x40000000, 0x40000000, 0x40000000, 0xffffffff]))
        receiveBackdrop = do
          surf <- receiveNewIdRequest reader peer compositor (Opcode 0)
          shell <- receiveNewIdAndObject reader peer manager (Opcode 5) surf
          bdNode <- receiveNewIdRequest reader peer shell (Opcode 1)
          vp <- receiveNewIdAndObject reader peer viewporter (Opcode 1) surf
          pure (surf, shell, bdNode, vp)
        expectBackdropMap (surf, shell, bdNode, vp) place pos (w, h) = do
          if place then request bdNode 3 (pure ()) else pure ()
          case pos of
            Just (x, y) -> request bdNode 1 (putInt x >> putInt y)
            Nothing -> pure ()
          request shell 2 (pure ())
          request surf 1 (putNullableObject (Just transparentBuf) >> putInt 0 >> putInt 0)
          request vp 2 (putInt w >> putInt h)
          request surf 6 (pure ())
        expectBackdropUnmap (surf, shell, _, vp) = do
          request shell 2 (pure ())
          request surf 1 (putNullableObject Nothing >> putInt 0 >> putInt 0)
          request vp 2 (putInt (-1) >> putInt (-1))
          request surf 6 (pure ())
    sendFrames
      peer
      [ event manager 6 (putNewId window)
      , event manager 7 (putNewId out1)
      , event manager 7 (putNewId out2)
      , event manager 8 (putNewId seat)
      ]
    node <- receiveNewIdRequest reader peer window (Opcode 2)
    ls1 <- receiveLayerShellOutputRequest reader peer layerShell out1
    bd1@(_, _, _, _) <- receiveBackdrop
    ls2 <- receiveLayerShellOutputRequest reader peer layerShell out2
    bd2@(bdSurf2, bdShell2, bdNode2, bdVp2) <- receiveBackdrop
    layerSeat <- receiveLayerShellSeatRequest reader peer layerShell seat
    sendFrames peer [event seat 1 (putUint 14)]
    wlSeat <- receiveGlobalBind reader peer "wl_seat" 14 "wl_seat" 5
    sendFrames peer [event wlSeat 0 (putUint 1)]
    wlPtr <- receiveNewIdRequest reader peer wlSeat (Opcode 0)
    cursorDev <- receiveNewIdAndObject reader peer cursorMgr (Opcode 1) wlPtr
    sendFrames
      peer
      [ event out1 2 (putInt 0 >> putInt 0)
      , event out1 3 (putInt 800 >> putInt 600)
      , event out2 2 (putInt 800 >> putInt 0)
      , event out2 3 (putInt 800 >> putInt 600)
      , event ls1 0 (putInt 0 >> putInt 0 >> putInt 800 >> putInt 600)
      , event ls2 0 (putInt 800 >> putInt 0 >> putInt 800 >> putInt 600)
      ]
    start
    request window 7 (pure ())
    request window 14 (putUint 4)
    request window 9 (putUint 15)
    request window 3 (putInt 796 >> putInt 596)
    request ls1 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    sendFrames peer [event window 2 (putInt 796 >> putInt 596)]
    render
    request node 1 (putInt 2 >> putInt 2)
    request window 22 (putInt 0 >> putInt 0 >> putInt 796 >> putInt 596)
    expectBackdropMap bd1 True (Just (0, 0)) (800, 600)
    expectBackdropMap bd2 True (Just (800, 0)) (800, 600)
    request node 2 (pure ())
    border True
    request window 5 (pure ())
    request manager 4 (pure ())
    request manager 3 (pure ())
    start
    request ls1 1 (pure ())
    request seat 1 (putObject window)
    request manager 2 (pure ())
    render
    request manager 4 (pure ())
    -- Entering the backdrop surface resets the cursor shape to default.
    sendFrames peer [event wlPtr 0 (putUint 42 >> putObject bdSurf2 >> putInt 256 >> putInt 512)]
    request cursorDev 1 (putUint 42 >> putUint 1)
    -- Clicking empty output 2 focuses output 2, updates default layer-shell output, clears keyboard focus, and unfocuses window borders.
    sendFrames peer [event seat 5 (putObject bdShell2)]
    start
    request ls2 1 (pure ())
    request seat 3 (pure ())
    request manager 2 (pure ())
    afterEmptyClick <- readPolicyState policy
    case coreWorkspaces afterEmptyClick of
      AttachedState ss _ -> output (current ss) @?= OutputId 0xff000072
      HeadlessState _ -> assertFailure "expected attached state after empty-output click"
    render
    border False
    request manager 4 (pure ())
    -- Clicking output 1's backdrop reclaims non-exclusive layer focus and refocuses window on output 1.
    sendFrames peer [event layerSeat 1 (pure ())]
    start
    request ls2 1 (pure ())
    request manager 2 (pure ())
    render
    request manager 4 (pure ())
    let (_, bdShell1, _, _) = bd1
    sendFrames peer [event seat 5 (putObject bdShell1), event seat 5 (putObject staleShell)]
    start
    request ls1 1 (pure ())
    request seat 1 (putObject window)
    request manager 2 (pure ())
    render
    border True
    request manager 4 (pure ())
    -- Zero usable area unmaps output 2's backdrop; positive usable area remaps it without re-placing at bottom.
    sendFrames peer [event ls2 0 (putInt 800 >> putInt 0 >> putInt 0 >> putInt 600)]
    start
    request ls1 1 (pure ())
    request manager 2 (pure ())
    render
    expectBackdropUnmap bd2
    request manager 4 (pure ())
    sendFrames peer [event ls2 0 (putInt 800 >> putInt 32 >> putInt 800 >> putInt 568)]
    start
    request ls1 1 (pure ())
    request manager 2 (pure ())
    render
    expectBackdropMap bd2 False (Just (800, 32)) (800, 568)
    request manager 4 (pure ())
    -- Removing output 2 and seat 1 tears down backdrop and cursor objects in dependency order.
    sendFrames peer [event out2 0 (pure ()), event seat 0 (pure ())]
    request bdVp2 0 (pure ())
    request bdNode2 0 (pure ())
    request bdShell2 0 (pure ())
    request bdSurf2 0 (pure ())
    request ls2 0 (pure ())
    request out2 0 (pure ())
    request cursorDev 0 (pure ())
    request wlPtr 1 (pure ())
    request wlSeat 3 (pure ())
    request layerSeat 0 (pure ())
    request seat 0 (pure ())
    closeTransport peer
  session <- expectRight =<< openRiverSessionAt target defaultObjectLimit (policyRuntimeHandlers policy)
  result <- runRiverSession session
  expectMockSuccess done
  result @?= Right RiverEnded
 where
  receiveNewIdAndObject reader peer sender opcode expectedObject = do
    frame <- receiveFrame reader peer
    assertEqual "sender" sender (rawFrameSender frame)
    assertEqual "opcode" opcode (rawFrameOpcode frame)
    case runCompleteArgumentDecoder ((,) <$> getNewId <*> getObject) (rawFramePayload frame) ([] :: [()]) of
      Done (newId, actualObj) remaining []
        | ByteString.null remaining -> do
            assertEqual "referenced object" expectedObject actualObj
            pure newId
      other -> assertFailure ("unexpected new_id+object payload: " <> show other)
  receiveNewIdAndUints reader peer sender opcode expectedUints = do
    frame <- receiveFrame reader peer
    assertEqual "sender" sender (rawFrameSender frame)
    assertEqual "opcode" opcode (rawFrameOpcode frame)
    case runCompleteArgumentDecoder ((,) <$> getNewId <*> mapM (const getUint) expectedUints) (rawFramePayload frame) ([] :: [()]) of
      Done (newId, actualUints) remaining []
        | ByteString.null remaining -> do
            assertEqual "uint arguments" expectedUints actualUints
            pure newId
      other -> assertFailure ("unexpected new_id+uints payload: " <> show other)
