{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Seki.Wire.Connection.DispatchTest (tests) where

import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (ErrorCall (..), IOException, MaskingState (..), SomeException, bracket, getMaskingState, onException, throwIO, try)
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isNothing)
import Data.Word (Word32)
import Network.Socket (Family (AF_UNIX), Socket, SocketType (Stream), close, defaultProtocol, socketPair, withFdSocket)
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Wire.Arguments (ArgumentEncoder, getFd, putArray, putNewId, putObject, putString, putUint, runArgumentEncoder)
import Seki.Wire.Binding (EventDecoder (..), Interface (..), RequestEncoder (..))
import Seki.Wire.Codec (encodeFrame)
import Seki.Wire.Connection (
  Connection,
  ConnectionError (..),
  DispatchResult (..),
  DispatchedEvent (..),
  closeConnection,
  dispatchNextEvent,
  eventRoute,
  eventRouteWithServerObjects,
  newConnection,
  registerEventRoute,
  serverObjectRoute,
  submitNewObjectRequest,
  submitNewObjectRequestWithRoute,
  submitRequest,
  wlDisplayEventRoute,
 )
import Seki.Wire.Connection.Buffer (ReceiveBufferError (..))
import Seki.Wire.Connection.Event (EventPreparationError (..))
import Seki.Wire.Connection.ObjectTable (Object, ObjectLimit, ObjectTableError (..), defaultObjectLimit, makeObjectLimit, objectId)
import Seki.Wire.Connection.Request (RequestPreparationError (..))
import Seki.Wire.Transport (
  ConnectionTarget (InheritedSocket),
  OwnedFd,
  ReceivedChunk (..),
  Transport,
  adoptFd,
  closeOwnedFd,
  closeTransport,
  openTransport,
  receiveChunk,
  sendMessage,
  withOwnedFd,
 )
import Seki.Wire.Types (ObjectId, Opcode (..), RawFrame (..), mkObjectId, objectIdValue)
import System.Posix.IO (closeFd, createPipe, dup)
import System.Posix.IO.ByteString (fdRead, fdWrite)
import System.Posix.Types (Fd (..))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

data DescriptorTarget

tests :: TestTree
tests =
  testGroup
    "Wayland connection dispatch"
    [ testCase "dispatches a typed callback and retires its sender" testCallbackDispatch
    , testCase "publishes a new object and route atomically" testAtomicRoute
    , testCase "does not publish a route after preparation failure" testRouteRollback
    , testCase "handles delete_id and reuses the released ID" testDeleteIdDispatch
    , testCase "makes wl_display.error terminal" testDisplayError
    , testCase "rejects an event without a registered route" testMissingRoute
    , testCase "drops an event for an object awaiting delete_id and closes its descriptor" testRetiredObjectEvent
    , testCase "rejects an event after a server destructor event before delete_id" testEventAfterDestructorEventRejected
    , testCase "rejects an event for an object after its delete_id" testReleasedObjectEvent
    , testCase "rejects a dropped event that introduces a server-created object" testRetiredObjectNewId
    , testCase "drains coalesced events in stream order" testCoalescedEvents
    , testCase "transfers an incoming descriptor to its handler" testIncomingDescriptor
    , testCase "allows a handler to submit a follow-up request" testHandlerSubmission
    , testCase "registers and routes a server-created object atomically" testServerObjectRoute
    , testCase "bounds retired server objects and routes under monotonic ID churn" testServerObjectMonotonicChurn
    , testCase "rejects an unhandled server-created object" testMissingServerObjectRoute
    , testCase "reports clean EOF idempotently" testCleanEof
    , testCase "drains delivered events before a reset as clean EOF" testResetAfterEvent
    , testCase "rejects a partial frame before a reset as at EOF" testResetAfterPartialFrame
    , testCase "drains delivered events after a send to a closed peer" testSendAfterPeerClose
    , testCase "completes a mock registry synchronization" testRegistrySync
    , testCase "runs creation callbacks, event handlers, and forked threads unmasked" testHandlerMaskingState
    , testCase "allows requests and close while awaiting missing event descriptors" testCloseUnblocksAwaitingArgumentFds
    , testCase "allows requests and close while awaiting descriptors for a retired object" testCloseUnblocksRetiredAwaitingArgumentFds
    , testCase "drops an event whose sender is retired while awaiting descriptors" testConcurrentDestructorWhileAwaitingArgumentFds
    , testCase "maps close during receiveNextFrame to ConnectionClosed" testCloseUnblocksReceiveNextFrame
    , testCase "drains incoming events while a concurrent request is blocked on a full send buffer" testDispatchProgressesWhileSendBlocked
    , testCase "closeConnection unblocks a request stalled on a full send buffer" testCloseUnblocksBlockedSend
    , testCase "marks connection failure before closing resources when a handler throws" testHandlerExceptionMarksFailedBeforeClose
    ]

testCallbackDispatch :: Assertion
testCallbackDispatch =
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    handled <- newEmptyMVar
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute
        connection
        Wayland.wlCallbackInterface
        callback
        (eventRoute Wayland.decodeWlCallbackEvent (\_ event -> putMVar handled event))
    sendEvent peer (objectId callback) (Opcode 0) (putUint 41) []
    assertEqual
      "dispatch metadata"
      (Right (EventDispatched (DispatchedEvent (objectId callback) "wl_callback" "done" (Opcode 0))))
      =<< dispatchNextEvent connection
    assertEqual "typed callback" (Wayland.WlCallbackDone 41) =<< takeMVar handled
    assertEqual
      "destructor event retired callback"
      (Left (ConnectionRequestError (RequestObjectError (ObjectNotActive (objectId callback)))))
      =<< submitRequest
        connection
        Wayland.wlCallbackInterface
        callback
        (RequestEncoder "invalid" (Opcode 0) 1 False (pure ()))

testAtomicRoute :: Assertion
testAtomicRoute =
  withConnectionPair $ \connection display peer -> do
    handled <- newEmptyMVar
    callback <-
      expectRight
        =<< submitNewObjectRequestWithRoute
          connection
          Wayland.wlDisplayInterface
          display
          Wayland.wlCallbackInterface
          1
          (Wayland.encodeWlDisplaySync . objectId)
          (eventRoute Wayland.decodeWlCallbackEvent (\_ event -> putMVar handled event))
    drainClientFrame peer 12
    sendEvent peer (objectId callback) (Opcode 0) (putUint 9) []
    expectDispatched =<< dispatchNextEvent connection
    assertEqual "atomic route handler" (Wayland.WlCallbackDone 9) =<< takeMVar handled

testRouteRollback :: Assertion
testRouteRollback =
  withConnectionPair $ \connection display peer -> do
    let route = eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> pure ())
    assertEqual
      "preparation failure"
      (Left (ConnectionRequestError (UnsupportedRequestVersion "wl_display" "future_sync" 2 1)))
      =<< submitNewObjectRequestWithRoute
        connection
        Wayland.wlDisplayInterface
        display
        Wayland.wlCallbackInterface
        1
        (RequestEncoder "future_sync" (Opcode 0) 2 False . putNewId . objectId)
        route
    callback <- createCallback connection display peer
    assertEqual "failed route was not installed" (Right ()) =<< registerEventRoute connection Wayland.wlCallbackInterface callback route
    assertEqual "failed transaction did not consume ID" 2 (objectIdValue (objectId callback))

testDeleteIdDispatch :: Assertion
testDeleteIdDispatch =
  withConnectionPair $ \connection display peer -> do
    displayEvent <- newEmptyMVar
    assertEqual
      "register display"
      (Right ())
      =<< registerEventRoute connection Wayland.wlDisplayInterface display (wlDisplayEventRoute (\_ event -> putMVar displayEvent event))
    callback <- createCallback connection display peer
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute connection Wayland.wlCallbackInterface callback (eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> pure ()))
    sendEvent peer (objectId callback) (Opcode 0) (putUint 0) []
    expectDispatched =<< dispatchNextEvent connection
    let deletedId = objectIdValue (objectId callback)
    sendEvent peer (objectId display) (Opcode 1) (putUint deletedId) []
    expectDispatched =<< dispatchNextEvent connection
    assertEqual "typed delete_id" (Wayland.WlDisplayDeleteId deletedId) =<< takeMVar displayEvent
    reused <- createCallback connection display peer
    assertEqual "released ID reused" (objectId callback) (objectId reused)

testDisplayError :: Assertion
testDisplayError =
  withConnectionPair $ \connection display peer -> do
    handlerCalled <- newIORef False
    assertEqual
      "register display"
      (Right ())
      =<< registerEventRoute connection Wayland.wlDisplayInterface display (wlDisplayEventRoute (\_ _ -> writeIORef handlerCalled True))
    sendEvent peer (objectId display) (Opcode 0) (putObject (objectId display) >> putUint 3 >> putString "fatal") []
    let expected = ConnectionDisplayError (objectId display) 3 (Just "wl_display") "fatal"
    assertEqual "fatal display error" (Left expected) =<< dispatchNextEvent connection
    assertEqual "handler not invoked" False =<< readIORef handlerCalled
    assertEqual
      "display failure is terminal"
      (Left expected)
      =<< submitRequest
        connection
        Wayland.wlDisplayInterface
        display
        (RequestEncoder "after_error" (Opcode 0) 1 False (pure ()))

testMissingRoute :: Assertion
testMissingRoute =
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    sendEvent peer (objectId callback) (Opcode 0) (putUint 0) []
    let expected = ConnectionEventRouteMissing (objectId callback)
    assertEqual "missing route" (Left expected) =<< dispatchNextEvent connection
    assertEqual
      "failure is terminal"
      (Left expected)
      =<< submitRequest
        connection
        Wayland.wlDisplayInterface
        display
        (RequestEncoder "after_failure" (Opcode 0) 1 False (pure ()))

testRetiredObjectEvent :: Assertion
testRetiredObjectEvent =
  withConnectionPair $ \connection display peer -> do
    targetHandled <- newIORef False
    target <- createDescriptorTarget connection display peer (\_ _ -> writeIORef targetHandled True)
    destroyDescriptorTarget connection target peer
    callback <- createCallback connection display peer
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute connection Wayland.wlCallbackInterface callback (eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> pure ()))
    (readDescriptor, writeDescriptor) <- createPipe
    outgoing <- dup readDescriptor >>= adoptFd
    sendEvent peer (objectId target) (Opcode 0) (pure ()) [outgoing]
    sendEvent peer (objectId callback) (Opcode 0) (putUint 5) []
    assertEqual
      "dispatch skips the retired object's event"
      (Right (EventDispatched (DispatchedEvent (objectId callback) "wl_callback" "done" (Opcode 0))))
      =<< dispatchNextEvent connection
    assertEqual "retired handler not invoked" False =<< readIORef targetHandled
    closeFd readDescriptor
    written <- try @IOException (fdWrite writeDescriptor (ByteString.singleton 0x5a))
    closeFd writeDescriptor
    assertEqual "dropped descriptor closed" True (either (const True) (const False) written)

testEventAfterDestructorEventRejected :: Assertion
testEventAfterDestructorEventRejected =
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute connection Wayland.wlCallbackInterface callback (eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> pure ()))
    sendEvent peer (objectId callback) (Opcode 0) (putUint 1) []
    expectDispatched =<< dispatchNextEvent connection
    -- Before wl_display.delete_id arrives, another event on the same callback is a protocol error.
    sendEvent peer (objectId callback) (Opcode 0) (putUint 2) []
    assertEqual
      "post-destructor event rejected"
      (Left (ConnectionEventError (EventObjectError (ObjectNotActive (objectId callback)))))
      =<< dispatchNextEvent connection

testReleasedObjectEvent :: Assertion
testReleasedObjectEvent =
  withConnectionPair $ \connection display peer -> do
    assertEqual
      "register display"
      (Right ())
      =<< registerEventRoute connection Wayland.wlDisplayInterface display (wlDisplayEventRoute (\_ _ -> pure ()))
    target <- createDescriptorTarget connection display peer (\_ _ -> pure ())
    destroyDescriptorTarget connection target peer
    sendEvent peer (objectId display) (Opcode 1) (putUint (objectIdValue (objectId target))) []
    expectDispatched =<< dispatchNextEvent connection
    sendEvent peer (objectId target) (Opcode 0) (pure ()) []
    assertEqual "released ID" (Left (ConnectionEventRouteMissing (objectId target))) =<< dispatchNextEvent connection

testRetiredObjectNewId :: Assertion
testRetiredObjectNewId =
  withConnectionPair $ \connection display peer -> do
    manager <-
      expectRight
        =<< submitNewObjectRequestWithRoute
          connection
          Wayland.wlDisplayInterface
          display
          River.riverWindowManagerV1Interface
          4
          (RequestEncoder "create_manager" (Opcode 1) 1 False . putNewId . objectId)
          (eventRoute River.decodeRiverWindowManagerV1Event (\_ _ -> pure ()))
    drainClientFrame peer 12
    assertEqual "destroy manager" (Right ()) =<< submitRequest connection River.riverWindowManagerV1Interface manager River.encodeRiverWindowManagerV1Destroy
    drainClientFrame peer 8
    serverId <- requireObjectId 0xff000003
    sendEvent peer (objectId manager) (Opcode 6) (putNewId serverId) []
    assertEqual "untracked child" (Left (ConnectionServerObjectRoutesMismatch [serverId] [])) =<< dispatchNextEvent connection

createDescriptorTarget ::
  Connection ->
  Object Wayland.WlDisplay ->
  Transport ->
  (Object DescriptorTarget -> OwnedFd -> IO ()) ->
  IO (Object DescriptorTarget)
createDescriptorTarget connection display peer handler = do
  target <-
    expectRight
      =<< submitNewObjectRequestWithRoute
        connection
        Wayland.wlDisplayInterface
        display
        descriptorTargetInterface
        1
        (RequestEncoder "create_target" (Opcode 1) 1 False . putNewId . objectId)
        (eventRoute decodeDescriptorEvent handler)
  drainClientFrame peer 12
  pure target

destroyDescriptorTarget :: Connection -> Object DescriptorTarget -> Transport -> IO ()
destroyDescriptorTarget connection target peer = do
  assertEqual "destroy target" (Right ()) =<< submitRequest connection descriptorTargetInterface target (RequestEncoder "destroy" (Opcode 0) 1 True (pure ()))
  drainClientFrame peer 8

testCoalescedEvents :: Assertion
testCoalescedEvents =
  withConnectionPair $ \connection display peer -> do
    registry <-
      expectRight
        =<< submitNewObjectRequest
          connection
          Wayland.wlDisplayInterface
          display
          Wayland.wlRegistryInterface
          1
          (Wayland.encodeWlDisplayGetRegistry . objectId)
    drainClientFrame peer 12
    handled <- newIORef []
    assertEqual
      "register registry"
      (Right ())
      =<< registerEventRoute
        connection
        Wayland.wlRegistryInterface
        registry
        (eventRoute Wayland.decodeWlRegistryEvent (\_ event -> modifyIORef' handled (<> [event])))
    first <- encodedFrame (objectId registry) (Opcode 0) (putUint 7 >> putString "first" >> putUint 1)
    second <- encodedFrame (objectId registry) (Opcode 1) (putUint 7)
    assertEqual "send coalesced events" (Right ()) =<< sendMessage peer (first <> second) []
    expectDispatched =<< dispatchNextEvent connection
    expectDispatched =<< dispatchNextEvent connection
    assertEqual
      "handler order"
      [Wayland.WlRegistryGlobal 7 "first" 1, Wayland.WlRegistryGlobalRemove 7]
      =<< readIORef handled

testIncomingDescriptor :: Assertion
testIncomingDescriptor =
  withPipe $ \readDescriptor writeDescriptor ->
    withConnectionPair $ \connection display peer -> do
      target <-
        expectRight
          =<< submitNewObjectRequest
            connection
            Wayland.wlDisplayInterface
            display
            descriptorTargetInterface
            1
            (RequestEncoder "create_target" (Opcode 1) 1 False . putNewId . objectId)
      drainClientFrame peer 12
      handled <- newEmptyMVar
      assertEqual
        "register descriptor target"
        (Right ())
        =<< registerEventRoute
          connection
          descriptorTargetInterface
          target
          ( eventRoute
              decodeDescriptorEvent
              ( \_ descriptor -> do
                  value <- withOwnedFd descriptor (`fdRead` 1)
                  void (closeOwnedFd descriptor)
                  putMVar handled value
              )
          )
      void (fdWrite writeDescriptor (ByteString.singleton 0x5a))
      outgoing <- dup readDescriptor >>= adoptFd
      sendEvent peer (objectId target) (Opcode 0) (pure ()) [outgoing]
      expectDispatched =<< dispatchNextEvent connection
      assertEqual "descriptor contents" (Right (ByteString.singleton 0x5a)) =<< takeMVar handled

testHandlerSubmission :: Assertion
testHandlerSubmission =
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    submitted <- newEmptyMVar
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute
        connection
        Wayland.wlCallbackInterface
        callback
        ( eventRoute
            Wayland.decodeWlCallbackEvent
            ( \_ _ ->
                submitRequest
                  connection
                  Wayland.wlDisplayInterface
                  display
                  (RequestEncoder "follow_up" (Opcode 0) 1 False (pure ()))
                  >>= putMVar submitted
            )
        )
    sendEvent peer (objectId callback) (Opcode 0) (putUint 0) []
    expectDispatched =<< dispatchNextEvent connection
    assertEqual "handler submission" (Right ()) =<< takeMVar submitted
    drainClientFrame peer 8

testServerObjectRoute :: Assertion
testServerObjectRoute =
  withConnectionPair $ \connection display peer -> do
    creationOrder <- newIORef ([] :: [String])
    createdWindow <- newEmptyMVar
    windowEvent <- newEmptyMVar
    let windowRoute =
          eventRoute
            River.decodeRiverWindowV1Event
            (\_ event -> modifyIORef' creationOrder (<> ["window"]) >> putMVar windowEvent event)
        selectRoutes event = case event of
          River.RiverWindowManagerV1Window newWindow ->
            [ serverObjectRoute
                newWindow
                River.riverWindowV1Interface
                windowRoute
                (\window -> modifyIORef' creationOrder (<> ["created"]) >> putMVar createdWindow window)
            ]
          _ -> []
        managerRoute =
          eventRouteWithServerObjects
            River.decodeRiverWindowManagerV1Event
            selectRoutes
            (\_ _ -> modifyIORef' creationOrder (<> ["manager"]))
    manager <-
      expectRight
        =<< submitNewObjectRequestWithRoute
          connection
          Wayland.wlDisplayInterface
          display
          River.riverWindowManagerV1Interface
          4
          (RequestEncoder "create_manager" (Opcode 1) 1 False . putNewId . objectId)
          managerRoute
    drainClientFrame peer 12
    serverId <- requireObjectId 0xff000001
    sendEvent peer (objectId manager) (Opcode 6) (putNewId serverId) []
    expectDispatched =<< dispatchNextEvent connection
    window <- takeMVar createdWindow
    assertEqual "registered server ID" serverId (objectId window)
    assertEqual "creation precedes parent handler" ["created", "manager"] =<< readIORef creationOrder
    sendEvent peer serverId (Opcode 17) (putString "stable-window") []
    expectDispatched =<< dispatchNextEvent connection
    assertEqual "typed child route" (River.RiverWindowV1Identifier "stable-window") =<< takeMVar windowEvent
    assertEqual "child handler order" ["created", "manager", "window"] =<< readIORef creationOrder

testServerObjectMonotonicChurn :: Assertion
testServerObjectMonotonicChurn = do
  limit <- expectRight (makeObjectLimit 4)
  withConnectionPairWithLimit limit $ \connection display peer -> do
    createdWindow <- newEmptyMVar
    let windowRoute = eventRoute River.decodeRiverWindowV1Event (\_ _ -> pure ())
        selectRoutes event = case event of
          River.RiverWindowManagerV1Window newWindow ->
            [serverObjectRoute newWindow River.riverWindowV1Interface windowRoute (putMVar createdWindow)]
          _ -> []
        managerRoute =
          eventRouteWithServerObjects
            River.decodeRiverWindowManagerV1Event
            selectRoutes
            (\_ _ -> pure ())
    manager <-
      expectRight
        =<< submitNewObjectRequestWithRoute
          connection
          Wayland.wlDisplayInterface
          display
          River.riverWindowManagerV1Interface
          4
          (RequestEncoder "create_manager" (Opcode 1) 1 False . putNewId . objectId)
          managerRoute
    drainClientFrame peer 12
    -- Create and destroy 10 distinct server-created windows, exceeding ObjectLimit 4.
    oldestId <- requireObjectId 0xff000001
    newestId <- requireObjectId 0xff00000a
    ids <- mapM (requireObjectId . (0xff000001 +)) [0 .. 9]
    mapM_
      ( \sid -> do
          sendEvent peer (objectId manager) (Opcode 6) (putNewId sid) []
          expectDispatched =<< dispatchNextEvent connection
          window <- takeMVar createdWindow
          assertEqual "destroy server window" (Right ()) =<< submitRequest connection River.riverWindowV1Interface window River.encodeRiverWindowV1Destroy
          drainClientFrame peer 8
      )
      ids
    -- A late event on the most recently retired server object is still dropped.
    callback <- createCallback connection display peer
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute connection Wayland.wlCallbackInterface callback (eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> pure ()))
    sendEvent peer newestId (Opcode 17) (putString "late-event") []
    sendEvent peer (objectId callback) (Opcode 0) (putUint 99) []
    assertEqual
      "recent retired server event dropped"
      (Right (EventDispatched (DispatchedEvent (objectId callback) "wl_callback" "done" (Opcode 0))))
      =<< dispatchNextEvent connection
    -- An event on an evicted oldest retired server object has no retained route.
    sendEvent peer oldestId (Opcode 17) (putString "evicted-event") []
    assertEqual
      "evicted retired server route pruned"
      (Left (ConnectionEventRouteMissing oldestId))
      =<< dispatchNextEvent connection

testMissingServerObjectRoute :: Assertion
testMissingServerObjectRoute =
  withConnectionPair $ \connection display peer -> do
    manager <-
      expectRight
        =<< submitNewObjectRequestWithRoute
          connection
          Wayland.wlDisplayInterface
          display
          River.riverWindowManagerV1Interface
          4
          (RequestEncoder "create_manager" (Opcode 1) 1 False . putNewId . objectId)
          (eventRoute River.decodeRiverWindowManagerV1Event (\_ _ -> pure ()))
    drainClientFrame peer 12
    serverId <- requireObjectId 0xff000002
    sendEvent peer (objectId manager) (Opcode 6) (putNewId serverId) []
    let expected = ConnectionServerObjectRoutesMismatch [serverId] []
    assertEqual "missing server route" (Left expected) =<< dispatchNextEvent connection
    assertEqual
      "route failure is terminal"
      (Left expected)
      =<< submitRequest
        connection
        Wayland.wlDisplayInterface
        display
        (RequestEncoder "after_failure" (Opcode 0) 1 False (pure ()))

testCleanEof :: Assertion
testCleanEof =
  withConnectionPair $ \connection display peer -> do
    closeTransport peer
    assertEqual "first EOF" (Right DispatchFinished) =<< dispatchNextEvent connection
    assertEqual "repeated EOF" (Right DispatchFinished) =<< dispatchNextEvent connection
    assertEqual
      "requests rejected"
      (Left ConnectionClosed)
      =<< submitRequest
        connection
        Wayland.wlDisplayInterface
        display
        (RequestEncoder "after_eof" (Opcode 0) 1 False (pure ()))

testResetAfterEvent :: Assertion
testResetAfterEvent =
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    handled <- newEmptyMVar
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute
        connection
        Wayland.wlCallbackInterface
        callback
        (eventRoute Wayland.decodeWlCallbackEvent (\_ event -> putMVar handled event))
    sendUnreadRequest connection display
    sendEvent peer (objectId callback) (Opcode 0) (putUint 41) []
    closeTransport peer
    expectDispatched =<< dispatchNextEvent connection
    assertEqual "delivered event" (Wayland.WlCallbackDone 41) =<< takeMVar handled
    assertEqual "reset ends the stream" (Right DispatchFinished) =<< dispatchNextEvent connection

testResetAfterPartialFrame :: Assertion
testResetAfterPartialFrame = do
  assertEqual "partial frame at clean EOF" truncatedHeader =<< partialFrameOutcome False
  assertEqual "partial frame at reset" truncatedHeader =<< partialFrameOutcome True
 where
  truncatedHeader = Left (ConnectionReceiveBufferError (TruncatedFrameAtEof 5 3))
  partialFrameOutcome leaveRequestUnread =
    withConnectionPair $ \connection display peer -> do
      when leaveRequestUnread (sendUnreadRequest connection display)
      frame <- encodedFrame (objectId display) (Opcode 0) (putUint 41)
      assertEqual "send partial frame" (Right ()) =<< sendMessage peer (ByteString.take 5 frame) []
      closeTransport peer
      dispatchNextEvent connection

testSendAfterPeerClose :: Assertion
testSendAfterPeerClose =
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    handled <- newEmptyMVar
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute
        connection
        Wayland.wlCallbackInterface
        callback
        (eventRoute Wayland.decodeWlCallbackEvent (\_ event -> putMVar handled event))
    sendEvent peer (objectId callback) (Opcode 0) (putUint 41) []
    closeTransport peer
    sendUnreadRequest connection display
    expectDispatched =<< dispatchNextEvent connection
    assertEqual "delivered event" (Wayland.WlCallbackDone 41) =<< takeMVar handled
    assertEqual "closed peer ends the stream" (Right DispatchFinished) =<< dispatchNextEvent connection

sendUnreadRequest :: Connection -> Object Wayland.WlDisplay -> IO ()
sendUnreadRequest connection display =
  void . expectRight
    =<< submitNewObjectRequest
      connection
      Wayland.wlDisplayInterface
      display
      Wayland.wlCallbackInterface
      1
      (Wayland.encodeWlDisplaySync . objectId)

testRegistrySync :: Assertion
testRegistrySync =
  withConnectionPair $ \connection display peer -> do
    globals <- newIORef []
    syncDone <- newEmptyMVar
    registry <-
      expectRight
        =<< submitNewObjectRequestWithRoute
          connection
          Wayland.wlDisplayInterface
          display
          Wayland.wlRegistryInterface
          1
          (Wayland.encodeWlDisplayGetRegistry . objectId)
          (eventRoute Wayland.decodeWlRegistryEvent (\_ event -> modifyIORef' globals (<> [event])))
    drainClientFrame peer 12
    callback <-
      expectRight
        =<< submitNewObjectRequestWithRoute
          connection
          Wayland.wlDisplayInterface
          display
          Wayland.wlCallbackInterface
          1
          (Wayland.encodeWlDisplaySync . objectId)
          (eventRoute Wayland.decodeWlCallbackEvent (\_ event -> putMVar syncDone event))
    drainClientFrame peer 12
    firstGlobal <- encodedFrame (objectId registry) (Opcode 0) (putUint 4 >> putString "wl_compositor" >> putUint 6)
    secondGlobal <- encodedFrame (objectId registry) (Opcode 0) (putUint 8 >> putString "wl_seat" >> putUint 9)
    barrier <- encodedFrame (objectId callback) (Opcode 0) (putUint 73)
    assertEqual "send registry burst" (Right ()) =<< sendMessage peer (firstGlobal <> secondGlobal <> barrier) []
    expectDispatched =<< dispatchNextEvent connection
    expectDispatched =<< dispatchNextEvent connection
    expectDispatched =<< dispatchNextEvent connection
    assertEqual
      "registry catalog"
      [ Wayland.WlRegistryGlobal 4 "wl_compositor" 6
      , Wayland.WlRegistryGlobal 8 "wl_seat" 9
      ]
      =<< readIORef globals
    assertEqual "sync barrier" (Wayland.WlCallbackDone 73) =<< takeMVar syncDone

testHandlerMaskingState :: Assertion
testHandlerMaskingState =
  withConnectionPair $ \connection display peer -> do
    createdMask <- newEmptyMVar
    handlerMask <- newEmptyMVar
    forkedMask <- newEmptyMVar
    let windowRoute = eventRoute River.decodeRiverWindowV1Event (\_ _ -> pure ())
        selectRoutes event = case event of
          River.RiverWindowManagerV1Window newWindow ->
            [ serverObjectRoute
                newWindow
                River.riverWindowV1Interface
                windowRoute
                (\_ -> getMaskingState >>= putMVar createdMask)
            ]
          _ -> []
        managerRoute =
          eventRouteWithServerObjects
            River.decodeRiverWindowManagerV1Event
            selectRoutes
            ( \_ _ -> do
                getMaskingState >>= putMVar handlerMask
                void (forkIO (getMaskingState >>= putMVar forkedMask))
            )
    manager <-
      expectRight
        =<< submitNewObjectRequestWithRoute
          connection
          Wayland.wlDisplayInterface
          display
          River.riverWindowManagerV1Interface
          4
          (RequestEncoder "create_manager" (Opcode 1) 1 False . putNewId . objectId)
          managerRoute
    drainClientFrame peer 12
    serverId <- requireObjectId 0xff000010
    sendEvent peer (objectId manager) (Opcode 6) (putNewId serverId) []
    expectDispatched =<< dispatchNextEvent connection
    assertEqual "creation callback masking state" Unmasked =<< takeMVar createdMask
    assertEqual "event handler masking state" Unmasked =<< takeMVar handlerMask
    assertEqual "forked thread masking state" Unmasked =<< takeMVar forkedMask

testCloseUnblocksAwaitingArgumentFds :: Assertion
testCloseUnblocksAwaitingArgumentFds =
  withConnectionPair $ \connection display peer -> do
    target <- createDescriptorTarget connection display peer (\_ _ -> pure ())
    -- Send the frame bytes without its declared descriptor so dispatch stalls in AwaitingArgumentFds.
    sendEvent peer (objectId target) (Opcode 0) (pure ()) []
    dispatchDone <- newEmptyMVar
    void (forkIO (try @SomeException (dispatchNextEvent connection) >>= putMVar dispatchDone))
    stalled <- timeout 50000 (takeMVar dispatchDone)
    assertBool "dispatch stalls waiting for missing descriptor" (isNothing stalled)
    submitted <-
      timeout
        2000000
        ( submitRequest
            connection
            Wayland.wlDisplayInterface
            display
            (RequestEncoder "concurrent" (Opcode 0) 1 False (pure ()))
        )
    assertEqual "concurrent request succeeds while awaiting FDs" (Just (Right ())) submitted
    closed <- timeout 2000000 (closeConnection connection)
    assertEqual "closeConnection completes without deadlock" (Just ()) closed
    result <- timeout 2000000 (takeMVar dispatchDone)
    case result of
      Nothing -> assertFailure "dispatchNextEvent did not wake up after closeConnection"
      Just (Left exception) -> assertFailure ("unexpected uncaught exception: " <> show exception)
      Just (Right dispatchResult) -> assertEqual "dispatch returns ConnectionClosed" (Left ConnectionClosed) dispatchResult

testCloseUnblocksRetiredAwaitingArgumentFds :: Assertion
testCloseUnblocksRetiredAwaitingArgumentFds =
  withConnectionPair $ \connection display peer -> do
    target <- createDescriptorTarget connection display peer (\_ _ -> pure ())
    destroyDescriptorTarget connection target peer
    sendEvent peer (objectId target) (Opcode 0) (pure ()) []
    dispatchDone <- newEmptyMVar
    void (forkIO (try @SomeException (dispatchNextEvent connection) >>= putMVar dispatchDone))
    stalled <- timeout 50000 (takeMVar dispatchDone)
    assertBool "retired dispatch stalls waiting for missing descriptor" (isNothing stalled)
    submitted <-
      timeout
        2000000
        ( submitRequest
            connection
            Wayland.wlDisplayInterface
            display
            (RequestEncoder "concurrent" (Opcode 0) 1 False (pure ()))
        )
    assertEqual "concurrent request succeeds while discarding FDs" (Just (Right ())) submitted
    closed <- timeout 2000000 (closeConnection connection)
    assertEqual "closeConnection completes without deadlock" (Just ()) closed
    result <- timeout 2000000 (takeMVar dispatchDone)
    case result of
      Nothing -> assertFailure "retired dispatchNextEvent did not wake up after closeConnection"
      Just (Left exception) -> assertFailure ("unexpected uncaught exception: " <> show exception)
      Just (Right dispatchResult) -> assertEqual "retired dispatch returns ConnectionClosed" (Left ConnectionClosed) dispatchResult

testConcurrentDestructorWhileAwaitingArgumentFds :: Assertion
testConcurrentDestructorWhileAwaitingArgumentFds =
  withConnectionPair $ \connection display peer -> do
    targetHandled <- newIORef False
    target <- createDescriptorTarget connection display peer (\_ _ -> writeIORef targetHandled True)
    callback <- createCallback connection display peer
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute connection Wayland.wlCallbackInterface callback (eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> pure ()))
    sendEvent peer (objectId target) (Opcode 0) (pure ()) []
    dispatchDone <- newEmptyMVar
    void (forkIO (dispatchNextEvent connection >>= putMVar dispatchDone))
    stalled <- timeout 50000 (takeMVar dispatchDone)
    assertBool "dispatch stalls waiting for missing descriptor" (isNothing stalled)
    destroyDescriptorTarget connection target peer
    (readDescriptor, writeDescriptor) <- createPipe
    outgoing <- dup readDescriptor >>= adoptFd
    sendEvent peer (objectId callback) (Opcode 0) (putUint 11) [outgoing]
    result <- timeout 2000000 (takeMVar dispatchDone)
    assertEqual
      "in-flight event for concurrently retired object is dropped"
      (Just (Right (EventDispatched (DispatchedEvent (objectId callback) "wl_callback" "done" (Opcode 0)))))
      result
    assertEqual "retired handler not invoked" False =<< readIORef targetHandled
    closeFd readDescriptor
    written <- try @IOException (fdWrite writeDescriptor (ByteString.singleton 0x5a))
    closeFd writeDescriptor
    assertBool "descriptor from concurrently retired event closed" (isLeft written)

testCloseUnblocksReceiveNextFrame :: Assertion
testCloseUnblocksReceiveNextFrame =
  withConnectionPair $ \connection _ _ -> do
    dispatchDone <- newEmptyMVar
    void (forkIO (try @SomeException (dispatchNextEvent connection) >>= putMVar dispatchDone))
    stalled <- timeout 50000 (takeMVar dispatchDone)
    assertBool "dispatch stalls waiting for frame bytes" (isNothing stalled)
    closed <- timeout 2000000 (closeConnection connection)
    assertEqual "closeConnection completes" (Just ()) closed
    result <- timeout 2000000 (takeMVar dispatchDone)
    case result of
      Nothing -> assertFailure "dispatchNextEvent did not wake up after closeConnection"
      Just (Left exception) -> assertFailure ("unexpected uncaught exception: " <> show exception)
      Just (Right dispatchResult) -> assertEqual "dispatch returns ConnectionClosed" (Left ConnectionClosed) dispatchResult

testDispatchProgressesWhileSendBlocked :: Assertion
testDispatchProgressesWhileSendBlocked =
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    handled <- newEmptyMVar
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute
        connection
        Wayland.wlCallbackInterface
        callback
        (eventRoute Wayland.decodeWlCallbackEvent (\_ event -> putMVar handled event))
    (senderTid, sendDone) <- startBlockedSend connection display
    sendEvent peer (objectId callback) (Opcode 0) (putUint 77) []
    dispatched <- timeout 2000000 (dispatchNextEvent connection)
    assertEqual
      "incoming event dispatches while send is blocked"
      (Just (Right (EventDispatched (DispatchedEvent (objectId callback) "wl_callback" "done" (Opcode 0)))))
      dispatched
    assertEqual "callback payload" (Wayland.WlCallbackDone 77) =<< takeMVar handled
    drainTid <- forkIO (drainAll peer)
    sendResult <- timeout 2000000 (takeMVar sendDone)
    killThread drainTid
    killThread senderTid
    assertEqual "blocked send completes once peer drains" (Just (Right ())) sendResult

testCloseUnblocksBlockedSend :: Assertion
testCloseUnblocksBlockedSend =
  withConnectionPair $ \connection display _ -> do
    (senderTid, sendDone) <- startBlockedSend connection display
    closed <- timeout 2000000 (closeConnection connection)
    assertEqual "closeConnection completes without deadlocking on blocked send" (Just ()) closed
    sendResult <- timeout 2000000 (takeMVar sendDone)
    killThread senderTid
    assertEqual "blocked send returns ConnectionClosed" (Just (Left ConnectionClosed)) sendResult

testHandlerExceptionMarksFailedBeforeClose :: Assertion
testHandlerExceptionMarksFailedBeforeClose = do
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute
        connection
        Wayland.wlCallbackInterface
        callback
        (eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> throwIO (ErrorCall "handler boom")))
    observedAfterPeerEof <- newEmptyMVar
    void . forkIO $ do
      waitForPeerEof peer
      res <-
        submitRequest
          connection
          Wayland.wlDisplayInterface
          display
          (RequestEncoder "probe" (Opcode 0) 1 False (pure ()))
      putMVar observedAfterPeerEof res
    sendEvent peer (objectId callback) (Opcode 0) (putUint 1) []
    thrown <- try @ErrorCall (dispatchNextEvent connection)
    assertBool "non-IOException handler error is rethrown" (isLeft thrown)
    probeResult <- timeout 2000000 (takeMVar observedAfterPeerEof)
    case probeResult of
      Just (Left (ConnectionUnexpectedError _)) -> pure ()
      other -> assertFailure ("expected ConnectionUnexpectedError immediately after peer EOF, got: " <> show other)
  withConnectionPair $ \connection display peer -> do
    callback <- createCallback connection display peer
    assertEqual
      "register callback"
      (Right ())
      =<< registerEventRoute
        connection
        Wayland.wlCallbackInterface
        callback
        (eventRoute Wayland.decodeWlCallbackEvent (\_ _ -> throwIO (userError "handler io boom")))
    sendEvent peer (objectId callback) (Opcode 0) (putUint 2) []
    dispatchResult <- dispatchNextEvent connection
    case dispatchResult of
      Left (ConnectionUnexpectedError _) -> pure ()
      other -> assertFailure ("expected ConnectionUnexpectedError for IOException in handler, got: " <> show other)

startBlockedSend :: Connection -> Object Wayland.WlDisplay -> IO (ThreadId, MVar (Either ConnectionError ()))
startBlockedSend connection display = loop
 where
  chunk = ByteString.replicate 32768 0x42
  request = RequestEncoder "bulk" (Opcode 9) 1 False (putArray chunk)
  loop = do
    done <- newEmptyMVar
    tid <- forkIO (submitRequest connection Wayland.wlDisplayInterface display request >>= putMVar done)
    timeout 50000 (takeMVar done) >>= \case
      Just (Right ()) -> loop
      Just failure -> putMVar done failure >> pure (tid, done)
      Nothing -> pure (tid, done)

drainAll :: Transport -> IO ()
drainAll peer =
  receiveChunk peer 65536 >>= \case
    Right (Just _) -> drainAll peer
    _ -> pure ()

waitForPeerEof :: Transport -> IO ()
waitForPeerEof peer =
  receiveChunk peer 65536 >>= \case
    Right (Just _) -> waitForPeerEof peer
    _ -> pure ()

createCallback :: Connection -> Object Wayland.WlDisplay -> Transport -> IO (Object Wayland.WlCallback)
createCallback connection display peer = do
  callback <-
    expectRight
      =<< submitNewObjectRequest
        connection
        Wayland.wlDisplayInterface
        display
        Wayland.wlCallbackInterface
        1
        (Wayland.encodeWlDisplaySync . objectId)
  drainClientFrame peer 12
  pure callback

descriptorTargetInterface :: Interface DescriptorTarget
descriptorTargetInterface = Interface "descriptor_target" 1

decodeDescriptorEvent :: Opcode -> Maybe (EventDecoder OwnedFd OwnedFd)
decodeDescriptorEvent (Opcode 0) = Just (EventDecoder "descriptor" 1 False getFd (const []))
decodeDescriptorEvent _ = Nothing

sendEvent :: Transport -> ObjectId -> Opcode -> ArgumentEncoder OwnedFd () -> [OwnedFd] -> IO ()
sendEvent peer sender opcode arguments descriptors = do
  bytes <- encodedFrame sender opcode arguments
  assertEqual "send event" (Right ()) =<< sendMessage peer bytes descriptors

encodedFrame :: ObjectId -> Opcode -> ArgumentEncoder fd () -> IO ByteString
encodedFrame sender opcode arguments = do
  payload <- case runArgumentEncoder arguments of
    Left errorValue -> assertFailure ("unexpected argument error: " <> show errorValue)
    Right ((), bytes, encodedDescriptors)
      | null encodedDescriptors -> pure bytes
      | otherwise -> assertFailure "encodedFrame expects descriptors separately"
  expectRight (encodeFrame (RawFrame sender opcode payload))

drainClientFrame :: Transport -> Int -> IO ()
drainClientFrame peer expectedBytes = go 0
 where
  go byteCount
    | byteCount >= expectedBytes = pure ()
    | otherwise = do
        received <- receiveChunk peer (expectedBytes - byteCount)
        case received of
          Right (Just chunk)
            | null (receivedFds chunk) ->
                go (byteCount + ByteString.length (receivedBytes chunk))
            | otherwise -> assertFailure "unexpected client descriptors"
          _ -> assertFailure "unexpected client receive result"

expectDispatched :: Either ConnectionError DispatchResult -> IO ()
expectDispatched result = case result of
  Right (EventDispatched _) -> pure ()
  other -> assertFailure ("expected dispatched event, got: " <> show other)

withConnectionPair :: (Connection -> Object Wayland.WlDisplay -> Transport -> IO value) -> IO value
withConnectionPair = withConnectionPairWithLimit defaultObjectLimit

withConnectionPairWithLimit :: ObjectLimit -> (Connection -> Object Wayland.WlDisplay -> Transport -> IO value) -> IO value
withConnectionPairWithLimit limit action =
  bracket (openConnectionPairWithLimit limit) closeConnectionPair $ \(connection, display, peer) ->
    action connection display peer

openConnectionPairWithLimit :: ObjectLimit -> IO (Connection, Object Wayland.WlDisplay, Transport)
openConnectionPairWithLimit limit = do
  (firstSocket, secondSocket) <- socketPair AF_UNIX Stream defaultProtocol
  firstDescriptor <- duplicateSocket firstSocket
  secondDescriptor <- duplicateSocket secondSocket `onException` closeFd firstDescriptor
  close firstSocket
  close secondSocket
  client <- expectTransport =<< openTransport (InheritedSocket firstDescriptor)
  peer <- (expectTransport =<< openTransport (InheritedSocket secondDescriptor)) `onException` closeTransport client
  (connection, display) <-
    (expectRight =<< newConnection client limit Wayland.wlDisplayInterface)
      `onException` (closeTransport client >> closeTransport peer)
  pure (connection, display, peer)

closeConnectionPair :: (Connection, Object Wayland.WlDisplay, Transport) -> IO ()
closeConnectionPair (connection, _, peer) = do
  closeConnection connection
  closeTransport peer

duplicateSocket :: Socket -> IO Fd
duplicateSocket connection = withFdSocket connection (dup . Fd)

expectTransport :: (Show errorValue) => Either errorValue value -> IO value
expectTransport = either (assertFailure . ("unexpected transport error: " <>) . show) pure

expectRight :: (Show errorValue) => Either errorValue value -> IO value
expectRight = either (assertFailure . ("unexpected error: " <>) . show) pure

requireObjectId :: Word32 -> IO ObjectId
requireObjectId rawId = maybe (assertFailure ("invalid object ID: " <> show rawId)) pure (mkObjectId rawId)

withPipe :: (Fd -> Fd -> IO value) -> IO value
withPipe action = bracket createPipe closePipe (uncurry action)

closePipe :: (Fd, Fd) -> IO ()
closePipe (readDescriptor, writeDescriptor) = do
  closeFd readDescriptor
  closeFd writeDescriptor
