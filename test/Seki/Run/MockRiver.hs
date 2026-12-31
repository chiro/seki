{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | A scripted river compositor on a socket pair, for runtime tests.
module Seki.Run.MockRiver (
  FrameReader,
  newFrameReader,
  acceptDescriptors,
  recordInputWakes,
  awaitInputWake,
  receiveFrame,
  receiveStartupRequests,
  decodeNewId,
  receiveRuntimeBinds,
  receiveRuntimeBindsAtManagerVersion,
  receiveGlobalBind,
  receiveKeyBindingRequest,
  receivePointerBindingRequest,
  expectNoBootstrapBind,
  receiveSequenceCompletion,
  receiveExpectedRequest,
  receiveNewIdRequest,
  receiveLayerShellOutputRequest,
  receiveLayerShellSeatRequest,
  registryGlobalFrame,
  callbackDoneFrame,
  encodedFrame,
  encodedPayload,
  sendFrames,
  runtimeHandlers,
  protocolHandlers,
  runMock,
  expectMockSuccess,
  withRuntimePair,
  openRuntimePair,
  duplicateSocket,
  requireObjectId,
  objectWithId,
  expectTransport,
  expectRight,
  handshake,
  event,
  requests,
  readUntil,
) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, bracket, onException, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Word (Word32)
import Network.Socket (Family (AF_UNIX), Socket, SocketType (Stream), close, defaultProtocol, socketPair, withFdSocket)
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.Pointer (RiverPointerBinding (..))
import Seki.Run.River (RiverWindowManagerHandlers (..))
import Seki.Run.Runtime (ManageOutcome (..), RenderOutcome (..), RiverRuntimeHandlers (..))
import Seki.Run.Xkb (RiverKeyBinding (..))
import Seki.Wire.Arguments (
  ArgumentEncoder,
  DecodeResult (..),
  getNewId,
  getObject,
  getUint,
  putString,
  putUint,
  runArgumentEncoder,
  runCompleteArgumentDecoder,
 )
import Seki.Wire.Binding (DynamicNewId (..), Interface, getDynamicNewId)
import Seki.Wire.Codec (decodeFrame, encodeFrame)
import Seki.Wire.Connection.ObjectTable (Object, defaultObjectLimit, newObjectTable, registerServerObject)
import Seki.Wire.Transport (
  ConnectionTarget (InheritedSocket),
  OwnedFd,
  ReceivedChunk (..),
  Transport,
  closeTransport,
  openTransport,
  receiveChunk,
  sendMessage,
 )
import Seki.Wire.Types (FrameDecode (..), ObjectId, Opcode (..), RawFrame (..), mkObjectId)
import System.Posix.IO (closeFd, dup)
import System.Posix.Types (Fd (..))
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure)

data FrameReader = FrameReader (IORef ByteString) (IORef (Maybe ObjectId)) (IORef Int) (IORef (Maybe [OwnedFd]))

newFrameReader :: IO FrameReader
newFrameReader = FrameReader <$> newIORef ByteString.empty <*> newIORef Nothing <*> newIORef 0 <*> newIORef Nothing

receiveFrame :: FrameReader -> Transport -> IO RawFrame

-- | Let requests carry descriptors from now on. The result takes the ones received so far.
acceptDescriptors :: FrameReader -> IO (IO [OwnedFd])
acceptDescriptors (FrameReader _ _ _ descriptors) = do
  writeIORef descriptors (Just [])
  pure (fromMaybe [] <$> atomicModifyIORef' descriptors (Just [],))

recordInputWakes :: FrameReader -> ObjectId -> IO (IO Int)
recordInputWakes (FrameReader _ manager count _) object = writeIORef manager (Just object) >> pure (readIORef count)
receiveFrame reader@(FrameReader _ manager count _) peer = do
  frame <- receiveRawFrame reader peer
  inputManager <- readIORef manager
  if Just (rawFrameSender frame) == inputManager && rawFrameOpcode frame == Opcode 3 && ByteString.null (rawFramePayload frame)
    then modifyIORef' count (+ 1) >> receiveFrame reader peer
    else pure frame

awaitInputWake :: FrameReader -> Transport -> IO ()
awaitInputWake reader@(FrameReader _ manager count _) peer = do
  observed <- readIORef count
  if observed > 0
    then pure ()
    else do
      frame <- receiveRawFrame reader peer
      expected <- readIORef manager
      assertEqual "input publication manager" expected (Just (rawFrameSender frame))
      assertEqual "input publication request" (Opcode 3) (rawFrameOpcode frame)
      assertEqual "empty manage_dirty payload" ByteString.empty (rawFramePayload frame)
      modifyIORef' count (+ 1)

receiveRawFrame :: FrameReader -> Transport -> IO RawFrame
receiveRawFrame reader@(FrameReader buffered _ _ descriptors) peer = do
  bytes <- readIORef buffered
  case decodeFrame bytes of
    Right (DecodedFrame frame suffix) -> writeIORef buffered suffix >> pure frame
    Right (NeedMoreBytes needed) -> do
      receiveChunk peer (max 8 needed) >>= \case
        Right (Just chunk)
          | null (receivedFds chunk) -> continue bytes chunk
          | otherwise ->
              readIORef descriptors >>= \case
                Nothing -> assertFailure "unexpected descriptors"
                Just accepted -> writeIORef descriptors (Just (accepted <> receivedFds chunk)) >> continue bytes chunk
        _ -> assertFailure "unexpected mock receive result"
    Left errorValue -> assertFailure ("unexpected frame error: " <> show errorValue)
 where
  continue bytes chunk = writeIORef buffered (bytes <> receivedBytes chunk) >> receiveRawFrame reader peer

receiveStartupRequests :: FrameReader -> Transport -> IO (ObjectId, ObjectId)
receiveStartupRequests reader peer = do
  registryFrame <- receiveFrame reader peer
  callbackFrame <- receiveFrame reader peer
  assertEqual "get_registry opcode" (Opcode 1) (rawFrameOpcode registryFrame)
  assertEqual "sync opcode" (Opcode 0) (rawFrameOpcode callbackFrame)
  (,) <$> decodeNewId registryFrame <*> decodeNewId callbackFrame

decodeNewId :: RawFrame -> IO ObjectId
decodeNewId frame = case runCompleteArgumentDecoder getNewId (rawFramePayload frame) ([] :: [()]) of
  Done identifier remaining []
    | ByteString.null remaining -> pure identifier
  result -> assertFailure ("unexpected new_id payload: " <> show result)

-- | Receive the manager, XKB, and layer-shell binds, returning their IDs in that order.
receiveRuntimeBinds :: FrameReader -> Transport -> IO (ObjectId, ObjectId, ObjectId)
receiveRuntimeBinds reader peer =
  receiveRuntimeBindsAtManagerVersion reader peer 4

receiveRuntimeBindsAtManagerVersion ::
  FrameReader ->
  Transport ->
  Word32 ->
  IO (ObjectId, ObjectId, ObjectId)
receiveRuntimeBindsAtManagerVersion reader peer managerVersion = do
  managerId <-
    receiveGlobalBind
      reader
      peer
      "manager"
      7
      "river_window_manager_v1"
      managerVersion
  xkbBindingsId <-
    receiveGlobalBind
      reader
      peer
      "XKB"
      8
      "river_xkb_bindings_v1"
      3
  layerShellId <-
    receiveGlobalBind
      reader
      peer
      "layer shell"
      9
      "river_layer_shell_v1"
      1
  pure (managerId, xkbBindingsId, layerShellId)

receiveGlobalBind ::
  FrameReader ->
  Transport ->
  String ->
  Word32 ->
  Text ->
  Word32 ->
  IO ObjectId
receiveGlobalBind reader peer label expectedName expectedInterface expectedVersion = do
  frame <- receiveFrame reader peer
  assertEqual (label <> " bind opcode") (Opcode 0) (rawFrameOpcode frame)
  case runCompleteArgumentDecoder ((,) <$> getUint <*> getDynamicNewId) (rawFramePayload frame) ([] :: [()]) of
    Done (name, dynamicId) remaining []
      | ByteString.null remaining -> do
          assertEqual (label <> " global name") expectedName name
          assertEqual (label <> " interface") expectedInterface (dynamicNewIdInterface dynamicId)
          assertEqual (label <> " version") expectedVersion (dynamicNewIdVersion dynamicId)
          pure (dynamicNewIdObject dynamicId)
    result -> assertFailure ("unexpected " <> label <> " bind payload: " <> show result)

receiveKeyBindingRequest ::
  FrameReader ->
  Transport ->
  ObjectId ->
  ObjectId ->
  RiverKeyBinding ->
  IO ObjectId
receiveKeyBindingRequest reader peer xkbBindingsId seatId definition = do
  frame <- receiveFrame reader peer
  assertEqual "binding request sender" xkbBindingsId (rawFrameSender frame)
  assertEqual "get_xkb_binding opcode" (Opcode 1) (rawFrameOpcode frame)
  let decoded =
        runCompleteArgumentDecoder
          ((,,,) <$> getObject <*> getNewId <*> getUint <*> getUint)
          (rawFramePayload frame)
          ([] :: [()])
  case decoded of
    Done (actualSeatId, bindingId, keysym, modifiers) remaining []
      | ByteString.null remaining -> do
          assertEqual "binding seat" seatId actualSeatId
          assertEqual "binding keysym" (riverKeyBindingKeysym definition) keysym
          assertEqual
            "binding modifiers"
            (River.riverSeatV1ModifiersFlagsValue (riverKeyBindingModifiers definition))
            modifiers
          pure bindingId
    result -> assertFailure ("unexpected key binding request: " <> show result)

-- | Receive @get_pointer_binding@ on the seat and return the new binding's ID.
receivePointerBindingRequest :: FrameReader -> Transport -> ObjectId -> RiverPointerBinding -> IO ObjectId
receivePointerBindingRequest reader peer seatId definition = do
  frame <- receiveFrame reader peer
  assertEqual "pointer binding request sender" seatId (rawFrameSender frame)
  assertEqual "get_pointer_binding opcode" (Opcode 6) (rawFrameOpcode frame)
  case runCompleteArgumentDecoder ((,,) <$> getNewId <*> getUint <*> getUint) (rawFramePayload frame) ([] :: [()]) of
    Done (bindingId, button, modifiers) remaining []
      | ByteString.null remaining -> do
          assertEqual "pointer binding button" (riverPointerButton definition) button
          assertEqual "pointer binding modifiers" (River.riverSeatV1ModifiersFlagsValue (riverPointerModifiers definition)) modifiers
          pure bindingId
    result -> assertFailure ("unexpected pointer binding request: " <> show result)

expectNoBootstrapBind :: Transport -> Assertion
expectNoBootstrapBind peer =
  receiveChunk peer 8 >>= \case
    Right Nothing -> pure ()
    Right (Just _) -> assertFailure "unexpected bind before bootstrap validation"
    Left errorValue -> assertFailure ("unexpected mock receive error: " <> show errorValue)

receiveSequenceCompletion :: FrameReader -> Transport -> ObjectId -> Opcode -> IO ()
receiveSequenceCompletion reader peer managerId opcode = do
  receiveExpectedRequest reader peer managerId opcode (pure ())

receiveExpectedRequest ::
  FrameReader ->
  Transport ->
  ObjectId ->
  Opcode ->
  ArgumentEncoder () () ->
  Assertion
receiveExpectedRequest reader peer sender opcode arguments = do
  frame <- receiveFrame reader peer
  assertEqual "request sender" sender (rawFrameSender frame)
  assertEqual "request opcode" opcode (rawFrameOpcode frame)
  payload <- encodedPayload arguments
  assertEqual "request payload" payload (rawFramePayload frame)

receiveNewIdRequest :: FrameReader -> Transport -> ObjectId -> Opcode -> IO ObjectId
receiveNewIdRequest reader peer sender opcode = do
  frame <- receiveFrame reader peer
  assertEqual "new-ID request sender" sender (rawFrameSender frame)
  assertEqual "new-ID request opcode" opcode (rawFrameOpcode frame)
  decodeNewId frame

-- | Receive @get_output@ for the given river output and return the new object's ID.
receiveLayerShellOutputRequest :: FrameReader -> Transport -> ObjectId -> ObjectId -> IO ObjectId
receiveLayerShellOutputRequest reader peer layerShellId =
  receiveLayerShellChildRequest reader peer layerShellId "get_output" (Opcode 1)

-- | Receive @get_seat@ for the given river seat and return the new object's ID.
receiveLayerShellSeatRequest :: FrameReader -> Transport -> ObjectId -> ObjectId -> IO ObjectId
receiveLayerShellSeatRequest reader peer layerShellId =
  receiveLayerShellChildRequest reader peer layerShellId "get_seat" (Opcode 2)

receiveLayerShellChildRequest ::
  FrameReader ->
  Transport ->
  ObjectId ->
  String ->
  Opcode ->
  ObjectId ->
  IO ObjectId
receiveLayerShellChildRequest reader peer layerShellId label opcode riverObjectId = do
  frame <- receiveFrame reader peer
  assertEqual (label <> " sender") layerShellId (rawFrameSender frame)
  assertEqual (label <> " opcode") opcode (rawFrameOpcode frame)
  case runCompleteArgumentDecoder ((,) <$> getNewId <*> getObject) (rawFramePayload frame) ([] :: [()]) of
    Done (childId, actualRiverObjectId) remaining []
      | ByteString.null remaining -> do
          assertEqual (label <> " river object") riverObjectId actualRiverObjectId
          pure childId
    result -> assertFailure ("unexpected " <> label <> " payload: " <> show result)

registryGlobalFrame :: ObjectId -> Word32 -> Text -> Word32 -> IO ByteString
registryGlobalFrame registryId name interfaceName version =
  encodedFrame registryId (Opcode 0) $ do
    putUint name
    putString interfaceName
    putUint version

callbackDoneFrame :: ObjectId -> Word32 -> IO ByteString
callbackDoneFrame callbackId serial =
  encodedFrame callbackId (Opcode 0) (putUint serial)

encodedFrame :: ObjectId -> Opcode -> ArgumentEncoder () () -> IO ByteString
encodedFrame sender opcode arguments = do
  payload <- encodedPayload arguments
  expectRight (encodeFrame (RawFrame sender opcode payload))

encodedPayload :: ArgumentEncoder () () -> IO ByteString
encodedPayload encoder = case runArgumentEncoder encoder of
  Left errorValue -> assertFailure ("unexpected argument error: " <> show errorValue)
  Right ((), payload, []) -> pure payload
  Right (_, _, descriptors) -> assertFailure ("unexpected descriptors: " <> show (length descriptors))

sendFrames :: Transport -> [IO ByteString] -> IO ()
sendFrames peer frameActions = do
  bytes <- ByteString.concat <$> sequence frameActions
  assertEqual "send mock events" (Right ()) =<< sendMessage peer bytes []

runMock :: IO value -> IO (MVar (Either SomeException value))
runMock action = do
  result <- newEmptyMVar
  void (forkIO (try action >>= putMVar result))
  pure result

expectMockSuccess :: MVar (Either SomeException value) -> IO value
expectMockSuccess result =
  takeMVar result >>= either (assertFailure . ("mock compositor failed: " <>) . show) pure

withRuntimePair :: (ConnectionTarget -> Transport -> IO value) -> IO value
withRuntimePair action =
  bracket openRuntimePair (closeTransport . snd) (uncurry action)

openRuntimePair :: IO (ConnectionTarget, Transport)
openRuntimePair = do
  (firstSocket, secondSocket) <- socketPair AF_UNIX Stream defaultProtocol
  firstDescriptor <- duplicateSocket firstSocket
  secondDescriptor <- duplicateSocket secondSocket `onException` closeFd firstDescriptor
  close firstSocket
  close secondSocket
  peer <- (expectTransport =<< openTransport (InheritedSocket secondDescriptor)) `onException` closeFd firstDescriptor
  pure (InheritedSocket firstDescriptor, peer)

duplicateSocket :: Socket -> IO Fd
duplicateSocket connection = withFdSocket connection (dup . Fd)

requireObjectId :: Word32 -> IO ObjectId
requireObjectId rawId = maybe (assertFailure ("invalid object ID: " <> show rawId)) pure (mkObjectId rawId)

-- | A typed handle for a compositor-allocated ID, made without a connection.
objectWithId :: Word32 -> Interface interface -> IO (Object interface)
objectWithId rawId interface = do
  identifier <- requireObjectId rawId
  (table, _) <- expectRight (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
  snd <$> expectRight (registerServerObject identifier interface 1 table)

expectTransport :: (Show errorValue) => Either errorValue value -> IO value
expectTransport = either (assertFailure . ("unexpected transport error: " <>) . show) pure

expectRight :: (Show errorValue) => Either errorValue value -> IO value
expectRight = either (assertFailure . ("unexpected error: " <>) . show) pure

-- | Bind the runtime's globals and return the manager, XKB, and layer-shell IDs.
handshake :: FrameReader -> Transport -> IO (ObjectId, ObjectId, ObjectId)
handshake reader peer = do
  (registry, callback) <- receiveStartupRequests reader peer
  sendFrames
    peer
    [ registryGlobalFrame registry 7 "river_window_manager_v1" 4
    , registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3
    , registryGlobalFrame registry 9 "river_layer_shell_v1" 1
    , callbackDoneFrame callback 1
    ]
  receiveRuntimeBinds reader peer

-- | An event frame from a mock object.
event :: ObjectId -> Int -> ArgumentEncoder () () -> IO ByteString
event sender opcode = encodedFrame sender (Opcode (fromIntegral opcode))

-- | The payloads of one object's requests with one opcode.
requests :: ObjectId -> Int -> [RawFrame] -> [ByteString]
requests sender opcode frames = [rawFramePayload f | f <- frames, rawFrameSender f == sender, rawFrameOpcode f == Opcode (fromIntegral opcode)]

-- | Every request up to the manager's request with this opcode, which is consumed.
readUntil :: FrameReader -> Transport -> ObjectId -> Int -> IO [RawFrame]
readUntil reader peer manager opcode = do
  frame <- receiveFrame reader peer
  if rawFrameSender frame == manager && rawFrameOpcode frame == Opcode (fromIntegral opcode)
    then pure []
    else (frame :) <$> readUntil reader peer manager opcode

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
    { handleRiverWindowManagerEvent = const managerHandler
    , handleRiverWindowCreated = \_ -> pure ()
    , handleRiverWindowEvent = \_ _ -> pure ()
    , handleRiverOutputCreated = \_ -> pure ()
    , handleRiverOutputEvent = \_ _ -> pure ()
    , handleRiverSeatCreated = \_ -> pure ()
    , handleRiverSeatEvent = \_ _ -> pure ()
    }
