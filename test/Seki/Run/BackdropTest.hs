{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.BackdropTest (tests) where

import Control.Exception (finally)
import Control.Monad (foldM, forM_, when)
import Data.ByteString qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Word (Word16, Word32)
import Seki.Protocol.CursorShapeV1 qualified as CursorShape
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.Backdrop (BackdropGlobals (..), SeatCursor, bindBackdropGlobals, bindSeatCursor, destroySeatCursor)
import Seki.Run.MockRiver (
  FrameReader,
  encodedFrame,
  expectRight,
  expectTransport,
  newFrameReader,
  receiveExpectedRequest,
  receiveFrame,
  receiveGlobalBind,
  receiveNewIdRequest,
  requireObjectId,
  sendFrames,
  withRuntimePair,
 )
import Seki.Wire.Arguments (ArgumentEncoder, DecodeResult (..), getNewId, getObject, putInt, putObject, putUint, runCompleteArgumentDecoder)
import Seki.Wire.Connection (Connection, DispatchResult (..), closeConnection, dispatchNextEvent, newConnection, submitNewObjectRequest)
import Seki.Wire.Connection.ObjectTable (Object, defaultObjectLimit, objectId)
import Seki.Wire.Connection.Registry (GlobalCatalog, applyRegistryEvent, bindGlobal, emptyGlobalCatalog, globalNameFromWord, selectGlobal)
import Seki.Wire.Transport (Transport, openTransport)
import Seki.Wire.Types (ObjectId, Opcode (..), RawFrame (..))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Output backdrop and seat cursor"
    [ testCase "backdrop globals bind only when all three are uniquely advertised" testPartialGlobals
    , testCase "pointer capability attach, detach, and reattach" testPointerChurn
    , testCase "wl_seat below version 5 is not released on teardown" testOldSeatTeardown
    ]

-- | One client connection with its registry, and the scripted compositor end.
data Pair = Pair
  { pairConnection :: Connection
  , pairDisplay :: Object Wayland.WlDisplay
  , pairRegistry :: Object Wayland.WlRegistry
  , pairPeer :: Transport
  , pairReader :: FrameReader
  }

-- | Fails after 5s, since a missing request otherwise blocks the compositor end forever.
withPair :: (Pair -> IO a) -> IO a
withPair action = maybe (assertFailure "expected request not sent within 5s") pure =<< timeout 5000000 (withRuntimePair session)
 where
  session target peer = do
    client <- expectTransport =<< openTransport target
    (connection, display) <- expectRight =<< newConnection client defaultObjectLimit Wayland.wlDisplayInterface
    flip finally (closeConnection connection) $ do
      reader <- newFrameReader
      registry <- expectRight =<< submitNewObjectRequest connection Wayland.wlDisplayInterface display Wayland.wlRegistryInterface 1 (Wayland.encodeWlDisplayGetRegistry . objectId)
      _ <- receiveFrame reader peer
      action (Pair connection display registry peer reader)

catalogOf :: [(Word32, Text, Word32)] -> IO GlobalCatalog
catalogOf = foldM (\catalog (name, iface, version) -> expectRight (applyRegistryEvent (Wayland.WlRegistryGlobal name iface version) catalog)) emptyGlobalCatalog

compositorGlobal, viewporterGlobal, singlePixelGlobal, cursorShapeGlobal :: (Word32, Text, Word32)
compositorGlobal = (10, "wl_compositor", 6)
viewporterGlobal = (11, "wp_viewporter", 1)
singlePixelGlobal = (12, "wp_single_pixel_buffer_manager_v1", 1)
cursorShapeGlobal = (13, "wp_cursor_shape_manager_v1", 1)

seatName :: Word32
seatName = 14

-- | Sends @wl_display.sync@ and checks it is the next request, so nothing was sent before it.
expectQuiet :: Pair -> Assertion
expectQuiet p = do
  _ <- expectRight =<< submitNewObjectRequest (pairConnection p) Wayland.wlDisplayInterface (pairDisplay p) Wayland.wlCallbackInterface 1 (Wayland.encodeWlDisplaySync . objectId)
  frame <- receiveFrame (pairReader p) (pairPeer p)
  (rawFrameSender frame, rawFrameOpcode frame) @?= (objectId (pairDisplay p), Opcode 0)

deliver :: Pair -> ObjectId -> Word16 -> ArgumentEncoder () () -> Assertion
deliver p sender opcode arguments = do
  sendFrames (pairPeer p) [encodedFrame sender (Opcode opcode) arguments]
  dispatched <- expectRight =<< dispatchNextEvent (pairConnection p)
  case dispatched of
    EventDispatched _ -> pure ()
    DispatchFinished -> assertFailure "connection finished before the event"

request :: Pair -> ObjectId -> Word16 -> ArgumentEncoder () () -> Assertion
request p sender opcode = receiveExpectedRequest (pairReader p) (pairPeer p) sender (Opcode opcode)

testPartialGlobals :: Assertion
testPartialGlobals = do
  forM_
    [ [compositorGlobal]
    , [compositorGlobal, viewporterGlobal]
    , [compositorGlobal, singlePixelGlobal]
    , [viewporterGlobal, singlePixelGlobal]
    , [compositorGlobal, (20, "wl_compositor", 6), viewporterGlobal, singlePixelGlobal]
    ]
    $ \globals -> withPair $ \p -> do
      catalog <- catalogOf (cursorShapeGlobal : globals)
      bound <- expectRight =<< bindBackdropGlobals (pairConnection p) (pairRegistry p) catalog
      assertBool ("no backdrop from " <> show globals) (isNothing bound)
      expectQuiet p
  withPair $ \p -> do
    catalog <- catalogOf [compositorGlobal, viewporterGlobal, singlePixelGlobal]
    bound <- expectRight =<< bindBackdropGlobals (pairConnection p) (pairRegistry p) catalog
    let reader = pairReader p
        peer = pairPeer p
    _ <- receiveGlobalBind reader peer "compositor" 10 "wl_compositor" 4
    _ <- receiveGlobalBind reader peer "viewporter" 11 "wp_viewporter" 1
    singlePixel <- receiveGlobalBind reader peer "single pixel" 12 "wp_single_pixel_buffer_manager_v1" 1
    buffer <- receiveFrame reader peer
    (rawFrameSender buffer, rawFrameOpcode buffer) @?= (singlePixel, Opcode 1)
    fmap backdropCursorShapeManager bound @?= Just Nothing
    expectQuiet p

-- | Bind the cursor-shape manager and the seat cursor for a @wl_seat@ advertised at @version@.
bindCursor :: Pair -> Word32 -> IO (SeatCursor, ObjectId, ObjectId, IO ())
bindCursor p version = do
  catalog <- catalogOf [cursorShapeGlobal, (seatName, "wl_seat", version)]
  managerGlobal <- expectRight (selectGlobal CursorShape.wpCursorShapeManagerV1Interface 1 (globalNameFromWord 13) catalog)
  manager <- expectRight =<< bindGlobal (pairConnection p) (pairRegistry p) managerGlobal
  _ <- receiveFrame (pairReader p) (pairPeer p)
  errors <- newIORef []
  bound <- expectRight =<< bindSeatCursor (pairConnection p) (pairRegistry p) catalog manager seatName (\e -> modifyIORef' errors (show e :))
  seat <- receiveGlobalBind (pairReader p) (pairPeer p) "wl_seat" seatName "wl_seat" (min 5 version)
  cursor <- maybe (assertFailure "seat cursor not bound") pure bound
  pure (cursor, seat, objectId manager, readIORef errors >>= (@?= []))

-- | Send @wl_seat.capabilities@ and receive @get_pointer@ and the cursor-shape device created for it.
attach :: Pair -> ObjectId -> ObjectId -> Word32 -> IO (ObjectId, ObjectId)
attach p seat manager capabilities = do
  deliver p seat 0 (putUint capabilities)
  pointer <- receiveNewIdRequest (pairReader p) (pairPeer p) seat (Opcode 0)
  frame <- receiveFrame (pairReader p) (pairPeer p)
  (rawFrameSender frame, rawFrameOpcode frame) @?= (manager, Opcode 1)
  case runCompleteArgumentDecoder ((,) <$> getNewId <*> getObject) (rawFramePayload frame) ([] :: [()]) of
    Done (device, target) remaining []
      | ByteString.null remaining -> do
          target @?= pointer
          pure (pointer, device)
    other -> assertFailure ("unexpected get_pointer payload: " <> show other)

testPointerChurn :: Assertion
testPointerChurn = withPair $ \p -> do
  (cursor, seat, manager, noErrors) <- bindCursor p 7
  surface <- requireObjectId 0xff000070
  (pointer1, device1) <- attach p seat manager 3
  deliver p seat 0 (putUint 1)
  expectQuiet p
  deliver p seat 0 (putUint 2)
  request p device1 0 (pure ())
  request p pointer1 1 (pure ())
  deliver p seat 0 (putUint 0)
  expectQuiet p
  (pointer2, device2) <- attach p seat manager 1
  deliver p pointer2 0 (putUint 42 >> putObject surface >> putInt 0 >> putInt 0)
  request p device2 1 (putUint 42 >> putUint 1)
  expectRight =<< destroySeatCursor (pairConnection p) cursor
  request p device2 0 (pure ())
  request p pointer2 1 (pure ())
  request p seat 3 (pure ())
  expectQuiet p
  noErrors

testOldSeatTeardown :: Assertion
testOldSeatTeardown =
  forM_ [4, 2] $ \version -> withPair $ \p -> do
    (cursor, seat, manager, noErrors) <- bindCursor p version
    (pointer, device) <- attach p seat manager 1
    expectRight =<< destroySeatCursor (pairConnection p) cursor
    request p device 0 (pure ())
    when (version >= 3) $ request p pointer 1 (pure ())
    expectQuiet p
    expectRight =<< destroySeatCursor (pairConnection p) cursor
    expectQuiet p
    noErrors
