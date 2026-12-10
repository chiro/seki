{-# LANGUAGE OverloadedStrings #-}

module Seki.Fixture.ProbeTest (tests) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, finally, onException)
import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map
import Network.Socket (
  Family (AF_UNIX),
  SockAddr (SockAddrUnix),
  SocketType (Stream),
  accept,
  bind,
  close,
  defaultProtocol,
  listen,
  socket,
 )
import Seki.Fixture.Probe (KeyboardSnapshot (..), captureLayout, keyboardSnapshot, withProbe)
import Seki.Protocol.Wayland qualified as W
import Seki.Run.MockRiver (
  callbackDoneFrame,
  duplicateSocket,
  expectMockSuccess,
  expectTransport,
  newFrameReader,
  receiveGlobalBind,
  receiveStartupRequests,
  registryGlobalFrame,
  runMock,
  sendFrames,
 )
import Seki.TestSupport (withSocketTempDirectory)
import Seki.Wire.Transport (ConnectionTarget (InheritedSocket), closeTransport, openTransport)
import System.FilePath ((</>))
import System.Posix.IO (closeFd)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Seki.Fixture.Probe"
    [ testCase "capture prefers XRGB8888 when both channel orders are offered" $
        fst <$> captureLayout [W.WlShmFormatEnumXbgr8888, W.WlShmFormatEnumXrgb8888] @?= Just W.WlShmFormatEnumXrgb8888
    , testCase "capture accepts XBGR8888 alone" $
        fst <$> captureLayout [W.WlShmFormatEnumXbgr8888] @?= Just W.WlShmFormatEnumXbgr8888
    , testCase "capture accepts ABGR8888 alone" $
        fst <$> captureLayout [W.WlShmFormatEnumAbgr8888] @?= Just W.WlShmFormatEnumAbgr8888
    , testCase "capture rejects formats with other layouts" $
        fst <$> captureLayout [W.WlShmFormatEnumRgb565] @?= Nothing
    , testCase "XRGB8888 pixels read as red, green, blue" $
        rgb [W.WlShmFormatEnumXrgb8888] [0x30, 0x20, 0x10, 0xff, 0x60, 0x50, 0x40, 0xff] @?= Just [0x10, 0x20, 0x30, 0x40, 0x50, 0x60]
    , testCase "XBGR8888 pixels read as red, green, blue" $
        rgb [W.WlShmFormatEnumXbgr8888] [0x10, 0x20, 0x30, 0xff, 0x40, 0x50, 0x60, 0xff] @?= Just [0x10, 0x20, 0x30, 0x40, 0x50, 0x60]
    , testCase "withProbe stops its parked dispatcher before closing an open Wayland socket" testWithProbeTeardown
    ]
 where
  rgb offered bytes = ByteString.unpack . ($ ByteString.pack bytes) . snd <$> captureLayout offered

testWithProbeTeardown :: Assertion
testWithProbeTeardown =
  withSocketTempDirectory "seki-probe-" $ \dir -> do
    let socketPath = dir </> "wayland-0"
    releasePeer <- newEmptyMVar
    bracket (socket AF_UNIX Stream defaultProtocol) close $ \server -> do
      bind server (SockAddrUnix socketPath)
      listen server 1
      mock <-
        runMock $ do
          (accepted, _) <- accept server
          descriptor <- duplicateSocket accepted `finally` close accepted
          peer <- (expectTransport =<< openTransport (InheritedSocket descriptor)) `onException` closeFd descriptor
          bracket (pure peer) closeTransport $ \transport -> do
            reader <- newFrameReader
            (registry, callback) <- receiveStartupRequests reader transport
            sendFrames
              transport
              [ registryGlobalFrame registry 1 "wl_compositor" 1
              , registryGlobalFrame registry 2 "wl_shm" 1
              , registryGlobalFrame registry 3 "xdg_wm_base" 1
              , registryGlobalFrame registry 4 "wl_seat" 1
              , callbackDoneFrame callback 1
              ]
            _ <- receiveGlobalBind reader transport "compositor" 1 "wl_compositor" 1
            _ <- receiveGlobalBind reader transport "shm" 2 "wl_shm" 1
            _ <- receiveGlobalBind reader transport "wm" 3 "xdg_wm_base" 1
            _ <- receiveGlobalBind reader transport "seat" 4 "wl_seat" 1
            takeMVar releasePeer
      snapshot <- withProbe socketPath keyboardSnapshot `finally` putMVar releasePeer ()
      expectMockSuccess mock
      snapshot @?= KeyboardSnapshot Nothing Map.empty 0
