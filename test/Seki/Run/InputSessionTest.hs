{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The requests one input session sends to a mock river, and the results it keeps.
module Seki.Run.InputSessionTest (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (onException)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Word (Word32)
import Seki.Internal.Input
import Seki.Run.Input
import Seki.Run.Libinput
import Seki.Run.MockRiver
import Seki.Run.Runtime
import Seki.Run.XkbConfig
import Seki.Wire.Arguments (ArgumentEncoder, putArray, putNewId, putObject, putString, putUint)
import Seki.Wire.Connection.ObjectTable (ObjectLimit, defaultObjectLimit, makeObjectLimit)
import Seki.Wire.Transport (Transport, closeOwnedFd, closeTransport)
import Seki.Wire.Types (ObjectId, Opcode (..), RawFrame (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "input session"
    [ testCase "a compiled keymap is set and retired before the settings that wait for it" testKeymapSuccess
    , testCase "a keymap river rejects is retired and keeps river's message" testKeymapFailure
    , testCase "a keymap file that cannot be read sends nothing" testKeymapUnreadable
    , testCase "a keymap compiled for a removed keyboard is only retired" testKeymapForRemovedKeyboard
    , testCase "a keymap loaded for a removed keyboard is never sent" testLoadForRemovedKeyboard
    , testCase "a keymap object that cannot be allocated is unavailable" testKeymapAllocationFailure
    , testCase "a finished XKB manager retires keymaps, keyboards, and itself" testXkbFinished
    , testCase "a finished input manager retires every facet before its device" testManagerFinished
    , testCase "facets that name an unknown device are destroyed" testUnknownDevice
    , testCase "a device without facets reports its settings unavailable after the sync" testMissingFacets
    , testCase "an output mapping follows the output" testOutputMapping
    , testCase "custom curves are sent in order with their types" testCurveTypes
    ]

keymapSettings :: FilePath -> [InputSetting]
keymapSettings path = [Keymap path, CapsLock True]

testKeymapSuccess :: Assertion
testKeymapSuccess = withKeymapFile $ \path -> do
  outcomes <- runSession defaultObjectLimit (keymapSettings path) $ \peer _ -> do
    (_, keyboard) <- announceKeyboard peer 1
    keymap <- receiveKeymap peer
    send peer [encodedFrame keymap (Opcode 0) (pure ())]
    expect peer keyboard (Opcode 1) (putObject keymap)
    expect peer keymap (Opcode 0) (pure ())
    expect peer keyboard (Opcode 4) (pure ())
  assertEqual "both settings sent" [(KeymapKey, SettingSent), (CapsLockKey, SettingSent)] (settingOutcomes outcomes)

testKeymapFailure :: Assertion
testKeymapFailure = withKeymapFile $ \path -> do
  inventory <- runSession defaultObjectLimit (keymapSettings path) $ \peer _ -> do
    _ <- announceKeyboard peer 1
    keymap <- receiveKeymap peer
    send peer [encodedFrame keymap (Opcode 1) (putString "syntax error")]
    expect peer keymap (Opcode 0) (pure ())
  assertEqual "the dependent setting still waits" [(KeymapKey, SettingRejectedInvalid), (CapsLockKey, SettingPending)] (settingOutcomes inventory)
  assertEqual "river's message" [["syntax error"]] (map (xkbDiagnostics . inputXkb) (devices inventory))

testKeymapUnreadable :: Assertion
testKeymapUnreadable = withSystemTempDirectory "seki-keymap" $ \directory ->
  assertKeymapUnavailable defaultObjectLimit (directory </> "missing.xkb")

-- | The keyboard and its two sync callbacks fill the table, so the keymap is one object too many.
testKeymapAllocationFailure :: Assertion
testKeymapAllocationFailure = withKeymapFile $ \path -> do
  limit <- expectRight (makeObjectLimit 13)
  assertKeymapUnavailable limit path

-- | seki settles the keymap without a request, and the setting that depends on it waits.
assertKeymapUnavailable :: ObjectLimit -> FilePath -> Assertion
assertKeymapUnavailable limit path = do
  (_, inventory) <- runSessionWith limit (keymapSettings path) $ \peer readInventory -> do
    _ <- announceKeyboard peer 1
    pollUntil "the keymap is settled" $ do
      cycleOnce peer
      any (elem (KeymapKey, SettingUnavailable) . settingOutcomes) <$> readInventory
  assertEqual "only the keymap is settled" [(KeymapKey, SettingUnavailable), (CapsLockKey, SettingPending)] (settingOutcomes inventory)

testKeymapForRemovedKeyboard :: Assertion
testKeymapForRemovedKeyboard = withKeymapFile $ \path -> do
  inventory <- runSession defaultObjectLimit (keymapSettings path) $ \peer _ -> do
    (_, keyboard) <- announceKeyboard peer 1
    keymap <- receiveKeymap peer
    send peer [encodedFrame keyboard (Opcode 0) (pure ())]
    expect peer keyboard (Opcode 0) (pure ())
    send peer [encodedFrame keymap (Opcode 0) (pure ())]
    expect peer keymap (Opcode 0) (pure ())
  assertEqual "nothing applies" [(KeymapKey, SettingUnavailable), (CapsLockKey, SettingUnavailable)] (settingOutcomes inventory)
  assertEqual "removed facet" [FacetRemoved] (map (xkbLifecycle . inputXkb) (devices inventory))

testLoadForRemovedKeyboard :: Assertion
testLoadForRemovedKeyboard = withKeymapFile $ \path -> do
  _ <- runSession defaultObjectLimit (keymapSettings path) $ \peer _ -> do
    (_, first) <- announceKeyboard peer 1
    send peer [encodedFrame first (Opcode 0) (pure ())]
    expect peer first (Opcode 0) (pure ())
    -- No manage sequence has run, so seki has not looked at the first load yet.
    (_, second) <- announceKeyboard peer 3
    keymap <- receiveKeymap peer
    send peer [encodedFrame keymap (Opcode 0) (pure ())]
    expect peer second (Opcode 1) (putObject keymap)
    expect peer keymap (Opcode 0) (pure ())
    expect peer second (Opcode 4) (pure ())
  pure ()

testXkbFinished :: Assertion
testXkbFinished = withKeymapFile $ \path -> do
  inventory <- runSession defaultObjectLimit (keymapSettings path) $ \peer _ -> do
    (_, keyboard) <- announceKeyboard peer 1
    keymap <- receiveKeymap peer
    send peer [encodedFrame (peerXkb peer) (Opcode 0) (pure ())]
    expect peer keymap (Opcode 0) (pure ())
    expect peer keyboard (Opcode 0) (pure ())
    expect peer (peerXkb peer) (Opcode 1) (pure ())
  assertEqual "nothing applies" [(KeymapKey, SettingUnavailable), (CapsLockKey, SettingUnavailable)] (settingOutcomes inventory)
  assertEqual "facet lost" [FacetUnavailable] (map (xkbLifecycle . inputXkb) (devices inventory))

testManagerFinished :: Assertion
testManagerFinished = do
  (result, snapshot) <- runSnapshot defaultObjectLimit [Tap True] $ \peer _ -> do
    (firstDevice, keyboard) <- announceKeyboard peer 1
    touchpad <- requireObjectId 0xff000003
    send peer [encodedFrame (peerLibinput peer) (Opcode 1) (putNewId touchpad), encodedFrame touchpad (Opcode 1) (putObject firstDevice), encodedFrame touchpad (Opcode 55) (pure ())]
    _ <- receiveNewId peer touchpad (Opcode 2)
    send peer [encodedFrame (peerInput peer) (Opcode 0) (pure ())]
    expect peer keyboard (Opcode 0) (pure ())
    expect peer touchpad (Opcode 0) (pure ())
    expect peer firstDevice (Opcode 0) (pure ())
    expect peer (peerInput peer) (Opcode 1) (pure ())
  assertEqual "the session goes on" (Right RiverEnded) result
  case snapshot of
    InputUnavailable _ -> pure ()
    InputAvailable _ -> assertFailure "a finished manager is unavailable"

testUnknownDevice :: Assertion
testUnknownDevice = do
  inventory <- runSession defaultObjectLimit [] $ \peer _ -> do
    unknown <- requireObjectId 0xff000009
    keyboard <- requireObjectId 0xff000001
    touchpad <- requireObjectId 0xff000002
    send peer [encodedFrame (peerXkb peer) (Opcode 1) (putNewId keyboard), encodedFrame keyboard (Opcode 1) (putObject unknown)]
    expect peer keyboard (Opcode 0) (pure ())
    send peer [encodedFrame (peerLibinput peer) (Opcode 1) (putNewId touchpad), encodedFrame touchpad (Opcode 1) (putObject unknown)]
    expect peer touchpad (Opcode 0) (pure ())
  assertEqual "no device" [] (devices inventory)

testMissingFacets :: Assertion
testMissingFacets = do
  inventory <- runSession defaultObjectLimit [Tap True, CapsLock True] $ \peer readInventory -> do
    (_, xkbSync, libinputSync) <- announceDevice peer 1 0
    let facets = map (\device -> (xkbLifecycle (inputXkb device), facetLifecycle (inputLibinput device))) . devices
        waitFor label expected = pollUntil label (maybe False ((== [expected]) . facets) <$> readInventory)
    waitFor "both facets wait for the sync" (FacetDiscovering, FacetDiscovering)
    send peer [callbackDoneFrame xkbSync 2]
    waitFor "the first sync settles XKB" (FacetUnavailable, FacetDiscovering)
    send peer [callbackDoneFrame libinputSync 3]
    waitFor "the second sync settles libinput" (FacetUnavailable, FacetUnavailable)
  assertEqual "both unavailable" [(TapKey, SettingUnavailable), (CapsLockKey, SettingUnavailable)] (settingOutcomes inventory)

testOutputMapping :: Assertion
testOutputMapping = do
  inventory <- runSession defaultObjectLimit [MapOutput (Just "HEADLESS-1")] $ \peer readInventory -> do
    (device, _, _) <- announceDevice peer 1 1
    output <- requireObjectId 0xff000090
    send peer [encodedFrame (peerManager peer) (Opcode 7) (putNewId output)]
    layerShellOutput <- receiveLayerShellOutputRequest (peerReader peer) (peerTransport peer) (peerLayerShell peer) output
    pollUntil "unavailable without the output" (maybe False ((== [(MapOutputKey, SettingUnavailable)]) . settingOutcomes) <$> readInventory)
    send peer [encodedFrame output (Opcode 1) (putUint 56)]
    wlOutput <- receiveGlobalBind (peerReader peer) (peerTransport peer) "wl_output" 56 "wl_output" 4
    send peer [encodedFrame wlOutput (Opcode 4) (putString "HEADLESS-1")]
    expect peer device (Opcode 4) (putObject wlOutput)
    send peer [encodedFrame output (Opcode 0) (pure ())]
    expect peer wlOutput (Opcode 0) (pure ())
    expect peer layerShellOutput (Opcode 0) (pure ())
    expect peer output (Opcode 0) (pure ())
  assertEqual "unavailable again" [(MapOutputKey, SettingUnavailable)] (settingOutcomes inventory)

testCurveTypes :: Assertion
testCurveTypes = do
  let curves = [AccelCurve CurveScroll 1 [0, 1], AccelCurve CurveFallback 2 [1, 2], AccelCurve CurveMotion 3 [2, 3]]
  inventory <- runSession defaultObjectLimit [Acceleration (AccelerationCurves curves)] $ \peer _ -> do
    (device, _, _) <- announceDevice peer 1 1
    touchpad <- requireObjectId 0xff000003
    send peer [encodedFrame (peerLibinput peer) (Opcode 1) (putNewId touchpad), encodedFrame touchpad (Opcode 1) (putObject device), encodedFrame touchpad (Opcode 20) (putUint 7), encodedFrame touchpad (Opcode 55) (pure ())]
    config <- receiveNewId peer (peerLibinput peer) (Opcode 2)
    let points kind step values = do
          frame <- receiveFrame (peerReader peer) (peerTransport peer)
          result <- leadingNewId frame
          payload <- encodedPayload (putNewId result >> putUint kind >> putArray (encodeDoubles [step]) >> putArray (encodeDoubles values))
          assertEqual "set_points" (RawFrame config (Opcode 1) payload) frame
          send peer [encodedFrame result (Opcode 0) (pure ())]
    points 2 1 [0, 1]
    points 0 2 [1, 2]
    points 1 3 [2, 3]
    applied <- receiveNewId peer touchpad (Opcode 10)
    expect peer config (Opcode 0) (pure ())
    send peer [encodedFrame applied (Opcode 0) (pure ())]
  assertEqual "applied" [(AccelerationKey, SettingApplied)] (settingOutcomes inventory)

-- | A mock river that has announced the input managers and is ready to announce devices.
data Peer = Peer
  { peerReader :: FrameReader
  , peerTransport :: Transport
  , peerManager :: ObjectId
  , peerLayerShell :: ObjectId
  , peerInput :: ObjectId
  , peerLibinput :: ObjectId
  , peerXkb :: ObjectId
  }

type Script = Peer -> IO (Maybe InputInventory) -> IO ()

-- | Like 'runSessionWith', with a last sequence that shows seki handled every event and sent nothing more.
runSession :: ObjectLimit -> [InputSetting] -> Script -> IO InputInventory
runSession limit settings script = do
  (result, inventory) <- runSessionWith limit settings $ \peer readInventory -> script peer readInventory >> cycleOnce peer
  assertEqual "clean EOF" (Right RiverEnded) result
  pure inventory

runSessionWith :: ObjectLimit -> [InputSetting] -> Script -> IO (Either RiverRuntimeError RiverExit, InputInventory)
runSessionWith limit settings script =
  runSnapshot limit settings script >>= \case
    (result, InputAvailable inventory) -> pure (result, inventory)
    (_, InputUnavailable _) -> assertFailure "missing input inventory"

-- | Run one session that applies the settings to every device.
runSnapshot :: ObjectLimit -> [InputSetting] -> Script -> IO (Either RiverRuntimeError RiverExit, RiverInputSnapshot)
runSnapshot limit settings script = withRuntimePair $ \target transport -> do
  everyDevice <- expectRight (compileDevicePattern "*")
  opened <- newEmptyMVar
  let readInventory = do
        session <- readMVar opened
        readRiverInputSnapshot session >>= \case
          InputAvailable inventory -> pure (Just inventory)
          InputUnavailable _ -> pure Nothing
  mockDone <- runMock $ flip onException (closeTransport transport) $ do
    peer <- connect transport
    script peer readInventory
    closeTransport transport
  session <- expectRight =<< openRiverSessionAt target limit (runtimeHandlers (\_ -> pure ())){riverInputRules = [InputRule everyDevice Nothing settings]}
  putMVar opened session
  result <- runRiverSession session
  expectMockSuccess mockDone
  (result,) <$> readRiverInputSnapshot session

connect :: Transport -> IO Peer
connect transport = do
  reader <- newFrameReader
  (registry, callback) <- receiveStartupRequests reader transport
  sendFrames
    transport
    [ registryGlobalFrame registry 7 "river_window_manager_v1" 4
    , registryGlobalFrame registry 8 "river_xkb_bindings_v1" 3
    , registryGlobalFrame registry 9 "river_layer_shell_v1" 1
    , registryGlobalFrame registry 10 "river_input_manager_v1" 2
    , registryGlobalFrame registry 11 "river_libinput_config_v1" 2
    , registryGlobalFrame registry 12 "river_xkb_config_v1" 3
    , registryGlobalFrame registry 56 "wl_output" 4
    , callbackDoneFrame callback 1
    ]
  input <- receiveGlobalBind reader transport "input manager" 10 "river_input_manager_v1" 2
  libinput <- receiveGlobalBind reader transport "libinput" 11 "river_libinput_config_v1" 2
  xkb <- receiveGlobalBind reader transport "XKB" 12 "river_xkb_config_v1" 3
  (manager, _, layerShell) <- receiveRuntimeBinds reader transport
  _ <- recordInputWakes reader manager
  pure (Peer reader transport manager layerShell input libinput xkb)

send :: Peer -> [IO ByteString] -> IO ()
send peer = sendFrames (peerTransport peer)

expect :: Peer -> ObjectId -> Opcode -> ArgumentEncoder () () -> Assertion
expect peer = receiveExpectedRequest (peerReader peer) (peerTransport peer)

-- | Announce a ready device of the given type. seki syncs once for each optional manager, XKB first.
announceDevice :: Peer -> Word32 -> Word32 -> IO (ObjectId, ObjectId, ObjectId)
announceDevice peer number kind = do
  device <- requireObjectId (0xff000000 + number)
  send peer [encodedFrame (peerInput peer) (Opcode 1) (putNewId device), encodedFrame device (Opcode 1) (putUint kind), encodedFrame device (Opcode 2) (putString "fixture"), encodedFrame device (Opcode 3) (pure ())]
  xkbSync <- receiveFrame (peerReader peer) (peerTransport peer) >>= decodeNewId
  libinputSync <- receiveFrame (peerReader peer) (peerTransport peer) >>= decodeNewId
  pure (device, xkbSync, libinputSync)

-- | Announce a ready keyboard device with a ready XKB facet.
announceKeyboard :: Peer -> Word32 -> IO (ObjectId, ObjectId)
announceKeyboard peer number = do
  (device, _, _) <- announceDevice peer number 0
  keyboard <- requireObjectId (0xff000001 + number)
  send peer [encodedFrame (peerXkb peer) (Opcode 1) (putNewId keyboard), encodedFrame keyboard (Opcode 1) (putObject device), encodedFrame keyboard (Opcode 7) (pure ())]
  pure (device, keyboard)

-- | Receive a request that creates an object and carries more arguments after it.
receiveNewId :: Peer -> ObjectId -> Opcode -> IO ObjectId
receiveNewId peer sender opcode = do
  frame <- receiveFrame (peerReader peer) (peerTransport peer)
  assertEqual "sender" sender (rawFrameSender frame)
  assertEqual "opcode" opcode (rawFrameOpcode frame)
  leadingNewId frame

leadingNewId :: RawFrame -> IO ObjectId
leadingNewId frame = decodeNewId frame{rawFramePayload = ByteString.take 4 (rawFramePayload frame)}

{- | Run manage sequences until seki sends @create_keymap@, which it does once
the keymap file is loaded, and finish the sequence that sent it.
-}
receiveKeymap :: Peer -> IO ObjectId
receiveKeymap peer = do
  takeDescriptors <- acceptDescriptors (peerReader peer)
  let go = do
        send peer [encodedFrame (peerManager peer) (Opcode 2) (pure ())]
        frame <- receiveFrame (peerReader peer) (peerTransport peer)
        if rawFrameSender frame == peerManager peer
          then do
            assertEqual "manage_finish" (Opcode 2) (rawFrameOpcode frame)
            render peer
            threadDelay 1000
            go
          else pure frame
  frame <- go
  keymap <- leadingNewId frame
  payload <- encodedPayload (putNewId keymap >> putUint 1)
  assertEqual "create_keymap" (RawFrame (peerXkb peer) (Opcode 2) payload) frame
  descriptors <- takeDescriptors
  assertEqual "one descriptor" 1 (length descriptors)
  mapM_ closeOwnedFd descriptors
  expect peer (peerManager peer) (Opcode 2) (pure ())
  render peer
  pure keymap

-- | One manage and render sequence in which seki sends nothing else.
cycleOnce :: Peer -> IO ()
cycleOnce peer = do
  send peer [encodedFrame (peerManager peer) (Opcode 2) (pure ())]
  expect peer (peerManager peer) (Opcode 2) (pure ())
  render peer

render :: Peer -> IO ()
render peer = do
  send peer [encodedFrame (peerManager peer) (Opcode 3) (pure ())]
  expect peer (peerManager peer) (Opcode 4) (pure ())

pollUntil :: String -> IO Bool -> IO ()
pollUntil label condition = go (5000 :: Int)
 where
  go 0 = assertFailure ("timed out: " <> label)
  go attempts = do
    done <- condition
    if done then pure () else threadDelay 1000 >> go (attempts - 1)

devices :: InputInventory -> [InputDevice]
devices = Map.elems . inputDevices

settingOutcomes :: InputInventory -> [(SettingKey, SettingOutcome)]
settingOutcomes inventory = [(key, settingOutcome result) | device <- devices inventory, (key, result) <- Map.toList (inputResults device)]

withKeymapFile :: (FilePath -> IO value) -> IO value
withKeymapFile action = withSystemTempDirectory "seki-keymap" $ \directory -> do
  let path = directory </> "keymap.xkb"
  writeFile path "xkb_keymap {};"
  action path
