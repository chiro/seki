{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.LibinputTest (tests) where

import Data.ByteString (ByteString)
import Data.Int (Int32)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32)
import Seki.Internal.Input
import Seki.Protocol.RiverLibinputConfigV1 qualified as L
import Seki.Run.Libinput
import Seki.Wire.Arguments
import Seki.Wire.Binding (RequestEncoder (..))
import Seki.Wire.Types (ObjectId, Opcode (..), mkObjectId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

type Event = L.RiverLibinputDeviceV1Event ()

-- | One enum setting, with its wire numbers as the river protocol defines them.
data EnumSetting = EnumSetting
  { enumKey :: SettingKey
  , enumName :: Text
  , enumOpcode :: Word32
  , enumDefault :: Word32 -> Event
  , enumCurrent :: Word32 -> Event
  , enumValues :: [(Word32, InputSetting)]
  , enumUnknown :: [Word32]
  }

tests :: TestTree
tests =
  testGroup
    "libinput wire values"
    [ testGroup "enum settings" [testCase (Text.unpack (enumName setting)) (checkEnum setting) | setting <- enumSettings]
    , testCase "raw settings" $ do
        checkRoundTrip 17 (putUint 274) (L.RiverLibinputDeviceV1ScrollButtonDefault 274) (L.RiverLibinputDeviceV1ScrollButtonCurrent 274) (ScrollButton 274)
        checkRoundTrip 21 (putUint 90) (L.RiverLibinputDeviceV1RotationDefault 90) (L.RiverLibinputDeviceV1RotationCurrent 90) (Rotation 90)
        let matrix = encodeFloats [1, 0, 0.5, 0, 1, 0]
            speed = encodeDoubles [-0.25]
        checkRoundTrip 7 (putArray matrix) (L.RiverLibinputDeviceV1CalibrationMatrixDefault matrix) (L.RiverLibinputDeviceV1CalibrationMatrixCurrent matrix) (CalibrationMatrix [1, 0, 0.5, 0, 1, 0])
        checkRoundTrip 9 (putArray speed) (L.RiverLibinputDeviceV1AccelSpeedDefault speed) (L.RiverLibinputDeviceV1AccelSpeedCurrent speed) (AccelSpeed (-0.25))
    , testCase "rejected raw values drop the old value and name the setting" $ do
        checkRejected (Rotation 90) L.RiverLibinputDeviceV1RotationDefault L.RiverLibinputDeviceV1RotationCurrent 360 "RotationKey: InvalidRotation"
        checkRejected (AccelSpeed 0.5) L.RiverLibinputDeviceV1AccelSpeedDefault L.RiverLibinputDeviceV1AccelSpeedCurrent (encodeDoubles [2]) "AccelSpeedKey: InvalidAccelSpeed"
        checkRejected (AccelSpeed 0.5) L.RiverLibinputDeviceV1AccelSpeedDefault L.RiverLibinputDeviceV1AccelSpeedCurrent "short" "AccelSpeedKey: speed must contain one native double"
        checkRejected (CalibrationMatrix [1, 0, 0, 0, 1, 0]) L.RiverLibinputDeviceV1CalibrationMatrixDefault L.RiverLibinputDeviceV1CalibrationMatrixCurrent "short" "CalibrationMatrixKey: calibration matrix must contain six native floats"
    , testCase "the newest sixteen diagnostics are kept" $ do
        let facet = foldl' (flip updateFacet) discovering [L.RiverLibinputDeviceV1RotationCurrent 360 | _ <- [1 .. 20 :: Int]]
            newest = updateFacet (tapCurrent 9) facet
        assertEqual "count" 16 (length (facetDiagnostics newest))
        assertEqual "newest first" ["TapKey: unknown tap value 9"] (take 1 (facetDiagnostics newest))
    , testCase "flag support accepts known bits and rejects the rest" $ do
        checkFlags (L.RiverLibinputDeviceV1SendEventsSupport . L.RiverLibinputDeviceV1SendEventsModesFlags) 3 [SendEventsKey]
        checkFlags (L.RiverLibinputDeviceV1AccelProfilesSupport . L.RiverLibinputDeviceV1AccelProfilesFlags) 7 [AccelerationKey, AccelSpeedKey]
        checkFlags (L.RiverLibinputDeviceV1ClickMethodSupport . L.RiverLibinputDeviceV1ClickMethodsFlags) 3 [ClickMethodKey, ClickfingerButtonMapKey]
        checkFlags (L.RiverLibinputDeviceV1ScrollMethodSupport . L.RiverLibinputDeviceV1ScrollMethodsFlags) 7 [ScrollMethodKey, ScrollButtonKey, ScrollButtonLockKey]
    , testCase "finger count support rejects negative counts" $ do
        checkSupport L.RiverLibinputDeviceV1TapSupport [(0, Right 0), (3, Right 3), (-1, Left "-1")] [TapKey, TapButtonMapKey, DragKey, DragLockKey]
        checkSupport L.RiverLibinputDeviceV1ThreeFingerDragSupport [(0, Right 0), (4, Right 4), (-2, Left "-2")] [ThreeFingerDragKey]
    , testCase "boolean support treats every nonzero value as supported" $ do
        checkBoolean L.RiverLibinputDeviceV1CalibrationMatrixSupport CalibrationMatrixKey
        checkBoolean L.RiverLibinputDeviceV1NaturalScrollSupport NaturalScrollKey
        checkBoolean L.RiverLibinputDeviceV1LeftHandedSupport LeftHandedKey
        checkBoolean L.RiverLibinputDeviceV1MiddleEmulationSupport MiddleEmulationKey
        checkBoolean L.RiverLibinputDeviceV1DwtSupport DisableWhileTypingKey
        checkBoolean L.RiverLibinputDeviceV1DwtpSupport DisableWhileTrackpointKey
        checkBoolean L.RiverLibinputDeviceV1RotationSupport RotationKey
    , testCase "done and removed change only the lifecycle" $ do
        let populated = updateFacet (tapCurrent 1) discovering
        assertEqual "done" populated{facetLifecycle = FacetReady} (updateFacet L.RiverLibinputDeviceV1Done populated)
        assertEqual "removed" populated{facetLifecycle = FacetRemoved} (updateFacet L.RiverLibinputDeviceV1Removed populated)
        device <- objectId 5
        assertEqual "input device" populated (updateFacet (L.RiverLibinputDeviceV1InputDevice device) populated)
    , testCase "settings outside this protocol request have no encoder" $
        mapM_
          (\setting -> request setting >>= assertEqual (show setting) Nothing)
          [NumLock True, Keymap "/keymap", Acceleration (AccelerationCurves [AccelCurve CurveMotion 1 [0, 1]])]
    ]

enumSettings :: [EnumSetting]
enumSettings =
  [ EnumSetting SendEventsKey "send_events" 1 (L.RiverLibinputDeviceV1SendEventsDefault . L.RiverLibinputDeviceV1SendEventsModesFlags) (L.RiverLibinputDeviceV1SendEventsCurrent . L.RiverLibinputDeviceV1SendEventsModesFlags) [(0, SendEvents EventsEnabled), (1, SendEvents EventsDisabled), (2, SendEvents EventsDisabledOnExternalMouse)] [3]
  , EnumSetting TapKey "tap" 2 (L.RiverLibinputDeviceV1TapDefault . L.RiverLibinputDeviceV1TapStateEnum) tapCurrent (booleans Tap) [2]
  , EnumSetting TapButtonMapKey "tap_button_map" 3 (L.RiverLibinputDeviceV1TapButtonMapDefault . L.RiverLibinputDeviceV1TapButtonMapEnum) (L.RiverLibinputDeviceV1TapButtonMapCurrent . L.RiverLibinputDeviceV1TapButtonMapEnum) (buttonMaps TapButtonMap) [2]
  , EnumSetting DragKey "drag" 4 (L.RiverLibinputDeviceV1DragDefault . L.RiverLibinputDeviceV1DragStateEnum) (L.RiverLibinputDeviceV1DragCurrent . L.RiverLibinputDeviceV1DragStateEnum) (booleans Drag) [2]
  , EnumSetting DragLockKey "drag_lock" 5 (L.RiverLibinputDeviceV1DragLockDefault . L.RiverLibinputDeviceV1DragLockStateEnum) (L.RiverLibinputDeviceV1DragLockCurrent . L.RiverLibinputDeviceV1DragLockStateEnum) [(0, DragLock DragLockDisabled), (1, DragLock DragLockTimeout), (2, DragLock DragLockSticky)] [3]
  , EnumSetting ThreeFingerDragKey "three_finger_drag" 6 (L.RiverLibinputDeviceV1ThreeFingerDragDefault . L.RiverLibinputDeviceV1ThreeFingerDragStateEnum) (L.RiverLibinputDeviceV1ThreeFingerDragCurrent . L.RiverLibinputDeviceV1ThreeFingerDragStateEnum) [(0, ThreeFingerDrag ThreeFingerDragDisabled), (1, ThreeFingerDrag ThreeFingerDragEnabled), (2, ThreeFingerDrag FourFingerDragEnabled)] [3]
  , EnumSetting AccelerationKey "accel_profile" 8 (L.RiverLibinputDeviceV1AccelProfileDefault . L.RiverLibinputDeviceV1AccelProfileEnum) (L.RiverLibinputDeviceV1AccelProfileCurrent . L.RiverLibinputDeviceV1AccelProfileEnum) [(wire, Acceleration (AccelerationProfile profile)) | (wire, profile) <- [(0, AccelNone), (1, AccelFlat), (2, AccelAdaptive), (4, AccelCustom)]] [3, 5]
  , EnumSetting NaturalScrollKey "natural_scroll" 11 (L.RiverLibinputDeviceV1NaturalScrollDefault . L.RiverLibinputDeviceV1NaturalScrollStateEnum) (L.RiverLibinputDeviceV1NaturalScrollCurrent . L.RiverLibinputDeviceV1NaturalScrollStateEnum) (booleans NaturalScroll) [2]
  , EnumSetting LeftHandedKey "left_handed" 12 (L.RiverLibinputDeviceV1LeftHandedDefault . L.RiverLibinputDeviceV1LeftHandedStateEnum) (L.RiverLibinputDeviceV1LeftHandedCurrent . L.RiverLibinputDeviceV1LeftHandedStateEnum) (booleans LeftHanded) [2]
  , EnumSetting ClickMethodKey "click_method" 13 (L.RiverLibinputDeviceV1ClickMethodDefault . L.RiverLibinputDeviceV1ClickMethodEnum) (L.RiverLibinputDeviceV1ClickMethodCurrent . L.RiverLibinputDeviceV1ClickMethodEnum) [(0, ClickMethod ClickNone), (1, ClickMethod ClickButtonAreas), (2, ClickMethod ClickFinger)] [3]
  , EnumSetting ClickfingerButtonMapKey "clickfinger_button_map" 14 (L.RiverLibinputDeviceV1ClickfingerButtonMapDefault . L.RiverLibinputDeviceV1ClickfingerButtonMapEnum) (L.RiverLibinputDeviceV1ClickfingerButtonMapCurrent . L.RiverLibinputDeviceV1ClickfingerButtonMapEnum) (buttonMaps ClickfingerButtonMap) [2]
  , EnumSetting MiddleEmulationKey "middle_emulation" 15 (L.RiverLibinputDeviceV1MiddleEmulationDefault . L.RiverLibinputDeviceV1MiddleEmulationStateEnum) (L.RiverLibinputDeviceV1MiddleEmulationCurrent . L.RiverLibinputDeviceV1MiddleEmulationStateEnum) (booleans MiddleEmulation) [2]
  , EnumSetting ScrollMethodKey "scroll_method" 16 (L.RiverLibinputDeviceV1ScrollMethodDefault . L.RiverLibinputDeviceV1ScrollMethodEnum) (L.RiverLibinputDeviceV1ScrollMethodCurrent . L.RiverLibinputDeviceV1ScrollMethodEnum) [(0, ScrollMethod ScrollNone), (1, ScrollMethod ScrollTwoFinger), (2, ScrollMethod ScrollEdge), (4, ScrollMethod ScrollOnButton)] [3, 5]
  , EnumSetting ScrollButtonLockKey "scroll_button_lock" 18 (L.RiverLibinputDeviceV1ScrollButtonLockDefault . L.RiverLibinputDeviceV1ScrollButtonLockStateEnum) (L.RiverLibinputDeviceV1ScrollButtonLockCurrent . L.RiverLibinputDeviceV1ScrollButtonLockStateEnum) (booleans ScrollButtonLock) [2]
  , EnumSetting DisableWhileTypingKey "dwt" 19 (L.RiverLibinputDeviceV1DwtDefault . L.RiverLibinputDeviceV1DwtStateEnum) (L.RiverLibinputDeviceV1DwtCurrent . L.RiverLibinputDeviceV1DwtStateEnum) (booleans DisableWhileTyping) [2]
  , EnumSetting DisableWhileTrackpointKey "dwtp" 20 (L.RiverLibinputDeviceV1DwtpDefault . L.RiverLibinputDeviceV1DwtpStateEnum) (L.RiverLibinputDeviceV1DwtpCurrent . L.RiverLibinputDeviceV1DwtpStateEnum) (booleans DisableWhileTrackpoint) [2]
  ]
 where
  booleans wrap = [(0, wrap False), (1, wrap True)]
  buttonMaps wrap = [(0, wrap LeftRightMiddle), (1, wrap LeftMiddleRight)]

tapCurrent :: Word32 -> Event
tapCurrent = L.RiverLibinputDeviceV1TapCurrent . L.RiverLibinputDeviceV1TapStateEnum

discovering :: LibinputFacet
discovering = emptyFacet FacetDiscovering

checkEnum :: EnumSetting -> Assertion
checkEnum setting = do
  mapM_ (\(wire, value) -> checkRoundTrip (enumOpcode setting) (putUint wire) (enumDefault setting wire) (enumCurrent setting wire) value) (enumValues setting)
  mapM_
    ( \(wire, (_, old)) ->
        checkRejected old (enumDefault setting) (enumCurrent setting) wire $
          Text.pack (show (enumKey setting)) <> ": unknown " <> enumName setting <> " value " <> Text.pack (show wire)
    )
    [(wire, value) | wire <- maxBound : enumUnknown setting, value <- take 1 (enumValues setting)]

-- | A default event fills only the defaults, a current event fills only the current values, and the request sends the same number back.
checkRoundTrip :: Word32 -> ArgumentEncoder () () -> Event -> Event -> InputSetting -> Assertion
checkRoundTrip opcode argument defaultEvent currentEvent setting = do
  let recorded = Map.singleton (settingKey setting) setting
  assertEqual ("default " <> show setting) discovering{facetDefaults = recorded} (updateFacet defaultEvent discovering)
  assertEqual ("current " <> show setting) discovering{facetCurrent = recorded} (updateFacet currentEvent discovering)
  result <- objectId 7
  expected <- encoded (putNewId result >> argument)
  actual <- request setting
  assertEqual ("request " <> show setting) (Just (Opcode (fromIntegral opcode), expected)) actual

-- | A rejected value removes the old one from its own map, leaves the other map alone, and adds one diagnostic.
checkRejected :: InputSetting -> (wire -> Event) -> (wire -> Event) -> wire -> Text -> Assertion
checkRejected old defaultEvent currentEvent wire diagnostic = do
  let recorded = Map.singleton (settingKey old) old
      populated = discovering{facetDefaults = recorded, facetCurrent = recorded}
  assertEqual "default" populated{facetDefaults = Map.empty, facetDiagnostics = [diagnostic]} (updateFacet (defaultEvent wire) populated)
  assertEqual "current" populated{facetCurrent = Map.empty, facetDiagnostics = [diagnostic]} (updateFacet (currentEvent wire) populated)

checkFlags :: (Word32 -> Event) -> Word32 -> [SettingKey] -> Assertion
checkFlags event known = checkSupport event [(0, Right 0), (1, Right 1), (known, Right known), (known + 1, Left (Text.pack (show (known + 1))))]

checkBoolean :: (Int32 -> Event) -> SettingKey -> Assertion
checkBoolean event key = checkSupport event [(0, Right 0), (1, Right 1), (5, Right 1), (-1, Right 1)] [key]

checkSupport :: (Show wire) => (wire -> Event) -> [(wire, Either Text Word32)] -> [SettingKey] -> Assertion
checkSupport event cases keys =
  mapM_
    ( \(wire, support) ->
        assertEqual
          (show keys <> " " <> show wire)
          discovering{facetSupport = Map.fromList [(key, support) | key <- keys]}
          (updateFacet (event wire) discovering)
    )
    cases

request :: InputSetting -> IO (Maybe (Opcode, ByteString))
request setting = do
  result <- objectId 7
  case settingRequest setting of
    Nothing -> pure Nothing
    Just build -> do
      let encoder = build result :: RequestEncoder ()
      payload <- encoded (requestArguments encoder)
      pure (Just (requestOpcode encoder, payload))

encoded :: ArgumentEncoder () () -> IO ByteString
encoded encoder = case runArgumentEncoder encoder of
  Left failure -> assertFailure (show failure)
  Right ((), payload, _) -> pure payload

objectId :: Word32 -> IO ObjectId
objectId value = maybe (assertFailure "invalid object ID") pure (mkObjectId value)
