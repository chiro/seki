{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.Libinput (FacetGeneration (..), FacetLifecycle (..), LibinputFacet (..), emptyFacet, encodeFloats, encodeDoubles, decodeFloats, decodeDouble, libinputKey, libinputKeys, updateFacet, supportsSetting, settingRequest) where

import Control.Monad (replicateM)
import Data.Bifunctor (first)
import Data.Binary.Get qualified as Get
import Data.Bits (complement, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as Lazy
import Data.Int (Int32)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32)
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)
import Seki.Internal.Input
import Seki.Protocol.RiverLibinputConfigV1 qualified as L
import Seki.Wire.Binding (RequestEncoder)
import Seki.Wire.Connection.ObjectTable (Object)
import Seki.Wire.Types (ObjectId)

newtype FacetGeneration = FacetGeneration Integer deriving (Eq, Ord, Show)

data FacetLifecycle = FacetDiscovering | FacetReady | FacetUnavailable | FacetRemoved deriving (Eq, Show)
data LibinputFacet = LibinputFacet
  { facetObject :: Maybe (Object L.RiverLibinputDeviceV1)
  , facetGeneration :: Maybe FacetGeneration
  , facetLifecycle :: FacetLifecycle
  , facetSupport :: Map SettingKey (Either Text Word32)
  , facetDefaults :: Map SettingKey InputSetting
  , facetCurrent :: Map SettingKey InputSetting
  , facetDiagnostics :: [Text]
  }
  deriving (Eq, Show)

emptyFacet :: FacetLifecycle -> LibinputFacet
emptyFacet lifecycle = LibinputFacet Nothing Nothing lifecycle Map.empty Map.empty Map.empty []

encodeFloats :: [Float] -> ByteString
encodeFloats = Lazy.toStrict . B.toLazyByteString . foldMap (case targetByteOrder of LittleEndian -> B.floatLE; BigEndian -> B.floatBE)
encodeDoubles :: [Double] -> ByteString
encodeDoubles = Lazy.toStrict . B.toLazyByteString . foldMap (case targetByteOrder of LittleEndian -> B.doubleLE; BigEndian -> B.doubleBE)

decodeFloats :: ByteString -> Either Text [Float]
decodeFloats bytes
  | BS.length bytes /= 24 = Left "calibration matrix must contain six native floats"
  | otherwise = finiteValues (Get.runGet (replicateM 6 Get.getFloathost) (Lazy.fromStrict bytes))
decodeDouble :: ByteString -> Either Text Double
decodeDouble bytes
  | BS.length bytes /= 8 = Left "speed must contain one native double"
  | otherwise = do
      values <- finiteValues [Get.runGet Get.getDoublehost (Lazy.fromStrict bytes)]
      case values of
        [value] -> Right value
        _ -> Left "invalid speed"
finiteValues :: (RealFloat a) => [a] -> Either Text [a]
finiteValues values
  | any (\v -> isNaN v || isInfinite v) values = Left "non-finite floating point payload"
  | otherwise = Right values

libinputKey :: SettingKey -> Bool
libinputKey key = key `elem` libinputKeys
libinputKeys :: [SettingKey]
libinputKeys = [SendEventsKey, TapKey, TapButtonMapKey, DragKey, DragLockKey, ThreeFingerDragKey, CalibrationMatrixKey, AccelerationKey, AccelSpeedKey, NaturalScrollKey, LeftHandedKey, ClickMethodKey, ClickfingerButtonMapKey, MiddleEmulationKey, ScrollMethodKey, ScrollButtonKey, ScrollButtonLockKey, DisableWhileTypingKey, DisableWhileTrackpointKey, RotationKey]

-- | A setting's wire numbers, used both to read events and to write requests.
class (Bounded a, Enum a) => WireEnum a where
  toWire :: a -> Word32

instance WireEnum Bool where
  toWire = \case
    False -> 0
    True -> 1

instance WireEnum SendEventsMode where
  toWire = \case
    EventsEnabled -> 0
    EventsDisabled -> 1
    EventsDisabledOnExternalMouse -> 2

instance WireEnum ButtonMap where
  toWire = \case
    LeftRightMiddle -> 0
    LeftMiddleRight -> 1

instance WireEnum DragLockMode where
  toWire = \case
    DragLockDisabled -> 0
    DragLockTimeout -> 1
    DragLockSticky -> 2

instance WireEnum ThreeFingerDragMode where
  toWire = \case
    ThreeFingerDragDisabled -> 0
    ThreeFingerDragEnabled -> 1
    FourFingerDragEnabled -> 2

instance WireEnum AccelProfile where
  toWire = \case
    AccelNone -> 0
    AccelFlat -> 1
    AccelAdaptive -> 2
    AccelCustom -> 4

instance WireEnum ClickMethod where
  toWire = \case
    ClickNone -> 0
    ClickButtonAreas -> 1
    ClickFinger -> 2

instance WireEnum ScrollMethod where
  toWire = \case
    ScrollNone -> 0
    ScrollTwoFinger -> 1
    ScrollEdge -> 2
    ScrollOnButton -> 4

fromWire :: (WireEnum a) => Text -> Word32 -> Either Text a
fromWire name value = maybe (Left ("unknown " <> name <> " value " <> showText value)) Right (find ((== value) . toWire) [minBound ..])

showText :: (Show a) => a -> Text
showText = Text.pack . show

-- | The setting an event reports, or why its value is not usable.
data Reading = Reading SettingKey (Either Text InputSetting)

-- Support is absent until its own event.
updateFacet :: L.RiverLibinputDeviceV1Event fd -> LibinputFacet -> LibinputFacet
updateFacet event facet = case event of
  L.RiverLibinputDeviceV1SendEventsSupport (L.RiverLibinputDeviceV1SendEventsModesFlags value) -> support [SendEventsKey] (knownFlags 3 value)
  L.RiverLibinputDeviceV1TapSupport value -> support [TapKey, TapButtonMapKey, DragKey, DragLockKey] (fingerCount value)
  L.RiverLibinputDeviceV1ThreeFingerDragSupport value -> support [ThreeFingerDragKey] (fingerCount value)
  L.RiverLibinputDeviceV1CalibrationMatrixSupport value -> support [CalibrationMatrixKey] (supported value)
  L.RiverLibinputDeviceV1AccelProfilesSupport (L.RiverLibinputDeviceV1AccelProfilesFlags value) -> support [AccelerationKey, AccelSpeedKey] (knownFlags 7 value)
  L.RiverLibinputDeviceV1NaturalScrollSupport value -> support [NaturalScrollKey] (supported value)
  L.RiverLibinputDeviceV1LeftHandedSupport value -> support [LeftHandedKey] (supported value)
  L.RiverLibinputDeviceV1ClickMethodSupport (L.RiverLibinputDeviceV1ClickMethodsFlags value) -> support [ClickMethodKey, ClickfingerButtonMapKey] (knownFlags 3 value)
  L.RiverLibinputDeviceV1MiddleEmulationSupport value -> support [MiddleEmulationKey] (supported value)
  L.RiverLibinputDeviceV1ScrollMethodSupport (L.RiverLibinputDeviceV1ScrollMethodsFlags value) -> support [ScrollMethodKey, ScrollButtonKey, ScrollButtonLockKey] (knownFlags 7 value)
  L.RiverLibinputDeviceV1DwtSupport value -> support [DisableWhileTypingKey] (supported value)
  L.RiverLibinputDeviceV1DwtpSupport value -> support [DisableWhileTrackpointKey] (supported value)
  L.RiverLibinputDeviceV1RotationSupport value -> support [RotationKey] (supported value)
  L.RiverLibinputDeviceV1SendEventsDefault value -> recordDefault (sendEvents value)
  L.RiverLibinputDeviceV1SendEventsCurrent value -> recordCurrent (sendEvents value)
  L.RiverLibinputDeviceV1TapDefault value -> recordDefault (tap value)
  L.RiverLibinputDeviceV1TapCurrent value -> recordCurrent (tap value)
  L.RiverLibinputDeviceV1TapButtonMapDefault value -> recordDefault (tapButtonMap value)
  L.RiverLibinputDeviceV1TapButtonMapCurrent value -> recordCurrent (tapButtonMap value)
  L.RiverLibinputDeviceV1DragDefault value -> recordDefault (drag value)
  L.RiverLibinputDeviceV1DragCurrent value -> recordCurrent (drag value)
  L.RiverLibinputDeviceV1DragLockDefault value -> recordDefault (dragLock value)
  L.RiverLibinputDeviceV1DragLockCurrent value -> recordCurrent (dragLock value)
  L.RiverLibinputDeviceV1ThreeFingerDragDefault value -> recordDefault (threeFingerDrag value)
  L.RiverLibinputDeviceV1ThreeFingerDragCurrent value -> recordCurrent (threeFingerDrag value)
  L.RiverLibinputDeviceV1CalibrationMatrixDefault value -> recordDefault (calibrationMatrix value)
  L.RiverLibinputDeviceV1CalibrationMatrixCurrent value -> recordCurrent (calibrationMatrix value)
  L.RiverLibinputDeviceV1AccelProfileDefault value -> recordDefault (accelProfile value)
  L.RiverLibinputDeviceV1AccelProfileCurrent value -> recordCurrent (accelProfile value)
  L.RiverLibinputDeviceV1AccelSpeedDefault value -> recordDefault (accelSpeed value)
  L.RiverLibinputDeviceV1AccelSpeedCurrent value -> recordCurrent (accelSpeed value)
  L.RiverLibinputDeviceV1NaturalScrollDefault value -> recordDefault (naturalScroll value)
  L.RiverLibinputDeviceV1NaturalScrollCurrent value -> recordCurrent (naturalScroll value)
  L.RiverLibinputDeviceV1LeftHandedDefault value -> recordDefault (leftHanded value)
  L.RiverLibinputDeviceV1LeftHandedCurrent value -> recordCurrent (leftHanded value)
  L.RiverLibinputDeviceV1ClickMethodDefault value -> recordDefault (clickMethod value)
  L.RiverLibinputDeviceV1ClickMethodCurrent value -> recordCurrent (clickMethod value)
  L.RiverLibinputDeviceV1ClickfingerButtonMapDefault value -> recordDefault (clickfingerButtonMap value)
  L.RiverLibinputDeviceV1ClickfingerButtonMapCurrent value -> recordCurrent (clickfingerButtonMap value)
  L.RiverLibinputDeviceV1MiddleEmulationDefault value -> recordDefault (middleEmulation value)
  L.RiverLibinputDeviceV1MiddleEmulationCurrent value -> recordCurrent (middleEmulation value)
  L.RiverLibinputDeviceV1ScrollMethodDefault value -> recordDefault (scrollMethod value)
  L.RiverLibinputDeviceV1ScrollMethodCurrent value -> recordCurrent (scrollMethod value)
  L.RiverLibinputDeviceV1ScrollButtonDefault value -> recordDefault (scrollButton value)
  L.RiverLibinputDeviceV1ScrollButtonCurrent value -> recordCurrent (scrollButton value)
  L.RiverLibinputDeviceV1ScrollButtonLockDefault value -> recordDefault (scrollButtonLock value)
  L.RiverLibinputDeviceV1ScrollButtonLockCurrent value -> recordCurrent (scrollButtonLock value)
  L.RiverLibinputDeviceV1DwtDefault value -> recordDefault (dwt value)
  L.RiverLibinputDeviceV1DwtCurrent value -> recordCurrent (dwt value)
  L.RiverLibinputDeviceV1DwtpDefault value -> recordDefault (dwtp value)
  L.RiverLibinputDeviceV1DwtpCurrent value -> recordCurrent (dwtp value)
  L.RiverLibinputDeviceV1RotationDefault value -> recordDefault (rotation value)
  L.RiverLibinputDeviceV1RotationCurrent value -> recordCurrent (rotation value)
  L.RiverLibinputDeviceV1Done -> facet{facetLifecycle = FacetReady}
  L.RiverLibinputDeviceV1Removed -> facet{facetLifecycle = FacetRemoved}
  L.RiverLibinputDeviceV1InputDevice _ -> facet
 where
  support keys value = facet{facetSupport = foldr (`Map.insert` value) (facetSupport facet) keys}
  recordDefault = record (\change -> facet{facetDefaults = change (facetDefaults facet)})
  recordCurrent = record (\change -> facet{facetCurrent = change (facetCurrent facet)})

  sendEvents (L.RiverLibinputDeviceV1SendEventsModesFlags value) = Reading SendEventsKey (SendEvents <$> fromWire "send_events" value)
  tap (L.RiverLibinputDeviceV1TapStateEnum value) = Reading TapKey (Tap <$> fromWire "tap" value)
  tapButtonMap (L.RiverLibinputDeviceV1TapButtonMapEnum value) = Reading TapButtonMapKey (TapButtonMap <$> fromWire "tap_button_map" value)
  drag (L.RiverLibinputDeviceV1DragStateEnum value) = Reading DragKey (Drag <$> fromWire "drag" value)
  dragLock (L.RiverLibinputDeviceV1DragLockStateEnum value) = Reading DragLockKey (DragLock <$> fromWire "drag_lock" value)
  threeFingerDrag (L.RiverLibinputDeviceV1ThreeFingerDragStateEnum value) = Reading ThreeFingerDragKey (ThreeFingerDrag <$> fromWire "three_finger_drag" value)
  calibrationMatrix value = Reading CalibrationMatrixKey (CalibrationMatrix <$> decodeFloats value)
  accelProfile (L.RiverLibinputDeviceV1AccelProfileEnum value) = Reading AccelerationKey ((Acceleration . AccelerationProfile) <$> fromWire "accel_profile" value)
  accelSpeed value = Reading AccelSpeedKey (AccelSpeed <$> decodeDouble value)
  naturalScroll (L.RiverLibinputDeviceV1NaturalScrollStateEnum value) = Reading NaturalScrollKey (NaturalScroll <$> fromWire "natural_scroll" value)
  leftHanded (L.RiverLibinputDeviceV1LeftHandedStateEnum value) = Reading LeftHandedKey (LeftHanded <$> fromWire "left_handed" value)
  clickMethod (L.RiverLibinputDeviceV1ClickMethodEnum value) = Reading ClickMethodKey (ClickMethod <$> fromWire "click_method" value)
  clickfingerButtonMap (L.RiverLibinputDeviceV1ClickfingerButtonMapEnum value) = Reading ClickfingerButtonMapKey (ClickfingerButtonMap <$> fromWire "clickfinger_button_map" value)
  middleEmulation (L.RiverLibinputDeviceV1MiddleEmulationStateEnum value) = Reading MiddleEmulationKey (MiddleEmulation <$> fromWire "middle_emulation" value)
  scrollMethod (L.RiverLibinputDeviceV1ScrollMethodEnum value) = Reading ScrollMethodKey (ScrollMethod <$> fromWire "scroll_method" value)
  scrollButton value = Reading ScrollButtonKey (Right (ScrollButton value))
  scrollButtonLock (L.RiverLibinputDeviceV1ScrollButtonLockStateEnum value) = Reading ScrollButtonLockKey (ScrollButtonLock <$> fromWire "scroll_button_lock" value)
  dwt (L.RiverLibinputDeviceV1DwtStateEnum value) = Reading DisableWhileTypingKey (DisableWhileTyping <$> fromWire "dwt" value)
  dwtp (L.RiverLibinputDeviceV1DwtpStateEnum value) = Reading DisableWhileTrackpointKey (DisableWhileTrackpoint <$> fromWire "dwtp" value)
  rotation value = Reading RotationKey (Right (Rotation value))

-- | Flag support, usable only when every reported bit is known.
knownFlags :: Word32 -> Word32 -> Either Text Word32
knownFlags known value
  | value .&. complement known /= 0 = Left (showText value)
  | otherwise = Right value

fingerCount :: Int32 -> Either Text Word32
fingerCount value
  | value < 0 = Left (showText value)
  | otherwise = Right (fromIntegral value)

supported :: Int32 -> Either Text Word32
supported value = Right (if value == 0 then 0 else 1)

-- | Store a usable reading. An unusable one removes the old value and adds a diagnostic.
record :: ((Map SettingKey InputSetting -> Map SettingKey InputSetting) -> LibinputFacet) -> Reading -> LibinputFacet
record change (Reading key decoded) = case decoded >>= validated of
  Left diagnostic -> addDiagnostic (showText key <> ": " <> diagnostic) (change (Map.delete key))
  Right value -> change (Map.insert key value)
 where
  validated value = first showText (value <$ validateInputSetting value)
  addDiagnostic diagnostic facet = facet{facetDiagnostics = take 16 (diagnostic : facetDiagnostics facet)}

-- Unknown or undiscovered support is Nothing; False is explicitly unsupported.
supportsSetting :: LibinputFacet -> InputSetting -> Maybe Bool
supportsSetting facet setting = case Map.lookup (settingKey setting) (facetSupport facet) of
  Nothing -> Nothing
  Just (Left _) -> Nothing
  Just (Right mask) -> Just $ case setting of
    SendEvents EventsEnabled -> True
    SendEvents EventsDisabled -> mask .&. 1 /= 0
    SendEvents EventsDisabledOnExternalMouse -> mask .&. 2 /= 0
    ThreeFingerDrag FourFingerDragEnabled -> mask >= 4
    ThreeFingerDrag _ -> mask >= 3
    Acceleration (AccelerationProfile AccelNone) -> mask /= 0
    Acceleration (AccelerationProfile AccelFlat) -> mask .&. 1 /= 0
    Acceleration (AccelerationProfile AccelAdaptive) -> mask .&. 2 /= 0
    Acceleration _ -> mask .&. 4 /= 0
    ClickMethod ClickNone -> mask /= 0
    ClickMethod ClickButtonAreas -> mask .&. 1 /= 0
    ClickMethod ClickFinger -> mask .&. 2 /= 0
    ClickfingerButtonMap _ -> mask .&. 2 /= 0
    ScrollMethod ScrollNone -> mask /= 0
    ScrollMethod ScrollTwoFinger -> mask .&. 1 /= 0
    ScrollMethod ScrollEdge -> mask .&. 2 /= 0
    ScrollMethod ScrollOnButton -> mask .&. 4 /= 0
    ScrollButton _ -> mask .&. 4 /= 0
    ScrollButtonLock _ -> mask .&. 4 /= 0
    _ -> mask /= 0

settingRequest :: InputSetting -> Maybe (ObjectId -> RequestEncoder fd)
settingRequest = \case
  SendEvents value -> Just (`L.encodeRiverLibinputDeviceV1SetSendEvents` L.RiverLibinputDeviceV1SendEventsModesFlags (toWire value))
  Tap value -> Just (`L.encodeRiverLibinputDeviceV1SetTap` L.RiverLibinputDeviceV1TapStateEnum (toWire value))
  TapButtonMap value -> Just (`L.encodeRiverLibinputDeviceV1SetTapButtonMap` L.RiverLibinputDeviceV1TapButtonMapEnum (toWire value))
  Drag value -> Just (`L.encodeRiverLibinputDeviceV1SetDrag` L.RiverLibinputDeviceV1DragStateEnum (toWire value))
  DragLock value -> Just (`L.encodeRiverLibinputDeviceV1SetDragLock` L.RiverLibinputDeviceV1DragLockStateEnum (toWire value))
  ThreeFingerDrag value -> Just (`L.encodeRiverLibinputDeviceV1SetThreeFingerDrag` L.RiverLibinputDeviceV1ThreeFingerDragStateEnum (toWire value))
  CalibrationMatrix value -> Just (`L.encodeRiverLibinputDeviceV1SetCalibrationMatrix` encodeFloats value)
  Acceleration (AccelerationProfile value) -> Just (`L.encodeRiverLibinputDeviceV1SetAccelProfile` L.RiverLibinputDeviceV1AccelProfileEnum (toWire value))
  AccelSpeed value -> Just (`L.encodeRiverLibinputDeviceV1SetAccelSpeed` encodeDoubles [value])
  NaturalScroll value -> Just (`L.encodeRiverLibinputDeviceV1SetNaturalScroll` L.RiverLibinputDeviceV1NaturalScrollStateEnum (toWire value))
  LeftHanded value -> Just (`L.encodeRiverLibinputDeviceV1SetLeftHanded` L.RiverLibinputDeviceV1LeftHandedStateEnum (toWire value))
  ClickMethod value -> Just (`L.encodeRiverLibinputDeviceV1SetClickMethod` L.RiverLibinputDeviceV1ClickMethodEnum (toWire value))
  ClickfingerButtonMap value -> Just (`L.encodeRiverLibinputDeviceV1SetClickfingerButtonMap` L.RiverLibinputDeviceV1ClickfingerButtonMapEnum (toWire value))
  MiddleEmulation value -> Just (`L.encodeRiverLibinputDeviceV1SetMiddleEmulation` L.RiverLibinputDeviceV1MiddleEmulationStateEnum (toWire value))
  ScrollMethod value -> Just (`L.encodeRiverLibinputDeviceV1SetScrollMethod` L.RiverLibinputDeviceV1ScrollMethodEnum (toWire value))
  ScrollButton value -> Just (`L.encodeRiverLibinputDeviceV1SetScrollButton` value)
  ScrollButtonLock value -> Just (`L.encodeRiverLibinputDeviceV1SetScrollButtonLock` L.RiverLibinputDeviceV1ScrollButtonLockStateEnum (toWire value))
  DisableWhileTyping value -> Just (`L.encodeRiverLibinputDeviceV1SetDwt` L.RiverLibinputDeviceV1DwtStateEnum (toWire value))
  DisableWhileTrackpoint value -> Just (`L.encodeRiverLibinputDeviceV1SetDwtp` L.RiverLibinputDeviceV1DwtpStateEnum (toWire value))
  Rotation value -> Just (`L.encodeRiverLibinputDeviceV1SetRotation` value)
  _ -> Nothing
