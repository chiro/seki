{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Scanner.ProtocolBindingsTest (tests) where

import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Binary.Put (putWord32host, runPut)
import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Coerce (Coercible, coerce)
import Data.Int (Int32)
import Data.List (nub, sort)
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word16, Word32, Word8)
import Seki.Fixture.Protocol.ExtImageCaptureSourceV1 qualified as ExtImageCaptureSource
import Seki.Fixture.Protocol.ExtImageCopyCaptureV1 qualified as ExtImageCopyCapture
import Seki.Fixture.Protocol.WlrLayerShellUnstableV1 qualified as WlrLayerShell
import Seki.Fixture.Protocol.WlrVirtualPointerUnstableV1 qualified as WlrVirtualPointer
import Seki.Fixture.Protocol.XdgShell qualified as XdgShell
import Seki.Protocol.CursorShapeV1 qualified as CursorShape
import Seki.Protocol.RiverInputManagementV1 qualified as RiverInput
import Seki.Protocol.RiverLayerShellV1 qualified as RiverLayerShell
import Seki.Protocol.RiverLibinputConfigV1 qualified as RiverLibinput
import Seki.Protocol.RiverWindowManagementV1 qualified as RiverWindow
import Seki.Protocol.RiverXkbBindingsV1 qualified as RiverXkb
import Seki.Protocol.RiverXkbConfigV1 qualified as RiverXkbConfig
import Seki.Protocol.SinglePixelBufferV1 qualified as SinglePixelBuffer
import Seki.Protocol.Viewporter qualified as Viewporter
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Scanner.IR qualified as IR
import Seki.Scanner.Parse (parseProtocolFile)
import Seki.Wire.Arguments (
  ArgumentDecoder,
  ArgumentEncoder,
  DecodeResult (..),
  runArgumentEncoder,
  runCompleteArgumentDecoder,
 )
import Seki.Wire.Arguments qualified as Arguments
import Seki.Wire.Binding qualified as Binding
import Seki.Wire.Codec (decodeFrame)
import Seki.Wire.Connection.Event (
  EventPreparationError (..),
  finalizeDecodedEvent,
  prepareEvent,
  preparedEventDestructor,
  preparedEventInterface,
  preparedEventName,
  preparedEventNewIds,
  preparedEventOpcode,
  preparedEventSince,
  preparedEventVersion,
 )
import Seki.Wire.Connection.ObjectTable (
  Object,
  ObjectInfo (..),
  ObjectLifecycle (..),
  ObjectTable,
  allocateClientObject,
  defaultObjectLimit,
  lookupObjectInfo,
  newObjectTable,
  objectId,
  retiredObjectCount,
  serverObjectIdMinimum,
  validateObject,
 )
import Seki.Wire.Connection.Request (
  PreparedRequest (..),
  RequestPreparationError (..),
  prepareRequest,
 )
import Seki.Wire.Types (
  FrameDecode (..),
  Opcode (..),
  RawFrame (..),
 )
import Seki.Wire.Types qualified as Wire
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.QuickCheck (
  Arbitrary (arbitrary),
  Gen,
  Property,
  chooseBoundedIntegral,
  chooseInt,
  forAll,
  frequency,
  ioProperty,
  oneof,
  sized,
  suchThat,
  vectorOf,
 )
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck qualified as QuickCheck

tests :: TestTree
tests =
  withResource loadParsedManifest (const (pure ())) $ \getManifest ->
    testGroup
      "ProtocolBindings"
      [ testCase
          "manifest covers all 15 generated protocol modules and vendored XML definitions"
          (getManifest >>= testManifestCompleteness)
      , testCase
          "interface metadata matches parsed protocol IR across all 15 modules"
          (getManifest >>= testInterfaceMetadata)
      , testCase
          "request metadata, version gating, destructors, and wire round-trip match IR"
          (getManifest >>= testRequestMetadataAndVersionGating)
      , testCase
          "event metadata, version gating, destructors, new_ids, and unknown opcodes match IR"
          (getManifest >>= testEventMetadataAndVersionGating)
      , QuickCheck.testProperty
          "all generated request encoders round-trip randomized wire arguments"
          (propRequestEncodersRoundTrip getManifest)
      , QuickCheck.testProperty
          "all generated event decoders round-trip synthesized wire payloads and extract new_ids"
          (propEventDecodersRoundTrip getManifest)
      , QuickCheck.testProperty
          "all generated event decoders reject arbitrary unknown opcodes"
          (propEventUnknownOpcodes getManifest)
      , QuickCheck.testProperty
          "all generated event decoders evaluate mutated, truncated, and arbitrary payloads totally"
          (propEventDecodersFuzzTotality getManifest)
      ]

data AnyEventDecoder where
  AnyEventDecoder ::
    (Eq event, Show event) =>
    (Opcode -> Maybe (Binding.EventDecoder Int event)) ->
    AnyEventDecoder

data InterfaceSpec where
  InterfaceSpec ::
    Binding.Interface interface ->
    [Gen (Binding.RequestEncoder Int)] ->
    Maybe AnyEventDecoder ->
    InterfaceSpec

data ProtocolSpec = ProtocolSpec
  { protocolSpecModule :: Text
  , protocolSpecGeneratedPath :: FilePath
  , protocolSpecXmlPath :: FilePath
  , protocolSpecInterfaces :: [InterfaceSpec]
  }

interfaceSpecName :: InterfaceSpec -> Text
interfaceSpecName (InterfaceSpec iface _ _) = Binding.interfaceName iface

class GenWireArg a where
  genWireArg :: Gen a

instance GenWireArg Int32 where
  genWireArg = arbitrary

instance GenWireArg Word32 where
  genWireArg = arbitrary

instance GenWireArg Int where
  genWireArg = arbitrary

instance GenWireArg Arguments.Fixed where
  genWireArg = Arguments.fixedFromRaw <$> arbitrary

instance GenWireArg Text where
  genWireArg = do
    len <- chooseInt (0, 48)
    Text.pack <$> vectorOf len (arbitrary `suchThat` (/= '\0'))

instance GenWireArg Wire.ObjectId where
  genWireArg = do
    raw <-
      oneof
        [ chooseBoundedIntegral (1, 64)
        , chooseBoundedIntegral (serverObjectIdMinimum, maxBound)
        , chooseBoundedIntegral (1, maxBound)
        ]
    case Wire.mkObjectId raw of
      Just oid -> pure oid
      Nothing -> error "impossible: generated zero ObjectId"

instance GenWireArg (Maybe Text) where
  genWireArg = oneof [pure Nothing, Just <$> genWireArg]

instance GenWireArg (Maybe Wire.ObjectId) where
  genWireArg = oneof [pure Nothing, Just <$> genWireArg]

instance GenWireArg Binding.DynamicNewId where
  genWireArg =
    Binding.DynamicNewId
      <$> genWireArg
      <*> chooseBoundedIntegral (1, 32)
      <*> genWireArg

instance GenWireArg ByteString where
  genWireArg = do
    len <- chooseInt (0, 96)
    ByteString.pack <$> vectorOf len arbitrary

instance {-# OVERLAPPABLE #-} (Coercible Word32 e) => GenWireArg e where
  genWireArg = coerce @Word32 <$> arbitrary

class SampleRequest f where
  genRequest :: f -> Gen (Binding.RequestEncoder Int)

instance (fd ~ Int) => SampleRequest (Binding.RequestEncoder fd) where
  genRequest = pure

instance (GenWireArg a, SampleRequest r) => SampleRequest (a -> r) where
  genRequest function = genWireArg >>= genRequest . function

req :: (SampleRequest f) => f -> Gen (Binding.RequestEncoder Int)
req = genRequest

eventDec ::
  (Eq event, Show event) =>
  (Opcode -> Maybe (Binding.EventDecoder Int event)) ->
  Maybe AnyEventDecoder
eventDec = Just . AnyEventDecoder

loadParsedManifest :: IO [(ProtocolSpec, IR.Protocol)]
loadParsedManifest =
  mapM
    ( \spec -> do
        parsed <- parseProtocolFile (protocolSpecXmlPath spec)
        case parsed of
          Left err -> assertFailure ("failed to parse " <> protocolSpecXmlPath spec <> ": " <> show err)
          Right ir -> pure (spec, ir)
    )
    protocolManifest

testManifestCompleteness :: [(ProtocolSpec, IR.Protocol)] -> Assertion
testManifestCompleteness parsedManifest = do
  discoveredFiles <- sort . concat <$> mapM listHaskellFiles ["src-generated", "tools-generated"]
  let manifestPaths = map (protocolSpecGeneratedPath . fst) parsedManifest
      manifestModules = map (protocolSpecModule . fst) parsedManifest
      manifestXmls = map (protocolSpecXmlPath . fst) parsedManifest
  assertEqual "15 generated Haskell modules exist on disk" 15 (length discoveredFiles)
  assertEqual "manifest has 15 protocol entries" 15 (length parsedManifest)
  assertEqual "manifest has unique module names" (length manifestModules) (Set.size (Set.fromList manifestModules))
  assertEqual "manifest has unique generated file paths" (length manifestPaths) (Set.size (Set.fromList manifestPaths))
  assertEqual "manifest has unique primary XML paths" (length manifestXmls) (Set.size (Set.fromList manifestXmls))
  assertEqual "manifest covers every generated Haskell file" discoveredFiles (sort manifestPaths)

  forM_ parsedManifest $ \(spec, irProtocol) -> do
    let modLabel = Text.unpack (protocolSpecModule spec)
        specIfaces = protocolSpecInterfaces spec
        irIfaces = IR.protocolInterfaces irProtocol
    assertBool (modLabel <> ": non-empty module name") (not (Text.null (protocolSpecModule spec)))
    assertEqual
      (modLabel <> ": exact interface list and order")
      (map IR.interfaceName irIfaces)
      (map interfaceSpecName specIfaces)

    forM_ (zip specIfaces irIfaces) $ \(InterfaceSpec _ reqGens maybeEventDec, irIface) -> do
      let ifaceLabel = modLabel <> "/" <> Text.unpack (IR.interfaceName irIface)
          sampledReqs = zipWith (\idx genR -> sampleDeterministic (idx + 1) genR) [0 :: Int ..] reqGens
          irReqs = IR.interfaceRequests irIface
          irEvents = IR.interfaceEvents irIface
      assertEqual
        (ifaceLabel <> ": exact request count and order")
        (map IR.messageName irReqs)
        (map Binding.requestName sampledReqs)
      assertEqual
        (ifaceLabel <> ": event decoder presence iff interface declares events")
        (not (null irEvents))
        (isJust maybeEventDec)
      case maybeEventDec of
        Nothing -> pure ()
        Just (AnyEventDecoder decodeEvent) -> do
          decodedNames <-
            mapM
              ( \idx -> case decodeEvent (Opcode (fromIntegral idx)) of
                  Nothing -> assertFailure (ifaceLabel <> ": missing event opcode " <> show idx)
                  Just dec -> pure (Binding.eventName dec)
              )
              [0 .. length irEvents - 1]
          assertEqual (ifaceLabel <> ": exact event count and order") (map IR.messageName irEvents) decodedNames
          assertBool
            (ifaceLabel <> ": opcode n is absent")
            (isNothing (decodeEvent (Opcode (fromIntegral (length irEvents)))))

testInterfaceMetadata :: [(ProtocolSpec, IR.Protocol)] -> Assertion
testInterfaceMetadata parsedManifest =
  forM_ parsedManifest $ \(spec, irProtocol) -> do
    let modLabel = Text.unpack (protocolSpecModule spec)
    forM_ (zip (protocolSpecInterfaces spec) (IR.protocolInterfaces irProtocol)) $
      \(InterfaceSpec iface _ _, irIface) -> do
        let ifaceLabel = modLabel <> "/" <> Text.unpack (IR.interfaceName irIface)
        assertEqual (ifaceLabel <> ": interfaceName") (IR.interfaceName irIface) (Binding.interfaceName iface)
        assertEqual
          (ifaceLabel <> ": interfaceMaximumVersion")
          (IR.interfaceVersion irIface)
          (Binding.interfaceMaximumVersion iface)
        assertBool
          (ifaceLabel <> ": interfaceMaximumVersion > 0")
          (Binding.interfaceMaximumVersion iface > 0)

testRequestMetadataAndVersionGating :: [(ProtocolSpec, IR.Protocol)] -> Assertion
testRequestMetadataAndVersionGating parsedManifest = do
  table0 <- freshObjectTable
  forM_ parsedManifest $ \(spec, irProtocol) -> do
    let modLabel = Text.unpack (protocolSpecModule spec)
    forM_ (zip (protocolSpecInterfaces spec) (IR.protocolInterfaces irProtocol)) $
      \(InterfaceSpec iface reqGens _, irIface) -> do
        let ifaceLabel = modLabel <> "/" <> Text.unpack (Binding.interfaceName iface)
            maxVer = Binding.interfaceMaximumVersion iface
        forM_ (zip3 [0 :: Int ..] reqGens (IR.interfaceRequests irIface)) $ \(idx, genR, irReq) -> do
          let request = sampleDeterministic (idx * 17 + 3) genR
              reqLabel = ifaceLabel <> "." <> Text.unpack (IR.messageName irReq)
              opcode = Opcode (fromIntegral idx)
              since = Binding.requestSince request
          assertEqual (reqLabel <> ": requestName") (IR.messageName irReq) (Binding.requestName request)
          assertEqual (reqLabel <> ": IR opcode") (fromIntegral idx) (IR.messageOpcode irReq)
          assertEqual (reqLabel <> ": requestOpcode") opcode (Binding.requestOpcode request)
          assertEqual (reqLabel <> ": requestSince") (IR.messageSince irReq) since
          assertBool
            (reqLabel <> ": 1 <= requestSince <= interfaceMaximumVersion")
            (1 <= since && since <= maxVer)
          assertEqual
            (reqLabel <> ": requestDestructor")
            (IR.messageDestructor irReq)
            (Binding.requestDestructor request)

          forM_ (nub [maxVer, since]) $ \version ->
            verifyAcceptedRequest table0 reqLabel iface version opcode irReq request

          when (since > 1) $
            forM_ (nub [since - 1, 1]) $ \unsupportedVer ->
              verifyRejectedRequestVersion table0 reqLabel iface unsupportedVer since request

verifyAcceptedRequest ::
  ObjectTable ->
  String ->
  Binding.Interface interface ->
  Word32 ->
  Opcode ->
  IR.Message ->
  Binding.RequestEncoder Int ->
  Assertion
verifyAcceptedRequest table0 reqLabel iface version expectedOpcode irReq request = do
  let label = reqLabel <> "@v" <> show version
  (table1, sender) <- expectRight (label <> ": allocate sender") (allocateClientObject iface version table0)
  (table2, PreparedRequest bytes fds) <-
    expectRight (label <> ": prepareRequest") (prepareRequest iface sender request table1)

  let expectedLifecycle = if Binding.requestDestructor request then ObjectRetired else ObjectActive
      expectedRetiredCount = if Binding.requestDestructor request then 1 else 0
  assertEqual
    (label <> ": sender retirement state")
    (Just expectedLifecycle)
    (objectInfoLifecycle <$> lookupObjectInfo (objectId sender) table2)
  assertEqual (label <> ": retiredObjectCount") expectedRetiredCount (retiredObjectCount table2)

  frameDecode <- expectRight (label <> ": decodeFrame") (decodeFrame bytes)
  raw <- case frameDecode of
    DecodedFrame frame trailing
      | ByteString.null trailing -> pure frame
      | otherwise -> assertFailure (label <> ": unexpected trailing frame bytes: " <> show (ByteString.length trailing))
    NeedMoreBytes count -> assertFailure (label <> ": incomplete frame, needed " <> show count <> " bytes")
  assertEqual (label <> ": frame sender") (objectId sender) (rawFrameSender raw)
  assertEqual (label <> ": frame opcode") expectedOpcode (rawFrameOpcode raw)

  case runCompleteArgumentDecoder (irRequestArgumentsDecoder (IR.messageArguments irReq)) (rawFramePayload raw) fds of
    Done decodedValues remainingBytes remainingFds -> do
      assertEqual (label <> ": no trailing payload bytes") ByteString.empty remainingBytes
      assertEqual (label <> ": all ancillary fds consumed") [] remainingFds
      assertEqual (label <> ": argument count") (length (IR.messageArguments irReq)) (length decodedValues)
      _ <- evaluate (forceString (show decodedValues))
      pure ()
    other -> assertFailure (label <> ": IR argument decode failed: " <> show other)

verifyRejectedRequestVersion ::
  ObjectTable ->
  String ->
  Binding.Interface interface ->
  Word32 ->
  Word32 ->
  Binding.RequestEncoder Int ->
  Assertion
verifyRejectedRequestVersion table0 reqLabel iface unsupportedVer since request = do
  (table1, sender) <-
    expectRight (reqLabel <> ": allocate unsupported") (allocateClientObject iface unsupportedVer table0)
  assertEqual
    (reqLabel <> ": rejects sender at v=" <> show unsupportedVer)
    ( Left
        ( UnsupportedRequestVersion
            (Binding.interfaceName iface)
            (Binding.requestName request)
            since
            unsupportedVer
        )
    )
    (prepareRequest iface sender request table1)
  senderInfo <- expectRight (reqLabel <> ": sender still active") (validateObject iface sender table1)
  assertEqual (reqLabel <> ": sender lifecycle") ObjectActive (objectInfoLifecycle senderInfo)
  assertEqual (reqLabel <> ": no retired objects") 0 (retiredObjectCount table1)

testEventMetadataAndVersionGating :: [(ProtocolSpec, IR.Protocol)] -> Assertion
testEventMetadataAndVersionGating parsedManifest = do
  table0 <- freshObjectTable
  forM_ parsedManifest $ \(spec, irProtocol) -> do
    let modLabel = Text.unpack (protocolSpecModule spec)
    forM_ (zip (protocolSpecInterfaces spec) (IR.protocolInterfaces irProtocol)) $
      \(InterfaceSpec iface _ maybeEventDec, irIface) -> do
        let ifaceLabel = modLabel <> "/" <> Text.unpack (Binding.interfaceName iface)
            irEvents = IR.interfaceEvents irIface
            maxVer = Binding.interfaceMaximumVersion iface
        case maybeEventDec of
          Nothing -> assertEqual (ifaceLabel <> ": no events in IR") [] irEvents
          Just (AnyEventDecoder decodeEvent) -> do
            let eventCount = length irEvents
            assertBool (ifaceLabel <> ": has events in IR") (eventCount > 0)
            forM_ (zip [0 :: Int ..] irEvents) $ \(idx, irEvent) -> do
              let evtLabel = ifaceLabel <> "." <> Text.unpack (IR.messageName irEvent)
                  opcode = Opcode (fromIntegral idx)
              dec <- case decodeEvent opcode of
                Nothing -> assertFailure (evtLabel <> ": missing decoder for opcode " <> show idx)
                Just decoder -> pure decoder

              let since = Binding.eventSince dec
              assertEqual (evtLabel <> ": eventName") (IR.messageName irEvent) (Binding.eventName dec)
              assertEqual (evtLabel <> ": IR opcode") (fromIntegral idx) (IR.messageOpcode irEvent)
              assertEqual (evtLabel <> ": eventSince") (IR.messageSince irEvent) since
              assertBool
                (evtLabel <> ": 1 <= eventSince <= interfaceMaximumVersion")
                (1 <= since && since <= maxVer)
              assertEqual
                (evtLabel <> ": eventDestructor")
                (IR.messageDestructor irEvent)
                (Binding.eventDestructor dec)

              (payloadBytes, payloadFds, expectedNewIds) <-
                expectValidEventPayload
                  evtLabel
                  (sampleDeterministic (idx * 23 + 7) (genValidEventPayload (IR.messageArguments irEvent)))

              forM_ (nub [since, maxVer]) $ \version ->
                verifyAcceptedEvent table0 evtLabel iface version opcode decodeEvent dec payloadBytes payloadFds expectedNewIds

              when (since > 1) $
                forM_ (nub [since - 1, 1]) $ \unsupportedVer ->
                  verifyRejectedEventVersion table0 evtLabel iface unsupportedVer opcode decodeEvent dec payloadBytes

            (tableMax, senderMax) <-
              expectRight (ifaceLabel <> ": allocate maxVer sender") (allocateClientObject iface maxVer table0)
            let boundaryUnknowns =
                  nub
                    ( [fromIntegral eventCount :: Word16]
                        <> [fromIntegral eventCount + 1 | fromIntegral eventCount < (maxBound :: Word16)]
                        <> [maxBound :: Word16]
                    )
            forM_ boundaryUnknowns $ \unknownWord ->
              verifyUnknownEventOpcode ifaceLabel iface senderMax tableMax decodeEvent unknownWord

verifyAcceptedEvent ::
  (Eq event, Show event) =>
  ObjectTable ->
  String ->
  Binding.Interface interface ->
  Word32 ->
  Opcode ->
  (Opcode -> Maybe (Binding.EventDecoder Int event)) ->
  Binding.EventDecoder Int event ->
  ByteString ->
  [Int] ->
  [Wire.ObjectId] ->
  Assertion
verifyAcceptedEvent table0 evtLabel iface version opcode decodeEvent dec payloadBytes payloadFds expectedNewIds = do
  let vLabel = evtLabel <> "@v" <> show version
  (table1, sender) <- expectRight (vLabel <> ": allocate sender") (allocateClientObject iface version table0)
  let frame = RawFrame (objectId sender) opcode payloadBytes
  prepared <-
    expectRight (vLabel <> ": prepareEvent") (prepareEvent iface sender decodeEvent frame table1)
  assertEqual (vLabel <> ": preparedEventInterface") (Binding.interfaceName iface) (preparedEventInterface prepared)
  assertEqual (vLabel <> ": preparedEventName") (Binding.eventName dec) (preparedEventName prepared)
  assertEqual (vLabel <> ": preparedEventOpcode") opcode (preparedEventOpcode prepared)
  assertEqual (vLabel <> ": preparedEventSince") (Binding.eventSince dec) (preparedEventSince prepared)
  assertEqual (vLabel <> ": preparedEventDestructor") (Binding.eventDestructor dec) (preparedEventDestructor prepared)
  assertEqual (vLabel <> ": preparedEventVersion") version (preparedEventVersion prepared)

  verifyEventDecode vLabel dec (Just (preparedEventNewIds prepared)) payloadBytes payloadFds expectedNewIds

  table2 <- expectRight (vLabel <> ": finalizeDecodedEvent") (finalizeDecodedEvent iface prepared table1)
  let expectedLifecycle = if Binding.eventDestructor dec then ObjectDestroyedByEvent else ObjectActive
  assertEqual
    (vLabel <> ": lifecycle after finalizeDecodedEvent")
    (Just expectedLifecycle)
    (objectInfoLifecycle <$> lookupObjectInfo (objectId sender) table2)

verifyRejectedEventVersion ::
  ObjectTable ->
  String ->
  Binding.Interface interface ->
  Word32 ->
  Opcode ->
  (Opcode -> Maybe (Binding.EventDecoder Int event)) ->
  Binding.EventDecoder Int event ->
  ByteString ->
  Assertion
verifyRejectedEventVersion table0 evtLabel iface unsupportedVer opcode decodeEvent dec payloadBytes = do
  (table1, sender) <-
    expectRight (evtLabel <> ": allocate unsupported") (allocateClientObject iface unsupportedVer table0)
  let frame = RawFrame (objectId sender) opcode payloadBytes
  case prepareEvent iface sender decodeEvent frame table1 of
    Left err ->
      assertEqual
        (evtLabel <> ": rejects sender at v=" <> show unsupportedVer)
        ( UnsupportedEventVersion
            (Binding.interfaceName iface)
            (Binding.eventName dec)
            (Binding.eventSince dec)
            unsupportedVer
        )
        err
    Right _ ->
      assertFailure (evtLabel <> ": expected UnsupportedEventVersion at v=" <> show unsupportedVer)

verifyEventDecode ::
  (Eq event, Show event) =>
  String ->
  Binding.EventDecoder Int event ->
  Maybe (event -> [Wire.ObjectId]) ->
  ByteString ->
  [Int] ->
  [Wire.ObjectId] ->
  Assertion
verifyEventDecode label dec maybePreparedNewIds payloadBytes payloadFds expectedNewIds =
  case runCompleteArgumentDecoder (Binding.eventArguments dec) payloadBytes payloadFds of
    Done eventValue remainingBytes remainingFds -> do
      assertEqual (label <> ": no trailing event bytes") ByteString.empty remainingBytes
      assertEqual (label <> ": no trailing event fds") [] remainingFds
      shownLen <- evaluate (forceString (show eventValue))
      assertBool (label <> ": show event evaluates cleanly") (shownLen > 0)
      isSelfEqual <- evaluate (eventValue == eventValue)
      assertBool (label <> ": Eq event reflexivity") isSelfEqual
      assertEqual (label <> ": eventNewIds") expectedNewIds (Binding.eventNewIds dec eventValue)
      case maybePreparedNewIds of
        Nothing -> pure ()
        Just extractPrepared ->
          assertEqual (label <> ": preparedEventNewIds") expectedNewIds (extractPrepared eventValue)
    other ->
      assertFailure (label <> ": expected Done from event decoder, got: " <> show other)

verifyUnknownEventOpcode ::
  String ->
  Binding.Interface interface ->
  Object interface ->
  ObjectTable ->
  (Opcode -> Maybe (Binding.EventDecoder Int event)) ->
  Word16 ->
  Assertion
verifyUnknownEventOpcode ifaceLabel iface sender table decodeEvent unknownWord = do
  let unknownOpcode = Opcode unknownWord
      opLabel = ifaceLabel <> ": unknown opcode " <> show unknownWord
      frame = RawFrame (objectId sender) unknownOpcode ByteString.empty
  assertBool (opLabel <> ": decodeEvent returns Nothing") (isNothing (decodeEvent unknownOpcode))
  case prepareEvent iface sender decodeEvent frame table of
    Left err ->
      assertEqual
        (opLabel <> ": prepareEvent rejects with UnexpectedEventOpcode")
        (UnexpectedEventOpcode (Binding.interfaceName iface) unknownOpcode)
        err
    Right _ ->
      assertFailure (opLabel <> ": prepareEvent unexpectedly accepted unknown opcode")

propRequestEncodersRoundTrip :: IO [(ProtocolSpec, IR.Protocol)] -> Property
propRequestEncodersRoundTrip getManifest =
  withManifestGen getManifest $ \parsedManifest -> do
    checks <-
      sequence
        [ do
            request <- genR
            let maxVer = Binding.interfaceMaximumVersion iface
                since = Binding.requestSince request
                reqLabel =
                  Text.unpack (protocolSpecModule spec)
                    <> "/"
                    <> Text.unpack (Binding.interfaceName iface)
                    <> "."
                    <> Text.unpack (IR.messageName irReq)
            validVer <- chooseBoundedIntegral (since, maxVer)
            maybeBadVer <-
              if since > 1
                then Just <$> chooseBoundedIntegral (1, since - 1)
                else pure Nothing
            pure $ \table0 -> do
              verifyAcceptedRequest table0 reqLabel iface validVer (Opcode (fromIntegral idx)) irReq request
              case maybeBadVer of
                Nothing -> pure ()
                Just badVer -> verifyRejectedRequestVersion table0 reqLabel iface badVer since request
        | (spec, irProtocol) <- parsedManifest
        , (InterfaceSpec iface reqGens _, irIface) <- zip (protocolSpecInterfaces spec) (IR.protocolInterfaces irProtocol)
        , (idx, genR, irReq) <- zip3 [0 :: Int ..] reqGens (IR.interfaceRequests irIface)
        ]
    pure $ do
      table0 <- freshObjectTable
      sequence_ [check table0 | check <- checks]

propEventDecodersRoundTrip :: IO [(ProtocolSpec, IR.Protocol)] -> Property
propEventDecodersRoundTrip getManifest =
  withManifestGen getManifest $ \parsedManifest -> do
    checks <-
      sequence
        [ do
            generatedPayload <- genValidEventPayload (IR.messageArguments irEvent)
            let maxVer = Binding.interfaceMaximumVersion iface
                since = IR.messageSince irEvent
                evtLabel =
                  Text.unpack (protocolSpecModule spec)
                    <> "/"
                    <> Text.unpack (Binding.interfaceName iface)
                    <> "."
                    <> Text.unpack (IR.messageName irEvent)
                opcode = Opcode (fromIntegral idx)
            validVer <- chooseBoundedIntegral (since, maxVer)
            maybeBadVer <-
              if since > 1
                then Just <$> chooseBoundedIntegral (1, since - 1)
                else pure Nothing
            pure $ \table0 -> do
              dec <- case decodeEvent opcode of
                Nothing -> assertFailure (evtLabel <> ": missing decoder")
                Just decoder -> pure decoder
              (payloadBytes, payloadFds, expectedNewIds) <- expectValidEventPayload evtLabel generatedPayload
              verifyAcceptedEvent table0 evtLabel iface validVer opcode decodeEvent dec payloadBytes payloadFds expectedNewIds
              case maybeBadVer of
                Nothing -> pure ()
                Just badVer -> verifyRejectedEventVersion table0 evtLabel iface badVer opcode decodeEvent dec payloadBytes
        | (spec, irProtocol) <- parsedManifest
        , (InterfaceSpec iface _ (Just (AnyEventDecoder decodeEvent)), irIface) <-
            zip (protocolSpecInterfaces spec) (IR.protocolInterfaces irProtocol)
        , (idx, irEvent) <- zip [0 :: Int ..] (IR.interfaceEvents irIface)
        ]
    pure $ do
      table0 <- freshObjectTable
      sequence_ [check table0 | check <- checks]

propEventUnknownOpcodes :: IO [(ProtocolSpec, IR.Protocol)] -> Property
propEventUnknownOpcodes getManifest =
  withManifestGen getManifest $ \parsedManifest -> do
    checks <-
      sequence
        [ do
            let eventCount = length (IR.interfaceEvents irIface)
                minUnknown = fromIntegral eventCount :: Word16
                ifaceLabel =
                  Text.unpack (protocolSpecModule spec)
                    <> "/"
                    <> Text.unpack (Binding.interfaceName iface)
            unknownWord <- chooseBoundedIntegral (minUnknown, maxBound :: Word16)
            pure $ \table0 -> do
              (table1, sender) <-
                expectRight
                  (ifaceLabel <> ": allocate maxVer sender")
                  (allocateClientObject iface (Binding.interfaceMaximumVersion iface) table0)
              verifyUnknownEventOpcode ifaceLabel iface sender table1 decodeEvent unknownWord
        | (spec, irProtocol) <- parsedManifest
        , (InterfaceSpec iface _ (Just (AnyEventDecoder decodeEvent)), irIface) <-
            zip (protocolSpecInterfaces spec) (IR.protocolInterfaces irProtocol)
        ]
    pure $ do
      table0 <- freshObjectTable
      sequence_ [check table0 | check <- checks]

propEventDecodersFuzzTotality :: IO [(ProtocolSpec, IR.Protocol)] -> Property
propEventDecodersFuzzTotality getManifest =
  withManifestGen getManifest $ \parsedManifest -> do
    checks <-
      sequence
        [ do
            (fuzzBytes, fuzzFds) <- genFuzzEventPayload (IR.messageArguments irEvent)
            let evtLabel =
                  Text.unpack (protocolSpecModule spec)
                    <> "/"
                    <> Text.unpack (Binding.interfaceName iface)
                    <> "."
                    <> Text.unpack (IR.messageName irEvent)
                opcode = Opcode (fromIntegral idx)
            pure $ do
              dec <- case decodeEvent opcode of
                Nothing -> assertFailure (evtLabel <> ": missing decoder")
                Just decoder -> pure decoder
              verifyFuzzEventDecode evtLabel dec fuzzBytes fuzzFds
        | (spec, irProtocol) <- parsedManifest
        , (InterfaceSpec iface _ (Just (AnyEventDecoder decodeEvent)), irIface) <-
            zip (protocolSpecInterfaces spec) (IR.protocolInterfaces irProtocol)
        , (idx, irEvent) <- zip [0 :: Int ..] (IR.interfaceEvents irIface)
        ]
    pure (sequence_ checks)

verifyFuzzEventDecode ::
  (Eq event, Show event) =>
  String ->
  Binding.EventDecoder Int event ->
  ByteString ->
  [Int] ->
  Assertion
verifyFuzzEventDecode label dec fuzzBytes fuzzFds = do
  let result = runCompleteArgumentDecoder (Binding.eventArguments dec) fuzzBytes fuzzFds
  totalChars <- evaluate (forceString (show result))
  assertBool (label <> ": result Show evaluates to normal form") (totalChars > 0)
  case result of
    Done eventValue remainingBytes remainingFds -> do
      assertEqual (label <> ": complete decode leaves zero bytes") ByteString.empty remainingBytes
      assertBool (label <> ": remaining fds bounded by input") (length remainingFds <= length fuzzFds)
      isSelfEqual <- evaluate (eventValue == eventValue)
      assertBool (label <> ": decoded event Eq is total") isSelfEqual
      newIdsChars <- evaluate (forceString (show (Binding.eventNewIds dec eventValue)))
      assertBool (label <> ": eventNewIds evaluates to normal form") (newIdsChars >= 2)
    NeedBytes needed ->
      assertBool (label <> ": NeedBytes is strictly positive") (needed > 0)
    NeedFds needed ->
      assertBool (label <> ": NeedFds is strictly positive") (needed > 0)
    DecodeFailed err -> do
      errSelfEqual <- evaluate (err == err)
      assertBool (label <> ": ArgumentError Eq is total") errSelfEqual

data IrWireValue
  = IrInt Int32
  | IrUint Word32
  | IrFixed Arguments.Fixed
  | IrString Text
  | IrNullableString (Maybe Text)
  | IrObject Wire.ObjectId
  | IrNullableObject (Maybe Wire.ObjectId)
  | IrNewId Wire.ObjectId
  | IrDynamicNewId Binding.DynamicNewId
  | IrArray ByteString
  | IrFd Int
  deriving (Show)

irRequestArgumentsDecoder :: [IR.Argument] -> ArgumentDecoder Int [IrWireValue]
irRequestArgumentsDecoder = mapM irRequestArgumentDecoder

irRequestArgumentDecoder :: IR.Argument -> ArgumentDecoder Int IrWireValue
irRequestArgumentDecoder argument = case IR.argumentType argument of
  IR.ArgumentInt -> IrInt <$> Arguments.getInt
  IR.ArgumentUint -> IrUint <$> Arguments.getUint
  IR.ArgumentFixed -> IrFixed <$> Arguments.getFixed
  IR.ArgumentString
    | IR.argumentNullable argument -> IrNullableString <$> Arguments.getNullableString
    | otherwise -> IrString <$> Arguments.getString
  IR.ArgumentObject
    | IR.argumentNullable argument -> IrNullableObject <$> Arguments.getNullableObject
    | otherwise -> IrObject <$> Arguments.getObject
  IR.ArgumentNewId
    | isNothing (IR.argumentInterface argument) -> IrDynamicNewId <$> Binding.getDynamicNewId
    | otherwise -> IrNewId <$> Arguments.getNewId
  IR.ArgumentArray -> IrArray <$> Arguments.getArray
  IR.ArgumentFd -> IrFd <$> Arguments.getFd

genEventArgumentEncoder :: IR.Argument -> Gen (ArgumentEncoder Int (), [Wire.ObjectId])
genEventArgumentEncoder argument = case IR.argumentType argument of
  IR.ArgumentInt -> (\v -> (Arguments.putInt v, [])) <$> genWireArg
  IR.ArgumentUint -> (\v -> (Arguments.putUint v, [])) <$> genWireArg
  IR.ArgumentFixed -> (\v -> (Arguments.putFixed v, [])) <$> genWireArg
  IR.ArgumentString
    | IR.argumentNullable argument -> (\v -> (Arguments.putNullableString v, [])) <$> genWireArg
    | otherwise -> (\v -> (Arguments.putString v, [])) <$> genWireArg
  IR.ArgumentObject
    | IR.argumentNullable argument -> (\v -> (Arguments.putNullableObject v, [])) <$> genWireArg
    | otherwise -> (\v -> (Arguments.putObject v, [])) <$> genWireArg
  IR.ArgumentNewId -> (\oid -> (Arguments.putNewId oid, [oid])) <$> genWireArg
  IR.ArgumentArray -> (\v -> (Arguments.putArray v, [])) <$> genWireArg
  IR.ArgumentFd -> (\v -> (Arguments.putFd v, [])) <$> genWireArg

genValidEventPayload :: [IR.Argument] -> Gen (Either Arguments.ArgumentError (ByteString, [Int], [Wire.ObjectId]))
genValidEventPayload arguments = do
  parts <- mapM genEventArgumentEncoder arguments
  let combinedEncoder = mapM_ fst parts
      expectedNewIds = concatMap snd parts
  pure $ case runArgumentEncoder combinedEncoder of
    Left err -> Left err
    Right ((), bytes, fds) -> Right (bytes, fds, expectedNewIds)

expectValidEventPayload ::
  String ->
  Either Arguments.ArgumentError (ByteString, [Int], [Wire.ObjectId]) ->
  IO (ByteString, [Int], [Wire.ObjectId])
expectValidEventPayload label result = case result of
  Left err -> assertFailure (label <> ": unexpected event payload synthesis error: " <> show err)
  Right payload -> pure payload

genFuzzEventPayload :: [IR.Argument] -> Gen (ByteString, [Int])
genFuzzEventPayload arguments = do
  validResult <- genValidEventPayload arguments
  let (validBytes, validFds) = case validResult of
        Right (b, f, _) -> (b, f)
        Left _ -> (ByteString.empty, [])
  frequency
    [ (3, truncatePayload validBytes validFds)
    , (3, mutatePayloadBytes validBytes validFds)
    , (2, appendTrailingPayload validBytes validFds)
    , (2, mutatePayloadFds validBytes validFds)
    , (4, arbitraryRawPayload)
    ]

truncatePayload :: ByteString -> [Int] -> Gen (ByteString, [Int])
truncatePayload validBytes validFds
  | ByteString.null validBytes = do
      extraLen <- chooseInt (1, 3)
      extra <- ByteString.pack <$> vectorOf extraLen arbitrary
      pure (extra, validFds)
  | otherwise = do
      prefixLen <- chooseInt (0, ByteString.length validBytes - 1)
      pure (ByteString.take prefixLen validBytes, validFds)

mutatePayloadBytes :: ByteString -> [Int] -> Gen (ByteString, [Int])
mutatePayloadBytes validBytes validFds
  | ByteString.null validBytes = do
      word <- oneof [pure 0, pure 1, pure 0x80000000, pure 0xffffffff, arbitrary]
      pure (encodeHostWord word, validFds)
  | otherwise =
      oneof
        [ do
            idx <- chooseInt (0, ByteString.length validBytes - 1)
            mask <- arbitrary `suchThat` (/= (0 :: Word8))
            let (before, rest) = ByteString.splitAt idx validBytes
                mutated = case ByteString.uncons rest of
                  Nothing -> validBytes
                  Just (byte, after) -> before <> ByteString.cons (byte `xor` mask) after
            pure (mutated, validFds)
        , do
            let wordCount = ByteString.length validBytes `quot` 4
            if wordCount == 0
              then pure (encodeHostWord 0xffffffff, validFds)
              else do
                wordIdx <- chooseInt (0, wordCount - 1)
                badWord <- oneof [pure 0, pure 0x00010000, pure 0x7fffffff, pure 0x80000000, pure 0xffffffff]
                let offset = wordIdx * 4
                    mutated =
                      ByteString.take offset validBytes
                        <> encodeHostWord badWord
                        <> ByteString.drop (offset + 4) validBytes
                pure (mutated, validFds)
        ]

appendTrailingPayload :: ByteString -> [Int] -> Gen (ByteString, [Int])
appendTrailingPayload validBytes validFds = do
  extraLen <- chooseInt (1, 16)
  extra <- ByteString.pack <$> vectorOf extraLen arbitrary
  pure (validBytes <> extra, validFds)

mutatePayloadFds :: ByteString -> [Int] -> Gen (ByteString, [Int])
mutatePayloadFds validBytes validFds
  | null validFds = do
      extraCount <- chooseInt (1, 4)
      extraFds <- vectorOf extraCount arbitrary
      pure (validBytes, extraFds)
  | otherwise =
      oneof
        [ do
            keepCount <- chooseInt (0, length validFds - 1)
            pure (validBytes, take keepCount validFds)
        , do
            extraCount <- chooseInt (1, 3)
            extraFds <- vectorOf extraCount arbitrary
            pure (validBytes, validFds <> extraFds)
        ]

arbitraryRawPayload :: Gen (ByteString, [Int])
arbitraryRawPayload = do
  len <- frequency [(4, chooseInt (0, 64)), (1, chooseInt (65, 256))]
  bytes <- ByteString.pack <$> vectorOf len arbitrary
  fdCount <- chooseInt (0, 6)
  fds <- vectorOf fdCount arbitrary
  pure (bytes, fds)

encodeHostWord :: Word32 -> ByteString
encodeHostWord = LazyByteString.toStrict . runPut . putWord32host

withManifestGen ::
  IO [(ProtocolSpec, IR.Protocol)] ->
  ([(ProtocolSpec, IR.Protocol)] -> Gen (IO ())) ->
  Property
withManifestGen getManifest buildCheck =
  forAll
    (sized (\sizeValue -> (\seed -> (seed, sizeValue)) <$> chooseBoundedIntegral (minBound :: Int, maxBound :: Int)))
    $ \(seed, sizeValue) ->
      ioProperty $ do
        manifest <- getManifest
        unGen (buildCheck manifest) (mkQCGen seed) sizeValue

sampleDeterministic :: Int -> Gen a -> a
sampleDeterministic seed generator = unGen generator (mkQCGen seed) 30

forceString :: String -> Int
forceString = foldl' (\count character -> count `seq` character `seq` (count + 1)) 0

freshObjectTable :: IO ObjectTable
freshObjectTable = fst <$> expectRight "newObjectTable" (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)

expectRight :: (Show err) => String -> Either err value -> IO value
expectRight label = either (\err -> assertFailure (label <> ": " <> show err)) pure

listHaskellFiles :: FilePath -> IO [FilePath]
listHaskellFiles root = do
  entries <- sort <$> listDirectory root
  concat
    <$> mapM
      ( \entry -> do
          let path = root </> entry
          isDir <- doesDirectoryExist path
          if isDir
            then listHaskellFiles path
            else pure [path | takeExtension path == ".hs"]
      )
      entries

protocolManifest :: [ProtocolSpec]
protocolManifest =
  [ ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.Wayland"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/Wayland.hs"
      , protocolSpecXmlPath = "protocol/wayland/wayland.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec Wayland.wlDisplayInterface [req Wayland.encodeWlDisplaySync, req Wayland.encodeWlDisplayGetRegistry] (eventDec Wayland.decodeWlDisplayEvent)
          , InterfaceSpec Wayland.wlRegistryInterface [req Wayland.encodeWlRegistryBind] (eventDec Wayland.decodeWlRegistryEvent)
          , InterfaceSpec Wayland.wlCallbackInterface [] (eventDec Wayland.decodeWlCallbackEvent)
          , InterfaceSpec Wayland.wlCompositorInterface [req Wayland.encodeWlCompositorCreateSurface, req Wayland.encodeWlCompositorCreateRegion, req Wayland.encodeWlCompositorRelease] Nothing
          , InterfaceSpec Wayland.wlShmPoolInterface [req Wayland.encodeWlShmPoolCreateBuffer, req Wayland.encodeWlShmPoolDestroy, req Wayland.encodeWlShmPoolResize] Nothing
          , InterfaceSpec Wayland.wlShmInterface [req Wayland.encodeWlShmCreatePool, req Wayland.encodeWlShmRelease] (eventDec Wayland.decodeWlShmEvent)
          , InterfaceSpec Wayland.wlBufferInterface [req Wayland.encodeWlBufferDestroy] (eventDec Wayland.decodeWlBufferEvent)
          , InterfaceSpec Wayland.wlDataOfferInterface [req Wayland.encodeWlDataOfferAccept, req Wayland.encodeWlDataOfferReceive, req Wayland.encodeWlDataOfferDestroy, req Wayland.encodeWlDataOfferFinish, req Wayland.encodeWlDataOfferSetActions] (eventDec Wayland.decodeWlDataOfferEvent)
          , InterfaceSpec Wayland.wlDataSourceInterface [req Wayland.encodeWlDataSourceOffer, req Wayland.encodeWlDataSourceDestroy, req Wayland.encodeWlDataSourceSetActions] (eventDec Wayland.decodeWlDataSourceEvent)
          , InterfaceSpec Wayland.wlDataDeviceInterface [req Wayland.encodeWlDataDeviceStartDrag, req Wayland.encodeWlDataDeviceSetSelection, req Wayland.encodeWlDataDeviceRelease] (eventDec Wayland.decodeWlDataDeviceEvent)
          , InterfaceSpec Wayland.wlDataDeviceManagerInterface [req Wayland.encodeWlDataDeviceManagerCreateDataSource, req Wayland.encodeWlDataDeviceManagerGetDataDevice, req Wayland.encodeWlDataDeviceManagerRelease] Nothing
          , InterfaceSpec Wayland.wlShellInterface [req Wayland.encodeWlShellGetShellSurface] Nothing
          , InterfaceSpec
              Wayland.wlShellSurfaceInterface
              [ req Wayland.encodeWlShellSurfacePong
              , req Wayland.encodeWlShellSurfaceMove
              , req Wayland.encodeWlShellSurfaceResize
              , req Wayland.encodeWlShellSurfaceSetToplevel
              , req Wayland.encodeWlShellSurfaceSetTransient
              , req Wayland.encodeWlShellSurfaceSetFullscreen
              , req Wayland.encodeWlShellSurfaceSetPopup
              , req Wayland.encodeWlShellSurfaceSetMaximized
              , req Wayland.encodeWlShellSurfaceSetTitle
              , req Wayland.encodeWlShellSurfaceSetClass
              ]
              (eventDec Wayland.decodeWlShellSurfaceEvent)
          , InterfaceSpec
              Wayland.wlSurfaceInterface
              [ req Wayland.encodeWlSurfaceDestroy
              , req Wayland.encodeWlSurfaceAttach
              , req Wayland.encodeWlSurfaceDamage
              , req Wayland.encodeWlSurfaceFrame
              , req Wayland.encodeWlSurfaceSetOpaqueRegion
              , req Wayland.encodeWlSurfaceSetInputRegion
              , req Wayland.encodeWlSurfaceCommit
              , req Wayland.encodeWlSurfaceSetBufferTransform
              , req Wayland.encodeWlSurfaceSetBufferScale
              , req Wayland.encodeWlSurfaceDamageBuffer
              , req Wayland.encodeWlSurfaceOffset
              , req Wayland.encodeWlSurfaceGetRelease
              ]
              (eventDec Wayland.decodeWlSurfaceEvent)
          , InterfaceSpec Wayland.wlSeatInterface [req Wayland.encodeWlSeatGetPointer, req Wayland.encodeWlSeatGetKeyboard, req Wayland.encodeWlSeatGetTouch, req Wayland.encodeWlSeatRelease] (eventDec Wayland.decodeWlSeatEvent)
          , InterfaceSpec Wayland.wlPointerInterface [req Wayland.encodeWlPointerSetCursor, req Wayland.encodeWlPointerRelease] (eventDec Wayland.decodeWlPointerEvent)
          , InterfaceSpec Wayland.wlKeyboardInterface [req Wayland.encodeWlKeyboardRelease] (eventDec Wayland.decodeWlKeyboardEvent)
          , InterfaceSpec Wayland.wlTouchInterface [req Wayland.encodeWlTouchRelease] (eventDec Wayland.decodeWlTouchEvent)
          , InterfaceSpec Wayland.wlOutputInterface [req Wayland.encodeWlOutputRelease] (eventDec Wayland.decodeWlOutputEvent)
          , InterfaceSpec Wayland.wlRegionInterface [req Wayland.encodeWlRegionDestroy, req Wayland.encodeWlRegionAdd, req Wayland.encodeWlRegionSubtract] Nothing
          , InterfaceSpec Wayland.wlSubcompositorInterface [req Wayland.encodeWlSubcompositorDestroy, req Wayland.encodeWlSubcompositorGetSubsurface] Nothing
          , InterfaceSpec
              Wayland.wlSubsurfaceInterface
              [ req Wayland.encodeWlSubsurfaceDestroy
              , req Wayland.encodeWlSubsurfaceSetPosition
              , req Wayland.encodeWlSubsurfacePlaceAbove
              , req Wayland.encodeWlSubsurfacePlaceBelow
              , req Wayland.encodeWlSubsurfaceSetSync
              , req Wayland.encodeWlSubsurfaceSetDesync
              ]
              Nothing
          , InterfaceSpec Wayland.wlFixesInterface [req Wayland.encodeWlFixesDestroy, req Wayland.encodeWlFixesDestroyRegistry] Nothing
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.RiverWindowManagementV1"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/RiverWindowManagementV1.hs"
      , protocolSpecXmlPath = "protocol/river/river-window-management-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              RiverWindow.riverWindowManagerV1Interface
              [ req RiverWindow.encodeRiverWindowManagerV1Stop
              , req RiverWindow.encodeRiverWindowManagerV1Destroy
              , req RiverWindow.encodeRiverWindowManagerV1ManageFinish
              , req RiverWindow.encodeRiverWindowManagerV1ManageDirty
              , req RiverWindow.encodeRiverWindowManagerV1RenderFinish
              , req RiverWindow.encodeRiverWindowManagerV1GetShellSurface
              , req RiverWindow.encodeRiverWindowManagerV1ExitSession
              ]
              (eventDec RiverWindow.decodeRiverWindowManagerV1Event)
          , InterfaceSpec
              RiverWindow.riverWindowV1Interface
              [ req RiverWindow.encodeRiverWindowV1Destroy
              , req RiverWindow.encodeRiverWindowV1Close
              , req RiverWindow.encodeRiverWindowV1GetNode
              , req RiverWindow.encodeRiverWindowV1ProposeDimensions
              , req RiverWindow.encodeRiverWindowV1Hide
              , req RiverWindow.encodeRiverWindowV1Show
              , req RiverWindow.encodeRiverWindowV1UseCsd
              , req RiverWindow.encodeRiverWindowV1UseSsd
              , req RiverWindow.encodeRiverWindowV1SetBorders
              , req RiverWindow.encodeRiverWindowV1SetTiled
              , req RiverWindow.encodeRiverWindowV1GetDecorationAbove
              , req RiverWindow.encodeRiverWindowV1GetDecorationBelow
              , req RiverWindow.encodeRiverWindowV1InformResizeStart
              , req RiverWindow.encodeRiverWindowV1InformResizeEnd
              , req RiverWindow.encodeRiverWindowV1SetCapabilities
              , req RiverWindow.encodeRiverWindowV1InformMaximized
              , req RiverWindow.encodeRiverWindowV1InformUnmaximized
              , req RiverWindow.encodeRiverWindowV1InformFullscreen
              , req RiverWindow.encodeRiverWindowV1InformNotFullscreen
              , req RiverWindow.encodeRiverWindowV1Fullscreen
              , req RiverWindow.encodeRiverWindowV1ExitFullscreen
              , req RiverWindow.encodeRiverWindowV1SetClipBox
              , req RiverWindow.encodeRiverWindowV1SetContentClipBox
              , req RiverWindow.encodeRiverWindowV1SetDimensionBounds
              ]
              (eventDec RiverWindow.decodeRiverWindowV1Event)
          , InterfaceSpec
              RiverWindow.riverDecorationV1Interface
              [ req RiverWindow.encodeRiverDecorationV1Destroy
              , req RiverWindow.encodeRiverDecorationV1SetOffset
              , req RiverWindow.encodeRiverDecorationV1SyncNextCommit
              ]
              Nothing
          , InterfaceSpec
              RiverWindow.riverShellSurfaceV1Interface
              [ req RiverWindow.encodeRiverShellSurfaceV1Destroy
              , req RiverWindow.encodeRiverShellSurfaceV1GetNode
              , req RiverWindow.encodeRiverShellSurfaceV1SyncNextCommit
              ]
              Nothing
          , InterfaceSpec
              RiverWindow.riverNodeV1Interface
              [ req RiverWindow.encodeRiverNodeV1Destroy
              , req RiverWindow.encodeRiverNodeV1SetPosition
              , req RiverWindow.encodeRiverNodeV1PlaceTop
              , req RiverWindow.encodeRiverNodeV1PlaceBottom
              , req RiverWindow.encodeRiverNodeV1PlaceAbove
              , req RiverWindow.encodeRiverNodeV1PlaceBelow
              ]
              Nothing
          , InterfaceSpec
              RiverWindow.riverOutputV1Interface
              [ req RiverWindow.encodeRiverOutputV1Destroy
              , req RiverWindow.encodeRiverOutputV1SetPresentationMode
              ]
              (eventDec RiverWindow.decodeRiverOutputV1Event)
          , InterfaceSpec
              RiverWindow.riverSeatV1Interface
              [ req RiverWindow.encodeRiverSeatV1Destroy
              , req RiverWindow.encodeRiverSeatV1FocusWindow
              , req RiverWindow.encodeRiverSeatV1FocusShellSurface
              , req RiverWindow.encodeRiverSeatV1ClearFocus
              , req RiverWindow.encodeRiverSeatV1OpStartPointer
              , req RiverWindow.encodeRiverSeatV1OpEnd
              , req RiverWindow.encodeRiverSeatV1GetPointerBinding
              , req RiverWindow.encodeRiverSeatV1SetXcursorTheme
              , req RiverWindow.encodeRiverSeatV1PointerWarp
              ]
              (eventDec RiverWindow.decodeRiverSeatV1Event)
          , InterfaceSpec
              RiverWindow.riverPointerBindingV1Interface
              [ req RiverWindow.encodeRiverPointerBindingV1Destroy
              , req RiverWindow.encodeRiverPointerBindingV1Enable
              , req RiverWindow.encodeRiverPointerBindingV1Disable
              ]
              (eventDec RiverWindow.decodeRiverPointerBindingV1Event)
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.RiverXkbBindingsV1"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/RiverXkbBindingsV1.hs"
      , protocolSpecXmlPath = "protocol/river/river-xkb-bindings-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              RiverXkb.riverXkbBindingsV1Interface
              [ req RiverXkb.encodeRiverXkbBindingsV1Destroy
              , req RiverXkb.encodeRiverXkbBindingsV1GetXkbBinding
              , req RiverXkb.encodeRiverXkbBindingsV1GetSeat
              ]
              Nothing
          , InterfaceSpec
              RiverXkb.riverXkbBindingV1Interface
              [ req RiverXkb.encodeRiverXkbBindingV1Destroy
              , req RiverXkb.encodeRiverXkbBindingV1SetLayoutOverride
              , req RiverXkb.encodeRiverXkbBindingV1Enable
              , req RiverXkb.encodeRiverXkbBindingV1Disable
              ]
              (eventDec RiverXkb.decodeRiverXkbBindingV1Event)
          , InterfaceSpec
              RiverXkb.riverXkbBindingsSeatV1Interface
              [ req RiverXkb.encodeRiverXkbBindingsSeatV1Destroy
              , req RiverXkb.encodeRiverXkbBindingsSeatV1EnsureNextKeyEaten
              , req RiverXkb.encodeRiverXkbBindingsSeatV1CancelEnsureNextKeyEaten
              , req RiverXkb.encodeRiverXkbBindingsSeatV1ModifiersWatch
              ]
              (eventDec RiverXkb.decodeRiverXkbBindingsSeatV1Event)
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.RiverLayerShellV1"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/RiverLayerShellV1.hs"
      , protocolSpecXmlPath = "protocol/river/river-layer-shell-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              RiverLayerShell.riverLayerShellV1Interface
              [ req RiverLayerShell.encodeRiverLayerShellV1Destroy
              , req RiverLayerShell.encodeRiverLayerShellV1GetOutput
              , req RiverLayerShell.encodeRiverLayerShellV1GetSeat
              ]
              Nothing
          , InterfaceSpec
              RiverLayerShell.riverLayerShellOutputV1Interface
              [ req RiverLayerShell.encodeRiverLayerShellOutputV1Destroy
              , req RiverLayerShell.encodeRiverLayerShellOutputV1SetDefault
              ]
              (eventDec RiverLayerShell.decodeRiverLayerShellOutputV1Event)
          , InterfaceSpec
              RiverLayerShell.riverLayerShellSeatV1Interface
              [req RiverLayerShell.encodeRiverLayerShellSeatV1Destroy]
              (eventDec RiverLayerShell.decodeRiverLayerShellSeatV1Event)
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.RiverInputManagementV1"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/RiverInputManagementV1.hs"
      , protocolSpecXmlPath = "protocol/river/river-input-management-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              RiverInput.riverInputManagerV1Interface
              [ req RiverInput.encodeRiverInputManagerV1Stop
              , req RiverInput.encodeRiverInputManagerV1Destroy
              , req RiverInput.encodeRiverInputManagerV1CreateSeat
              , req RiverInput.encodeRiverInputManagerV1DestroySeat
              ]
              (eventDec RiverInput.decodeRiverInputManagerV1Event)
          , InterfaceSpec
              RiverInput.riverInputDeviceV1Interface
              [ req RiverInput.encodeRiverInputDeviceV1Destroy
              , req RiverInput.encodeRiverInputDeviceV1AssignToSeat
              , req RiverInput.encodeRiverInputDeviceV1SetRepeatInfo
              , req RiverInput.encodeRiverInputDeviceV1SetScrollFactor
              , req RiverInput.encodeRiverInputDeviceV1MapToOutput
              , req RiverInput.encodeRiverInputDeviceV1MapToRectangle
              ]
              (eventDec RiverInput.decodeRiverInputDeviceV1Event)
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.RiverLibinputConfigV1"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/RiverLibinputConfigV1.hs"
      , protocolSpecXmlPath = "protocol/river/river-libinput-config-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              RiverLibinput.riverLibinputConfigV1Interface
              [ req RiverLibinput.encodeRiverLibinputConfigV1Stop
              , req RiverLibinput.encodeRiverLibinputConfigV1Destroy
              , req RiverLibinput.encodeRiverLibinputConfigV1CreateAccelConfig
              ]
              (eventDec RiverLibinput.decodeRiverLibinputConfigV1Event)
          , InterfaceSpec
              RiverLibinput.riverLibinputDeviceV1Interface
              [ req RiverLibinput.encodeRiverLibinputDeviceV1Destroy
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetSendEvents
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetTap
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetTapButtonMap
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetDrag
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetDragLock
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetThreeFingerDrag
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetCalibrationMatrix
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetAccelProfile
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetAccelSpeed
              , req RiverLibinput.encodeRiverLibinputDeviceV1ApplyAccelConfig
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetNaturalScroll
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetLeftHanded
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetClickMethod
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetClickfingerButtonMap
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetMiddleEmulation
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetScrollMethod
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetScrollButton
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetScrollButtonLock
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetDwt
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetDwtp
              , req RiverLibinput.encodeRiverLibinputDeviceV1SetRotation
              ]
              (eventDec RiverLibinput.decodeRiverLibinputDeviceV1Event)
          , InterfaceSpec
              RiverLibinput.riverLibinputAccelConfigV1Interface
              [ req RiverLibinput.encodeRiverLibinputAccelConfigV1Destroy
              , req RiverLibinput.encodeRiverLibinputAccelConfigV1SetPoints
              ]
              Nothing
          , InterfaceSpec
              RiverLibinput.riverLibinputResultV1Interface
              []
              (eventDec RiverLibinput.decodeRiverLibinputResultV1Event)
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.RiverXkbConfigV1"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/RiverXkbConfigV1.hs"
      , protocolSpecXmlPath = "protocol/river/river-xkb-config-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              RiverXkbConfig.riverXkbConfigV1Interface
              [ req RiverXkbConfig.encodeRiverXkbConfigV1Stop
              , req RiverXkbConfig.encodeRiverXkbConfigV1Destroy
              , req RiverXkbConfig.encodeRiverXkbConfigV1CreateKeymap
              ]
              (eventDec RiverXkbConfig.decodeRiverXkbConfigV1Event)
          , InterfaceSpec
              RiverXkbConfig.riverXkbKeymapV1Interface
              [req RiverXkbConfig.encodeRiverXkbKeymapV1Destroy]
              (eventDec RiverXkbConfig.decodeRiverXkbKeymapV1Event)
          , InterfaceSpec
              RiverXkbConfig.riverXkbKeyboardV1Interface
              [ req RiverXkbConfig.encodeRiverXkbKeyboardV1Destroy
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1SetKeymap
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1SetLayoutByIndex
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1SetLayoutByName
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1CapslockEnable
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1CapslockDisable
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1NumlockEnable
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1NumlockDisable
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1ScrolllockEnable
              , req RiverXkbConfig.encodeRiverXkbKeyboardV1ScrolllockDisable
              ]
              (eventDec RiverXkbConfig.decodeRiverXkbKeyboardV1Event)
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.Viewporter"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/Viewporter.hs"
      , protocolSpecXmlPath = "protocol/wayland-protocols/viewporter.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              Viewporter.wpViewporterInterface
              [ req Viewporter.encodeWpViewporterDestroy
              , req Viewporter.encodeWpViewporterGetViewport
              ]
              Nothing
          , InterfaceSpec
              Viewporter.wpViewportInterface
              [ req Viewporter.encodeWpViewportDestroy
              , req Viewporter.encodeWpViewportSetSource
              , req Viewporter.encodeWpViewportSetDestination
              ]
              Nothing
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.SinglePixelBufferV1"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/SinglePixelBufferV1.hs"
      , protocolSpecXmlPath = "protocol/wayland-protocols/single-pixel-buffer-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              SinglePixelBuffer.wpSinglePixelBufferManagerV1Interface
              [ req SinglePixelBuffer.encodeWpSinglePixelBufferManagerV1Destroy
              , req SinglePixelBuffer.encodeWpSinglePixelBufferManagerV1CreateU32RgbaBuffer
              ]
              Nothing
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Protocol.CursorShapeV1"
      , protocolSpecGeneratedPath = "src-generated/Seki/Protocol/CursorShapeV1.hs"
      , protocolSpecXmlPath = "protocol/wayland-protocols/cursor-shape-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              CursorShape.wpCursorShapeManagerV1Interface
              [ req CursorShape.encodeWpCursorShapeManagerV1Destroy
              , req CursorShape.encodeWpCursorShapeManagerV1GetPointer
              , req CursorShape.encodeWpCursorShapeManagerV1GetTabletToolV2
              ]
              Nothing
          , InterfaceSpec
              CursorShape.wpCursorShapeDeviceV1Interface
              [ req CursorShape.encodeWpCursorShapeDeviceV1Destroy
              , req CursorShape.encodeWpCursorShapeDeviceV1SetShape
              ]
              Nothing
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Fixture.Protocol.WlrLayerShellUnstableV1"
      , protocolSpecGeneratedPath = "tools-generated/layer-surface-fixture/Seki/Fixture/Protocol/WlrLayerShellUnstableV1.hs"
      , protocolSpecXmlPath = "protocol/river/upstream/wlr-layer-shell-unstable-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              WlrLayerShell.zwlrLayerShellV1Interface
              [ req WlrLayerShell.encodeZwlrLayerShellV1GetLayerSurface
              , req WlrLayerShell.encodeZwlrLayerShellV1Destroy
              ]
              Nothing
          , InterfaceSpec
              WlrLayerShell.zwlrLayerSurfaceV1Interface
              [ req WlrLayerShell.encodeZwlrLayerSurfaceV1SetSize
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1SetAnchor
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1SetExclusiveZone
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1SetMargin
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1SetKeyboardInteractivity
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1GetPopup
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1AckConfigure
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1Destroy
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1SetLayer
              , req WlrLayerShell.encodeZwlrLayerSurfaceV1SetExclusiveEdge
              ]
              (eventDec WlrLayerShell.decodeZwlrLayerSurfaceV1Event)
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Fixture.Protocol.WlrVirtualPointerUnstableV1"
      , protocolSpecGeneratedPath = "tools-generated/layer-surface-fixture/Seki/Fixture/Protocol/WlrVirtualPointerUnstableV1.hs"
      , protocolSpecXmlPath = "protocol/wlr-protocols/wlr-virtual-pointer-unstable-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              WlrVirtualPointer.zwlrVirtualPointerV1Interface
              [ req WlrVirtualPointer.encodeZwlrVirtualPointerV1Motion
              , req WlrVirtualPointer.encodeZwlrVirtualPointerV1MotionAbsolute
              , req WlrVirtualPointer.encodeZwlrVirtualPointerV1Button
              , req WlrVirtualPointer.encodeZwlrVirtualPointerV1Axis
              , req WlrVirtualPointer.encodeZwlrVirtualPointerV1Frame
              , req WlrVirtualPointer.encodeZwlrVirtualPointerV1AxisSource
              , req WlrVirtualPointer.encodeZwlrVirtualPointerV1AxisStop
              , req WlrVirtualPointer.encodeZwlrVirtualPointerV1AxisDiscrete
              , req WlrVirtualPointer.encodeZwlrVirtualPointerV1Destroy
              ]
              Nothing
          , InterfaceSpec
              WlrVirtualPointer.zwlrVirtualPointerManagerV1Interface
              [ req WlrVirtualPointer.encodeZwlrVirtualPointerManagerV1CreateVirtualPointer
              , req WlrVirtualPointer.encodeZwlrVirtualPointerManagerV1Destroy
              , req WlrVirtualPointer.encodeZwlrVirtualPointerManagerV1CreateVirtualPointerWithOutput
              ]
              Nothing
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Fixture.Protocol.XdgShell"
      , protocolSpecGeneratedPath = "tools-generated/layer-surface-fixture/Seki/Fixture/Protocol/XdgShell.hs"
      , protocolSpecXmlPath = "protocol/wayland-protocols/xdg-shell.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              XdgShell.xdgWmBaseInterface
              [ req XdgShell.encodeXdgWmBaseDestroy
              , req XdgShell.encodeXdgWmBaseCreatePositioner
              , req XdgShell.encodeXdgWmBaseGetXdgSurface
              , req XdgShell.encodeXdgWmBasePong
              ]
              (eventDec XdgShell.decodeXdgWmBaseEvent)
          , InterfaceSpec
              XdgShell.xdgPositionerInterface
              [ req XdgShell.encodeXdgPositionerDestroy
              , req XdgShell.encodeXdgPositionerSetSize
              , req XdgShell.encodeXdgPositionerSetAnchorRect
              , req XdgShell.encodeXdgPositionerSetAnchor
              , req XdgShell.encodeXdgPositionerSetGravity
              , req XdgShell.encodeXdgPositionerSetConstraintAdjustment
              , req XdgShell.encodeXdgPositionerSetOffset
              , req XdgShell.encodeXdgPositionerSetReactive
              , req XdgShell.encodeXdgPositionerSetParentSize
              , req XdgShell.encodeXdgPositionerSetParentConfigure
              ]
              Nothing
          , InterfaceSpec
              XdgShell.xdgSurfaceInterface
              [ req XdgShell.encodeXdgSurfaceDestroy
              , req XdgShell.encodeXdgSurfaceGetToplevel
              , req XdgShell.encodeXdgSurfaceGetPopup
              , req XdgShell.encodeXdgSurfaceSetWindowGeometry
              , req XdgShell.encodeXdgSurfaceAckConfigure
              ]
              (eventDec XdgShell.decodeXdgSurfaceEvent)
          , InterfaceSpec
              XdgShell.xdgToplevelInterface
              [ req XdgShell.encodeXdgToplevelDestroy
              , req XdgShell.encodeXdgToplevelSetParent
              , req XdgShell.encodeXdgToplevelSetTitle
              , req XdgShell.encodeXdgToplevelSetAppId
              , req XdgShell.encodeXdgToplevelShowWindowMenu
              , req XdgShell.encodeXdgToplevelMove
              , req XdgShell.encodeXdgToplevelResize
              , req XdgShell.encodeXdgToplevelSetMaxSize
              , req XdgShell.encodeXdgToplevelSetMinSize
              , req XdgShell.encodeXdgToplevelSetMaximized
              , req XdgShell.encodeXdgToplevelUnsetMaximized
              , req XdgShell.encodeXdgToplevelSetFullscreen
              , req XdgShell.encodeXdgToplevelUnsetFullscreen
              , req XdgShell.encodeXdgToplevelSetMinimized
              ]
              (eventDec XdgShell.decodeXdgToplevelEvent)
          , InterfaceSpec
              XdgShell.xdgPopupInterface
              [ req XdgShell.encodeXdgPopupDestroy
              , req XdgShell.encodeXdgPopupGrab
              , req XdgShell.encodeXdgPopupReposition
              ]
              (eventDec XdgShell.decodeXdgPopupEvent)
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Fixture.Protocol.ExtImageCaptureSourceV1"
      , protocolSpecGeneratedPath = "tools-generated/layer-surface-fixture/Seki/Fixture/Protocol/ExtImageCaptureSourceV1.hs"
      , protocolSpecXmlPath = "protocol/wayland-protocols/ext-image-capture-source-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              ExtImageCaptureSource.extImageCaptureSourceV1Interface
              [req ExtImageCaptureSource.encodeExtImageCaptureSourceV1Destroy]
              Nothing
          , InterfaceSpec
              ExtImageCaptureSource.extOutputImageCaptureSourceManagerV1Interface
              [ req ExtImageCaptureSource.encodeExtOutputImageCaptureSourceManagerV1CreateSource
              , req ExtImageCaptureSource.encodeExtOutputImageCaptureSourceManagerV1Destroy
              ]
              Nothing
          , InterfaceSpec
              ExtImageCaptureSource.extForeignToplevelImageCaptureSourceManagerV1Interface
              [ req ExtImageCaptureSource.encodeExtForeignToplevelImageCaptureSourceManagerV1CreateSource
              , req ExtImageCaptureSource.encodeExtForeignToplevelImageCaptureSourceManagerV1Destroy
              ]
              Nothing
          ]
      }
  , ProtocolSpec
      { protocolSpecModule = "Seki.Fixture.Protocol.ExtImageCopyCaptureV1"
      , protocolSpecGeneratedPath = "tools-generated/layer-surface-fixture/Seki/Fixture/Protocol/ExtImageCopyCaptureV1.hs"
      , protocolSpecXmlPath = "protocol/wayland-protocols/ext-image-copy-capture-v1.xml"
      , protocolSpecInterfaces =
          [ InterfaceSpec
              ExtImageCopyCapture.extImageCopyCaptureManagerV1Interface
              [ req ExtImageCopyCapture.encodeExtImageCopyCaptureManagerV1CreateSession
              , req ExtImageCopyCapture.encodeExtImageCopyCaptureManagerV1CreatePointerCursorSession
              , req ExtImageCopyCapture.encodeExtImageCopyCaptureManagerV1Destroy
              ]
              Nothing
          , InterfaceSpec
              ExtImageCopyCapture.extImageCopyCaptureSessionV1Interface
              [ req ExtImageCopyCapture.encodeExtImageCopyCaptureSessionV1CreateFrame
              , req ExtImageCopyCapture.encodeExtImageCopyCaptureSessionV1Destroy
              ]
              (eventDec ExtImageCopyCapture.decodeExtImageCopyCaptureSessionV1Event)
          , InterfaceSpec
              ExtImageCopyCapture.extImageCopyCaptureFrameV1Interface
              [ req ExtImageCopyCapture.encodeExtImageCopyCaptureFrameV1Destroy
              , req ExtImageCopyCapture.encodeExtImageCopyCaptureFrameV1AttachBuffer
              , req ExtImageCopyCapture.encodeExtImageCopyCaptureFrameV1DamageBuffer
              , req ExtImageCopyCapture.encodeExtImageCopyCaptureFrameV1Capture
              ]
              (eventDec ExtImageCopyCapture.decodeExtImageCopyCaptureFrameV1Event)
          , InterfaceSpec
              ExtImageCopyCapture.extImageCopyCaptureCursorSessionV1Interface
              [ req ExtImageCopyCapture.encodeExtImageCopyCaptureCursorSessionV1Destroy
              , req ExtImageCopyCapture.encodeExtImageCopyCaptureCursorSessionV1GetCaptureSession
              ]
              (eventDec ExtImageCopyCapture.decodeExtImageCopyCaptureCursorSessionV1Event)
          ]
      }
  ]
