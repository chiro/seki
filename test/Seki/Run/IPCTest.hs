{-# LANGUAGE OverloadedStrings #-}

module Seki.Run.IPCTest (tests) where

import Control.Exception (SomeException, displayException, evaluate, try)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Bits (shiftL, xor)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (chr, isSpace)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding
import Data.Word (Word8)
import Seki.Internal.Core.State (newCoreState)
import Seki.Internal.Input
import Seki.Internal.Layout.Full (Full (..))
import Seki.Protocol.RiverInputManagementV1 qualified as Input
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Run.IPCClient (
  initialReconnectDelayMicroseconds,
  maxReconnectDelayMicroseconds,
  nextReconnectDelay,
 )
import Seki.Run.IPCSchema
import Seki.Run.Input (InputDevice (..), InputInventory (..), SettingOutcome (..), discoverInput, emptyInputInventory)
import Seki.Run.InputSnapshot (inputStatusValue, inputValue, outcomeName, settingValue)
import Seki.Run.Inventory (emptyRiverInventory)
import Seki.Run.Runtime (RiverInputSnapshot (..), RiverRuntimeSnapshot (..))
import Seki.Run.Snapshot (projectSnapshot)
import Seki.Wire.Connection.ObjectTable
import System.Timeout (timeout)
import Test.QuickCheck (
  Gen,
  Property,
  arbitrary,
  choose,
  chooseInt,
  counterexample,
  elements,
  forAll,
  frequency,
  ioProperty,
  listOf,
  listOf1,
  oneof,
  shuffle,
  sublistOf,
  vectorOf,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck qualified as QuickCheck

tests :: TestTree
tests =
  testGroup
    "IPC"
    [ testCase "large input metadata retains explicit truncation within framing" $ do
        (table, _) <- either (assertFailure . show) pure (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
        (_, device) <- either (assertFailure . show) pure (allocateClientObject Input.riverInputDeviceV1Interface 2 table)
        let discovered = foldl' (\i _ -> discoverInput device i) emptyInputInventory [1 .. 200 :: Int]
            inventory = discovered{inputDevices = Map.map (\d -> d{inputName = Just (Text.replicate 4096 "界"), inputType = Just Keyboard}) (inputDevices discovered)}
            projected = inputValue (InputAvailable inventory)
        case projected of
          Object fields -> case KM.lookup "devices" fields of
            Just (Object devices) -> do
              KM.lookup "count" devices @?= Just (Number 200)
              KM.lookup "truncated" devices @?= Just (Bool True)
            _ -> assertFailure "device collection missing"
          _ -> assertFailure "input object missing"
        st <- either (assertFailure . show) pure (newCoreState Full ["1"])
        let snapshot = projectSnapshot "large-input" id ["1"] 1 st (RiverRuntimeSnapshot emptyRiverInventory (InputAvailable inventory) [])
        assertBool "bounded actual IPC line" (either (const False) ((< 65536) . BS.length) (encodeLine snapshot))
    , testCase "input logs name each device" $ do
        (table, _) <- either (assertFailure . show) pure (newObjectTable defaultObjectLimit Wayland.wlDisplayInterface)
        (_, device) <- either (assertFailure . show) pure (allocateClientObject Input.riverInputDeviceV1Interface 2 table)
        let inventory = discoverInput device emptyInputInventory
            named = inventory{inputDevices = Map.map (\d -> d{inputName = Just "Lane5 Synthetic Touchpad"}) (inputDevices inventory)}
        assertBool "status names the device" ("Lane5 Synthetic Touchpad" `BS.isInfixOf` Lazy.toStrict (encode (inputStatusValue (InputAvailable named))))
    , testCase "unavailable rules name each requested setting" $ do
        patternValue <- either (assertFailure . show) pure (compileDevicePattern "*")
        let projected = Lazy.toStrict (encode (inputValue (InputUnavailable [InputRule patternValue Nothing [Tap True, CapsLock True]])))
        assertBool "unavailable tap is identified" ("\"setting\":\"tap\"" `BS.isInfixOf` projected)
        assertBool "unavailable caps lock is identified" ("\"setting\":\"caps_lock\"" `BS.isInfixOf` projected)
    , testCase "curve projection keeps every valid point and nulls nonfinite numbers" $ do
        let value = settingValue (Acceleration (AccelerationCurves [AccelCurve CurveMotion 1 (replicate 63 0.5 <> [0 / 0])]))
        value @?= toJSON [object ["type" .= ("curve_motion" :: Text.Text), "step" .= (1 :: Double), "points" .= (map Number (replicate 63 0.5) <> [Null])]]
        settingValue (AccelSpeed (0 / 0)) @?= Null
        outcomeName SettingSent @?= "sent"
        outcomeName SettingObserved @?= "observed"
        outcomeName SettingApplied @?= "applied"
    , testCase "CLI operations and usage errors" $ do
        parseCLI ["workspace", "3"] @?= Right (Workspace "3")
        parseCLI ["spawn", "echo hello world"] @?= Right (Spawn "echo hello world")
        parseCLI ["layout", "next"] @?= Right (Layout Next)
        mapM_ (\args -> assertBool "usage error" (either (const True) (const False) (parseCLI args))) [[], ["layout", "bogus"], ["spawn", "  "], ["snapshot", "extra"]]
    , testCase "scratchpad toggle/reset share CLI and JSON schema" $ do
        parseCLI ["scratchpad", "term"] @?= Right (Scratchpad "term")
        parseCLI ["scratchpad-reset", "term"] @?= Right (ScratchpadReset "term")
        decodeRequest "{\"version\":1,\"id\":\"pad-1\",\"op\":\"scratchpad\",\"name\":\"term\"}" @?= Right (Request "pad-1" (Scratchpad "term"))
        decodeRequest "{\"version\":1,\"id\":\"pad-2\",\"op\":\"scratchpad-reset\",\"name\":\"term\"}" @?= Right (Request "pad-2" (ScratchpadReset "term"))
    , testCase "typed command schema" $
        decodeRequest "{\"version\":1,\"id\":\"a\",\"op\":\"workspace\",\"tag\":\"3\"}" @?= Right (Request "a" (Workspace "3"))
    , testCase "only framing and JSON errors close request connections" $ do
        mapM_ (\bytes -> case decodeRequest bytes of Left err -> assertBool "fatal input" (errorClosesConnection err); Right _ -> assertFailure "invalid input accepted") ["{", BS.pack [255], BS.replicate 65537 32]
        mapM_ (\bytes -> case decodeRequest bytes of Left err -> assertBool "schema error is recoverable" (not (errorClosesConnection err)); Right _ -> assertFailure "invalid schema accepted") ["{}", "{\"version\":9}", "[]"]
    , testCase "CLI layout names and wire encoding share their contract" $
        mapM_
          ( \(name, action) -> do
              parseCLI ["layout", name] @?= Right (Layout action)
              bytes <- either assertFailure pure (encodeLine (toJSON (Request "roundtrip" (Layout action))))
              decodeRequest bytes @?= Right (Request "roundtrip" (Layout action))
          )
          [("next", Next), ("shrink", Shrink), ("expand", Expand), ("inc-master", IncMaster), ("dec-master", DecMaster)]
    , testCase "invalid version preserves request correlation" $ case decodeRequest "{\"version\":9,\"id\":\"request-42\",\"op\":\"snapshot\"}" of
        Left err -> errorRequestId err @?= "request-42"
        Right _ -> assertFailure "unsupported version accepted"
    , testCase "reject invalid commands and input" $
        mapM_
          (assertBool "refused" . either (const True) (const False) . decodeRequest)
          ["{\"version\":2,\"id\":\"a\",\"op\":\"snapshot\"}", "{\"version\":1,\"id\":\"a\",\"op\":\"layout\",\"action\":\"bogus\"}", BS.pack [255], BS.replicate 65537 32]
    , testCase "JSON escaping and byte bound" $ do
        let value = object ["title" .= ("<b>\"\n$(touch /tmp/oops)" :: Text.Text)]
        assertBool "valid escaped line" (either (const False) ((== 10) . BS.last) (encodeLine value))
        assertBool "escaped size bounded" (either (const True) (const False) (encodeLine (String (Text.replicate 65536 "\n"))))
    , testCase "headless projection preserves configured order and unsupported capabilities" $ do
        st <- either (assertFailure . show) pure (newCoreState Full ["3", "1"])
        projectSnapshot "test-session" id ["3", "1"] 7 st (RiverRuntimeSnapshot emptyRiverInventory (InputUnavailable []) [])
          @?= object
            [ "scratchpads" .= ([] :: [Value])
            , "session" .= ("test-session" :: Text.Text)
            , "revision" .= (7 :: Int)
            , "outputs" .= ([] :: [Value])
            , "workspaces"
                .= [ object ["tag" .= ("3" :: Text.Text), "occupied" .= False, "visible" .= False, "focused" .= True, "layout" .= ("Full" :: String)]
                   , object ["tag" .= ("1" :: Text.Text), "occupied" .= False, "visible" .= False, "focused" .= False, "layout" .= ("Full" :: String)]
                   ]
            , "focused_title" .= Null
            , "keyboard_available" .= False
            , "input" .= object ["availability" .= ("unavailable" :: Text.Text), "requested_rule_count" .= (0 :: Int), "requested_rules" .= ([] :: [Value]), "devices" .= object ["items" .= ([] :: [Value]), "count" .= (0 :: Int), "truncated" .= False]]
            , "xkb" .= Null
            ]
    , testCase "IPC client reconnect backoff doubles from 50ms up to 1s cap" $ do
        initialReconnectDelayMicroseconds @?= 50000
        maxReconnectDelayMicroseconds @?= 1000000
        take 7 (iterate nextReconnectDelay initialReconnectDelayMicroseconds)
          @?= [50000, 100000, 200000, 400000, 800000, 1000000, 1000000]
        nextReconnectDelay 0 @?= 100000
    , decodeRequestFuzzTests
    ]

decodeRequestFuzzTests :: TestTree
decodeRequestFuzzTests =
  testGroup
    "decodeRequest adversarial fuzz"
    [ QuickCheck.testProperty "raw ByteStrings (0..512 bytes) and maxLineBytes boundaries" propRawAndBoundaryBytes
    , QuickCheck.testProperty "invalid UTF-8 sequences (high bytes, overlong, surrogates, truncated)" propInvalidUtf8Bytes
    , QuickCheck.testProperty "deeply nested JSON, non-objects, and duplicate keys" propNestedNonObjectAndDuplicateKeys
    , QuickCheck.testProperty "extreme numeric literals and fractional versions" propExtremeNumbers
    , QuickCheck.testProperty "valid Requests across all operations and layout actions round-trip" propValidRequestRoundTrip
    , QuickCheck.testProperty "adversarially mutated Requests preserve framing and correlation invariants" propMutatedRequests
    ]

-- | Force a 'Show'-able value to full normal form in O(1) extra heap.
forceViaShow :: (Show a) => a -> ()
forceViaShow x = foldl' (\acc c -> acc `seq` c `seq` ()) () (show x)

{- | Evaluate a pure value to full normal form inside a 500 ms wall-clock budget,
catching any synchronous exception.
-}
evaluateBounded :: (Show a) => (() -> a) -> IO (Maybe (Either SomeException a))
evaluateBounded thunk =
  timeout 500000 $
    try @SomeException $ do
      let x = thunk ()
      () <- evaluate (forceViaShow x)
      pure x

propRawAndBoundaryBytes :: Property
propRawAndBoundaryBytes =
  forAll genRawAndBoundaryBytes (ioProperty . assertDecodeRequestInvariants)

propInvalidUtf8Bytes :: Property
propInvalidUtf8Bytes =
  forAll genInvalidUtf8Payload (ioProperty . assertDecodeRequestInvariants)

propNestedNonObjectAndDuplicateKeys :: Property
propNestedNonObjectAndDuplicateKeys =
  forAll genStructuralJsonPayload (ioProperty . assertDecodeRequestInvariants)

propExtremeNumbers :: Property
propExtremeNumbers =
  forAll genExtremeNumericPayload (ioProperty . assertDecodeRequestInvariants)

propValidRequestRoundTrip :: Property
propValidRequestRoundTrip =
  forAll genValidRequest $ \req -> ioProperty $ do
    encodedOutcome <- evaluateBounded (\() -> encodeLine (toJSON req))
    case encodedOutcome of
      Nothing -> pure (counterexample "encodeLine timed out" False)
      Just (Left ex) -> pure (counterexample ("encodeLine threw: " <> displayException ex) False)
      Just (Right (Left err)) -> pure (counterexample ("unexpected encodeLine failure: " <> err) False)
      Just (Right (Right encodedLine)) -> do
        let stripped = BS.dropEnd 1 encodedLine
        strippedOutcome <- evaluateBounded (\() -> decodeRequest stripped)
        lineOutcome <-
          if BS.length encodedLine <= maxLineBytes
            then Just <$> evaluateBounded (\() -> decodeRequest encodedLine)
            else pure Nothing
        invariantsStripped <- assertDecodeRequestInvariants stripped
        invariantsLine <- assertDecodeRequestInvariants encodedLine
        let strippedOk = case strippedOutcome of
              Just (Right actual) -> actual == Right req
              _ -> False
            lineOk = case lineOutcome of
              Nothing -> True
              Just (Just (Right actual)) -> actual == Right req
              _ -> False
        pure $
          counterexample
            ("round-trip failed for request: " <> show req)
            ( if strippedOk && lineOk
                then QuickCheck.conjoin [invariantsStripped, invariantsLine]
                else QuickCheck.property False
            )

propMutatedRequests :: Property
propMutatedRequests =
  forAll genMutatedRequestBytes (ioProperty . assertDecodeRequestInvariants)

assertDecodeRequestInvariants :: BS.ByteString -> IO Property
assertDecodeRequestInvariants bytes = do
  let summary =
        "len="
          <> show (BS.length bytes)
          <> " prefix="
          <> show (BS.take 96 bytes)
          <> (if BS.length bytes > 96 then " suffix=" <> show (BS.takeEnd 32 bytes) else "")
  outcome <- evaluateBounded (\() -> decodeRequest bytes)
  case outcome of
    Nothing ->
      pure (counterexample ("decodeRequest timed out (>500ms): " <> summary) False)
    Just (Left ex) ->
      pure (counterexample ("decodeRequest threw exception (" <> displayException ex <> "): " <> summary) False)
    Just (Right decoded)
      | BS.length bytes > maxLineBytes ->
          pure $ case decoded of
            Left err ->
              counterexample
                ("oversized payload must close connection with empty id, got " <> show err <> " for " <> summary)
                (errorClosesConnection err && Text.null (errorRequestId err))
            Right req ->
              counterexample
                ("oversized payload unexpectedly decoded to " <> show req <> " for " <> summary)
                False
      | otherwise -> do
          aesonOutcome <- timeout 500000 (try @SomeException (evaluate (eitherDecodeStrict' @Value bytes)))
          case aesonOutcome of
            Nothing ->
              pure (counterexample ("eitherDecodeStrict' timed out: " <> summary) False)
            Just (Left ex) ->
              pure (counterexample ("eitherDecodeStrict' threw (" <> displayException ex <> "): " <> summary) False)
            Just (Right (Left _)) ->
              pure $ case decoded of
                Left err ->
                  counterexample
                    ("invalid JSON must close connection with empty id, got " <> show err <> " for " <> summary)
                    (errorClosesConnection err && Text.null (errorRequestId err))
                Right req ->
                  counterexample
                    ("invalid JSON unexpectedly decoded to " <> show req <> " for " <> summary)
                    False
            Just (Right (Right val)) ->
              let validId = case val of
                    Object fields
                      | Just (String ident) <- KM.lookup "id" fields
                      , Text.length ident <= 128 ->
                          Just ident
                    _ -> Nothing
                  expectedErrId = fromMaybe "" validId
                  iffIdMatches actualId =
                    actualId == expectedErrId
                      && case val of
                        Object fields
                          | Just (String rawId) <- KM.lookup "id" fields
                          , Text.length rawId > 128 ->
                              Text.null actualId && actualId /= rawId
                        _ -> True
               in case decoded of
                    Left err ->
                      pure $
                        counterexample
                          ( "schema error violated invariants: err="
                              <> show err
                              <> " expectedId="
                              <> show expectedErrId
                              <> " for "
                              <> summary
                          )
                          ( not (errorClosesConnection err)
                              && Text.length (errorRequestId err) <= 128
                              && iffIdMatches (errorRequestId err)
                          )
                    Right req -> do
                      let idBoundOk = Text.length (requestId req) <= 128 && Just (requestId req) == validId
                          spawnOk = case requestOperation req of
                            Spawn cmd -> not (Text.null (Text.strip cmd))
                            _ -> True
                      encodeOutcome <- evaluateBounded (\() -> encodeLine (toJSON req))
                      roundTripOk <- case encodeOutcome of
                        Just (Right (Left _)) -> pure True
                        Just (Right (Right encodedLine)) -> do
                          droppedOutcome <- evaluateBounded (\() -> decodeRequest (BS.dropEnd 1 encodedLine))
                          let droppedOk = case droppedOutcome of
                                Just (Right actual) -> actual == Right req
                                _ -> False
                          fullOk <-
                            if BS.length encodedLine <= maxLineBytes
                              then do
                                fullOutcome <- evaluateBounded (\() -> decodeRequest encodedLine)
                                pure $ case fullOutcome of
                                  Just (Right actual) -> actual == Right req
                                  _ -> False
                              else pure True
                          pure (droppedOk && fullOk)
                        _ -> pure False
                      pure $
                        counterexample
                          ("valid decode violated invariants: req=" <> show req <> " for " <> summary)
                          (idBoundOk && spawnOk && roundTripOk)

-- ---------------------------------------------------------------------------
-- 1. Arbitrary raw ByteStrings (0..512) and maxLineBytes boundaries
-- ---------------------------------------------------------------------------

boundaryLengths :: [Int]
boundaryLengths = [65535, 65536, 65537, 70000]

genRawAndBoundaryBytes :: Gen BS.ByteString
genRawAndBoundaryBytes =
  frequency
    [ (4, genShortRawBytes)
    , (3, genBoundaryRawBytes)
    , (3, genBoundarySizedJson)
    ]

genShortRawBytes :: Gen BS.ByteString
genShortRawBytes = do
  len <-
    frequency
      [ (1, pure 0)
      , (1, pure 1)
      , (2, elements [2, 16, 127, 128, 129, 255, 256, 511, 512])
      , (6, chooseInt (0, 512))
      ]
  BS.pack <$> vectorOf len arbitrary

genBoundaryRawBytes :: Gen BS.ByteString
genBoundaryRawBytes = do
  targetLen <-
    frequency
      [ (7, elements boundaryLengths)
      , (3, chooseInt (maxLineBytes - 8, maxLineBytes + 8))
      ]
  seedLen <- chooseInt (1, 64)
  seed <- BS.pack <$> vectorOf seedLen arbitrary
  prefixLen <- chooseInt (0, min 32 targetLen)
  prefix <- BS.pack <$> vectorOf prefixLen arbitrary
  let remaining = targetLen - prefixLen
      copies = (remaining `div` seedLen) + 1
  pure (prefix <> BS.take remaining (BS.concat (replicate copies seed)))

genBoundarySizedJson :: Gen BS.ByteString
genBoundarySizedJson = do
  targetLen <- elements boundaryLengths
  fillByte <- elements [97, 122, 48, 95, 45] -- 'a', 'z', '0', '_', '-'
  oneof
    [ -- Exact-length valid Workspace request: 53 + tagLen + 2 == targetLen
      let prefix = "{\"version\":1,\"id\":\"boundary\",\"op\":\"workspace\",\"tag\":\""
          suffix = "\"}"
          tagLen = max 0 (targetLen - BS.length prefix - BS.length suffix)
       in pure (prefix <> BS.replicate tagLen fillByte <> suffix)
    , -- Exact-length valid request padded with trailing JSON whitespace
      do
        req <- genSmallValidRequest
        let base = Lazy.toStrict (encode (toJSON req))
            padLen = max 0 (targetLen - BS.length base)
        wsByte <- elements [32, 9, 10, 13]
        pure (BS.take targetLen (base <> BS.replicate padLen wsByte))
    , -- Exact-length schema-invalid JSON object (unknown op) with valid id
      let prefix = "{\"version\":1,\"id\":\"err-bound\",\"op\":\"unknown\",\"pad\":\""
          suffix = "\"}"
          padLen = max 0 (targetLen - BS.length prefix - BS.length suffix)
       in pure (prefix <> BS.replicate padLen fillByte <> suffix)
    ]

-- ---------------------------------------------------------------------------
-- 2. Invalid UTF-8 byte sequences
-- ---------------------------------------------------------------------------

genInvalidUtf8Payload :: Gen BS.ByteString
genInvalidUtf8Payload =
  frequency
    [ (3, genInvalidUtf8Sequence)
    , (2, surroundWithBytes genInvalidUtf8Sequence)
    , (3, embedInJsonField "id" genInvalidUtf8Sequence)
    , (2, oneof [embedInJsonField field genInvalidUtf8Sequence | field <- ["op", "name", "tag", "command", "action"]])
    , (1, embedAsJsonKey genInvalidUtf8Sequence)
    , (1, genBoundaryInvalidUtf8)
    , (1, genJsonSurrogateEscapes)
    ]
 where
  surroundWithBytes genFault = do
    pre <- BS.pack <$> listOf (choose (0x20, 0x7e))
    fault <- genFault
    post <- BS.pack <$> listOf (choose (0x20, 0x7e))
    pure (pre <> fault <> post)

  embedInJsonField field genFault = do
    fault <- genFault
    let fieldBytes = TextEncoding.encodeUtf8 field
    pure $
      if field == "id"
        then "{\"version\":1,\"id\":\"" <> fault <> "\",\"op\":\"snapshot\"}"
        else "{\"version\":1,\"id\":\"utf8-id\",\"op\":\"workspace\",\"" <> fieldBytes <> "\":\"" <> fault <> "\"}"

  embedAsJsonKey genFault = do
    fault <- genFault
    pure ("{\"" <> fault <> "\":1,\"version\":1,\"id\":\"utf8-key\",\"op\":\"snapshot\"}")

  genBoundaryInvalidUtf8 = do
    targetLen <- elements [65535, 65536, 65537]
    fault <- genInvalidUtf8Sequence
    let prefix = "{\"version\":1,\"id\":\"b-utf8\",\"op\":\"workspace\",\"tag\":\""
        suffix = "\"}"
        padLen = max 0 (targetLen - BS.length prefix - BS.length fault - BS.length suffix)
    pure (BS.take targetLen (prefix <> BS.replicate padLen 97 <> fault <> suffix))

genInvalidUtf8Sequence :: Gen BS.ByteString
genInvalidUtf8Sequence =
  frequency
    [ -- Arbitrary single or repeated high bytes 0x80..0xff
      (3, BS.singleton <$> choose (0x80, 0xff))
    , (2, BS.pack <$> listOf1 (choose (0x80, 0xff)))
    , -- Overlong 2-byte sequences (0xc0..0xc1, 0x80..0xbf)
      (2, (\b0 b1 -> BS.pack [b0, b1]) <$> choose (0xc0, 0xc1) <*> choose (0x80, 0xbf))
    , -- Overlong 3-byte sequences (0xe0, 0x80..0x9f, 0x80..0xbf)
      (2, (\b1 b2 -> BS.pack [0xe0, b1, b2]) <$> choose (0x80, 0x9f) <*> choose (0x80, 0xbf))
    , -- Overlong 4-byte sequences (0xf0, 0x80..0x8f, 0x80..0xbf, 0x80..0xbf)
      (2, (\b1 b2 b3 -> BS.pack [0xf0, b1, b2, b3]) <$> choose (0x80, 0x8f) <*> choose (0x80, 0xbf) <*> choose (0x80, 0xbf))
    , -- UTF-16 surrogate halves encoded in UTF-8 (U+D800..U+DFFF => 0xed 0xa0..0xbf 0x80..0xbf)

      ( 3
      , oneof
          [ pure (BS.pack [0xed, 0xa0, 0x80])
          , pure (BS.pack [0xed, 0xad, 0xbf])
          , pure (BS.pack [0xed, 0xb0, 0x80])
          , pure (BS.pack [0xed, 0xbf, 0xbf])
          , pure (BS.pack [0xed, 0xa0, 0x80, 0xed, 0xb0, 0x80])
          , (\b1 b2 -> BS.pack [0xed, b1, b2]) <$> choose (0xa0, 0xbf) <*> choose (0x80, 0xbf)
          ]
      )
    , -- Out-of-range 4-byte sequences (> U+10FFFF)

      ( 1
      , oneof
          [ (\b1 b2 b3 -> BS.pack [0xf4, b1, b2, b3]) <$> choose (0x90, 0xbf) <*> choose (0x80, 0xbf) <*> choose (0x80, 0xbf)
          , (\b0 b1 b2 b3 -> BS.pack [b0, b1, b2, b3]) <$> choose (0xf5, 0xf7) <*> choose (0x80, 0xbf) <*> choose (0x80, 0xbf) <*> choose (0x80, 0xbf)
          ]
      )
    , -- Truncated multibyte UTF-8 sequences

      ( 3
      , oneof
          [ BS.singleton <$> choose (0xc2, 0xdf)
          , BS.singleton <$> choose (0xe0, 0xef)
          , (\b0 b1 -> BS.pack [b0, b1]) <$> choose (0xe0, 0xef) <*> choose (0x80, 0xbf)
          , BS.singleton <$> choose (0xf0, 0xf4)
          , (\b0 b1 -> BS.pack [b0, b1]) <$> choose (0xf0, 0xf4) <*> choose (0x80, 0xbf)
          , (\b0 b1 b2 -> BS.pack [b0, b1, b2]) <$> choose (0xf0, 0xf4) <*> choose (0x80, 0xbf) <*> choose (0x80, 0xbf)
          ]
      )
    ]

genJsonSurrogateEscapes :: Gen BS.ByteString
genJsonSurrogateEscapes = do
  esc <-
    elements
      [ "\\ud800"
      , "\\udfff"
      , "\\ud800\\ud800"
      , "\\udc00\\ud800"
      , "\\ud83d"
      , "\\ud83d\\ude00"
      ]
  oneof
    [ pure ("{\"version\":1,\"id\":\"" <> esc <> "\",\"op\":\"snapshot\"}")
    , pure ("{\"version\":1,\"id\":\"surr\",\"op\":\"workspace\",\"tag\":\"" <> esc <> "\"}")
    ]

-- ---------------------------------------------------------------------------
-- 3. Deeply nested JSON, non-object values, and duplicate keys
-- ---------------------------------------------------------------------------

genStructuralJsonPayload :: Gen BS.ByteString
genStructuralJsonPayload =
  frequency
    [ (3, genDeepNestedArrays)
    , (3, genDeepNestedObjects)
    , (2, genNonObjectJson)
    , (3, genDuplicateKeyJson)
    ]

genDeepNestedArrays :: Gen BS.ByteString
genDeepNestedArrays = do
  depth <-
    frequency
      [ (4, chooseInt (1, 256))
      , (3, chooseInt (257, 4096))
      , (3, elements [8192, 16384, 32766, 32767, 32768, 32769])
      ]
  inner <- elements ["", "0", "null", "{\"version\":1,\"id\":\"arr\",\"op\":\"snapshot\"}"]
  balanced <- frequency [(4, pure True), (1, pure False)]
  let opens = BS.replicate depth 91
      closes = if balanced then BS.replicate depth 93 else BS.empty
      raw = opens <> inner <> closes
  pure (if BS.length raw > 70000 then BS.take 70000 raw else raw)

genDeepNestedObjects :: Gen BS.ByteString
genDeepNestedObjects = do
  depth <-
    frequency
      [ (4, chooseInt (1, 256))
      , (3, chooseInt (257, 2048))
      , (3, elements [4096, 8192, 10910, 10921, 10922, 10923])
      ]
  inner <- elements ["0", "null", "\"leaf\"", "{}"]
  balanced <- frequency [(4, pure True), (1, pure False)]
  inExtraField <- elements [False, True]
  let opens = BS.concat (replicate depth "{\"a\":")
      closes = if balanced then BS.replicate depth 125 else BS.empty
      nested = opens <> inner <> closes
      wrapped
        | inExtraField = "{\"version\":1,\"id\":\"deep-extra\",\"op\":\"snapshot\",\"extra\":" <> nested <> "}"
        | otherwise = nested
  pure (if BS.length wrapped > 70000 then BS.take 70000 wrapped else wrapped)

genNonObjectJson :: Gen BS.ByteString
genNonObjectJson = do
  core <-
    oneof
      [ pure "null"
      , pure "true"
      , pure "false"
      , BS.pack . map (fromIntegral . fromEnum) . show <$> (arbitrary :: Gen Int)
      , Lazy.toStrict . encode . String <$> genShortText
      , pure "[]"
      , pure "[1,\"id\",\"snapshot\"]"
      , pure "[{\"version\":1,\"id\":\"in-list\",\"op\":\"snapshot\"}]"
      ]
  leadWs <- BS.pack <$> listOf (elements [32, 9, 10, 13])
  trailWs <- BS.pack <$> listOf (elements [32, 9, 10, 13])
  pure (leadWs <> core <> trailWs)

genDuplicateKeyJson :: Gen BS.ByteString
genDuplicateKeyJson = do
  overlongId <- Text.replicate <$> chooseInt (129, 200) <*> pure "x"
  let encText = Lazy.toStrict . encode . String
      overlongBytes = encText overlongId
  pairs <-
    oneof
      [ -- Duplicate "id" with valid, overlong, and non-string combinations + valid or invalid op
        do
          opVal <- elements ["\"snapshot\"", "\"bogus\""]
          idPairs <-
            elements
              [ [("\"id\"", "\"first\""), ("\"id\"", "\"second\"")]
              , [("\"id\"", "\"short\""), ("\"id\"", overlongBytes)]
              , [("\"id\"", overlongBytes), ("\"id\"", "\"short\"")]
              , [("\"id\"", "\"str-id\""), ("\"id\"", "42")]
              , [("\"id\"", "42"), ("\"id\"", "\"str-id\"")]
              , [("\"id\"", "null"), ("\"id\"", "\"after-null\"")]
              ]
          pure ([("\"version\"", "1"), ("\"op\"", opVal)] <> idPairs)
      , -- Duplicate "version"
        elements
          [ [("\"version\"", "1"), ("\"version\"", "2"), ("\"id\"", "\"dup-v\""), ("\"op\"", "\"snapshot\"")]
          , [("\"version\"", "2"), ("\"version\"", "1"), ("\"id\"", "\"dup-v\""), ("\"op\"", "\"snapshot\"")]
          , [("\"version\"", "\"bad\""), ("\"version\"", "1"), ("\"id\"", "\"dup-v\""), ("\"op\"", "\"snapshot\"")]
          , [("\"version\"", "1"), ("\"version\"", "1.5"), ("\"id\"", "\"dup-v\""), ("\"op\"", "\"snapshot\"")]
          ]
      , -- Duplicate "op" and operation arguments
        elements
          [ [("\"version\"", "1"), ("\"id\"", "\"dup-op\""), ("\"op\"", "\"snapshot\""), ("\"op\"", "\"bogus\"")]
          , [("\"version\"", "1"), ("\"id\"", "\"dup-op\""), ("\"op\"", "\"bogus\""), ("\"op\"", "\"snapshot\"")]
          , [("\"version\"", "1"), ("\"id\"", "\"dup-cmd\""), ("\"op\"", "\"spawn\""), ("\"command\"", "\"echo ok\""), ("\"command\"", "\"   \"")]
          , [("\"version\"", "1"), ("\"id\"", "\"dup-cmd\""), ("\"op\"", "\"spawn\""), ("\"command\"", "\"   \""), ("\"command\"", "\"echo ok\"")]
          , [("\"version\"", "1"), ("\"id\"", "\"dup-act\""), ("\"op\"", "\"layout\""), ("\"action\"", "\"next\""), ("\"action\"", "\"bogus\"")]
          , [("\"version\"", "1"), ("\"id\"", "\"dup-act\""), ("\"op\"", "\"layout\""), ("\"action\"", "\"bogus\""), ("\"action\"", "\"next\"")]
          ]
      , -- Many repeated duplicate keys
        do
          count <- chooseInt (16, 128)
          pure
            ( [("\"version\"", "1"), ("\"op\"", "\"unknown\"")]
                <> [("\"id\"", encText ("id-" <> Text.pack (show idx))) | idx <- [1 .. count]]
            )
      ]
  shuffled <- frequency [(3, pure pairs), (2, shuffle pairs)]
  let rendered = [k <> ":" <> v | (k, v) <- shuffled]
  pure ("{" <> BS.intercalate "," rendered <> "}")

-- ---------------------------------------------------------------------------
-- 4. Extreme numeric values
-- ---------------------------------------------------------------------------

genExtremeNumericPayload :: Gen BS.ByteString
genExtremeNumericPayload = do
  numLiteral <- genExtremeNumberLiteral
  ident <- genValidId
  let encId = Lazy.toStrict (encode (String ident))
  oneof
    [ pure ("{\"version\":" <> numLiteral <> ",\"id\":" <> encId <> ",\"op\":\"snapshot\"}")
    , pure ("{\"version\":1,\"id\":" <> numLiteral <> ",\"op\":\"snapshot\"}")
    , pure ("{\"version\":1,\"id\":" <> encId <> ",\"op\":" <> numLiteral <> "}")
    , pure ("{\"version\":1,\"id\":" <> encId <> ",\"op\":\"workspace\",\"tag\":" <> numLiteral <> "}")
    , pure ("{\"version\":1,\"id\":" <> encId <> ",\"op\":\"layout\",\"action\":" <> numLiteral <> "}")
    , pure ("{\"version\":1,\"id\":" <> encId <> ",\"op\":\"snapshot\",\"extra\":" <> numLiteral <> "}")
    , pure numLiteral
    ]

genExtremeNumberLiteral :: Gen BS.ByteString
genExtremeNumberLiteral =
  frequency
    [ (4, elements ["1e1000000", "-1e1000000", "1e-1000000", "-1e-1000000", "1E+1000000", "0e1000000"])
    , (3, pure "1.5")
    , (2, elements ["-1.5", "0.5", "1.0000001", "1.9999999", "-0.0", "1.0"])
    , -- Huge 100-digit (and 100..300-digit) positive and negative integers

      ( 3
      , do
          digitCount <- frequency [(3, pure 100), (2, chooseInt (100, 300))]
          sign <- elements ["", "-"]
          firstDigit <- choose (49, 57) -- '1'..'9'
          restDigits <- BS.pack <$> vectorOf (digitCount - 1) (choose (48, 57))
          pure (sign <> BS.singleton firstDigit <> restDigits)
      )
    , -- Randomized extreme exponents

      ( 2
      , do
          sign <- elements ["", "-"]
          expSign <- elements ["", "+", "-"]
          expVal <- chooseInt (1000, 2000000)
          pure (sign <> "1e" <> expSign <> TextEncoding.encodeUtf8 (Text.pack (show expVal)))
      )
    , -- Int boundaries and off-by-one overflow

      ( 2
      , elements $
          map
            (TextEncoding.encodeUtf8 . Text.pack . show)
            [ 0 :: Integer
            , -1
            , 2
            , fromIntegral (maxBound :: Int)
            , fromIntegral (minBound :: Int)
            , fromIntegral (maxBound :: Int) + 1
            , fromIntegral (minBound :: Int) - 1
            , (2 :: Integer) ^ (128 :: Int)
            , negate ((2 :: Integer) ^ (128 :: Int))
            ]
      )
    , -- Malformed numeric literals
      (1, elements ["1.", ".5", "+1", "01", "1e", "1e+", "1e-", "-", "NaN", "Infinity", "-Infinity"])
    ]

-- ---------------------------------------------------------------------------
-- 5. Valid Request generation and adversarial mutations
-- ---------------------------------------------------------------------------

asciiControlChars :: [Char]
asciiControlChars = ['\x00' .. '\x1f'] <> ['\x7f']

asciiControlBytes :: [Word8]
asciiControlBytes = [0x00 .. 0x1f] <> [0x7f]

genRichChar :: Gen Char
genRichChar =
  frequency
    [ (5, chr <$> chooseInt (0x20, 0x7e))
    , (2, elements asciiControlChars)
    , (1, elements ['"', '\\', '/', '\b', '\f', '\n', '\r', '\t'])
    , (2, elements ['界', 'λ', 'é', 'ü', '\x0080', '\x07ff', '\xfffd', '\x1f600'])
    ]

genNonSpaceRichChar :: Gen Char
genNonSpaceRichChar =
  frequency
    [ (5, chr <$> chooseInt (0x21, 0x7e))
    , (2, elements [c | c <- asciiControlChars, not (isSpace c)])
    , (2, elements ['"', '\\', '界', 'λ', 'é', '\x1f600'])
    ]

genTextWithLen :: (Int, Int) -> Gen Text.Text
genTextWithLen bounds = do
  len <- chooseInt bounds
  Text.pack <$> vectorOf len genRichChar

genShortText :: Gen Text.Text
genShortText =
  frequency
    [ (1, pure "")
    , (6, genTextWithLen (1, 48))
    , (2, genTextWithLen (49, 256))
    ]

genValidId :: Gen Text.Text
genValidId =
  frequency
    [ (1, pure "")
    , (2, genTextWithLen (127, 128))
    , (1, pure (Text.replicate 128 "界"))
    , (6, genTextWithLen (1, 64))
    ]

genValidSpawnCommand :: Gen Text.Text
genValidSpawnCommand = do
  lead <- genTextWithLen (0, 6)
  core <- genNonSpaceRichChar
  middle <- genShortText
  trail <- Text.pack <$> listOf (elements [' ', '\t', '\n', '\r'])
  pure (lead <> Text.singleton core <> middle <> trail)

genValidOperation :: Gen Operation
genValidOperation =
  oneof
    [ pure Snapshot
    , pure Subscribe
    , pure Recompile
    , Scratchpad <$> genShortText
    , ScratchpadReset <$> genShortText
    , Workspace <$> genShortText
    , Spawn <$> genValidSpawnCommand
    , Layout <$> elements [minBound .. maxBound]
    ]

genValidRequest :: Gen Request
genValidRequest = Request <$> genValidId <*> genValidOperation

genSmallValidRequest :: Gen Request
genSmallValidRequest =
  Request
    <$> (Text.pack <$> vectorOf 8 (chr <$> chooseInt (0x61, 0x7a)))
    <*> elements [Snapshot, Subscribe, Recompile, Layout Next, Workspace "1", Spawn "true"]

genMutatedRequestBytes :: Gen BS.ByteString
genMutatedRequestBytes = do
  req <- genValidRequest
  let baseValue = toJSON req
      baseBytes = Lazy.toStrict (encode baseValue)
      baseLine = fromMaybe (baseBytes <> "\n") (either (const Nothing) Just (encodeLine baseValue))
  frequency
    [ (2, mutateRawControlBytes req)
    , (2, mutateEscapedControls baseValue)
    , (2, mutateOverlongId baseValue)
    , (2, mutateNonStringId baseValue)
    , (2, mutateWrongVersion baseValue)
    , (2, mutateWhitespaceSpawn req)
    , (2, mutateUnknownOpOrAction baseValue)
    , (2, mutateMissingOrMistypedFields baseValue)
    , (3, oneof [mutateBitFlips baseBytes, mutateBitFlips baseLine])
    , (2, oneof [mutateTruncation baseBytes, mutateTruncation baseLine])
    ]

mutateRawControlBytes :: Request -> Gen BS.ByteString
mutateRawControlBytes req = do
  ctrl <- elements asciiControlBytes
  let validIdBytes = Lazy.toStrict (encode (String (requestId req)))
  elements
    [ "{\"version\":1,\"id\":\"pre" <> BS.singleton ctrl <> "post\",\"op\":\"snapshot\"}"
    , "{\"version\":1,\"id\":" <> validIdBytes <> ",\"op\":\"snap" <> BS.singleton ctrl <> "shot\"}"
    , "{\"version\":1,\"id\":" <> validIdBytes <> ",\"op\":\"scratchpad\",\"name\":\"pad" <> BS.singleton ctrl <> "1\"}"
    , "{\"version\":1,\"id\":" <> validIdBytes <> ",\"op\":\"scratchpad-reset\",\"name\":\"pad" <> BS.singleton ctrl <> "1\"}"
    , "{\"version\":1,\"id\":" <> validIdBytes <> ",\"op\":\"workspace\",\"tag\":\"ws" <> BS.singleton ctrl <> "1\"}"
    , "{\"version\":1,\"id\":" <> validIdBytes <> ",\"op\":\"spawn\",\"command\":\"echo " <> BS.singleton ctrl <> "hi\"}"
    , "{\"version\":1,\"id\":" <> validIdBytes <> ",\"op\":\"layout\",\"action\":\"ne" <> BS.singleton ctrl <> "xt\"}"
    ]

mutateEscapedControls :: Value -> Gen BS.ByteString
mutateEscapedControls val = do
  ctrls <- Text.pack <$> listOf1 (elements asciiControlChars)
  case val of
    Object fields -> do
      mutated <-
        oneof
          [ pure (KM.insert "id" (String (ctrls <> "id")) fields)
          , pure (KM.insert "op" (String ("snapshot" <> ctrls)) fields)
          , pure (KM.insert "op" (String "layout") (KM.insert "action" (String ("next" <> ctrls)) fields))
          , pure (KM.insert "op" (String "spawn") (KM.insert "command" (String ctrls) fields))
          ]
      pure (Lazy.toStrict (encode (Object mutated)))
    _ -> pure (Lazy.toStrict (encode val))

mutateOverlongId :: Value -> Gen BS.ByteString
mutateOverlongId val = do
  len <- frequency [(3, pure 129), (5, chooseInt (129, 300))]
  ch <- frequency [(4, elements ['a', 'z', '0', '-']), (2, elements asciiControlChars), (2, elements ['界', 'λ', '\x1f600'])]
  let longId = Text.replicate len (Text.singleton ch)
  pure $ case val of
    Object fields -> Lazy.toStrict (encode (Object (KM.insert "id" (String longId) fields)))
    _ -> Lazy.toStrict (encode val)

mutateNonStringId :: Value -> Gen BS.ByteString
mutateNonStringId val = do
  badId <-
    oneof
      [ pure Null
      , Bool <$> elements [False, True]
      , toJSON <$> (arbitrary :: Gen Int)
      , pure (toJSON (1.5 :: Double))
      , pure (toJSON ([] :: [Text.Text]))
      , pure (toJSON ["nested-id" :: Text.Text])
      , pure (object ["id" .= ("nested" :: Text.Text)])
      ]
  pure $ case val of
    Object fields -> Lazy.toStrict (encode (Object (KM.insert "id" badId fields)))
    _ -> Lazy.toStrict (encode val)

mutateWrongVersion :: Value -> Gen BS.ByteString
mutateWrongVersion val = do
  badVersion <-
    oneof
      [ toJSON <$> elements [0 :: Int, 2, -1, 99, maxBound, minBound]
      , pure (toJSON (1.5 :: Double))
      , pure (String "1")
      , pure Null
      , pure (Bool True)
      , pure (toJSON [1 :: Int])
      , pure (object ["v" .= (1 :: Int)])
      ]
  pure $ case val of
    Object fields -> Lazy.toStrict (encode (Object (KM.insert "version" badVersion fields)))
    _ -> Lazy.toStrict (encode val)

mutateWhitespaceSpawn :: Request -> Gen BS.ByteString
mutateWhitespaceSpawn req = do
  wsCmd <-
    frequency
      [ (3, pure "")
      , (3, pure " \t\r\n ")
      , (3, Text.pack <$> listOf1 (elements [' ', '\t', '\r', '\n', '\v', '\f', '\xa0', '\x3000']))
      ]
  let mutated =
        object
          [ "version" .= (1 :: Int)
          , "id" .= requestId req
          , "op" .= ("spawn" :: Text.Text)
          , "command" .= wsCmd
          ]
  pure (Lazy.toStrict (encode mutated))

mutateUnknownOpOrAction :: Value -> Gen BS.ByteString
mutateUnknownOpOrAction val =
  case val of
    Object fields -> do
      mutated <-
        oneof
          [ do
              badOp <-
                oneof
                  [ String <$> elements ["", "SNAPSHOT", " snapshot", "snapshot ", "quit", "reload", "layout next", "scratchpad_reset"]
                  , pure Null
                  , pure (toJSON (1 :: Int))
                  , pure (Bool False)
                  , pure (toJSON ["snapshot" :: Text.Text])
                  ]
              pure (KM.insert "op" badOp fields)
          , do
              badAction <-
                oneof
                  [ String <$> elements ["", "NEXT", "prev", "inc_master", "dec_master", " next", "next ", "bogus"]
                  , pure Null
                  , pure (toJSON (0 :: Int))
                  , pure (Bool True)
                  , pure (object [])
                  ]
              pure (KM.insert "op" (String "layout") (KM.insert "action" badAction fields))
          ]
      pure (Lazy.toStrict (encode (Object mutated)))
    _ -> pure (Lazy.toStrict (encode val))

mutateMissingOrMistypedFields :: Value -> Gen BS.ByteString
mutateMissingOrMistypedFields val =
  case val of
    Object fields -> do
      let allKeys = map Key.toText (KM.keys fields)
      mutated <-
        oneof
          [ pure KM.empty
          , do
              toDrop <- sublistOf allKeys
              let keysToDrop = if null toDrop then take 1 allKeys else toDrop
              pure (foldl' (\m k -> KM.delete (Key.fromText k) m) fields keysToDrop)
          , do
              badVal <- elements [Null, Bool True, toJSON (123 :: Int), toJSON ([] :: [Int]), object []]
              targetKey <- elements ["name", "tag", "command", "action"]
              opForKey <- case targetKey of
                "name" -> elements ["scratchpad", "scratchpad-reset"]
                "tag" -> pure "workspace"
                "command" -> pure "spawn"
                _ -> pure "layout"
              pure (KM.insert "op" (String opForKey) (KM.insert (Key.fromText targetKey) badVal fields))
          ]
      pure (Lazy.toStrict (encode (Object mutated)))
    _ -> pure "{}"

mutateBitFlips :: BS.ByteString -> Gen BS.ByteString
mutateBitFlips bs
  | BS.null bs = pure (BS.singleton 0xff)
  | otherwise = do
      flipCount <- chooseInt (1, 4)
      edits <- vectorOf flipCount ((,) <$> chooseInt (0, BS.length bs - 1) <*> chooseInt (0, 7))
      pure (foldl' flipOne bs edits)
 where
  flipOne acc (idx, bitIdx) =
    let (before, rest) = BS.splitAt idx acc
        mask = (1 :: Word8) `shiftL` bitIdx
     in case BS.uncons rest of
          Nothing -> acc
          Just (byte, after) -> before <> BS.singleton (byte `xor` mask) <> after

mutateTruncation :: BS.ByteString -> Gen BS.ByteString
mutateTruncation bs
  | BS.null bs = pure BS.empty
  | otherwise =
      oneof
        [ (`BS.take` bs) <$> chooseInt (0, BS.length bs - 1)
        , (`BS.drop` bs) <$> chooseInt (1, BS.length bs)
        , do
            start <- chooseInt (0, BS.length bs - 1)
            dropCount <- chooseInt (1, BS.length bs - start)
            let (before, rest) = BS.splitAt start bs
            pure (before <> BS.drop dropCount rest)
        ]
