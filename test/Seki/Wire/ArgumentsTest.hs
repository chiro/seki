{-# LANGUAGE OverloadedStrings #-}

module Seki.Wire.ArgumentsTest (tests) where

import Control.Exception (
  SomeAsyncException (..),
  SomeException,
  displayException,
  evaluate,
  fromException,
  throwIO,
  try,
 )
import Data.Binary.Put (putByteString, putWord32host, runPut)
import Data.Bits (bit, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Int (Int32)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as TextEncoding
import Data.Word (Word32, Word8)
import Seki.Wire.Arguments (
  ArgumentDecoder,
  ArgumentEncoder,
  ArgumentError (..),
  DecodeResult (..),
  Fixed,
  fixedFromRaw,
  getArray,
  getFd,
  getFixed,
  getInt,
  getNewId,
  getNullableObject,
  getNullableString,
  getObject,
  getString,
  getUint,
  putArray,
  putFd,
  putFixed,
  putInt,
  putNewId,
  putNullableObject,
  putNullableString,
  putObject,
  putString,
  putUint,
  runArgumentDecoder,
  runArgumentEncoder,
  runCompleteArgumentDecoder,
 )
import Seki.Wire.Binding qualified as Binding
import Seki.Wire.Codec (maxFramePayloadSize)
import Seki.Wire.Types (ObjectId, mkObjectId)
import System.Timeout (timeout)
import Test.QuickCheck (
  Arbitrary (arbitrary),
  Gen,
  Property,
  chooseInt,
  conjoin,
  counterexample,
  elements,
  forAll,
  frequency,
  ioProperty,
  listOf,
  oneof,
  property,
  resize,
  suchThat,
  vectorOf,
  (===),
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Test.Tasty.QuickCheck qualified as QuickCheck

tests :: TestTree
tests =
  testGroup
    "Wayland argument codec"
    [ testCase "encodes primitive words in host byte order" testGoldenWords
    , testCase "round trips a mixed argument sequence" testMixedArguments
    , testCase "distinguishes null and empty strings" testNullableStrings
    , testCase "distinguishes null and present objects" testNullableObjects
    , testCase "passes descriptors separately and in order" testDescriptors
    , testCase "reports exact missing bytes" testMissingBytes
    , testCase "reports missing descriptors separately" testMissingDescriptors
    , testCase "rejects interior NUL and invalid UTF-8 strings" testInvalidStrings
    , testCase "rejects missing string terminators" testMissingTerminator
    , testCase "rejects non-zero padding" testNonZeroPadding
    , testCase "rejects null for non-null arguments" testUnexpectedNull
    , testCase "rejects undeclared trailing payload" testTrailingPayload
    , testCase "accepts the largest single array argument" testLargestArray
    , testCase "rejects an argument too large for a frame" testOversizedArgument
    , QuickCheck.testProperty "integers round trip" propIntegerRoundTrip
    , QuickCheck.testProperty "strings round trip" propStringRoundTrip
    , QuickCheck.testProperty "arrays round trip" propArrayRoundTrip
    , QuickCheck.testProperty "every array split requests the exact byte count" propArrayFragmentation
    , QuickCheck.testProperty "composable 12-decoder schemas round trip" propSchemaRoundTrip
    , QuickCheck.testProperty "arbitrary payloads and mismatched FD lists satisfy decoder invariants" propArbitraryPayloadsAndFds
    , QuickCheck.testProperty "adversarial mutations of encoded argument schemas satisfy invariants" propAdversarialMutations
    ]

testGoldenWords :: IO ()
testGoldenWords =
  assertEqual
    "int, uint, and fixed"
    (Right ((), nativeWords [0xffffffff, 0x01020304, 0xffffff80], [] :: [()]))
    ( runArgumentEncoder $ do
        putInt (-1)
        putUint 0x01020304
        putFixed (fixedFromRaw (-128))
    )

testMixedArguments :: IO ()
testMixedArguments = do
  objectId <- requireObjectId 42
  let encoder = do
        putInt (-7)
        putUint 9
        putFixed (fixedFromRaw 384)
        putString "river"
        putObject objectId
        putArray (ByteString.pack [1, 2, 3])
      decoder = (,,,,,) <$> getInt <*> getUint <*> getFixed <*> getString <*> getObject <*> getArray
      expected = (-7, 9, fixedFromRaw 384, "river", objectId, ByteString.pack [1, 2, 3])
  bytes <- expectBytes encoder
  assertEqual "decoded values" (Done expected ByteString.empty []) (runCompleteArgumentDecoder decoder bytes ([] :: [()]))

testNullableStrings :: IO ()
testNullableStrings = do
  bytes <- expectBytes $ do
    putNullableString Nothing
    putNullableString (Just "")
  assertEqual
    "null and empty"
    (Done (Nothing, Just "") ByteString.empty [])
    (runCompleteArgumentDecoder ((,) <$> getNullableString <*> getNullableString) bytes ([] :: [()]))

testNullableObjects :: IO ()
testNullableObjects = do
  objectId <- requireObjectId 7
  bytes <- expectBytes $ do
    putNullableObject Nothing
    putNullableObject (Just objectId)
  assertEqual
    "null and present"
    (Done (Nothing, Just objectId) ByteString.empty [])
    (runCompleteArgumentDecoder ((,) <$> getNullableObject <*> getNullableObject) bytes ([] :: [()]))

testDescriptors :: IO ()
testDescriptors = do
  let encoder = putFd (10 :: Int) >> putUint 5 >> putFd 20
      decoder = (,,) <$> getFd <*> getUint <*> getFd
  case runArgumentEncoder encoder of
    Left errorValue -> fail ("unexpected encode error: " <> show errorValue)
    Right ((), bytes, descriptors) -> do
      assertEqual "descriptor-free payload" (nativeWords [5]) bytes
      assertEqual "descriptor order" [10, 20] descriptors
      assertEqual
        "decoded descriptors"
        (Done (10, 5, 20) ByteString.empty [30])
        (runCompleteArgumentDecoder decoder bytes (descriptors <> [30]))

testMissingBytes :: IO ()
testMissingBytes = do
  bytes <- expectBytes (putArray (ByteString.pack [1, 2, 3, 4, 5]))
  assertEqual "missing length word" (NeedBytes 2) (decodeArray (ByteString.take 2 bytes))
  assertEqual "missing data and padding" (NeedBytes 6) (decodeArray (ByteString.take 6 bytes))
 where
  decodeArray bytes = runCompleteArgumentDecoder getArray bytes ([] :: [()])

testMissingDescriptors :: IO ()
testMissingDescriptors =
  assertEqual
    "one descriptor"
    (NeedFds 1)
    (runCompleteArgumentDecoder getFd ByteString.empty ([] :: [Int]))

testInvalidStrings :: IO ()
testInvalidStrings = do
  assertEqual
    "encoder rejects NUL"
    (Left StringContainsNul)
    (encodedResult (putString "a\0b" :: ArgumentEncoder () ()))
  assertEqual
    "decoder rejects interior NUL"
    (DecodeFailed StringContainsInteriorNul)
    (decodeString (lengthPrefixed (ByteString.pack [97, 0, 98, 0])))
  assertEqual
    "decoder rejects invalid UTF-8"
    (DecodeFailed InvalidStringUtf8)
    (decodeString (lengthPrefixed (ByteString.pack [0xff, 0])))
 where
  decodeString bytes = runCompleteArgumentDecoder getString bytes ([] :: [()])

testMissingTerminator :: IO ()
testMissingTerminator =
  assertEqual
    "last byte is not NUL"
    (DecodeFailed StringMissingTerminatingNul)
    (runCompleteArgumentDecoder getString (lengthPrefixed (ByteString.pack [97, 98])) ([] :: [()]))

testNonZeroPadding :: IO ()
testNonZeroPadding =
  assertEqual
    "array padding"
    (DecodeFailed NonZeroPadding)
    (runCompleteArgumentDecoder getArray bytes ([] :: [()]))
 where
  bytes = nativeWords [1] <> ByteString.pack [0xaa, 0, 1, 0]

testUnexpectedNull :: IO ()
testUnexpectedNull = do
  assertEqual
    "non-null string"
    (DecodeFailed StringIsNull)
    (runCompleteArgumentDecoder getString (nativeWords [0]) ([] :: [()]))
  assertEqual
    "non-null object"
    (DecodeFailed NullObjectId)
    (runCompleteArgumentDecoder getObject (nativeWords [0]) ([] :: [()]))

testTrailingPayload :: IO ()
testTrailingPayload =
  assertEqual
    "one undeclared word"
    (DecodeFailed (TrailingPayload 4))
    (runCompleteArgumentDecoder getUint (nativeWords [1, 2]) ([] :: [()]))

testLargestArray :: IO ()
testLargestArray = do
  let value = ByteString.replicate (maxFramePayloadSize - 4) 0xaa
  bytes <- expectBytes (putArray value)
  assertEqual "fills payload" maxFramePayloadSize (ByteString.length bytes)
  assertEqual
    "largest array"
    (Done value ByteString.empty [])
    (runCompleteArgumentDecoder getArray bytes ([] :: [()]))

testOversizedArgument :: IO ()
testOversizedArgument = do
  let valueSize = maxFramePayloadSize - 3
      value = ByteString.replicate valueSize 0
  assertEqual
    "encoder limit"
    (Left (ArgumentSizeTooLarge valueSize))
    (encodedResult (putArray value :: ArgumentEncoder () ()))
  assertEqual
    "decoder limit"
    (DecodeFailed (ArgumentSizeTooLarge valueSize))
    (runCompleteArgumentDecoder getArray (nativeWords [fromIntegral valueSize]) ([] :: [()]))
  mapM_
    ( \rawSize ->
        case runCompleteArgumentDecoder getArray (nativeWords [rawSize]) ([] :: [()]) of
          DecodeFailed (ArgumentSizeTooLarge reported)
            | reported > 0 -> pure ()
          other -> fail ("expected positive ArgumentSizeTooLarge for " <> show rawSize <> ", got: " <> show other)
    )
    [0x80000000, 0xffffffff]

propIntegerRoundTrip :: Int32 -> Word32 -> Property
propIntegerRoundTrip signed unsigned =
  roundTrip ((,) <$> getInt <*> getUint) (putInt signed >> putUint unsigned) (signed, unsigned)

propStringRoundTrip :: Property
propStringRoundTrip =
  forAll validText $ \value -> roundTrip getString (putString value) value

propArrayRoundTrip :: Property
propArrayRoundTrip =
  forAll byteArray $ \value -> roundTrip getArray (putArray value) value

propArrayFragmentation :: Property
propArrayFragmentation =
  forAll nonEmptyByteArray $ \value ->
    case runArgumentEncoder (putArray value :: ArgumentEncoder () ()) of
      Left errorValue -> counterexample ("unexpected encode error: " <> show errorValue) False
      Right ((), bytes, _) ->
        forAll (chooseInt (0, ByteString.length bytes - 1)) $ \splitPoint ->
          let expectedNeeded
                | splitPoint < 4 = 4 - splitPoint
                | otherwise = ByteString.length bytes - splitPoint
           in runCompleteArgumentDecoder getArray (ByteString.take splitPoint bytes) ([] :: [()])
                === NeedBytes expectedNeeded

roundTrip :: (Eq value, Show value) => ArgumentDecoder () value -> ArgumentEncoder () () -> value -> Property
roundTrip decoder encoder expected =
  case runArgumentEncoder encoder of
    Left errorValue -> counterexample ("unexpected encode error: " <> show errorValue) False
    Right ((), bytes, descriptors) ->
      runCompleteArgumentDecoder decoder bytes descriptors === Done expected ByteString.empty []

validText :: Gen Text
validText = Text.pack <$> listOf (arbitrary `suchThat` (/= '\0'))

byteArray :: Gen ByteString
byteArray = do
  size <- chooseInt (0, 256)
  ByteString.pack <$> vectorOf size arbitrary

nonEmptyByteArray :: Gen ByteString
nonEmptyByteArray = do
  size <- chooseInt (1, 256)
  ByteString.pack <$> vectorOf size arbitrary

expectBytes :: ArgumentEncoder () () -> IO ByteString
expectBytes encoder =
  case runArgumentEncoder encoder of
    Left errorValue -> fail ("unexpected encode error: " <> show errorValue)
    Right ((), bytes, []) -> pure bytes
    Right ((), _, descriptors) -> fail ("unexpected descriptors: " <> show descriptors)

encodedResult :: ArgumentEncoder fd () -> Either ArgumentError ()
encodedResult encoder = case runArgumentEncoder encoder of
  Left errorValue -> Left errorValue
  Right _ -> Right ()

requireObjectId :: Word32 -> IO ObjectId
requireObjectId value = maybe (fail "test attempted to construct object ID zero") pure (mkObjectId value)

nativeWords :: [Word32] -> ByteString
nativeWords = LazyByteString.toStrict . runPut . mapM_ putWord32host

lengthPrefixed :: ByteString -> ByteString
lengthPrefixed value =
  LazyByteString.toStrict . runPut $ do
    putWord32host (fromIntegral (ByteString.length value))
    putByteString value
    putByteString (ByteString.replicate padding 0)
 where
  padding = (4 - ByteString.length value `rem` 4) `rem` 4

data ArgSpec
  = SpecInt
  | SpecUint
  | SpecFixed
  | SpecString
  | SpecNullableString
  | SpecObject
  | SpecNullableObject
  | SpecNewId
  | SpecArray
  | SpecFd
  | SpecNewObject
  | SpecDynamicNewId
  deriving (Eq, Show, Enum, Bounded)

data ArgValue
  = ValInt Int32
  | ValUint Word32
  | ValFixed Fixed
  | ValString Text
  | ValNullableString (Maybe Text)
  | ValObject ObjectId
  | ValNullableObject (Maybe ObjectId)
  | ValNewId ObjectId
  | ValArray ByteString
  | ValFd Int
  | ValNewObject (Binding.NewObject ())
  | ValDynamicNewId Binding.DynamicNewId
  deriving (Eq, Show)

decodeSpec :: ArgSpec -> ArgumentDecoder Int ArgValue
decodeSpec spec = case spec of
  SpecInt -> ValInt <$> getInt
  SpecUint -> ValUint <$> getUint
  SpecFixed -> ValFixed <$> getFixed
  SpecString -> ValString <$> getString
  SpecNullableString -> ValNullableString <$> getNullableString
  SpecObject -> ValObject <$> getObject
  SpecNullableObject -> ValNullableObject <$> getNullableObject
  SpecNewId -> ValNewId <$> getNewId
  SpecArray -> ValArray <$> getArray
  SpecFd -> ValFd <$> getFd
  SpecNewObject -> ValNewObject <$> Binding.getNewObject
  SpecDynamicNewId -> ValDynamicNewId <$> Binding.getDynamicNewId

decodeSchema :: [ArgSpec] -> ArgumentDecoder Int [ArgValue]
decodeSchema = traverse decodeSpec

encodeValue :: ArgValue -> ArgumentEncoder Int ()
encodeValue val = case val of
  ValInt v -> putInt v
  ValUint v -> putUint v
  ValFixed v -> putFixed v
  ValString v -> putString v
  ValNullableString v -> putNullableString v
  ValObject v -> putObject v
  ValNullableObject v -> putNullableObject v
  ValNewId v -> putNewId v
  ValArray v -> putArray v
  ValFd v -> putFd v
  ValNewObject v -> putNewId (Binding.newObjectId v)
  ValDynamicNewId v -> Binding.putDynamicNewId v

encodeValues :: [ArgValue] -> ArgumentEncoder Int ()
encodeValues = mapM_ encodeValue

forceNormalForm :: (Show a) => a -> ()
forceNormalForm x = foldl' (\acc c -> acc `seq` c `seq` ()) () (show x)

evaluateTotality :: (Show a) => a -> IO (Either String a)
evaluateTotality value = do
  outcome <-
    timeout 500000 $ do
      tried <- try @SomeException (evaluate (forceNormalForm value))
      case tried of
        Left err
          | Just (SomeAsyncException asyncErr) <- fromException err -> throwIO asyncErr
          | otherwise -> pure (Left err)
        Right () -> pure (Right value)
  pure $ case outcome of
    Nothing -> Left "evaluation timed out after 500000us"
    Just (Left err) -> Left ("uncaught exception: " <> displayException err)
    Just (Right evaluated) -> Right evaluated

assertDecoderInvariants :: [ArgSpec] -> ByteString -> [Int] -> IO Property
assertDecoderInvariants specs inputBytes inputFds = do
  let decoder = decodeSchema specs
  partialOutcome <- evaluateTotality (runArgumentDecoder decoder inputBytes inputFds)
  completeOutcome <- evaluateTotality (runCompleteArgumentDecoder decoder inputBytes inputFds)
  case (partialOutcome, completeOutcome) of
    (Left failure, _) -> pure (counterexample ("runArgumentDecoder: " <> failure) False)
    (_, Left failure) -> pure (counterexample ("runCompleteArgumentDecoder: " <> failure) False)
    (Right partialRes, Right completeRes) -> do
      partialProp <- checkPartialResult partialRes
      let completeProp = checkCompleteResult partialRes completeRes
      pure (conjoin [partialProp, completeProp])
 where
  inputByteLen = ByteString.length inputBytes
  inputFdLen = length inputFds

  checkPartialResult :: DecodeResult Int [ArgValue] -> IO Property
  checkPartialResult partialRes = case partialRes of
    NeedBytes needed ->
      pure (counterexample ("NeedBytes must be positive: " <> show needed) (needed > 0))
    NeedFds needed ->
      pure (counterexample ("NeedFds must be positive: " <> show needed) (needed > 0))
    DecodeFailed err ->
      pure (checkArgumentError err)
    Done vals remBytes remFds -> do
      reencodedOutcome <- evaluateTotality (runArgumentEncoder (encodeValues vals))
      case reencodedOutcome of
        Left failure -> pure (counterexample ("re-encode: " <> failure) False)
        Right reencoded ->
          let remByteLen = ByteString.length remBytes
              remFdLen = length remFds
              consumedByteLen = inputByteLen - remByteLen
              consumedFdLen = inputFdLen - remFdLen
              consumedBytes = ByteString.take consumedByteLen inputBytes
              consumedFds = take consumedFdLen inputFds
           in pure $
                conjoin
                  [ counterexample "decoded value count must match schema" (length vals === length specs)
                  , counterexample "remBytes length must not exceed inputBytes" (remByteLen <= inputByteLen)
                  , counterexample "remBytes must be a suffix of inputBytes" (consumedBytes <> remBytes === inputBytes)
                  , counterexample "remFds length must not exceed inputFds" (remFdLen <= inputFdLen)
                  , counterexample "remFds must be a suffix of inputFds" (consumedFds <> remFds === inputFds)
                  , counterexample "re-encoding decoded values must equal consumed byte and FD prefixes" (reencoded === Right ((), consumedBytes, consumedFds))
                  ]

  checkCompleteResult :: DecodeResult Int [ArgValue] -> DecodeResult Int [ArgValue] -> Property
  checkCompleteResult partialRes completeRes = case completeRes of
    NeedBytes needed ->
      conjoin
        [ counterexample "complete NeedBytes must be positive" (needed > 0)
        , completeRes === partialRes
        ]
    NeedFds needed ->
      conjoin
        [ counterexample "complete NeedFds must be positive" (needed > 0)
        , completeRes === partialRes
        ]
    Done vals remBytes remFds ->
      conjoin
        [ counterexample "complete Done must have empty remaining bytes" (ByteString.null remBytes)
        , partialRes === Done vals ByteString.empty remFds
        ]
    DecodeFailed err ->
      let errProp = checkArgumentError err
          consistencyProp = case partialRes of
            Done _ partialRemBytes _ ->
              conjoin
                [ counterexample "TrailingPayload requires non-empty partial remaining bytes" (not (ByteString.null partialRemBytes))
                , err === TrailingPayload (ByteString.length partialRemBytes)
                ]
            _ -> completeRes === partialRes
       in conjoin [errProp, consistencyProp]

  checkArgumentError :: ArgumentError -> Property
  checkArgumentError err = case err of
    ArgumentSizeTooLarge reported ->
      counterexample ("ArgumentSizeTooLarge must report positive size: " <> show reported) (reported > 0)
    _ -> property True

propSchemaRoundTrip :: Property
propSchemaRoundTrip =
  forAll genSchemaPairs $ \pairs -> ioProperty $ do
    let specs = map fst pairs
        expectedVals = map snd pairs
    case buildEncodedSchema pairs of
      Left err -> pure (counterexample ("unexpected encode error: " <> show err) False)
      Right (_, bytes, fds) -> do
        invariantsProp <- assertDecoderInvariants specs bytes fds
        let partialRes = runArgumentDecoder (decodeSchema specs) bytes fds
            completeRes = runCompleteArgumentDecoder (decodeSchema specs) bytes fds
        pure $
          conjoin
            [ invariantsProp
            , partialRes === Done expectedVals ByteString.empty []
            , completeRes === Done expectedVals ByteString.empty []
            ]

propArbitraryPayloadsAndFds :: Property
propArbitraryPayloadsAndFds =
  forAll genArbitraryDecodeInput $ \(specs, inputBytes, inputFds) ->
    ioProperty (assertDecoderInvariants specs inputBytes inputFds)

genArbitraryDecodeInput :: Gen ([ArgSpec], ByteString, [Int])
genArbitraryDecodeInput = do
  specs <- genSchemaSpecs
  (inputBytes, inputFds) <-
    frequency
      [ (3, (,) <$> (chooseInt (0, 32) >>= fastRandomBytes) <*> genArbitraryFds)
      , (3, (,) <$> (chooseInt (0, 256) >>= fastRandomBytes) <*> genArbitraryFds)
      , (2, (,) <$> (chooseInt (257, 70000) >>= fastRandomBytes) <*> genArbitraryFds)
      , (3, (,) <$> genAdversarialWordStream <*> genArbitraryFds)
      , (3, genCrossSchemaPayload)
      ]
  pure (specs, inputBytes, inputFds)

genAdversarialWordStream :: Gen ByteString
genAdversarialWordStream = do
  wordCount <- chooseInt (0, 24)
  rawWords <- vectorOf wordCount genAdversarialWord
  tailLen <- chooseInt (0, 3)
  tailBytes <- fastRandomBytes tailLen
  pure (nativeWords rawWords <> tailBytes)

genAdversarialWord :: Gen Word32
genAdversarialWord =
  frequency
    [ (3, pure 0)
    , (4, fromIntegral <$> chooseInt (1, 24))
    , (2, elements [65520, 65521, 65524, 65532, 0x7fffffff, 0x80000000, 0xffffffff])
    , (3, arbitrary)
    ]

genCrossSchemaPayload :: Gen (ByteString, [Int])
genCrossSchemaPayload = do
  otherPairs <- genSchemaPairs
  mismatchedFds <- genArbitraryFds
  case buildEncodedSchema otherPairs of
    Left _ -> (,) <$> (chooseInt (0, 64) >>= fastRandomBytes) <*> pure mismatchedFds
    Right (_, validBytes, validFds) -> do
      mutatedBytes <-
        oneof
          [ pure validBytes
          , do
              cut <- chooseInt (0, ByteString.length validBytes)
              pure (ByteString.take cut validBytes)
          , do
              extra <- chooseInt (1, 32) >>= fastRandomBytes
              pure (validBytes <> extra)
          ]
      chosenFds <-
        oneof
          [ pure mismatchedFds
          , pure []
          , pure validFds
          , (validFds <>) <$> genArbitraryFds
          ]
      pure (mutatedBytes, chosenFds)

genArbitraryFds :: Gen [Int]
genArbitraryFds = do
  count <- frequency [(3, pure 0), (4, chooseInt (1, 4)), (2, chooseInt (5, 16))]
  vectorOf count arbitrary

buildEncodedSchema :: [(ArgSpec, ArgValue)] -> Either ArgumentError ([(Int, Int)], ByteString, [Int])
buildEncodedSchema pairs = go 0 [] ByteString.empty [] pairs
 where
  go _ accSlices accBytes accFds [] =
    Right (reverse accSlices, accBytes, accFds)
  go offset accSlices accBytes accFds ((_, val) : rest) = do
    ((), chunk, argFds) <- runArgumentEncoder (encodeValue val)
    let chunkLen = ByteString.length chunk
    go (offset + chunkLen) ((offset, chunkLen) : accSlices) (accBytes <> chunk) (accFds <> argFds) rest

data AdversarialArgCase
  = CaseTruncated [ArgSpec] ByteString [Int] Int Int
  | CaseBitFlip [ArgSpec] ByteString [Int]
  | CaseNonZeroPadding [ArgSpec] ByteString [Int]
  | CaseMissingTerminator [ArgSpec] ByteString [Int]
  | CaseInteriorNul [ArgSpec] ByteString [Int]
  | CaseInvalidUtf8 [ArgSpec] ByteString [Int]
  | CaseOversizedLength [ArgSpec] ByteString [Int]
  | CaseNullNonNullable [ArgSpec] ByteString [Int] ArgumentError
  | CaseTrailingBytes [ArgSpec] [ArgValue] ByteString [Int] ByteString
  | CaseDepletedFds [ArgSpec] ByteString [Int]
  | CaseSurplusFds [ArgSpec] [ArgValue] ByteString [Int] [Int]
  | CaseCompound [ArgSpec] ByteString [Int]
  deriving (Show)

propAdversarialMutations :: Property
propAdversarialMutations =
  forAll genAdversarialArgCase $ \advCase -> ioProperty $ do
    let (specs, mutBytes, mutFds) = adversarialCaseInputs advCase
    invariantsProp <- assertDecoderInvariants specs mutBytes mutFds
    let specificProp = checkSpecificAdversarialCase advCase
    pure (conjoin [invariantsProp, specificProp])

adversarialCaseInputs :: AdversarialArgCase -> ([ArgSpec], ByteString, [Int])
adversarialCaseInputs advCase = case advCase of
  CaseTruncated specs bytes fds _ _ -> (specs, bytes, fds)
  CaseBitFlip specs bytes fds -> (specs, bytes, fds)
  CaseNonZeroPadding specs bytes fds -> (specs, bytes, fds)
  CaseMissingTerminator specs bytes fds -> (specs, bytes, fds)
  CaseInteriorNul specs bytes fds -> (specs, bytes, fds)
  CaseInvalidUtf8 specs bytes fds -> (specs, bytes, fds)
  CaseOversizedLength specs bytes fds -> (specs, bytes, fds)
  CaseNullNonNullable specs bytes fds _ -> (specs, bytes, fds)
  CaseTrailingBytes specs _ bytes fds _ -> (specs, bytes, fds)
  CaseDepletedFds specs bytes fds -> (specs, bytes, fds)
  CaseSurplusFds specs _ bytes fds _ -> (specs, bytes, fds)
  CaseCompound specs bytes fds -> (specs, bytes, fds)

checkSpecificAdversarialCase :: AdversarialArgCase -> Property
checkSpecificAdversarialCase advCase = case advCase of
  CaseTruncated specs bytes fds cut origLen ->
    let partialRes = runArgumentDecoder (decodeSchema specs) bytes fds
        completeRes = runCompleteArgumentDecoder (decodeSchema specs) bytes fds
     in case partialRes of
          NeedBytes needed ->
            conjoin
              [ counterexample "truncated valid bytes must need positive count" (needed > 0 && cut + needed <= origLen)
              , completeRes === NeedBytes needed
              ]
          other -> counterexample ("expected NeedBytes on truncation, got: " <> show other) False
  CaseBitFlip _ _ _ -> property True
  CaseNonZeroPadding specs bytes fds ->
    expectBothFailed specs bytes fds NonZeroPadding
  CaseMissingTerminator specs bytes fds ->
    expectBothFailed specs bytes fds StringMissingTerminatingNul
  CaseInteriorNul specs bytes fds ->
    expectBothFailed specs bytes fds StringContainsInteriorNul
  CaseInvalidUtf8 specs bytes fds ->
    expectBothFailed specs bytes fds InvalidStringUtf8
  CaseOversizedLength specs bytes fds ->
    let partialRes = runArgumentDecoder (decodeSchema specs) bytes fds
        completeRes = runCompleteArgumentDecoder (decodeSchema specs) bytes fds
     in case partialRes of
          DecodeFailed (ArgumentSizeTooLarge reported) ->
            conjoin
              [ counterexample "reported oversized length must be positive" (reported > 0)
              , completeRes === partialRes
              ]
          other -> counterexample ("expected ArgumentSizeTooLarge, got: " <> show other) False
  CaseNullNonNullable specs bytes fds expectedErr ->
    expectBothFailed specs bytes fds expectedErr
  CaseTrailingBytes specs expectedVals combined fds extraBytes ->
    conjoin
      [ runArgumentDecoder (decodeSchema specs) combined fds === Done expectedVals extraBytes []
      , runCompleteArgumentDecoder (decodeSchema specs) combined fds
          === DecodeFailed (TrailingPayload (ByteString.length extraBytes))
      ]
  CaseDepletedFds specs bytes depletedFds ->
    conjoin
      [ runArgumentDecoder (decodeSchema specs) bytes depletedFds === NeedFds 1
      , runCompleteArgumentDecoder (decodeSchema specs) bytes depletedFds === NeedFds 1
      ]
  CaseSurplusFds specs expectedVals bytes combinedFds surplusFds ->
    conjoin
      [ runArgumentDecoder (decodeSchema specs) bytes combinedFds === Done expectedVals ByteString.empty surplusFds
      , runCompleteArgumentDecoder (decodeSchema specs) bytes combinedFds === Done expectedVals ByteString.empty surplusFds
      ]
  CaseCompound _ _ _ -> property True
 where
  expectBothFailed specs bytes fds expectedErr =
    conjoin
      [ runArgumentDecoder (decodeSchema specs) bytes fds === DecodeFailed expectedErr
      , runCompleteArgumentDecoder (decodeSchema specs) bytes fds === DecodeFailed expectedErr
      ]

genAdversarialArgCase :: Gen AdversarialArgCase
genAdversarialArgCase =
  frequency
    [ (2, genTruncatedCase)
    , (2, genBitFlipCase)
    , (2, genNonZeroPaddingCase)
    , (2, genMissingTerminatorCase)
    , (2, genInteriorNulCase)
    , (3, genInvalidUtf8Case)
    , (3, genOversizedLengthCase)
    , (2, genNullNonNullableCase)
    , (2, genTrailingBytesCase)
    , (2, genDepletedFdsCase)
    , (2, genSurplusFdsCase)
    , (2, genCompoundCase)
    ]

genTruncatedCase :: Gen AdversarialArgCase
genTruncatedCase = do
  targetSpec <- elements byteConsumingSpecs
  (specs, _, bytes, fds) <- genWithTargetSpec targetSpec
  let origLen = ByteString.length bytes
  cut <- chooseInt (0, origLen - 1)
  pure (CaseTruncated specs (ByteString.take cut bytes) fds cut origLen)

genBitFlipCase :: Gen AdversarialArgCase
genBitFlipCase = do
  targetSpec <- elements byteConsumingSpecs
  (specs, _, bytes, fds) <- genWithTargetSpec targetSpec
  flipCount <- frequency [(3, pure 1), (2, chooseInt (2, 16))]
  flips <- vectorOf flipCount ((,) <$> chooseInt (0, ByteString.length bytes - 1) <*> chooseInt (0, 7))
  let mutated = foldl' (\acc (idx, bitIdx) -> flipBitAt idx bitIdx acc) bytes flips
  pure (CaseBitFlip specs mutated fds)

genNonZeroPaddingCase :: Gen AdversarialArgCase
genNonZeroPaddingCase = do
  targetSpec <- elements [SpecString, SpecNullableString, SpecArray, SpecDynamicNewId]
  (specs, (offset, chunkLen), bytes, fds) <- genWithTargetSpec targetSpec
  rawPayload <- case targetSpec of
    SpecArray -> do
      unalignedLen <- chooseInt (1, 31) `suchThat` (\n -> n `rem` 4 /= 0)
      fastRandomBytes unalignedLen
    _ -> genUnalignedNullTerminatedUtf8
  let padLen = (4 - ByteString.length rawPayload `rem` 4) `rem` 4
  rawPadding <- genNonZeroPadding padLen
  let badChunk = customLengthPrefixed rawPayload rawPadding
      targetSliceLen = stringOrArraySliceLen targetSpec chunkLen
  pure (CaseNonZeroPadding specs (replaceSlice offset targetSliceLen badChunk bytes) fds)

genMissingTerminatorCase :: Gen AdversarialArgCase
genMissingTerminatorCase = do
  targetSpec <- elements [SpecString, SpecNullableString, SpecDynamicNewId]
  (specs, (offset, chunkLen), bytes, fds) <- genWithTargetSpec targetSpec
  txt <- resize 24 validText
  nonZeroTerminator <- fromIntegral <$> chooseInt (1, 255)
  let rawPayload = TextEncoding.encodeUtf8 txt <> ByteString.singleton nonZeroTerminator
      badChunk = lengthPrefixed rawPayload
      strSliceLen = stringOrArraySliceLen targetSpec chunkLen
  pure (CaseMissingTerminator specs (replaceSlice offset strSliceLen badChunk bytes) fds)

genInteriorNulCase :: Gen AdversarialArgCase
genInteriorNulCase = do
  targetSpec <- elements [SpecString, SpecNullableString, SpecDynamicNewId]
  (specs, (offset, chunkLen), bytes, fds) <- genWithTargetSpec targetSpec
  prefixTxt <- resize 12 validText
  suffixTxt <- resize 12 validText
  nulCount <- chooseInt (1, 3)
  let rawPayload =
        TextEncoding.encodeUtf8 prefixTxt
          <> ByteString.replicate nulCount 0
          <> TextEncoding.encodeUtf8 suffixTxt
          <> ByteString.singleton 0
      badChunk = lengthPrefixed rawPayload
      strSliceLen = stringOrArraySliceLen targetSpec chunkLen
  pure (CaseInteriorNul specs (replaceSlice offset strSliceLen badChunk bytes) fds)

genInvalidUtf8Case :: Gen AdversarialArgCase
genInvalidUtf8Case = do
  targetSpec <- elements [SpecString, SpecNullableString, SpecDynamicNewId]
  (specs, (offset, chunkLen), bytes, fds) <- genWithTargetSpec targetSpec
  prefixTxt <- resize 8 validText
  suffixTxt <- resize 8 validText
  badUtf8 <-
    elements
      [ ByteString.singleton 0xff
      , ByteString.singleton 0xfe
      , ByteString.singleton 0x80
      , ByteString.singleton 0xbf
      , ByteString.singleton 0xc3
      , ByteString.pack [0xe2, 0x82]
      , ByteString.pack [0xf0, 0x9f]
      , ByteString.pack [0xf0, 0x9f, 0x98]
      , ByteString.pack [0xc0, 0xaf]
      , ByteString.pack [0xed, 0xa0, 0x80]
      ]
  let rawPayload =
        TextEncoding.encodeUtf8 prefixTxt
          <> badUtf8
          <> TextEncoding.encodeUtf8 suffixTxt
          <> ByteString.singleton 0
      badChunk = lengthPrefixed rawPayload
      strSliceLen = stringOrArraySliceLen targetSpec chunkLen
  pure (CaseInvalidUtf8 specs (replaceSlice offset strSliceLen badChunk bytes) fds)

genOversizedLengthCase :: Gen AdversarialArgCase
genOversizedLengthCase = do
  targetSpec <- elements [SpecString, SpecNullableString, SpecArray, SpecDynamicNewId]
  (specs, (offset, _), bytes, fds) <- genWithTargetSpec targetSpec
  oversized <- elements [65521, 65524, 0x80000000, 0xffffffff]
  truncateAfterPrefix <- arbitrary
  let mutated
        | truncateAfterPrefix = ByteString.take offset bytes <> nativeWords [oversized]
        | otherwise = replaceSlice offset 4 (nativeWords [oversized]) bytes
  pure (CaseOversizedLength specs mutated fds)

genNullNonNullableCase :: Gen AdversarialArgCase
genNullNonNullableCase = do
  targetSpec <- elements [SpecString, SpecObject, SpecNewId, SpecNewObject, SpecDynamicNewId]
  (specs, (offset, chunkLen), bytes, fds) <- genWithTargetSpec targetSpec
  case targetSpec of
    SpecString ->
      pure (CaseNullNonNullable specs (replaceSlice offset chunkLen (nativeWords [0]) bytes) fds StringIsNull)
    SpecDynamicNewId -> do
      nullStringPart <- arbitrary
      if nullStringPart
        then do
          let strSliceLen = chunkLen - 8
          pure (CaseNullNonNullable specs (replaceSlice offset strSliceLen (nativeWords [0]) bytes) fds StringIsNull)
        else do
          let oidOffset = offset + chunkLen - 4
          pure (CaseNullNonNullable specs (replaceSlice oidOffset 4 (nativeWords [0]) bytes) fds NullObjectId)
    _ ->
      pure (CaseNullNonNullable specs (replaceSlice offset 4 (nativeWords [0]) bytes) fds NullObjectId)

genTrailingBytesCase :: Gen AdversarialArgCase
genTrailingBytesCase = do
  pairs <- genSchemaPairs
  extraBytes <- chooseInt (1, 256) >>= fastRandomBytes
  case buildEncodedSchema pairs of
    Left _ -> genTrailingBytesCase
    Right (_, bytes, fds) ->
      pure (CaseTrailingBytes (map fst pairs) (map snd pairs) (bytes <> extraBytes) fds extraBytes)

genDepletedFdsCase :: Gen AdversarialArgCase
genDepletedFdsCase = do
  (specs, _, bytes, fds) <- genWithTargetSpec SpecFd
  keepCount <- chooseInt (0, length fds - 1)
  pure (CaseDepletedFds specs bytes (take keepCount fds))

genSurplusFdsCase :: Gen AdversarialArgCase
genSurplusFdsCase = do
  pairs <- genSchemaPairs
  surplusCount <- chooseInt (1, 16)
  surplusFds <- vectorOf surplusCount arbitrary
  case buildEncodedSchema pairs of
    Left _ -> genSurplusFdsCase
    Right (_, bytes, fds) ->
      pure (CaseSurplusFds (map fst pairs) (map snd pairs) bytes (fds <> surplusFds) surplusFds)

genCompoundCase :: Gen AdversarialArgCase
genCompoundCase = do
  pairs <- genSchemaPairs
  case buildEncodedSchema pairs of
    Left _ -> genCompoundCase
    Right (_, bytes, fds) -> do
      stepCount <- chooseInt (2, 4)
      byteSteps <- vectorOf stepCount genCompoundByteStep
      mutatedFds <-
        oneof
          [ pure fds
          , take <$> chooseInt (0, length fds) <*> pure fds
          , (fds <>) <$> genArbitraryFds
          ]
      let mutatedBytes = foldl' (\acc step -> step acc) bytes byteSteps
      pure (CaseCompound (map fst pairs) mutatedBytes mutatedFds)

genCompoundByteStep :: Gen (ByteString -> ByteString)
genCompoundByteStep =
  oneof
    [ do
        rawPos <- chooseInt (0, 65536)
        bitIdx <- chooseInt (0, 7)
        pure $ \bytes ->
          if ByteString.null bytes
            then bytes
            else flipBitAt (rawPos `rem` ByteString.length bytes) bitIdx bytes
    , do
        ratio <- chooseInt (0, 100)
        pure $ \bytes -> ByteString.take ((ByteString.length bytes * ratio) `quot` 100) bytes
    , do
        extra <- chooseInt (1, 32) >>= fastRandomBytes
        pure (<> extra)
    , do
        oversized <- elements [0, 65521, 65524, 0x80000000, 0xffffffff]
        wordSlot <- chooseInt (0, 32)
        pure $ \bytes ->
          if ByteString.length bytes < 4
            then nativeWords [oversized] <> bytes
            else
              let maxWord = max 1 (ByteString.length bytes `quot` 4)
                  offset = (wordSlot `rem` maxWord) * 4
               in replaceSlice offset 4 (nativeWords [oversized]) bytes
    ]

genWithTargetSpec :: ArgSpec -> Gen ([ArgSpec], (Int, Int), ByteString, [Int])
genWithTargetSpec targetSpec = do
  beforeCount <- chooseInt (0, 4)
  afterCount <- chooseInt (0, 4)
  beforeSpecs <- vectorOf beforeCount genAnySpec
  afterSpecs <- vectorOf afterCount genAnySpec
  beforePairs <- traverse (\s -> (s,) <$> genValueForSpec s) beforeSpecs
  targetVal <- genValueForSpec targetSpec
  afterPairs <- traverse (\s -> (s,) <$> genValueForSpec s) afterSpecs
  let allPairs = beforePairs <> [(targetSpec, targetVal)] <> afterPairs
  case buildEncodedSchema allPairs of
    Left _ -> genWithTargetSpec targetSpec
    Right (slices, bytes, fds) ->
      case drop beforeCount slices of
        targetSlice : _ ->
          pure (map fst allPairs, targetSlice, bytes, fds)
        [] -> genWithTargetSpec targetSpec

stringOrArraySliceLen :: ArgSpec -> Int -> Int
stringOrArraySliceLen spec chunkLen = case spec of
  SpecDynamicNewId -> chunkLen - 8
  _ -> chunkLen

genUnalignedNullTerminatedUtf8 :: Gen ByteString
genUnalignedNullTerminatedUtf8 = do
  txt <- resize 24 validText
  let utf8 = TextEncoding.encodeUtf8 txt
      withNul = utf8 <> ByteString.singleton 0
  if ByteString.length withNul `rem` 4 /= 0
    then pure withNul
    else pure (ByteString.singleton 0x61 <> withNul)

genNonZeroPadding :: Int -> Gen ByteString
genNonZeroPadding padLen = do
  base <- vectorOf padLen arbitrary
  hotIdx <- chooseInt (0, padLen - 1)
  nonZero <- fromIntegral <$> chooseInt (1, 255)
  let updated =
        [ if idx == hotIdx then nonZero else val
        | (idx, val) <- zip [0 ..] base
        ]
  pure (ByteString.pack updated)

customLengthPrefixed :: ByteString -> ByteString -> ByteString
customLengthPrefixed rawPayload rawPadding =
  LazyByteString.toStrict . runPut $ do
    putWord32host (fromIntegral (ByteString.length rawPayload))
    putByteString rawPayload
    putByteString rawPadding

replaceSlice :: Int -> Int -> ByteString -> ByteString -> ByteString
replaceSlice offset sliceLen replacement bytes =
  ByteString.take offset bytes <> replacement <> ByteString.drop (offset + sliceLen) bytes

flipBitAt :: Int -> Int -> ByteString -> ByteString
flipBitAt byteIndex bitIndex bytes
  | byteIndex < 0 || byteIndex >= ByteString.length bytes = bytes
  | otherwise =
      let (before, after) = ByteString.splitAt byteIndex bytes
       in case ByteString.uncons after of
            Nothing -> bytes
            Just (targetByte, suffix) ->
              let flipped :: Word8
                  flipped = targetByte `xor` bit bitIndex
               in before <> ByteString.singleton flipped <> suffix

byteConsumingSpecs :: [ArgSpec]
byteConsumingSpecs = filter (/= SpecFd) [minBound .. maxBound]

genAnySpec :: Gen ArgSpec
genAnySpec = elements [minBound .. maxBound]

genSchemaSpecs :: Gen [ArgSpec]
genSchemaSpecs = do
  count <- chooseInt (0, 12)
  vectorOf count genAnySpec

genSchemaPairs :: Gen [(ArgSpec, ArgValue)]
genSchemaPairs = do
  specs <-
    frequency
      [ (4, genSchemaSpecs)
      , (1, pure [minBound .. maxBound])
      ]
  traverse (\s -> (s,) <$> genValueForSpec s) specs

genValueForSpec :: ArgSpec -> Gen ArgValue
genValueForSpec spec = case spec of
  SpecInt -> ValInt <$> arbitrary
  SpecUint -> ValUint <$> arbitrary
  SpecFixed -> ValFixed . fixedFromRaw <$> arbitrary
  SpecString -> ValString <$> resize 32 validText
  SpecNullableString ->
    ValNullableString
      <$> frequency
        [ (1, pure Nothing)
        , (1, pure (Just ""))
        , (3, Just <$> resize 32 validText)
        ]
  SpecObject -> ValObject <$> arbitraryObjectId
  SpecNullableObject ->
    ValNullableObject
      <$> frequency
        [ (1, pure Nothing)
        , (3, Just <$> arbitraryObjectId)
        ]
  SpecNewId -> ValNewId <$> arbitraryObjectId
  SpecArray -> do
    len <- chooseInt (0, 96)
    ValArray <$> fastRandomBytes len
  SpecFd -> ValFd <$> arbitrary
  SpecNewObject -> ValNewObject <$> arbitraryNewObject
  SpecDynamicNewId ->
    ValDynamicNewId
      <$> ( Binding.DynamicNewId
              <$> resize 24 validText
              <*> arbitrary
              <*> arbitraryObjectId
          )

arbitraryObjectId :: Gen ObjectId
arbitraryObjectId = do
  raw <- arbitrary `suchThat` (/= 0)
  maybe arbitraryObjectId pure (mkObjectId raw)

arbitraryNewObject :: Gen (Binding.NewObject ())
arbitraryNewObject = do
  oid <- arbitraryObjectId
  case runArgumentEncoder (putNewId oid :: ArgumentEncoder Int ()) of
    Right ((), bytes, fds) ->
      case runCompleteArgumentDecoder Binding.getNewObject bytes fds of
        Done newObj _ _ -> pure newObj
        _ -> arbitraryNewObject
    Left _ -> arbitraryNewObject

fastRandomBytes :: Int -> Gen ByteString
fastRandomBytes len
  | len <= 0 = pure ByteString.empty
  | len <= 256 = ByteString.pack <$> vectorOf len arbitrary
  | otherwise = do
      prefix <- ByteString.pack <$> vectorOf 64 arbitrary
      tile <- ByteString.pack <$> vectorOf 64 arbitrary
      suffix <- ByteString.pack <$> vectorOf 64 arbitrary
      let middleLen = len - 128
          tileCount = (middleLen + 63) `quot` 64
          middle = ByteString.take middleLen (ByteString.concat (replicate tileCount tile))
      pure (prefix <> middle <> suffix)
