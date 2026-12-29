module Seki.Wire.CodecTest (tests) where

import Control.Exception (
  SomeAsyncException (..),
  SomeException,
  displayException,
  evaluate,
  fromException,
  throwIO,
  try,
 )
import Data.Binary.Put (putWord32host, runPut)
import Data.Bits (bit, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Word (Word16, Word32, Word8)
import GHC.ByteOrder (ByteOrder (..), targetByteOrder)
import Seki.Wire.Codec (
  decodeFrame,
  encodeFrame,
  frameHeaderSize,
  maxFramePayloadSize,
  maxFrameSize,
 )
import Seki.Wire.Types (
  FrameDecode (..),
  FrameError (..),
  ObjectId,
  Opcode (..),
  RawFrame (..),
  mkObjectId,
  objectIdValue,
 )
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
  oneof,
  property,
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
    "Wayland frame codec"
    [ testCase "encodes a golden header in host byte order" testGoldenHeader
    , testCase "returns the exact missing header byte count" testIncompleteHeader
    , testCase "returns the exact missing payload byte count" testIncompletePayload
    , testCase "decodes one frame and retains the next" testCoalescedFrames
    , testCase "rejects sender object ID zero" testZeroSender
    , testCase "rejects a frame smaller than its header" testFrameTooSmall
    , testCase "rejects an unaligned frame size" testUnalignedFrame
    , testCase "rejects an unaligned payload" testUnalignedPayload
    , testCase "accepts the largest aligned frame" testLargestFrame
    , testCase "rejects a frame beyond the 16-bit aligned maximum" testFrameTooLarge
    , QuickCheck.testProperty "encoded frames round trip" propRoundTrip
    , QuickCheck.testProperty "every incomplete split requests the exact byte count" propFragmentation
    , QuickCheck.testProperty "decodeFrame is total and satisfies postconditions on arbitrary ByteStrings" propArbitraryByteStrings
    , QuickCheck.testProperty "decodeFrame is total and satisfies postconditions on mutated frames" propMutatedFrames
    ]

testGoldenHeader :: IO ()
testGoldenHeader = do
  frame <- makeFrame 0x01020304 0x0506 (ByteString.pack [0xaa, 0xbb, 0xcc, 0xdd])
  assertEqual "encoded frame" (Right goldenFrame) (encodeFrame frame)
 where
  goldenFrame = ByteString.pack (goldenHeader <> [0xaa, 0xbb, 0xcc, 0xdd])
  goldenHeader = case targetByteOrder of
    BigEndian -> [0x01, 0x02, 0x03, 0x04, 0x00, 0x0c, 0x05, 0x06]
    LittleEndian -> [0x04, 0x03, 0x02, 0x01, 0x06, 0x05, 0x0c, 0x00]

testIncompleteHeader :: IO ()
testIncompleteHeader = do
  assertEqual "empty input" (Right (NeedMoreBytes frameHeaderSize)) (decodeFrame ByteString.empty)
  assertEqual "seven header bytes" (Right (NeedMoreBytes 1)) (decodeFrame (ByteString.replicate 7 0))

testIncompletePayload :: IO ()
testIncompletePayload =
  assertEqual
    "complete header and absent payload"
    (Right (NeedMoreBytes 4))
    (decodeFrame (header 1 12 2))

testCoalescedFrames :: IO ()
testCoalescedFrames = do
  first <- makeFrame 1 2 ByteString.empty
  second <- makeFrame 3 4 (ByteString.pack [1, 2, 3, 4])
  firstBytes <- expectEncoded first
  secondBytes <- expectEncoded second
  assertEqual
    "first frame and untouched second frame"
    (Right (DecodedFrame first secondBytes))
    (decodeFrame (firstBytes <> secondBytes))

testZeroSender :: IO ()
testZeroSender =
  assertEqual "zero sender" (Left SenderIdIsZero) (decodeFrame (header 0 8 0))

testFrameTooSmall :: IO ()
testFrameTooSmall =
  assertEqual "four-byte frame" (Left (FrameSizeTooSmall 4)) (decodeFrame (header 1 4 0))

testUnalignedFrame :: IO ()
testUnalignedFrame =
  assertEqual "ten-byte frame" (Left (FrameSizeNotAligned 10)) (decodeFrame (header 1 10 0))

testUnalignedPayload :: IO ()
testUnalignedPayload = do
  frame <- makeFrame 1 0 (ByteString.singleton 0)
  assertEqual "one-byte payload" (Left (PayloadSizeNotAligned 1)) (encodeFrame frame)

testLargestFrame :: IO ()
testLargestFrame = do
  frame <- makeFrame 1 maxBound (ByteString.replicate maxFramePayloadSize 0xff)
  encoded <- expectEncoded frame
  assertEqual "maximum frame length" maxFrameSize (ByteString.length encoded)
  assertEqual "maximum frame decode" (Right (DecodedFrame frame ByteString.empty)) (decodeFrame encoded)

testFrameTooLarge :: IO ()
testFrameTooLarge = do
  frame <- makeFrame 1 0 (ByteString.replicate (maxFramePayloadSize + 4) 0)
  assertEqual
    "frame beyond maximum"
    (Left (FrameSizeTooLarge (maxFrameSize + 4)))
    (encodeFrame frame)

propRoundTrip :: ValidFrame -> Property
propRoundTrip (ValidFrame frame) =
  case encodeFrame frame of
    Left err -> counterexample ("unexpected encode error: " <> show err) False
    Right bytes -> decodeFrame bytes === Right (DecodedFrame frame ByteString.empty)

propFragmentation :: ValidFrame -> Property
propFragmentation (ValidFrame frame) =
  case encodeFrame frame of
    Left err -> counterexample ("unexpected encode error: " <> show err) False
    Right bytes ->
      forAll (chooseInt (0, ByteString.length bytes - 1)) $ \splitPoint ->
        let expectedNeeded
              | splitPoint < frameHeaderSize = frameHeaderSize - splitPoint
              | otherwise = ByteString.length bytes - splitPoint
         in decodeFrame (ByteString.take splitPoint bytes) === Right (NeedMoreBytes expectedNeeded)

newtype ValidFrame = ValidFrame RawFrame
  deriving (Show)

instance Arbitrary ValidFrame where
  arbitrary = do
    senderId <- arbitraryObjectId
    opcode <- arbitrary
    wordCount <- chooseInt (0, 64)
    payload <- ByteString.pack <$> vectorOf (wordCount * 4) arbitrary
    pure (ValidFrame (RawFrame senderId (Opcode opcode) payload))

makeFrame :: Word32 -> Word16 -> ByteString.ByteString -> IO RawFrame
makeFrame sender opcode payload =
  case mkObjectId sender of
    Nothing -> fail "test attempted to construct object ID zero"
    Just senderId -> pure (RawFrame senderId (Opcode opcode) payload)

arbitraryObjectId :: Gen ObjectId
arbitraryObjectId = do
  value <- arbitrary `suchThat` (/= 0)
  maybe arbitraryObjectId pure (mkObjectId value)

expectEncoded :: RawFrame -> IO ByteString.ByteString
expectEncoded frame =
  case encodeFrame frame of
    Left err -> fail ("unexpected encode error: " <> show err)
    Right bytes -> pure bytes

header :: Word32 -> Word16 -> Word16 -> ByteString.ByteString
header sender size opcode =
  LazyByteString.toStrict . runPut $ do
    putWord32host sender
    putWord32host ((fromIntegral size * 65536) + fromIntegral opcode)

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

assertDecodeFrameInvariants :: ByteString -> IO Property
assertDecodeFrameInvariants input = do
  evaluated <- evaluateTotality (decodeFrame input)
  case evaluated of
    Left failure -> pure (counterexample failure False)
    Right decoded ->
      let inputLen = ByteString.length input
          label = "inputLen=" <> show inputLen <> ", decoded=" <> show decoded
       in case decoded of
            Right (NeedMoreBytes n) ->
              pure $
                counterexample label $
                  conjoin
                    [ counterexample "NeedMoreBytes count must be positive" (n > 0)
                    , counterexample "input + needed must reach at least frameHeaderSize" (inputLen + n >= frameHeaderSize)
                    , counterexample "input + needed must not exceed maxFrameSize" (inputLen + n <= maxFrameSize)
                    ]
            Right (DecodedFrame frame rest) -> do
              reencodedOutcome <- evaluateTotality (encodeFrame frame)
              case reencodedOutcome of
                Left failure -> pure (counterexample failure False)
                Right reencoded ->
                  let consumed = ByteString.take (inputLen - ByteString.length rest) input
                   in pure $
                        counterexample label $
                          conjoin
                            [ counterexample "decoded sender ID must be non-zero" (objectIdValue (rawFrameSender frame) /= 0)
                            , counterexample "remaining bytes must not exceed input" (ByteString.length rest <= inputLen)
                            , counterexample "consumed prefix <> rest must equal input" (consumed <> rest === input)
                            , counterexample "encodeFrame must reproduce exact consumed prefix" (reencoded === Right consumed)
                            ]
            Left _ ->
              pure $
                counterexample label $
                  counterexample "FrameError requires at least frameHeaderSize bytes" (inputLen >= frameHeaderSize)

propArbitraryByteStrings :: Property
propArbitraryByteStrings =
  forAll arbitraryWireBytes (ioProperty . assertDecodeFrameInvariants)

arbitraryWireBytes :: Gen ByteString
arbitraryWireBytes =
  frequency
    [ (3, chooseInt (0, 16) >>= fastRandomBytes)
    , (3, chooseInt (8, 256) >>= fastRandomBytes)
    , (2, chooseInt (257, 70000) >>= fastRandomBytes)
    , (2, chooseInt (maxFrameSize - 64, 70000) >>= fastRandomBytes)
    , (2, arbitraryBoundaryFrameBuffer)
    ]

arbitraryBoundaryFrameBuffer :: Gen ByteString
arbitraryBoundaryFrameBuffer = do
  senderWord <- frequency [(1, pure 0), (9, arbitrary `suchThat` (/= 0))]
  declaredSize <-
    oneof
      [ elements [0, 1, 4, 7, 8, 9, 10, 11, 12, 65528, 65532, 65533, 65534, 65535]
      , fromIntegral <$> chooseInt (maxFrameSize - 32, 65535)
      ]
  opcodeWord <- arbitrary
  totalLen <-
    oneof
      [ chooseInt (0, 16)
      , chooseInt (maxFrameSize - 32, 70000)
      ]
  let hdrBytes = header senderWord declaredSize opcodeWord
  if totalLen <= frameHeaderSize
    then pure (ByteString.take totalLen hdrBytes)
    else do
      body <- fastRandomBytes (totalLen - frameHeaderSize)
      pure (hdrBytes <> body)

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

data MutatedFrameCase
  = MutatedTruncated RawFrame ByteString Int
  | MutatedBitFlip ByteString
  | MutatedMultiBitFlip ByteString
  | MutatedZeroSender ByteString
  | MutatedSmallHeader Word16 ByteString
  | MutatedUnalignedSize Word16 ByteString
  | MutatedCoalesced RawFrame ByteString ByteString
  | MutatedCompound ByteString
  deriving (Show)

propMutatedFrames :: Property
propMutatedFrames =
  forAll genMutatedFrameCase $ \mutationCase -> ioProperty $ do
    let mutatedBytes = mutatedCaseBytes mutationCase
    baseProp <- assertDecodeFrameInvariants mutatedBytes
    let specificProp = checkSpecificMutation mutationCase
    pure (conjoin [baseProp, specificProp])

mutatedCaseBytes :: MutatedFrameCase -> ByteString
mutatedCaseBytes mutationCase = case mutationCase of
  MutatedTruncated _ bytes _ -> bytes
  MutatedBitFlip bytes -> bytes
  MutatedMultiBitFlip bytes -> bytes
  MutatedZeroSender bytes -> bytes
  MutatedSmallHeader _ bytes -> bytes
  MutatedUnalignedSize _ bytes -> bytes
  MutatedCoalesced _ bytes _ -> bytes
  MutatedCompound bytes -> bytes

checkSpecificMutation :: MutatedFrameCase -> Property
checkSpecificMutation mutationCase = case mutationCase of
  MutatedTruncated origFrame truncated splitPoint ->
    let fullFrameLen = frameHeaderSize + ByteString.length (rawFramePayload origFrame)
        expectedNeeded
          | splitPoint < frameHeaderSize = frameHeaderSize - splitPoint
          | otherwise = fullFrameLen - splitPoint
     in decodeFrame truncated === Right (NeedMoreBytes expectedNeeded)
  MutatedBitFlip _ -> property True
  MutatedMultiBitFlip _ -> property True
  MutatedZeroSender bytes
    | ByteString.length bytes < frameHeaderSize ->
        decodeFrame bytes === Right (NeedMoreBytes (frameHeaderSize - ByteString.length bytes))
    | otherwise ->
        decodeFrame bytes === Left SenderIdIsZero
  MutatedSmallHeader badSize bytes ->
    decodeFrame bytes === Left (FrameSizeTooSmall badSize)
  MutatedUnalignedSize badSize bytes ->
    decodeFrame bytes === Left (FrameSizeNotAligned badSize)
  MutatedCoalesced frame combined trailing ->
    decodeFrame combined === Right (DecodedFrame frame trailing)
  MutatedCompound _ -> property True

genMutatedFrameCase :: Gen MutatedFrameCase
genMutatedFrameCase = do
  (frame, encoded) <- genAdversarialEncodedFrame
  let senderWord = objectIdValue (rawFrameSender frame)
      opcodeWord = opcodeValue (rawFrameOpcode frame)
      body = ByteString.drop frameHeaderSize encoded
  frequency
    [
      ( 2
      , do
          splitPoint <- chooseInt (0, ByteString.length encoded - 1)
          pure (MutatedTruncated frame (ByteString.take splitPoint encoded) splitPoint)
      )
    ,
      ( 2
      , do
          idx <-
            frequency
              [ (7, chooseInt (0, frameHeaderSize - 1))
              , (3, chooseInt (0, ByteString.length encoded - 1))
              ]
          bitIdx <- chooseInt (0, 7)
          pure (MutatedBitFlip (flipBitAt idx bitIdx encoded))
      )
    ,
      ( 2
      , do
          flipCount <- chooseInt (2, 16)
          flips <- vectorOf flipCount ((,) <$> chooseInt (0, ByteString.length encoded - 1) <*> chooseInt (0, 7))
          let mutated = foldl' (\acc (idx, bitIdx) -> flipBitAt idx bitIdx acc) encoded flips
          pure (MutatedMultiBitFlip mutated)
      )
    ,
      ( 2
      , do
          zeroed <-
            oneof
              [ pure (header 0 (fromIntegral (ByteString.length encoded)) opcodeWord <> body)
              , do
                  anySize <- arbitrary
                  extra <- chooseInt (0, 32) >>= fastRandomBytes
                  pure (header 0 anySize opcodeWord <> extra)
              , do
                  shortLen <- chooseInt (0, frameHeaderSize - 1)
                  pure (ByteString.take shortLen (header 0 8 opcodeWord))
              ]
          pure (MutatedZeroSender zeroed)
      )
    ,
      ( 2
      , do
          badSize <- fromIntegral <$> chooseInt (0, frameHeaderSize - 1)
          extra <- oneof [pure body, chooseInt (0, 64) >>= fastRandomBytes]
          pure (MutatedSmallHeader badSize (header senderWord badSize opcodeWord <> extra))
      )
    ,
      ( 2
      , do
          badSize <-
            oneof
              [ elements [9, 10, 11]
              , fromIntegral <$> (chooseInt (frameHeaderSize + 1, 65535) `suchThat` (\n -> n `rem` 4 /= 0))
              ]
          extra <-
            oneof
              [ pure body
              , chooseInt (0, 64) >>= fastRandomBytes
              ]
          pure (MutatedUnalignedSize badSize (header senderWord badSize opcodeWord <> extra))
      )
    ,
      ( 2
      , do
          trailing <-
            oneof
              [ chooseInt (1, 256) >>= fastRandomBytes
              , snd <$> genAdversarialEncodedFrame
              , chooseInt (1, max 1 (70000 - ByteString.length encoded)) >>= fastRandomBytes
              ]
          pure (MutatedCoalesced frame (encoded <> trailing) trailing)
      )
    ,
      ( 2
      , do
          stepCount <- chooseInt (2, 4)
          steps <- vectorOf stepCount genRawByteStep
          pure (MutatedCompound (foldl' (\acc step -> step acc) encoded steps))
      )
    ]

genAdversarialEncodedFrame :: Gen (RawFrame, ByteString)
genAdversarialEncodedFrame = do
  senderId <- arbitraryObjectId
  opcode <- arbitrary
  wordCount <-
    frequency
      [ (4, chooseInt (0, 64))
      , (1, pure 0)
      , (1, chooseInt (16370, maxFramePayloadSize `quot` 4))
      ]
  payload <- fastRandomBytes (wordCount * 4)
  let frame = RawFrame senderId (Opcode opcode) payload
  case encodeFrame frame of
    Left _ -> genAdversarialEncodedFrame
    Right encoded -> pure (frame, encoded)

genRawByteStep :: Gen (ByteString -> ByteString)
genRawByteStep =
  oneof
    [ do
        rawPos <- chooseInt (0, 70000)
        bitIdx <- chooseInt (0, 7)
        pure $ \bytes ->
          if ByteString.null bytes
            then bytes
            else flipBitAt (rawPos `rem` ByteString.length bytes) bitIdx bytes
    , do
        cutRatio <- chooseInt (0, 100)
        pure $ \bytes -> ByteString.take ((ByteString.length bytes * cutRatio) `quot` 100) bytes
    , do
        trailing <- chooseInt (1, 64) >>= fastRandomBytes
        pure (<> trailing)
    , do
        opcodeWord <- arbitrary
        badHeader <-
          oneof
            [ pure (header 0 8 opcodeWord)
            , do
                small <- fromIntegral <$> chooseInt (0, 7)
                pure (header 1 small opcodeWord)
            , do
                unaligned <- elements [9, 10, 11, 13, 14, 15, 65533, 65534, 65535]
                pure (header 1 unaligned opcodeWord)
            ]
        pure $ \bytes -> badHeader <> ByteString.drop frameHeaderSize bytes
    ]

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
