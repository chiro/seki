{-# LANGUAGE OverloadedStrings #-}

module Seki.Internal.InputTest (tests) where

import Control.Exception (
  SomeAsyncException,
  SomeException,
  displayException,
  evaluate,
  fromException,
  throwIO,
  try,
 )
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Seki.Internal.Input
import System.Timeout (timeout)
import Test.QuickCheck (
  Gen,
  Property,
  arbitraryUnicodeChar,
  chooseEnum,
  chooseInt,
  counterexample,
  elements,
  forAllShrink,
  frequency,
  ioProperty,
  shrink,
  suchThat,
  vectorOf,
  (===),
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck qualified as QuickCheck

tests :: TestTree
tests =
  testGroup
    "Input rule model"
    [ testCase "patterns are anchored and case sensitive" $ do
        check "*Touch?ad*" "USB Touchpad 1" True
        check "Touchpad" "USB Touchpad" False
        check "Touchpad" "touchpad" False
        check "" "" True
        check "" "keyboard" False
        check "*" "" True
        check "?" "" False
        check "a**?b" "axyb" True
        check "a**?b" "ab" False
    , testCase "escapes match literal wildcard characters" $ do
        check "USB\\*\\?\\\\" "USB*?\\" True
        assertEqual "unknown escape" (Left (InvalidPatternEscape (Just 'x'))) (compileDevicePattern "\\x")
        assertEqual "trailing escape" (Left (InvalidPatternEscape Nothing)) (compileDevicePattern "device\\")
        assertEqual "pattern bound" (Left PatternTooLong) (compileDevicePattern (Text.replicate 257 "a"))
    , testCase "matching fields merge in order with last specified field winning" $ do
        allDevices <- patternOf "*"
        touchpads <- patternOf "*Touchpad*"
        let rules =
              [ InputRule allDevices Nothing [Tap False, NaturalScroll True, ScrollFactor 1]
              , InputRule touchpads (Just Pointer) [Tap True, ScrollFactor 2]
              , InputRule touchpads (Just Keyboard) [Tap False]
              ]
        assertEqual
          "merged fields"
          (Map.fromList [(TapKey, Tap True), (NaturalScrollKey, NaturalScroll True), (ScrollFactorKey, ScrollFactor 2)])
          (resolveInputRules rules "USB Touchpad" Pointer)
        assertEqual "no defaults" Map.empty (resolveInputRules [] "USB Touchpad" Pointer)
    , testCase "clearing a mapping and selecting layouts replaces the previous desired field" $ do
        devices <- patternOf "*"
        let rules = [InputRule devices Nothing [MapOutput (Just "DP-1"), ActiveLayout (LayoutByIndex 0)], InputRule devices Nothing [MapOutput Nothing, ActiveLayout (LayoutByName "Japanese")]]
        assertEqual
          "explicit clears survive"
          (Map.fromList [(MapOutputKey, MapOutput Nothing), (ActiveLayoutKey, ActiveLayout (LayoutByName "Japanese"))])
          (resolveInputRules rules "keyboard" Keyboard)
    , testCase "invalid settings are rejected before protocol use" $ do
        mapM_
          (\(setting, expected) -> assertEqual (show setting) (Left expected) (validateInputSetting setting))
          [ (RepeatInfo (-1) 200, NegativeRepeat)
          , (ScrollFactor (0 / 0), InvalidScrollFactor)
          , (ScrollFactor (1 / 0), InvalidScrollFactor)
          , (ScrollFactor 8388608, InvalidScrollFactor)
          , (MapRectangle (Just (InputRectangle 0 0 (-1) 2)), InvalidRectangle)
          , (MapRectangle (Just (InputRectangle 0 0 0 2)), InvalidRectangle)
          , (MapRectangle (Just (InputRectangle 0 0 2 0)), InvalidRectangle)
          , (MapRectangle (Just (InputRectangle (-100) 0 0 0)), InvalidRectangle)
          , (MapRectangle (Just (InputRectangle maxBound 0 1 1)), InvalidRectangle)
          , (MapRectangle (Just (InputRectangle 0 maxBound 1 1)), InvalidRectangle)
          , (MapOutput (Just ""), EmptyOutputName)
          , (CalibrationMatrix [1, 0], InvalidMatrix)
          , (CalibrationMatrix [1, 0, 0, 0, 1, 1 / 0], InvalidMatrix)
          , (AccelSpeed 1.01, InvalidAccelSpeed)
          , (Acceleration (AccelerationCurves [AccelCurve CurveMotion 0 [1, 2]]), InvalidCurve)
          , (Rotation 360, InvalidRotation)
          , (ActiveLayout (LayoutByIndex (-1)), InvalidLayout)
          , (ActiveLayout (LayoutByName (Text.replicate 1362 "界")), InvalidLayout)
          , (Keymap "", EmptyKeymapPath)
          ]
        mapM_
          (\setting -> assertEqual (show setting) (Right ()) (validateInputSetting setting))
          [ RepeatInfo 0 0
          , ScrollFactor 0
          , AccelSpeed (-1)
          , AccelSpeed 1
          , CalibrationMatrix [1, 0, 0, 0, 1, 0]
          , MapRectangle Nothing
          , MapRectangle (Just (InputRectangle (-100) 0 1 1))
          , MapRectangle (Just (InputRectangle (maxBound - 1) (maxBound - 1) 1 1))
          , Acceleration (AccelerationCurves [AccelCurve CurveMotion 1 [0, 1]])
          ]
    , QuickCheck.testProperty
        "compileDevicePattern evaluates totally, enforces bounds and escape rules, and round-trips"
        propAdversarialCompileDevicePattern
    , QuickCheck.testProperty
        "matchesDevicePattern agrees with NFA reference matcher on small-alphabet globs"
        propDifferentialSmallAlphabet
    , QuickCheck.testProperty
        "matchesDevicePattern agrees with NFA reference matcher on arbitrary Unicode globs"
        propDifferentialUnicode
    , testCase
        "pathological wildcard backtracking traps finish within bounded polynomial time"
        testPathologicalWildcardTiming
    ]
 where
  patternOf source = either (assertFailure . show) pure (compileDevicePattern source)
  check source name expected = do
    patternValue <- patternOf source
    assertEqual (show (source, name)) expected (matchesDevicePattern patternValue name)

forceViaShow :: (Show a) => a -> ()
forceViaShow x = foldl' (\acc c -> acc `seq` c `seq` ()) () (show x)

evaluateNormalForm :: (Show a) => a -> IO (Either String a)
evaluateNormalForm = evaluateNormalFormWithin 500000

evaluateNormalFormWithin :: (Show a) => Int -> a -> IO (Either String a)
evaluateNormalFormWithin micros x = do
  outcome <-
    timeout micros $ do
      evaluated <- try @SomeException (evaluate (forceViaShow x))
      case evaluated of
        Left err
          | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
          | otherwise -> pure (Left err)
        Right () -> pure (Right x)
  case outcome of
    Nothing -> pure (Left ("evaluation timed out after " <> show micros <> " us"))
    Just (Left err) -> pure (Left ("evaluation threw exception: " <> displayException err))
    Just (Right value) -> pure (Right value)

propAdversarialCompileDevicePattern :: Property
propAdversarialCompileDevicePattern =
  forAllShrink genAdversarialPattern shrinkText $ \src -> ioProperty $ do
    evaluated <- evaluateNormalForm (compileDevicePattern src)
    case evaluated of
      Left failure ->
        pure (counterexample ("compileDevicePattern failed totality: " <> failure) False)
      Right compiled -> do
        let len = Text.length src
            tooLong = len > 256
            isPatternTooLong = compiled == Left PatternTooLong
        if tooLong /= isPatternTooLong
          then
            pure
              ( counterexample
                  ("length/PatternTooLong mismatch for length " <> show len <> ": " <> show compiled)
                  False
              )
          else case compiled of
            Left PatternTooLong -> pure (counterexample "verified PatternTooLong" True)
            Left err ->
              pure
                ( counterexample
                    ("escape error mismatch for " <> show src)
                    (Just err === fmap InvalidPatternEscape (independentEscapeError src))
                )
            Right pat ->
              case independentEscapeError src of
                Just badEscape ->
                  pure
                    ( counterexample
                        ("unexpected compilation success despite bad escape " <> show badEscape)
                        False
                    )
                Nothing -> do
                  roundTripOutcome <-
                    evaluateNormalForm
                      ( let rendered = devicePatternText pat
                         in (rendered, compileDevicePattern rendered)
                      )
                  case roundTripOutcome of
                    Left failure ->
                      pure (counterexample ("round-trip failed totality: " <> failure) False)
                    Right (rendered, recompiled) ->
                      pure
                        ( counterexample
                            ("round-trip mismatch: rendered=" <> show rendered <> ", recompiled=" <> show recompiled)
                            (recompiled == Right pat && Text.length rendered <= 256)
                        )

propDifferentialSmallAlphabet :: Property
propDifferentialSmallAlphabet =
  forAllShrink genSmallPair shrinkValidPair verifyAgainstReference

propDifferentialUnicode :: Property
propDifferentialUnicode =
  forAllShrink genUnicodePair shrinkValidPair verifyAgainstReference

verifyAgainstReference :: (Text, Text) -> Property
verifyAgainstReference (rawPattern, name) =
  case compileDevicePattern rawPattern of
    Left err ->
      counterexample
        ("valid pattern generator produced rejected pattern: " <> show (rawPattern, err))
        False
    Right pat ->
      counterexample
        ("rawPattern=" <> show rawPattern <> ", name=" <> show name)
        (matchesDevicePattern pat name === referenceMatches rawPattern name)

testPathologicalWildcardTiming :: IO ()
testPathologicalWildcardTiming = do
  let allAs = Text.replicate 4096 "a"
      allAsThenB = allAs <> "b"
      exact4096EndingB = Text.replicate 4095 "a" <> "b"
      repeatedAStarB = Text.replicate 127 "a*" <> "b"
      leadingStarAStarB = "*" <> Text.replicate 126 "a*" <> "b"
      alternatingStarAnyB = Text.replicate 85 "*?" <> "b"
      maxStars = Text.replicate 256 "*"
      traps :: [(String, Text, Text, Bool)]
      traps =
        [ ("127x(a*)b vs 4096x(a)", repeatedAStarB, allAs, False)
        , ("127x(a*)b vs 4096x(a)b", repeatedAStarB, allAsThenB, True)
        , ("*126x(a*)b vs 4096x(a)", leadingStarAStarB, allAs, False)
        , ("85x(*?)b vs 4096x(a)", alternatingStarAnyB, allAs, False)
        , ("85x(*?)b vs 4095x(a)b", alternatingStarAnyB, exact4096EndingB, True)
        , ("256x(*) vs 4096x(a)", maxStars, allAs, True)
        ]
      batch =
        [ fmap (`matchesDevicePattern` deviceName) (compileDevicePattern rawPattern)
        | (_, rawPattern, deviceName, _) <- traps
        ]
  assertEqual "127x(a*)b length" 255 (Text.length repeatedAStarB)
  assertEqual "*126x(a*)b length" 254 (Text.length leadingStarAStarB)
  assertEqual "85x(*?)b length" 171 (Text.length alternatingStarAnyB)
  assertEqual "256x(*) length" 256 (Text.length maxStars)
  -- Evaluating all six 256x4096 traps through matchesDevicePattern's lazy
  -- foldr/scanr suffix DP allocates ~969 MB (~1.0s on -N12, ~2.1s on -N1);
  -- a 5s bound rejects exponential ReDoS while avoiding GC-induced CI flakes.
  outcome <- evaluateNormalFormWithin 5000000 batch
  case outcome of
    Left failure -> assertFailure ("pathological wildcard batch failed: " <> failure)
    Right actuals ->
      assertEqual
        "pathological wildcard batch results"
        [(label, Right expected) | (label, _, _, expected) <- traps]
        (zip [label | (label, _, _, _) <- traps] actuals)

data EscapeScan
  = ScanReady
  | ScanEscaping
  | ScanFailed (Maybe Char)

independentEscapeError :: Text -> Maybe (Maybe Char)
independentEscapeError src =
  case Text.foldl' step ScanReady src of
    ScanReady -> Nothing
    ScanEscaping -> Just Nothing
    ScanFailed bad -> Just bad
 where
  step (ScanFailed bad) _ = ScanFailed bad
  step ScanReady '\\' = ScanEscaping
  step ScanReady _ = ScanReady
  step ScanEscaping c
    | isEscapable c = ScanReady
    | otherwise = ScanFailed (Just c)

data NfaTransition
  = NfaLiteral Char
  | NfaAnyChar
  | NfaStar

referenceMatches :: Text -> Text -> Bool
referenceMatches rawPattern name =
  case buildNfa rawPattern of
    Nothing -> False
    Just (acceptState, transitions) ->
      let startStates = epsilonClosure transitions (Set.singleton 0)
          finalStates = Text.foldl' (stepNfa transitions) startStates name
       in Set.member acceptState finalStates

buildNfa :: Text -> Maybe (Int, Map.Map Int NfaTransition)
buildNfa raw
  | Text.length raw > 256 = Nothing
  | otherwise = go 0 Map.empty raw
 where
  go !state !acc remaining = case Text.uncons remaining of
    Nothing -> Just (state, acc)
    Just ('\\', afterSlash) -> case Text.uncons afterSlash of
      Just (escaped, rest)
        | isEscapable escaped ->
            go (state + 1) (Map.insert state (NfaLiteral escaped) acc) rest
      _ -> Nothing
    Just ('*', rest) ->
      go (state + 1) (Map.insert state NfaStar acc) rest
    Just ('?', rest) ->
      go (state + 1) (Map.insert state NfaAnyChar acc) rest
    Just (ch, rest) ->
      go (state + 1) (Map.insert state (NfaLiteral ch) acc) rest

epsilonClosure :: Map.Map Int NfaTransition -> Set.Set Int -> Set.Set Int
epsilonClosure transitions initial = go initial (Set.toList initial)
 where
  go !visited [] = visited
  go !visited (state : rest) =
    case Map.lookup state transitions of
      Just NfaStar ->
        let nextState = state + 1
         in if Set.member nextState visited
              then go visited rest
              else go (Set.insert nextState visited) (nextState : rest)
      _ -> go visited rest

stepNfa :: Map.Map Int NfaTransition -> Set.Set Int -> Char -> Set.Set Int
stepNfa transitions active ch =
  epsilonClosure
    transitions
    (Set.fromList (concatMap advance (Set.toList active)))
 where
  advance state = case Map.lookup state transitions of
    Just (NfaLiteral expected) | ch == expected -> [state + 1]
    Just NfaAnyChar -> [state + 1]
    Just NfaStar -> [state]
    _ -> []

isEscapable :: Char -> Bool
isEscapable c = c == '*' || c == '?' || c == '\\'

genAdversarialPattern :: Gen Text
genAdversarialPattern = do
  targetLen <-
    frequency
      [ (1, pure 0)
      , (1, pure 1)
      , (2, pure 255)
      , (3, pure 256)
      , (3, pure 257)
      , (1, pure 512)
      , (10, chooseInt (0, 256))
      , (6, chooseInt (257, 512))
      ]
  frequency
    [ (4, Text.pack <$> vectorOf targetLen genAdversarialChar)
    , (4, buildValidPattern targetLen genAdversarialNonBackslashChar genEscapableChar)
    , (3, genInvalidEscapePattern targetLen)
    ]

genInvalidEscapePattern :: Int -> Gen Text
genInvalidEscapePattern targetLen
  | targetLen <= 0 = pure ""
  | targetLen == 1 = pure "\\"
  | otherwise =
      frequency
        [ (1, (<> "\\") <$> buildValidPattern (targetLen - 1) genAdversarialNonBackslashChar genEscapableChar)
        ,
          ( 2
          , do
              prefixLen <- chooseInt (0, targetLen - 2)
              prefix <- buildValidPattern prefixLen genAdversarialNonBackslashChar genEscapableChar
              badChar <- genAdversarialChar `suchThat` (not . isEscapable)
              suffix <- Text.pack <$> vectorOf (targetLen - prefixLen - 2) genAdversarialChar
              pure (prefix <> Text.pack ['\\', badChar] <> suffix)
          )
        ]

genAdversarialChar :: Gen Char
genAdversarialChar =
  frequency
    [ (4, elements ['\\', '*', '?', '\NUL'])
    , (2, chooseEnum ('\x00', '\x1f'))
    , (1, pure '\DEL')
    , (4, chooseEnum (' ', '~'))
    , (4, arbitraryUnicodeChar)
    ]

genAdversarialNonBackslashChar :: Gen Char
genAdversarialNonBackslashChar =
  frequency
    [ (4, elements ['*', '?', '\NUL'])
    , (2, chooseEnum ('\x00', '\x1f'))
    , (1, pure '\DEL')
    , (4, chooseEnum (' ', '~') `suchThat` (/= '\\'))
    , (4, arbitraryUnicodeChar `suchThat` (/= '\\'))
    ]

genEscapableChar :: Gen Char
genEscapableChar = elements ['*', '?', '\\']

smallAlphabet :: [Char]
smallAlphabet = ['a', 'b', 'c', '*', '?', '\\']

genSmallPair :: Gen (Text, Text)
genSmallPair = do
  patLen <- chooseInt (0, 40)
  rawPattern <- buildValidPattern patLen (elements ['a', 'b', 'c', '*', '?']) genEscapableChar
  name <-
    frequency
      [ (1, do nameLen <- chooseInt (0, 60); Text.pack <$> vectorOf nameLen (elements smallAlphabet))
      , (1, genDerivedDeviceName 60 (elements smallAlphabet) rawPattern)
      ]
  pure (rawPattern, name)

genUnicodePair :: Gen (Text, Text)
genUnicodePair = do
  patLen <-
    frequency
      [ (1, pure 0)
      , (1, pure 1)
      , (1, pure 255)
      , (2, pure 256)
      , (15, chooseInt (0, 256))
      ]
  rawPattern <- buildValidPattern patLen genAdversarialNonBackslashChar genEscapableChar
  name <-
    frequency
      [ (1, do nameLen <- chooseInt (0, 256); Text.pack <$> vectorOf nameLen genAdversarialChar)
      , (1, genDerivedDeviceName 256 genAdversarialChar rawPattern)
      ]
  pure (rawPattern, name)

buildValidPattern :: Int -> Gen Char -> Gen Char -> Gen Text
buildValidPattern targetLen genSingleChar genEscapedChar =
  Text.pack <$> go targetLen
 where
  go remaining
    | remaining <= 0 = pure []
    | remaining == 1 = (: []) <$> genSingleChar
    | otherwise =
        frequency
          [ (4, (:) <$> genSingleChar <*> go (remaining - 1))
          , (1, (\escaped rest -> '\\' : escaped : rest) <$> genEscapedChar <*> go (remaining - 2))
          ]

data PatternPiece
  = PieceChar Char
  | PieceAny
  | PieceStar

parsePieces :: Text -> [PatternPiece]
parsePieces raw = case Text.uncons raw of
  Nothing -> []
  Just ('\\', rest) -> case Text.uncons rest of
    Just (escaped, rest') -> PieceChar escaped : parsePieces rest'
    Nothing -> []
  Just ('*', rest) -> PieceStar : parsePieces rest
  Just ('?', rest) -> PieceAny : parsePieces rest
  Just (ch, rest) -> PieceChar ch : parsePieces rest

genDerivedDeviceName :: Int -> Gen Char -> Text -> Gen Text
genDerivedDeviceName maxLen genChar rawPattern = do
  let pieces = parsePieces rawPattern
      fixedCount = length [() | piece <- pieces, not (isStar piece)]
      initialSlack = max 0 (maxLen - fixedCount)
  baseChars <- expandPieces initialSlack pieces
  let clamped = take maxLen baseChars
  shouldPerturb <- elements [False, True]
  if shouldPerturb
    then Text.pack <$> perturbChars maxLen genChar clamped
    else pure (Text.pack clamped)
 where
  isStar PieceStar = True
  isStar (PieceChar _) = False
  isStar PieceAny = False

  expandPieces _ [] = pure []
  expandPieces !slack (piece : rest) = case piece of
    PieceChar ch -> (ch :) <$> expandPieces slack rest
    PieceAny -> (:) <$> genChar <*> expandPieces slack rest
    PieceStar -> do
      fillCount <- chooseInt (0, min 5 slack)
      fill <- vectorOf fillCount genChar
      (fill <>) <$> expandPieces (slack - fillCount) rest

perturbChars :: Int -> Gen Char -> [Char] -> Gen [Char]
perturbChars maxLen genChar chars =
  case chars of
    []
      | maxLen > 0 -> (: []) <$> genChar
      | otherwise -> pure []
    _ -> do
      let len = length chars
      mode <-
        if len < maxLen
          then elements [0 :: Int, 1, 2]
          else elements [0 :: Int, 1]
      case mode of
        0 -> do
          idx <- chooseInt (0, len - 1)
          replacement <- genChar
          pure (take idx chars <> [replacement] <> drop (idx + 1) chars)
        1 -> do
          idx <- chooseInt (0, len - 1)
          pure (take idx chars <> drop (idx + 1) chars)
        _ -> do
          idx <- chooseInt (0, len)
          inserted <- genChar
          pure (take idx chars <> [inserted] <> drop idx chars)

shrinkText :: Text -> [Text]
shrinkText txt = map Text.pack (shrink (Text.unpack txt))

shrinkValidPair :: (Text, Text) -> [(Text, Text)]
shrinkValidPair (rawPattern, deviceName) =
  [ (rawPattern', deviceName)
  | rawPattern' <- shrinkText rawPattern
  , Text.length rawPattern' <= Text.length rawPattern
  , isNothing (independentEscapeError rawPattern')
  ]
    <> [(rawPattern, deviceName') | deviceName' <- shrinkText deviceName]
