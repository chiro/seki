{-# LANGUAGE LambdaCase #-}

module Seki.Internal.Core.RestoreTest (tests) where

import Control.Exception (SomeAsyncException, SomeException, displayException, evaluate, fromException, tryJust)
import Data.List (nub, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Ratio ((%))
import Data.Set qualified as Set
import Data.Text qualified as Text
import Seki.Internal.Core.Event (CoreEvent (..), drainCore)
import Seki.Internal.Core.Geometry (OutputRect (..), Point (..), mkRect, mkSize)
import Seki.Internal.Core.Layout (CLR (..), ChangeLayout (..), Choose (..), IncMasterN (..), LayoutClass (..), Mirror (..), ModifiedLayout, Resize (..), SomeMessage (..), Tolerant, tolerant)
import Seki.Internal.Core.ManageHook (ManageHook, doShift, idHook, noWindowProps)
import Seki.Internal.Core.Restore
import Seki.Internal.Core.Restore.Legacy qualified as Legacy
import Seki.Internal.Core.Scratchpad.Types (ScratchpadState (..))
import Seki.Internal.Core.StackSet (FloatGeom (..), OutputId (..), Screen (..), Stack (..), StackSet (..), WindowId (..), Workspace (..), integrate')
import Seki.Internal.Core.StackSetGen (DefaultLayout, EventHistory (..), EventStep (..), coreFloating, coreInvariant, historyStart, sortedWorkspaces)
import Seki.Internal.Core.State (CoreState (..), HeadlessWorkspaces (..), Workspaces (..), newCoreState)
import Seki.Internal.Layout.Full (Full (..))
import Seki.Internal.Layout.Tall (Tall (..))
import System.Timeout (timeout)
import Test.QuickCheck (Args (chatty), Gen, Positive (..), Property, arbitrary, checkCoverage, chooseInt, conjoin, counterexample, cover, elements, forAll, frequency, ioProperty, isSuccess, listOf, once, oneof, property, quickCheckWithResult, scale, stdArgs, sublistOf, vectorOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)
import Text.Read (readMaybe)

tests :: TestTree
tests =
  testGroup
    "Core restore"
    [ testProperty "a layout reached by messages reads back from its show" $
        forAll (messaged defaultLayout) $
          \l -> read (show l) === l
    , testProperty "a tolerant layout reached by messages reads back from its show" $
        forAll (messaged (tolerant defaultLayout)) $
          \l -> read (show l) === (l :: ModifiedLayout Tolerant DefaultLayout)
    , testProperty "any Tall layout including negative ratios reads back from its show" $
        forAll arbitraryTall $
          \t -> read (show t) === t
    , testProperty "a saved state decodes from its encoding" $ forAll restoreStates $ \s -> decodeRestoreState (encodeRestoreState s) === Right s
    , testProperty "a saved generated core decodes from its encoding" $ \h ->
        let st = finalCore h
         in forAll (inventoryOf st) $ \inv -> let s = saveCore inv st in decodeRestoreState (encodeRestoreState s) === Right s
    , testCase "an encoding starts with the version header" $
        takeWhile (/= '\n') (encodeRestoreState emptyState) @?= "seki-restore 2"
    , testCase "an unknown version is refused by name" $
        decodeInt ("seki-restore 99\n" <> dropWhile (/= 'R') (encodeRestoreState emptyState)) @?= Left (RestoreUnknownVersion "99")
    , testCase "a file without the header is unreadable" $
        decodeInt (show emptyState) @?= Left RestoreUnreadable
    , testCase "a known version with an unreadable body is unreadable" $
        decodeInt "seki-restore 1\nnot a state" @?= Left RestoreUnreadable
    , testCase "a populated v1 file migrates every field" testPopulatedV1
    , testProperty "survivors keep their place, gone windows are dropped, and new windows place normally" (checkCoverage propKeepsSurvivors)
    , testProperty "any saved state restores over any inventory to a valid core" $
        forAll restoreStates $ \saved -> forAll liveInventories $ \inv ->
          let (st, notes) = restoreCore inv saved (freshCore [1, 2, 3]){coreScratchpadDefinitions = Map.singleton "term" ("foot", ClientSized)}
              invalid = [k | FloatBoxInvalid k <- notes]
           in conjoin
                [ restoredInvariant [1, 2, 3] st
                , counterexample "each invalid box is reported once" (invalid === nub invalid)
                , counterexample "an invalid box belongs to a live window" (all (`Map.member` liveWindows inv) invalid)
                ]
    , testCase "a workspace whose output is unknown stays hidden" testUnknownOutput
    , testCase "a headless save shows the remembered workspace on the first output" testHeadless
    , testCase "a dropped shown tag gives its output to the first configured workspace" testDroppedShownTag
    , testCase "each output that loses its tag shows the next configured workspace not already shown" testDroppedShownTags
    , testCase "a dropped remembered tag leaves the first configured workspace for the first output" testDroppedRememberedTag
    , testCase "a dropped tag's windows go through the manage hook" testDroppedTag
    , testCase "a layout that does not read falls back to the configured layout" testLayoutFallback
    , testCase "zero-denominator Tall ratios fail Read cleanly and fall back without throwing" testZeroDenominatorTallFallback
    , testCase "deeply nested or mismatched unquoted delimiters are rejected quickly" testDeepNestedDelimiters
    , testCase "quoted delimiters, backslashes, and escapes round-trip cleanly" testQuotedDelimitersRoundTrip
    , testProperty "decodeRestoreState is total and bounded on arbitrary and mutated v1/v2 inputs" propAdversarialDecodeRestoreState
    , testProperty "restoreCore is total and keeps invariants under adversarial savedLayout strings" propAdversarialSavedLayouts
    , testCase "without identifiers every window is new and goes through the manage hook" testNoIdentifiers
    , testCase "an invalid float box lets the client pick its size" testInvalidFloatBox
    ]
 where
  emptyState = RestoreState [] [] Set.empty Set.empty [] :: RestoreState Int
  decodeInt = decodeRestoreState :: String -> Either RestoreError (RestoreState Int)

finalCore :: EventHistory -> CoreState Int DefaultLayout
finalCore h = fst (drainCore idHook [e | EventStep _ e <- historySteps h] (historyStart h))

freshCore :: [Int] -> CoreState Int DefaultLayout
freshCore = either (error . show) id . newCoreState defaultLayout

keyOf :: WindowId -> WindowKey
keyOf (WindowId w) = WindowKey (Text.pack ("id-" ++ show w))

-- | Names for the generated outputs, and identifiers for some managed windows, as a version 4 river gives.
inventoryOf :: CoreState Int l -> Gen LiveInventory
inventoryOf st = do
  named <- sublistOf (managed st)
  pure (LiveInventory (Map.fromList [(keyOf w, w) | w <- named]) (Map.fromList [(OutputKey (100 + n), OutputId n) | n <- [1 .. 4]]))

managed :: CoreState i l -> [WindowId]
managed st = concatMap (integrate' . stack) (allWorkspaces (coreWorkspaces st))

allWorkspaces :: Workspaces i l -> [Workspace i l]
allWorkspaces (HeadlessState (HeadlessWorkspaces c hs _)) = c : hs
allWorkspaces (AttachedState ss _) = map workspace (current ss : visible ss) ++ hidden ss

{- | Save a generated core keyed by identifier, then restore it where a random
subset of its windows survive under new object ids, with new windows and
renumbered outputs, as the next process sees them.
-}
propKeepsSurvivors :: EventHistory -> Property
propKeepsSurvivors h = forAll ((,) <$> sublistOf (managed st) <*> chooseInt (0, 3)) $ \(survivors, newCount) ->
  let newIds = [WindowId (2000 + fromIntegral i) | i <- [1 .. newCount :: Int]]
      inv =
        LiveInventory
          (Map.fromList ([(keyOf w, renumber w) | w <- survivors] ++ [(WindowKey (Text.pack ("new-" ++ show w)), w) | w <- newIds]))
          (Map.fromList [(OutputKey (100 + n), OutputId (500 + n)) | n <- [1 .. 4]])
      survivorKeys = Set.fromList (map keyOf survivors)
      (restored, _) = restoreCore inv saved (historyStart h)
      again = saveCore inv restored
      shownOutputs = case coreWorkspaces restored of
        AttachedState ss _ -> map output (current ss : visible ss)
        HeadlessState _ -> []
      outputEvents = [OutputCreated o | o <- Map.elems (liveOutputs inv)]
      newOutputEvents = [OutputCreated o | o <- Map.elems (liveOutputs inv), o `notElem` shownOutputs]
      windowEvents ws = [WindowCreated w noWindowProps | w <- ws]
      (drained, _) = drainCore hook (outputEvents ++ windowEvents (Map.elems (liveWindows inv))) restored
      (onlyNew, _) = drainCore hook (newOutputEvents ++ windowEvents newIds) restored
      keep k = if k `Set.member` survivorKeys then Just k else Nothing
   in cover 5 (any ((`Set.member` survivorKeys) . fst) (savedFloats saved)) "a surviving float"
        . cover 2 (any (`Set.member` survivorKeys) (savedFullscreen saved)) "a surviving fullscreen window"
        . cover 10 (length survivors < length (managed st)) "a gone window"
        $ conjoin
          [ counterexample "restored core" (restoredInvariant (historyTags h) restored)
          , counterexample "drained core" (restoredInvariant (historyTags h) drained)
          , counterexample "no old object id leaks" (all (`elem` map renumber survivors) (managed restored))
          , counterexample "survivors keep tag, order, and focus; gone windows are dropped" $
              Map.fromList [(savedTag w, savedStack w) | w <- savedWorkspaces again]
                === Map.fromList [(savedTag w, savedStack w >>= keepKeys keep) | w <- savedWorkspaces saved]
          , counterexample "workspaces keep their outputs, order, and layouts" $
              map shape (savedWorkspaces again) === map shape (savedWorkspaces saved)
          , counterexample "survivors keep their float boxes" $
              Map.fromList (savedFloats again) === Map.fromList [f | f@(k, _) <- savedFloats saved, k `Set.member` survivorKeys]
          , counterexample "survivors stay fullscreen" $
              savedFullscreen again === Set.intersection survivorKeys (savedFullscreen saved)
          , savedSpawnedOnce again === savedSpawnedOnce saved
          , counterexample "replayed creation leaves survivors and shown outputs alone and places new windows by the hook" (drained === onlyNew)
          ]
 where
  st = finalCore h
  saved = saveCore (LiveInventory (Map.fromList [(keyOf w, w) | w <- managed st]) (Map.fromList [(OutputKey (100 + n), OutputId n) | n <- [1 .. 4]])) st
  renumber (WindowId w) = WindowId (1000 + w)
  shape w = (savedTag w, savedOutput w, savedLayout w)
  hook = doShift (last (historyTags h))

-- | xmonad's delete rule written out: focus stays, else the next below, else the nearest above.
keepKeys :: (a -> Maybe b) -> Stack a -> Maybe (Stack b)
keepKeys f (Stack x u d) = case (f x, mapMaybe f u, mapMaybe f d) of
  (Just x', u', d') -> Just (Stack x' u' d')
  (Nothing, u', y : d') -> Just (Stack y u' d')
  (Nothing, y : u', []) -> Just (Stack y u' [])
  (Nothing, [], []) -> Nothing

-- | The core invariants restore must keep, beyond the StackSet's own.
restoredInvariant :: [Int] -> CoreState Int l -> Property
restoredInvariant configured st =
  conjoin
    [ coreInvariant configured ws
    , counterexample "floats are managed windows" (all (`elem` managed st) (Map.keys floats))
    , counterexample "the raise order holds each float once" (sort (coreRaiseOrder st) === Map.keys floats)
    , counterexample "fullscreen windows focus their workspace" (all (`elem` focuses) (Set.toList (coreFullscreen st)))
    , counterexample "no pointer op survives" (isNothing (corePointerOp st))
    , counterexample "a hidden pad is not managed and a shown one is" (all placedPad (Map.elems (coreScratchpads st)))
    ]
 where
  ws = coreWorkspaces st
  floats = coreFloating ws
  focuses = [focus s | Just s <- map stack (sortedWorkspaces ws)]
  placedPad = \case
    HiddenPad w _ -> w `notElem` managed st
    ShownPad w _ -> w `elem` managed st
    LaunchPending _ -> False

-- | Any inventory, including two keys on one window and two names on one output.
liveInventories :: Gen LiveInventory
liveInventories =
  LiveInventory
    <$> (Map.fromList <$> scale (min 8) (listOf ((,) <$> key <*> (WindowId . fromIntegral <$> chooseInt (1, 4)))))
    <*> (Map.fromList <$> scale (min 8) (listOf ((,) <$> (OutputKey . fromIntegral <$> chooseInt (0, 3)) <*> (OutputId . fromIntegral <$> chooseInt (1, 3)))))

-- | Any saved state, including keys and tags no live session would produce.
restoreStates :: Gen (RestoreState Int)
restoreStates =
  RestoreState
    <$> scale (min 6) (listOf workspace)
    <*> scale (min 8) (listOf ((,) <$> key <*> saved))
    <*> (Set.fromList <$> scale (min 8) (listOf key))
    <*> (Set.fromList <$> scale (min 8) (listOf command))
    <*> scale (min 4) (listOf pad)
 where
  pad = SavedScratchpad <$> elements ["term", "removed"] <*> key <*> arbitrary <*> saved <*> oneof [pure Nothing, Just <$> key]
  workspace =
    SavedWorkspace
      <$> chooseInt (0, 4)
      <*> oneof [pure Nothing, Just . OutputKey . fromIntegral <$> chooseInt (0, 3)]
      <*> elements ["Full", show defaultLayout, "garbage"]
      <*> oneof [pure Nothing, Just <$> stack]
  stack = Stack <$> key <*> scale (min 6) (listOf key) <*> scale (min 6) (listOf key)
  saved = oneof [pure SavedClientSized, SavedFloatAt <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary]
  command = elements ["foot", "waybar -c \"x y\"", "printf '%s\\n' \12354"]

key :: Gen WindowKey
key = WindowKey . Text.pack <$> elements ["c68415ce", "9b107380", "", "with space", "\"quoted\"", "\12354"]

defaultLayout :: DefaultLayout
defaultLayout = Choose CL tall (Choose CL (Mirror tall) Full)
 where
  tall = Tall 1 (3 / 100) (1 / 2)

messaged :: (LayoutClass l) => l -> Gen l
messaged l0 = foldl' (\l m -> fromMaybe l (pureMessage l m)) l0 <$> listOf message
 where
  message =
    oneof
      [ elements [SomeMessage NextLayout, SomeMessage FirstLayout, SomeMessage Shrink, SomeMessage Expand]
      , SomeMessage . IncMasterN <$> chooseInt (-2, 2)
      ]

workspaceAt :: Int -> Maybe OutputKey -> [String] -> SavedWorkspace Int
workspaceAt t o ks = SavedWorkspace t o (show defaultLayout) (case map (WindowKey . Text.pack) ks of [] -> Nothing; k : rest -> Just (Stack k [] rest))

savedOf :: [SavedWorkspace Int] -> RestoreState Int
savedOf ws = RestoreState ws [] Set.empty Set.empty []

windowsOf :: [(String, Int)] -> Map.Map WindowKey WindowId
windowsOf ws = Map.fromList [(WindowKey (Text.pack k), WindowId (fromIntegral w)) | (k, w) <- ws]

stacks :: CoreState Int l -> [(Int, [WindowId])]
stacks st = [(tag w, integrate' (stack w)) | w <- allWorkspaces (coreWorkspaces st)]

-- | Each screen's tag and output, the current screen first.
shownTags :: CoreState Int l -> [(Int, OutputId)]
shownTags st = case coreWorkspaces st of
  AttachedState ss _ -> [(tag (workspace s), output s) | s <- current ss : visible ss]
  HeadlessState _ -> []

testUnknownOutput :: Assertion
testUnknownOutput = do
  let saved = savedOf [workspaceAt 1 (Just (OutputKey 1)) ["a"], workspaceAt 2 (Just (OutputKey 2)) ["b"], workspaceAt 3 Nothing []]
      inv = LiveInventory (windowsOf [("a", 5), ("b", 6)]) (Map.singleton (OutputKey 1) (OutputId 10))
      (st, notes) = restoreCore inv saved (freshCore [1, 2, 3])
  notes @?= [OutputUnknown (OutputKey 2)]
  case coreWorkspaces st of
    AttachedState ss [] -> do
      (tag (workspace (current ss)), output (current ss)) @?= (1, OutputId 10)
      map (tag . workspace) (visible ss) @?= []
      [(tag w, integrate' (stack w)) | w <- hidden ss] @?= [(2, [WindowId 6]), (3, [])]
    other -> assertFailure ("expected workspace 1 shown alone, got " <> show other)

testHeadless :: Assertion
testHeadless = do
  let saved = savedOf [workspaceAt 2 Nothing ["a"], workspaceAt 1 Nothing [], workspaceAt 3 Nothing []]
      inv = LiveInventory (windowsOf [("a", 5)]) (Map.singleton (OutputKey 1) (OutputId 10))
      (st, notes) = restoreCore inv saved (freshCore [1, 2, 3])
      (shown, _) = drainCore idHook [OutputCreated (OutputId 10), WindowCreated (WindowId 5) noWindowProps] st
  notes @?= []
  case coreWorkspaces shown of
    AttachedState ss [] -> (tag (workspace (current ss)), integrate' (stack (workspace (current ss))), output (current ss)) @?= (2, [WindowId 5], OutputId 10)
    other -> assertFailure ("expected workspace 2 shown, got " <> show other)

-- | The handover from @seki-default@ to a configuration that shares only later tags with it.
testDroppedShownTag :: Assertion
testDroppedShownTag = do
  let saved = savedOf [workspaceAt 1 (Just (OutputKey 1)) ["a"], workspaceAt 2 Nothing [], workspaceAt 4 Nothing ["b"], workspaceAt 5 Nothing []]
      inv = LiveInventory (windowsOf [("a", 5), ("b", 6)]) (Map.singleton (OutputKey 1) (OutputId 10))
      (st, notes) = restoreCore inv saved (freshCore [7, 8, 4, 5])
      (placed, _) = drainCore idHook [OutputCreated (OutputId 10), WindowCreated (WindowId 5) noWindowProps, WindowCreated (WindowId 6) noWindowProps] st
  notes @?= [TagDropped 1, TagDropped 2, TagAdded 7, TagAdded 8]
  shownTags placed @?= [(7, OutputId 10)]
  Map.fromList (stacks placed) @?= Map.fromList [(7, [WindowId 5]), (8, []), (4, [WindowId 6]), (5, [])]

testDroppedShownTags :: Assertion
testDroppedShownTags = do
  let saved = savedOf [workspaceAt 1 (Just (OutputKey 1)) [], workspaceAt 4 (Just (OutputKey 2)) [], workspaceAt 2 (Just (OutputKey 3)) [], workspaceAt 5 Nothing []]
      inv = LiveInventory Map.empty (Map.fromList [(OutputKey n, OutputId (10 * n)) | n <- [1, 2, 3]])
      (st, _) = restoreCore inv saved (freshCore [4, 7, 8, 5])
      (placed, _) = drainCore idHook [OutputCreated (OutputId o) | o <- [30, 20, 10]] st
  shownTags placed @?= [(7, OutputId 10), (4, OutputId 20), (8, OutputId 30)]

testDroppedRememberedTag :: Assertion
testDroppedRememberedTag = do
  let saved = savedOf [workspaceAt 1 Nothing [], workspaceAt 4 Nothing [], workspaceAt 5 Nothing []]
      inv = LiveInventory Map.empty (Map.singleton (OutputKey 1) (OutputId 10))
      (st, _) = restoreCore inv saved (freshCore [7, 4, 5])
      (shown, _) = drainCore idHook [OutputCreated (OutputId 10)] st
  shownTags shown @?= [(7, OutputId 10)]

testDroppedTag :: Assertion
testDroppedTag = do
  let saved = savedOf [workspaceAt 1 (Just (OutputKey 1)) [], workspaceAt 9 Nothing ["a"]]
      inv = LiveInventory (windowsOf [("a", 5)]) (Map.singleton (OutputKey 1) (OutputId 10))
      (st, notes) = restoreCore inv saved (freshCore [1, 2])
      hook = doShift 2 :: ManageHook Int DefaultLayout
      (placed, _) = drainCore hook [WindowCreated (WindowId 5) noWindowProps] st
  notes @?= [TagDropped 9, TagAdded 2]
  managed st @?= []
  stacks placed @?= [(1, []), (2, [WindowId 5])]

testLayoutFallback :: Assertion
testLayoutFallback = do
  let other = Choose CR (Tall 2 (1 / 10) (1 / 3)) (Choose CL (Mirror (Tall 1 (3 / 100) (1 / 2))) Full)
      saved = savedOf [(workspaceAt 1 (Just (OutputKey 1)) []){savedLayout = "Spiral 3"}, (workspaceAt 2 Nothing []){savedLayout = show other}]
      inv = LiveInventory Map.empty (Map.singleton (OutputKey 1) (OutputId 10))
      (st, notes) = restoreCore inv saved (freshCore [1, 2])
  notes @?= [LayoutFallback 1]
  [(tag w, layout w) | w <- allWorkspaces (coreWorkspaces st)] @?= [(1, defaultLayout), (2, other)]

testNoIdentifiers :: Assertion
testNoIdentifiers = do
  let saved = savedOf [workspaceAt 1 (Just (OutputKey 1)) ["a", "b"], workspaceAt 2 Nothing ["c"]]
      inv = LiveInventory Map.empty (Map.singleton (OutputKey 1) (OutputId 10))
      (st, notes) = restoreCore inv saved (freshCore [1, 2])
      hook = doShift 2 :: ManageHook Int DefaultLayout
      (placed, _) = drainCore hook [WindowCreated (WindowId w) noWindowProps | w <- [5, 6, 7]] st
  notes @?= [WindowsGone 3]
  managed st @?= []
  stacks placed @?= [(1, []), (2, map WindowId [7, 6, 5])]

testInvalidFloatBox :: Assertion
testInvalidFloatBox = do
  let saved = (savedOf [workspaceAt 1 (Just (OutputKey 1)) ["a", "b"]]){savedFloats = [(WindowKey (Text.pack "a"), SavedFloatAt 10 20 (-5) 30), (WindowKey (Text.pack "b"), SavedFloatAt 10 20 300 200)]}
      inv = LiveInventory (windowsOf [("a", 5), ("b", 6)]) (Map.singleton (OutputKey 1) (OutputId 10))
      (st, notes) = restoreCore inv saved (freshCore [1])
      box = either (error . show) (FloatAt . OutputRect) (mkSize 300 200 >>= mkRect (Point 10 20))
  notes @?= [FloatBoxInvalid (WindowKey (Text.pack "a"))]
  coreFloating (coreWorkspaces st) @?= Map.fromList [(WindowId 5, ClientSized), (WindowId 6, box)]
  coreRaiseOrder st @?= [WindowId 6, WindowId 5]

{- | A @seki-restore 1@ file as v1 wrote it: derived 'show', so non-ASCII
window keys are escaped. Migration keeps every field and adds no scratchpads.
-}
testPopulatedV1 :: Assertion
testPopulatedV1 =
  decodeRestoreState v1 @?= Right expected
 where
  v1 =
    concat
      [ "seki-restore 1\n"
      , "RestoreState {savedWorkspaces = ["
      , "SavedWorkspace {savedTag = \"web\", savedOutput = Just (OutputKey 42), savedLayout = \"Tall 1 (3 % 100) (1 % 2)\", "
      , "savedStack = Just (Stack {focus = WindowKey \"\\12354-term\", up = [WindowKey \"b\"], down = [WindowKey \"c\",WindowKey \"d\"]})},"
      , "SavedWorkspace {savedTag = \"2\", savedOutput = Nothing, savedLayout = \"Full\", savedStack = Nothing}], "
      , "savedFloats = [(WindowKey \"d\",SavedFloatAt (-10) 20 640 480),(WindowKey \"\\26085\\26412\",SavedClientSized)], "
      , "savedFullscreen = fromList [WindowKey \"c\",WindowKey \"\\26085\\26412\"], "
      , "savedSpawnedOnce = fromList [\"foot\",\"waybar -c \\\"x\\\"\"]}"
      ]
  expected :: RestoreState String
  expected =
    RestoreState
      { savedWorkspaces =
          [ SavedWorkspace "web" (Just (OutputKey 42)) "Tall 1 (3 % 100) (1 % 2)" (Just (Stack (windowKey "\x3042-term") [windowKey "b"] [windowKey "c", windowKey "d"]))
          , SavedWorkspace "2" Nothing "Full" Nothing
          ]
      , savedFloats = [(windowKey "d", SavedFloatAt (-10) 20 640 480), (windowKey "\x65e5\x672c", SavedClientSized)]
      , savedFullscreen = Set.fromList [windowKey "c", windowKey "\x65e5\x672c"]
      , savedSpawnedOnce = Set.fromList ["foot", "waybar -c \"x\""]
      , savedScratchpads = []
      }
  windowKey = WindowKey . Text.pack

forceShow :: (Show a) => a -> ()
forceShow x = foldl' (\acc c -> acc `seq` c `seq` ()) () (show x)

evaluateBounded :: (Show a) => a -> IO (Maybe (Either SomeException a))
evaluateBounded x =
  timeout
    500000
    ( tryJust
        (\ex -> case fromException @SomeAsyncException ex of Just _ -> Nothing; Nothing -> Just ex)
        (evaluate (forceShow x `seq` x))
    )

assertBounded :: (Show a) => String -> a -> IO a
assertBounded label value = do
  outcome <- evaluateBounded value
  case outcome of
    Nothing -> assertFailure (label <> ": exceeded 500ms timeout")
    Just (Left ex) -> assertFailure (label <> ": threw exception: " <> displayException ex)
    Just (Right evaluated) -> pure evaluated

propBounded :: (Show a) => a -> (a -> Property) -> Property
propBounded value check = ioProperty $ do
  outcome <- evaluateBounded value
  pure $ case outcome of
    Nothing -> counterexample "evaluation exceeded 500ms timeout" (property False)
    Just (Left ex) -> counterexample ("evaluation threw exception: " <> displayException ex) (property False)
    Just (Right evaluated) -> check evaluated

arbitraryTall :: Gen Tall
arbitraryTall = Tall <$> arbitrary <*> signedRatio <*> signedRatio
 where
  signedRatio = do
    num <- arbitrary :: Gen Integer
    Positive den <- arbitrary :: Gen (Positive Integer)
    pure (num % den)

testDeepNestedDelimiters :: Assertion
testDeepNestedDelimiters = do
  let emptyInt = RestoreState [] [] Set.empty Set.empty [] :: RestoreState Int
      decodeInt = decodeRestoreState :: String -> Either RestoreError (RestoreState Int)
      topMatched = "seki-restore 2\n" <> replicate 5000 '(' <> show emptyInt <> replicate 5000 ')'
      topUnmatched = "seki-restore 2\n" <> replicate 5000 '(' <> show emptyInt
      floatsMatched =
        "seki-restore 2\nRestoreState {savedWorkspaces = [], savedFloats = ["
          <> replicate 5000 '('
          <> "WindowKey \"a\", Bogus"
          <> replicate 5000 ')'
          <> "], savedFullscreen = fromList [], savedSpawnedOnce = fromList [], savedScratchpads = []}"
      floatsUnmatched =
        "seki-restore 2\nRestoreState {savedWorkspaces = [], savedFloats = ["
          <> replicate 5000 '('
          <> "WindowKey \"a\", SavedClientSized], savedFullscreen = fromList [], savedSpawnedOnce = fromList [], savedScratchpads = []}"
      v1FloatsMatched =
        "seki-restore 1\nRestoreState {savedWorkspaces = [], savedFloats = ["
          <> replicate 5000 '('
          <> "WindowKey \"a\", Bogus"
          <> replicate 5000 ')'
          <> "], savedFullscreen = fromList [], savedSpawnedOnce = fromList []}"
      overDepth33 = "seki-restore 2\n" <> replicate 33 '(' <> show emptyInt <> replicate 33 ')'
      mismatched = "seki-restore 2\nRestoreState {savedWorkspaces = [)}"
      unclosedString = "seki-restore 2\nRestoreState {savedWorkspaces = [], savedFloats = [(WindowKey \"unclosed, SavedClientSized)]}"
      stringGapBypass =
        "seki-restore 2\nRestoreState {savedWorkspaces = [], savedFloats = [(WindowKey \"gap\\   \\\"\", SavedClientSized), "
          <> replicate 5000 '('
          <> "WindowKey \"a\", Bogus"
          <> replicate 5000 ')'
          <> "]}"
      identPrimeBypass =
        "seki-restore 2\nRestoreState {savedWorkspaces = [], savedFloats = [x'"
          <> replicate 5000 '('
          <> "WindowKey \"a\", Bogus"
          <> replicate 5000 ')'
          <> "']}"
      ctrlBackslashBypass =
        "seki-restore 2\nRestoreState {savedWorkspaces = [], savedFloats = [(WindowKey \"\\^\\\"\", SavedClientSized), "
          <> replicate 5000 '('
          <> "WindowKey \"a\", Bogus"
          <> replicate 5000 ')'
          <> "]}"
      cases =
        [ ("5000 top-level matched parens", topMatched)
        , ("5000 top-level unmatched parens", topUnmatched)
        , ("5000 savedFloats matched parens", floatsMatched)
        , ("5000 savedFloats unmatched parens", floatsUnmatched)
        , ("5000 v1 savedFloats matched parens", v1FloatsMatched)
        , ("depth 33 matched parens", overDepth33)
        , ("mismatched delimiters", mismatched)
        , ("unclosed string literal", unclosedString)
        , ("string gap quote exit + 5000 parens", stringGapBypass)
        , ("identifier prime + 5000 parens", identPrimeBypass)
        , ("control-backslash escape + 5000 parens", ctrlBackslashBypass)
        ]
  mapM_
    ( \(label, payload) -> do
        res <- assertBounded label (decodeInt payload)
        res @?= Left RestoreUnreadable
    )
    cases

testQuotedDelimitersRoundTrip :: Assertion
testQuotedDelimitersRoundTrip = do
  let noisyKey =
        WindowKey
          ( Text.pack
              ( replicate 200 '('
                  <> replicate 150 '['
                  <> replicate 150 '{'
                  <> ")\"}]\\\"\\\\'('\"\\^\x1c\NUL\x30429\SOH\SOH"
              )
          )
      noisyCmd =
        "sh -c "
          <> show (replicate 250 '(' <> "{{[[\\\"\\\\'))'\"" <> replicate 100 '}')
      stString :: RestoreState String
      stString =
        RestoreState
          { savedWorkspaces =
              [ SavedWorkspace
                  { savedTag = "tag-(((({{{{[[[[\"\\'"
                  , savedOutput = Just (OutputKey 7)
                  , savedLayout = show defaultLayout
                  , savedStack = Just (Stack noisyKey [WindowKey (Text.pack "))))]]]]}}}}\"\\")] [])
                  }
              ]
          , savedFloats = [(noisyKey, SavedFloatAt (-10) 20 640 480)]
          , savedFullscreen = Set.singleton noisyKey
          , savedSpawnedOnce = Set.fromList [noisyCmd, replicate 300 ')' <> "\\\"\\\\'[({"]
          , savedScratchpads = [SavedScratchpad ("pad-" <> replicate 120 '(' <> "\"\\") noisyKey False SavedClientSized (Just noisyKey)]
          }
      stChar :: RestoreState Char
      stChar =
        RestoreState
          { savedWorkspaces =
              [ SavedWorkspace '(' Nothing "Full" Nothing
              , SavedWorkspace '\'' Nothing "Full" Nothing
              , SavedWorkspace '"' Nothing "Full" Nothing
              , SavedWorkspace '\\' Nothing "Full" Nothing
              ]
          , savedFloats = [(noisyKey, SavedClientSized)]
          , savedFullscreen = Set.empty
          , savedSpawnedOnce = Set.singleton noisyCmd
          , savedScratchpads = []
          }
  decodedString <- assertBounded "quoted delimiters RestoreState String" (decodeRestoreState (encodeRestoreState stString))
  decodedString @?= Right stString
  decodedChar <- assertBounded "char delimiters RestoreState Char" (decodeRestoreState (encodeRestoreState stChar))
  decodedChar @?= Right stChar

testZeroDenominatorTallFallback :: Assertion
testZeroDenominatorTallFallback = do
  let badInc = "Tall {tallNMaster = 1, tallRatioIncrement = 1 % 0, tallRatio = 1 % 2}"
      badRatio = "Tall {tallNMaster = 1, tallRatioIncrement = 3 % 100, tallRatio = 1 % 0}"
      badNegZero = "Tall {tallNMaster = 1, tallRatioIncrement = 1 % (-0), tallRatio = 1 % 2}"
      badNegDen = "Tall {tallNMaster = 1, tallRatioIncrement = 3 % 100, tallRatio = 1 % (-2)}"
      badChooseLeft =
        "Choose CL (" <> badInc <> ") (Choose CL (Mirror (Tall {tallNMaster = 1, tallRatioIncrement = 3 % 100, tallRatio = 1 % 2})) Full)"
      badChooseMirror =
        "Choose CL (Tall {tallNMaster = 1, tallRatioIncrement = 3 % 100, tallRatio = 1 % 2}) (Choose CR (Mirror (" <> badNegZero <> ")) Full)"
  mapM_
    ( \raw -> do
        parsedTall <- assertBounded ("readMaybe @Tall " <> raw) (readMaybe @Tall raw)
        parsedTall @?= Nothing
    )
    [badInc, badRatio, badNegZero, badNegDen]
  mapM_
    ( \raw -> do
        parsedDefault <- assertBounded ("readMaybe @DefaultLayout " <> raw) (readMaybe @DefaultLayout raw)
        parsedDefault @?= Nothing
    )
    [badInc, badNegZero, badChooseLeft, badChooseMirror]
  let negTall = Tall 1 ((-3) % 100) ((-1) % 2)
  parsedNeg <- assertBounded "negative numerator Tall round-trip" (readMaybe @Tall (show negTall))
  parsedNeg @?= Just negTall
  let saved =
        savedOf
          [ (workspaceAt 1 (Just (OutputKey 1)) ["a"]){savedLayout = badInc}
          , (workspaceAt 2 Nothing ["b"]){savedLayout = badChooseLeft}
          , (workspaceAt 3 Nothing []){savedLayout = badChooseMirror}
          ]
      inv = LiveInventory (windowsOf [("a", 5), ("b", 6)]) (Map.singleton (OutputKey 1) (OutputId 10))
  (st, notes) <- assertBounded "restoreCore zero-denominator layouts" (restoreCore inv saved (freshCore [1, 2, 3]))
  notes @?= [LayoutFallback 1, LayoutFallback 2, LayoutFallback 3]
  [(tag w, layout w) | w <- allWorkspaces (coreWorkspaces st)] @?= [(1, defaultLayout), (2, defaultLayout), (3, defaultLayout)]
  qcResult <- quickCheckWithResult stdArgs{chatty = False} (once (restoredInvariant [1, 2, 3] st))
  assertBool ("restoredInvariant failed: " <> show qcResult) (isSuccess qcResult)

propAdversarialDecodeRestoreState :: Property
propAdversarialDecodeRestoreState =
  forAll adversarialRestoreInputs $ \payload ->
    propBounded
      ( decodeRestoreState payload :: Either RestoreError (RestoreState Int)
      , decodeRestoreState payload :: Either RestoreError (RestoreState String)
      )
      $ \(resInt, resString) ->
        conjoin
          [ validDecodeOutcome resInt
          , validDecodeOutcome resString
          ]
 where
  validDecodeOutcome :: (Eq i, Read i, Show i) => Either RestoreError (RestoreState i) -> Property
  validDecodeOutcome = \case
    Left RestoreUnreadable -> property True
    Left (RestoreUnknownVersion v) -> counterexample ("unexpected version in error: " <> show v) (property (not (null v) && v /= "1" && v /= "2"))
    Right decoded -> decodeRestoreState (encodeRestoreState decoded) === Right decoded

propAdversarialSavedLayouts :: Property
propAdversarialSavedLayouts =
  forAll restoreStates $ \baseSaved ->
    forAll liveInventories $ \inv ->
      forAll (traverse (\sw -> (\bad -> sw{savedLayout = bad}) <$> adversarialSavedLayout) (savedWorkspaces baseSaved)) $ \ws' ->
        let mutated = baseSaved{savedWorkspaces = ws'}
            freshDefault = (freshCore [1, 2, 3]){coreScratchpadDefinitions = Map.singleton "term" ("foot", ClientSized)}
            freshTolerant =
              (either (error . show) id (newCoreState (tolerant defaultLayout) [1, 2, 3]))
                { coreScratchpadDefinitions = Map.singleton "term" ("foot", ClientSized)
                }
         in propBounded
              (restoreCore inv mutated freshDefault, restoreCore inv mutated freshTolerant)
              $ \((stDefault, _), (stTolerant, _)) ->
                conjoin
                  [ restoredInvariant [1, 2, 3] stDefault
                  , restoredInvariant [1, 2, 3] stTolerant
                  ]

adversarialRestoreInputs :: Gen String
adversarialRestoreInputs =
  frequency
    [ (2, arbitrary)
    , (4, encodeRestoreState <$> restoreStates >>= mutateText)
    , (3, encodeRestoreState <$> restoreStringStates >>= mutateText)
    , (3, encodeLegacyV1 <$> legacyRestoreStates >>= mutateText)
    , (4, craftedAdversarialPayload)
    ]
 where
  encodeLegacyV1 st = "seki-restore 1\n" <> show st
  restoreStringStates :: Gen (RestoreState String)
  restoreStringStates = do
    st <- restoreStates
    let toStr sw = sw{savedTag = "ws-" <> show (savedTag sw)}
    pure st{savedWorkspaces = map toStr (savedWorkspaces st)}
  legacyRestoreStates :: Gen (Legacy.RestoreState Int)
  legacyRestoreStates = do
    st <- restoreStates
    pure (Legacy.RestoreState (savedWorkspaces st) (savedFloats st) (savedFullscreen st) (savedSpawnedOnce st))

mutateText :: String -> Gen String
mutateText start = do
  steps <- chooseInt (1, 4)
  go steps start
 where
  go 0 currentText = pure currentText
  go k currentText = mutateOnce currentText >>= go (k - 1)

mutateOnce :: String -> Gen String
mutateOnce s =
  oneof
    [ do
        cut <- chooseInt (0, length s)
        pure (take cut s)
    , do
        at <- chooseInt (0, length s)
        dropCount <- chooseInt (1, 24)
        pure (take at s <> drop (at + dropCount) s)
    , do
        at <- chooseInt (0, length s)
        ch <- adversarialChar
        pure (take at s <> [ch] <> drop at s)
    , if null s
        then pure s
        else do
          at <- chooseInt (0, length s - 1)
          ch <- adversarialChar
          pure (take at s <> [ch] <> drop (at + 1) s)
    , do
        at <- chooseInt (0, length s)
        frag <- adversarialFragment
        pure (take at s <> frag <> drop at s)
    , do
        hdr <-
          elements
            [ "seki-restore 0\n"
            , "seki-restore 1\n"
            , "seki-restore 2\n"
            , "seki-restore 99\n"
            , "seki-restore -1\n"
            , "seki-restore \NUL\n"
            , "seki-restore 2 trailing\n"
            , "seki-restore\n"
            , ""
            ]
        pure (hdr <> drop 1 (dropWhile (/= '\n') s))
    , do
        suffix <- elements [" trailing", "\nextra", ")", "}", "\"", " % 0", "\NUL"]
        pure (s <> suffix)
    ]

adversarialChar :: Gen Char
adversarialChar =
  elements
    [ '('
    , ')'
    , '['
    , ']'
    , '{'
    , '}'
    , '"'
    , '\''
    , '\\'
    , '\NUL'
    , '\n'
    , '%'
    , '0'
    , '-'
    , '^'
    , '&'
    , ' '
    ]

adversarialFragment :: Gen String
adversarialFragment =
  oneof
    [ pure "\"\\999999999\""
    , pure "'\\999999999'"
    , pure "\"\\x110000\""
    , pure "\"\\55296\""
    , pure "\"\\57343\""
    , pure "'\\55296'"
    , pure "\"\\^\\\"\""
    , pure "\"\\   \\\"\""
    , pure "\"\\&\""
    , pure "\NUL"
    , pure "1 % 0"
    , pure "1 % (-0)"
    , pure "1e999999"
    , do
        digits <- chooseInt (40, 400)
        sign <- elements ["", "-"]
        pure (sign <> replicate digits '9')
    , do
        depth <- chooseInt (20, 1200)
        opener <- elements ['(', '[', '{']
        closer <- elements [')', ']', '}']
        matched <- arbitrary
        pure (replicate depth opener <> "WindowKey \"a\", SavedClientSized" <> if matched then replicate depth closer else "")
    ]

craftedAdversarialPayload :: Gen String
craftedAdversarialPayload = do
  ver <- elements ["1", "2"]
  keyLit <-
    oneof
      [ pure "\"\\999999999\""
      , pure "\"\\55296\""
      , pure "\"\\NUL\\55296((((\""
      , pure "\"\\^\\\"\""
      , pure "\"\\   \\\\a\""
      , show <$> vectorOf 80 adversarialChar
      ]
  numLit <-
    oneof
      [ pure "0"
      , pure "-1"
      , do
          digits <- chooseInt (30, 400)
          sign <- elements ["", "(-"]
          let body = replicate digits '9'
          pure (if sign == "(-" then "(-" <> body <> ")" else body)
      , pure "1e999999"
      ]
  floatEntry <-
    oneof
      [ pure ("(WindowKey " <> keyLit <> ", SavedFloatAt " <> numLit <> " 0 100 100)")
      , do
          depth <- chooseInt (1, 1200)
          closeCount <- oneof [pure depth, chooseInt (0, depth)]
          inner <- elements ["WindowKey \"a\", SavedClientSized", "WindowKey \"a\", Bogus"]
          pure (replicate depth '(' <> inner <> replicate closeCount ')')
      ]
  let padsField = if ver == "2" then ", savedScratchpads = []" else ""
  pure
    ( "seki-restore "
        <> ver
        <> "\nRestoreState {savedWorkspaces = [SavedWorkspace {savedTag = "
        <> numLit
        <> ", savedOutput = Just (OutputKey "
        <> numLit
        <> "), savedLayout = \"Full\", savedStack = Nothing}], savedFloats = ["
        <> floatEntry
        <> "], savedFullscreen = fromList [WindowKey "
        <> keyLit
        <> "], savedSpawnedOnce = fromList ["
        <> keyLit
        <> "]"
        <> padsField
        <> "}"
    )

adversarialSavedLayout :: Gen String
adversarialSavedLayout =
  frequency
    [ (2, pure "Tall {tallNMaster = 1, tallRatioIncrement = 1 % 0, tallRatio = 1 % 2}")
    , (2, pure "Tall {tallNMaster = 1, tallRatioIncrement = 3 % 100, tallRatio = 1 % (-0)}")
    , (2, pure "Choose CL (Tall {tallNMaster = 1, tallRatioIncrement = 0 % 0, tallRatio = 1 % 2}) (Choose CL (Mirror (Tall {tallNMaster = 1, tallRatioIncrement = 3 % 100, tallRatio = 1 % (-3)})) Full)")
    , (3, show <$> messaged defaultLayout >>= mutateOnce)
    ,
      ( 3
      , do
          depth <- chooseInt (1, 1000)
          closeCount <- oneof [pure depth, chooseInt (0, depth)]
          core <-
            elements
              [ "Full"
              , show defaultLayout
              , "Tall {tallNMaster = 1, tallRatioIncrement = 1 % 0, tallRatio = 1 % 2}"
              , "Bogus"
              ]
          pure (replicate depth '(' <> core <> replicate closeCount ')')
      )
    ,
      ( 2
      , do
          digits <- chooseInt (30, 300)
          den <- elements ["0", "(-0)", "1", replicate digits '9']
          pure ("Tall {tallNMaster = 1, tallRatioIncrement = " <> replicate digits '9' <> " % " <> den <> ", tallRatio = 1 % 2}")
      )
    , (2, arbitrary)
    ]
