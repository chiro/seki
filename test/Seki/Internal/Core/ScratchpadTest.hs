{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Seki.Internal.Core.ScratchpadTest (tests) where

import Data.Function ((&))
import Data.Int (Int32)
import Data.List (nub, sort)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Seki.Internal.Core.Action
import Seki.Internal.Core.Event
import Seki.Internal.Core.Geometry
import Seki.Internal.Core.ManageHook
import Seki.Internal.Core.PointerOp (PointerOp (..))
import Seki.Internal.Core.Restore
import Seki.Internal.Core.Scratchpad.Types
import Seki.Internal.Core.StackSet qualified as W
import Seki.Internal.Core.StackSetGen (DefaultLayout, EventHistory (..), EventStep (..), coreFloating, coreInvariant, defaultActions, eventSteps, historyStart, historyWindow, sortedWorkspaces)
import Seki.Internal.Core.State
import Seki.Internal.Layout.Full
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

box :: OutputRect
box = either (error . show) OutputRect (mkSize 500 400 >>= mkRect (Point 30 20))
definitions :: [Scratchpad]
definitions = [Scratchpad "term" "foot -a pad" (appId =? "pad") box, Scratchpad "other" "foot -a other" (appId =? "other") box]
configured :: CoreState i l -> CoreState i l
configured st = st{coreScratchpadDefinitions = M.fromList [(scratchpadName p, (scratchpadCommand p, W.FloatAt (scratchpadGeometry p))) | p <- definitions]}
initial :: CoreState String Full
initial = configured (either (error . show) id (newCoreState Full ["1", "2", "3"]))
run :: [CoreEvent String Full] -> CoreState String Full -> (CoreState String Full, [Intent])
run = drainCoreWithScratchpads definitions idHook
attached :: CoreState String Full
attached = fst (run [OutputCreated (W.OutputId 1), OutputCreated (W.OutputId 2), WindowCreated ordinary noWindowProps] initial)
ordinary, pad, extra :: W.WindowId
ordinary = W.WindowId 1
pad = W.WindowId 2
extra = W.WindowId 3
props :: WindowProps
props = noWindowProps{propAppId = Just "pad"}
shown :: CoreState String Full
shown = fst (run [WindowCreated pad props] attached)
unplug :: [CoreEvent String Full]
unplug = [OutputRemoved (W.OutputId 2), OutputRemoved (W.OutputId 1)]
unplugged :: CoreState String Full
unplugged = fst (run unplug shown)
slot :: CoreState i l -> Maybe ScratchpadState
slot = M.lookup "term" . coreScratchpads
act :: Action String Full () -> CoreEvent String Full
act = RunAction
ssOf :: CoreState i l -> W.StackSet i l
ssOf st = case coreWorkspaces st of AttachedState ss _ -> ss; _ -> error "not attached"
padFloat :: CoreState i l -> Maybe W.FloatGeom
padFloat st = M.lookup pad $ case coreWorkspaces st of
  AttachedState ss _ -> W.floating ss
  HeadlessState h -> headlessFloating h

inv :: LiveInventory
inv = LiveInventory (M.fromList [(WindowKey "ordinary", ordinary), (WindowKey "stable-pad", pad), (WindowKey "extra", extra)]) (M.fromList [(OutputKey 10, W.OutputId 1), (OutputKey 20, W.OutputId 2)])

tests :: TestTree
tests =
  testGroup
    "Scratchpads"
    [ testProperty "generated histories keep the core and scratchpad invariants at every step, across restarts" propPadHistory
    , testCase "validation rejects duplicate definitions" $ assertBool "duplicate" (case validateScratchpads (definitions ++ definitions) of Left _ -> True; _ -> False)
    , testCase "validation rejects blank name/command" $ do
        let p = Scratchpad " " "foot" (pure True) box
        assertBool "blank name" (case validateScratchpads [p] of Left _ -> True; _ -> False)
        assertBool "blank command" (case validateScratchpads [p{scratchpadName = "term", scratchpadCommand = ""}] of Left _ -> True; _ -> False)
    , testCase "absent launch coalesces a pending burst" $ do
        let (st, effects) = run (replicate 100 (act (toggleScratchpad "term"))) attached
        slot st @?= Just (LaunchPending 1)
        length [() | LaunchScratchpad{} <- effects] @?= 1
    , testCase "pending repeats do not launch, late map resolves" $ do
        let (st, effects) = run [act (toggleScratchpad "term"), act (toggleScratchpad "term")] attached
        slot st @?= Just (LaunchPending 1)
        length [() | LaunchScratchpad{} <- effects] @?= 1
        slot (fst (run [WindowCreated pad props] st)) @?= Just (ShownPad pad (Just ordinary))
    , testCase "reset explicitly permits a fresh generation" $ do
        let (st, effects) = run [act (toggleScratchpad "term"), act (resetScratchpad "term"), act (toggleScratchpad "term")] attached
        slot st @?= Just (LaunchPending 2)
        length [() | LaunchScratchpad{} <- effects] @?= 2
        assertBool "reset warns" (any (\e -> case e of ScratchpadNotice _ -> True; _ -> False) effects)
    , testCase "reset preserves owned shown and hidden windows" $ do
        let hidden = fst (run [act (toggleScratchpad "term")] shown)
        mapM_
          ( \owned -> do
              let (st, effects) = run [act (resetScratchpad "term")] owned
              st @?= owned
              effects @?= []
          )
          [shown, hidden]
    , testCase "hide detaches pad and restores prior eligible focus" $ do
        let (st, _) = run [act (toggleScratchpad "term")] shown
        slot st @?= Just (HiddenPad pad (W.FloatAt box))
        W.member pad (ssOf st) @?= False
        W.peek (ssOf st) @?= Just ordinary
        M.member pad (W.floating (ssOf st)) @?= False
    , testCase "hiding an unfocused pad leaves the focused window's focus and fullscreen alone" $ do
        let (st, _) = run [WindowCreated extra noWindowProps, FullscreenRequested extra, act (toggleScratchpad "term")] shown
        slot st @?= Just (HiddenPad pad (W.FloatAt box))
        W.peek (ssOf st) @?= Just extra
        coreFullscreen st @?= S.singleton extra
    , testCase "with no output, a toggle hides a pad on the remembered workspace" $ do
        let (st, _) = run [act (toggleScratchpad "term")] unplugged
        slot st @?= Just (HiddenPad pad (W.FloatAt box))
        let (replugged, _) = run [OutputCreated (W.OutputId 1)] st
        W.member pad (ssOf replugged) @?= False
        W.peek (ssOf replugged) @?= Just ordinary
    , testCase "with no output, showing a pad remembers the focus it takes" $
        slot (fst (run [act (toggleScratchpad "term"), act (toggleScratchpad "term")] unplugged)) @?= Just (ShownPad pad (Just ordinary))
    , testCase "with no output, a toggle brings a pad from another workspace" $ do
        let away = [act (windows (W.view "2")), OutputRemoved (W.OutputId 1), OutputRemoved (W.OutputId 2)]
            (st, _) = run (away ++ [act (toggleScratchpad "term"), OutputCreated (W.OutputId 1)]) shown
        W.findTag pad (ssOf st) @?= Just "2"
    , testProperty "any finite existing-pad toggles never spawn or lose ordinary window" $ \(NonNegative n) ->
        let (st, effects) = run (replicate (n `mod` 1000) (act (toggleScratchpad "term"))) shown
         in W.member ordinary (ssOf st) .&&. null [() | LaunchScratchpad{} <- effects] .&&. (slot st /= Nothing)
    , testCase "duplicate remains ordinary, warning once, ownership unchanged" $ do
        let (st, effects) = run [WindowCreated extra props, WindowCreated (W.WindowId 4) props] shown
        slot st @?= slot shown
        assertBool "extra ordinary" (W.member extra (ssOf st))
        length [() | ScratchpadNotice{} <- effects] @?= 1
    , testCase "first matching definition wins even when occupied" $ do
        let defs = definitions ++ [Scratchpad "overlap" "foot" (pure True) box]
            (st, _) = drainCoreWithScratchpads defs idHook [WindowCreated extra props] shown
        M.lookup "overlap" (coreScratchpads st) @?= Nothing
        W.member extra (ssOf st) @?= True
    , testCase "owned matching bypasses hook; duplicate takes hook" $ do
        let (st, _) = drainCoreWithScratchpads definitions (doShift "3") [WindowCreated pad props, WindowCreated extra props] attached
        W.findTag pad (ssOf st) @?= Just "1"
        W.findTag extra (ssOf st) @?= Just "3"
    , testCase "bring uses current output and retains ordinary source" $ do
        let (st, _) = run [act (windows (W.view "2")), act (toggleScratchpad "term")] shown
        W.findTag pad (ssOf st) @?= Just "2"
        W.findTag ordinary (ssOf st) @?= Just "1"
        W.output (W.current (ssOf st)) @?= W.OutputId 2
    , testCase "fullscreen hide exits; close clears ownership and allows new launch" $ do
        let (hidden, _) = run [act (toggleFullscreen pad), act (toggleScratchpad "term")] shown
        S.member pad (coreFullscreen hidden) @?= False
        let (st, effects) = run [WindowClosed pad, act (toggleScratchpad "term")] hidden
        slot st @?= Just (LaunchPending 1)
        length [() | LaunchScratchpad{} <- effects] @?= 1
    , testCase "reset clears only the named pending pad" $ do
        let (st, effects) = run [act (toggleScratchpad "term"), act (toggleScratchpad "other"), act (resetScratchpad "term")] attached
        slot st @?= Nothing
        M.lookup "other" (coreScratchpads st) @?= Just (LaunchPending 2)
        length [() | LaunchScratchpad{} <- effects] @?= 2
    , testCase "v2 hidden identity roundtrip does not rematch title" $ do
        let hidden = fst (run [act (toggleScratchpad "term")] shown)
            saved = saveCore inv hidden
            restored = fst (restoreCore inv saved initial)
        decodeRestoreState (encodeRestoreState saved) @?= Right saved
        slot restored @?= Just (HiddenPad pad (W.FloatAt box))
        let replayed = fst (run [WindowCreated pad noWindowProps] restored)
        slot replayed @?= slot restored
    , testCase "removed definition releases hidden survivor with missing output" $ do
        let hidden = fst (run [act (toggleScratchpad "term")] shown)
            saved = saveCore inv hidden
            restored = fst (restoreCore inv{liveOutputs = M.empty} saved initial{coreScratchpadDefinitions = M.empty})
        M.null (coreScratchpads restored) @?= True
        let withOutput = fst (run [OutputCreated (W.OutputId 9)] restored)
        W.member pad (ssOf withOutput) @?= True
    , testCase "shown restore recovers geometry without redundant floats" $ do
        let saved = (saveCore inv shown){savedFloats = []}
            restored = fst (restoreCore inv saved initial)
            headless = fst (restoreCore inv{liveOutputs = M.empty} saved initial)
        decodeRestoreState (encodeRestoreState saved) @?= Right saved
        slot restored @?= slot shown
        M.lookup pad (W.floating (ssOf restored)) @?= Just (W.FloatAt box)
        case coreWorkspaces headless of
          HeadlessState h -> M.lookup pad (headlessFloating h) @?= Just (W.FloatAt box)
          _ -> assertFailure "missing outputs should restore headless"
    , testCase "shown restore uses its own geometry over a conflicting float copy" $ do
        let saved = (saveCore inv shown){savedFloats = [(WindowKey "stable-pad", SavedClientSized)]}
            restored = fst (restoreCore inv saved initial)
        slot restored @?= slot shown
        M.lookup pad (W.floating (ssOf restored)) @?= Just (W.FloatAt box)
    , testCase "sunk pad restores tiled and re-shows at configured geometry" $ do
        let sunk = fst (run [act (sink pad)] shown)
            saved = saveCore inv sunk
            restored = fst (restoreCore inv saved initial)
            headless = fst (restoreCore inv{liveOutputs = M.empty} saved initial)
            reshown = fst (run [act (toggleScratchpad "term"), act (toggleScratchpad "term")] restored)
        padFloat restored @?= Nothing
        padFloat headless @?= Nothing
        padFloat reshown @?= Just (W.FloatAt box)
        slot restored @?= slot sunk
    , testCase "generated client-sized pad keeps its floating intent on restore" $ do
        let clientSized = fst (run [act (sink pad), act (float pad)] shown)
            saved = saveCore inv clientSized
            renamed = initial{coreWorkspaces = coreWorkspaces (either (error . show) id (newCoreState Full ["new"]))}
        mapM_ (\(inventory, fresh) -> padFloat (fst (restoreCore inventory saved fresh)) @?= Just W.ClientSized) [(inventory, fresh) | inventory <- [inv, inv{liveOutputs = M.empty}], fresh <- [initial, renamed]]
    , testCase "invalid pad box retains valid generic float geometry" $ do
        let saved = (saveCore inv shown){savedScratchpads = [SavedScratchpad "term" (WindowKey "stable-pad") False (SavedFloatAt 0 0 (-1) 100) Nothing]}
        mapM_
          ( \inventory -> do
              let (restored, notes) = restoreCore inventory saved initial
              padFloat restored @?= Just (W.FloatAt box)
              assertBool "invalid pad box is diagnosed" (FloatBoxInvalid (WindowKey "stable-pad") `elem` notes)
          )
          [inv, inv{liveOutputs = M.empty}]
    , testCase "an invalid box is reported once, and only for a pad that is restored" $ do
        let bad = SavedFloatAt 0 0 (-1) 100
            record name k = SavedScratchpad name (WindowKey k) False bad Nothing
            notesOf pads floats = snd (restoreCore inv (saveCore inv shown){savedScratchpads = pads, savedFloats = floats} initial)
            reported = [FloatBoxInvalid (WindowKey "stable-pad")]
        notesOf [record "term" "stable-pad"] [(WindowKey "stable-pad", bad)] @?= reported
        notesOf [record "term" "stable-pad", record "other" "stable-pad", record "term" "extra", record "other" "gone"] [] @?= reported
    , testCase "client-sized pad marker retains an explicit generic float box" $ do
        let saved = (saveCore inv shown){savedScratchpads = [SavedScratchpad "term" (WindowKey "stable-pad") False SavedClientSized Nothing]}
        padFloat (fst (restoreCore inv saved initial)) @?= Just (W.FloatAt box)
    , testCase "sunk restore keeps configured re-show geometry after workspace replacement" $ do
        let sunk = fst (run [act (sink pad)] shown)
            saved = saveCore inv sunk
            workspaces = coreWorkspaces (either (error . show) id (newCoreState Full ["new"]))
            fresh = initial{coreWorkspaces = workspaces}
            restored = fst (restoreCore inv saved fresh)
            attachedAgain = fst (run [OutputCreated (W.OutputId 1)] restored)
            reshown = fst (run [act (toggleScratchpad "term"), act (toggleScratchpad "term")] attachedAgain)
        padFloat restored @?= Nothing
        padFloat reshown @?= Just (W.FloatAt box)
        let fallbackBox = either (error . show) OutputRect (mkSize 320 240 >>= mkRect (Point 10 15))
            copied = saved{savedFloats = [(WindowKey "stable-pad", SavedFloatAt 10 15 320 240)]}
            explicit = copied{savedScratchpads = [SavedScratchpad "term" (WindowKey "stable-pad") False (SavedFloatAt 30 20 500 400) Nothing]}
            invalid = copied{savedScratchpads = [SavedScratchpad "term" (WindowKey "stable-pad") False (SavedFloatAt 0 0 (-1) 100) Nothing]}
        padFloat (fst (restoreCore inv copied fresh)) @?= Just (W.FloatAt fallbackBox)
        padFloat (fst (restoreCore inv explicit fresh)) @?= Just (W.FloatAt box)
        padFloat (fst (restoreCore inv invalid fresh)) @?= Just (W.FloatAt fallbackBox)
    , testCase "unresolved launches are not restored" $ do
        let pending = fst (run [act (toggleScratchpad "term")] attached)
            restored = fst (restoreCore inv (saveCore inv pending) initial)
        M.null (coreScratchpads restored) @?= True
        let (relaunched, effects) = run [act (toggleScratchpad "term")] restored
        assertBool "fresh launch is pending" (case slot relaunched of Just LaunchPending{} -> True; _ -> False)
        length [() | LaunchScratchpad{} <- effects] @?= 1
    , testCase "v1 migration accepts exact old schema" $ do
        let old = "seki-restore 1\nRestoreState {savedWorkspaces = [], savedFloats = [], savedFullscreen = fromList [], savedSpawnedOnce = fromList []}"
        fmap savedScratchpads (decodeRestoreState old :: Either RestoreError (RestoreState String)) @?= Right []
    , testCase "empty rectangle is rejected before use" $ do
        let emptyBox = either (error . show) OutputRect (mkSize 0 10 >>= mkRect (Point 0 0))
        assertBool "empty" (case validateScratchpads [Scratchpad "bad" "foot" (pure True) emptyBox] of Left _ -> True; _ -> False)
    , testProperty "malformed duplicate restore claims preserve accessible window union" $ \entries ->
        let padKey n = [WindowKey "ordinary", WindowKey "stable-pad", WindowKey "extra", WindowKey "gone"] !! (abs (toInteger n) `mod` 4 & fromInteger)
            make (n, hidden, width) = SavedScratchpad (if even n then "term" else "other") (padKey n) hidden (SavedFloatAt 0 0 (fromIntegral width :: Int32) 100) Nothing
            saved = (saveCore inv shown){savedScratchpads = map make (take 40 (entries :: [(Int, Bool, Int)]))}
            restored = fst (restoreCore inv saved initial)
            work = case coreWorkspaces restored of
              AttachedState ss _ -> W.allWindows ss
              HeadlessState h -> concatMap (W.integrate' . W.stack) (headlessCurrent h : headlessHidden h)
            hiddenOwned = [w | HiddenPad w _ <- M.elems (coreScratchpads restored)]
            owned = [w | s <- M.elems (coreScratchpads restored), w <- case s of HiddenPad x _ -> [x]; ShownPad x _ -> [x]; _ -> []]
         in counterexample (show restored) (ordinary `elem` (work ++ hiddenOwned) && pad `elem` (work ++ hiddenOwned) && length owned == S.size (S.fromList owned) && all (`notElem` work) hiddenOwned)
    , testCase "malformed v2 and malformed v1 are rejected" $ do
        (decodeRestoreState "seki-restore 2\nnot-state" :: Either RestoreError (RestoreState String)) @?= Left RestoreUnreadable
        (decodeRestoreState "seki-restore 1\nnot-state" :: Either RestoreError (RestoreState String)) @?= Left RestoreUnreadable
    , testCase "a toggle reclaims focus only when it launches, shows, or hides" $ do
        let toggle = act (toggleScratchpad "term")
            (hidden, hiding) = run [toggle] shown
            (pending, launching) = run [toggle] attached
        launching @?= [ReclaimFocus, LaunchScratchpad "term" 1 "foot -a pad"]
        hiding @?= [ReclaimFocus]
        snd (run [toggle] hidden) @?= [ReclaimFocus]
        snd (run [act (windows (W.view "2")), toggle] shown) @?= [ReclaimFocus, ReclaimFocus]
        snd (run [toggle] pending) @?= []
        snd (run [act (toggleScratchpad "missing")] shown) @?= [ScratchpadNotice "unknown scratchpad: missing"]
    , testCase "public insertion cannot expose an owned hidden identity" $ do
        let (st, _) = run [act (toggleScratchpad "term" >> windows (W.insertUp pad))] shown
        slot st @?= Just (HiddenPad pad (W.FloatAt box))
        W.member pad (ssOf st) @?= False
        W.peek (ssOf st) @?= Just ordinary
    , testProperty "hidden pad stays outside arbitrary user workspace navigation" $ \(NonNegative n) ->
        let hiddenState = fst (run [act (toggleScratchpad "term")] shown)
            actions = take (n `mod` 100) (cycle [windows (W.insertUp pad), windows (W.view "2"), windows W.focusDown, windows (W.view "1")])
            (st, _) = run (map act actions) hiddenState
         in not (W.member pad (ssOf st)) .&&. (slot st == Just (HiddenPad pad (W.FloatAt box)))
    , testCase "public deletion hides ownership and preserves hidden restore" $ do
        let st = fst (run [act (windows (W.delete pad))] shown)
            restored = fst (restoreCore inv (saveCore inv st) initial)
        slot st @?= Just (HiddenPad pad (W.FloatAt box))
        slot restored @?= slot st
        W.member pad (ssOf st) @?= False
    , testCase "public deletion keeps the box the user gave the pad" $ do
        let move = windows (W.float pad movedBox)
            remove = windows (W.delete pad)
        mapM_
          (\events -> slot (fst (run events shown)) @?= Just (HiddenPad pad movedBox))
          [[act move, act remove], [act (move >> remove)]]
        padFloat (fst (run [act (move >> remove >> toggleScratchpad "term")] shown)) @?= Just movedBox
    , testProperty "actions in sequence do what the same actions do one event at a time" propActionSequence
    ]

movedBox :: W.FloatGeom
movedBox = W.FloatAt (either (error . show) OutputRect (mkSize 300 200 >>= mkRect (Point 70 90)))

{- | So a later action never sees a state that an event could not leave. The
actions start from the state a generated history reaches.
-}
propActionSequence :: PadHistory -> Property
propActionSequence (PadHistory ts steps) =
  forAllShrinkShow (listOf (chooseInt (1, last ts) >>= elements . actionPool)) (shrinkList (const [])) (show . map fst) $ \actions ->
    drainCoreWithScratchpads definitions idHook [RunAction (mapM_ snd actions)] start
      === drainCoreWithScratchpads definitions idHook (map (RunAction . snd) actions) start
 where
  start = sessionCore (foldl' (\s step -> fst (advance ts s step)) (Session (padStart ts) M.empty S.empty) steps)
  actionPool t =
    defaultActions t
      ++ [("toggleScratchpad " ++ show n, toggleScratchpad n) | n <- ["term", "other", "missing"]]
      ++ [("windows (delete " ++ show w ++ ")", windows (W.delete w)) | w <- pool]
      ++ [("windows (float " ++ show w ++ ")", windows (\ss -> if W.member w ss then W.float w movedBox ss else ss)) | w <- pool]
      ++ [("toggleFullscreen " ++ show w, toggleFullscreen w) | w <- pool]
  pool = map W.WindowId [1 .. 8]

{- | A step of a generated history: a core event, a config's public insertion
of a window river reports as open, or a restart into a new process.
-}
data PadStep = PadEvent EventStep | PadInsert W.WindowId | PadRestart

instance Show PadStep where
  show (PadEvent e) = show e
  show (PadInsert w) = "RunAction (windows (insertUp " ++ show w ++ ")) if open"
  show PadRestart = "Restart"

{- | Configured tags and the steps applied to a fresh core that has the two
test definitions. The steps mix every 'EventHistory' event with pad-matching
windows, toggles and resets of defined and undefined pads, public
insertions, and restarts.
-}
data PadHistory = PadHistory [Int] [PadStep]
  deriving (Show)

instance Arbitrary PadHistory where
  arbitrary = do
    numWs <- chooseInt (1, 5)
    steps <- listOf (frequency ([(n, PadEvent <$> g) | (n, g) <- eventSteps numWs] ++ padSteps))
    pure (PadHistory [1 .. numWs] steps)
  shrink (PadHistory ts steps) = PadHistory ts <$> shrinkList (const []) steps

padSteps :: [(Int, Gen PadStep)]
padSteps =
  [ (4, (\w a -> event ("WindowCreated " ++ show w ++ " (appId " ++ show a ++ ")") (WindowCreated w noWindowProps{propAppId = Just a})) <$> historyWindow <*> elements ["pad", "other"])
  , (6, (\n -> event ("RunAction (toggleScratchpad " ++ show n ++ ")") (RunAction (toggleScratchpad n))) <$> name)
  , (2, (\n -> event ("RunAction (resetScratchpad " ++ show n ++ ")") (RunAction (resetScratchpad n))) <$> name)
  , (2, PadInsert <$> historyWindow)
  , (2, pure PadRestart)
  ]
 where
  event d e = PadEvent (EventStep d e)
  name = frequency [(3, pure "term"), (2, pure "other"), (1, pure "missing")]

-- | The core, and the windows and outputs river reports as open.
data Session = Session
  { sessionCore :: CoreState Int DefaultLayout
  , sessionWindows :: M.Map W.WindowId WindowProps
  , sessionOutputs :: S.Set W.OutputId
  }

-- | Every open window has an identifier and every open output a name.
sessionInventory :: Session -> LiveInventory
sessionInventory s =
  LiveInventory
    (M.fromList [(WindowKey (T.pack ("id-" ++ show n)), w) | w@(W.WindowId n) <- M.keys (sessionWindows s)])
    (M.fromList [(OutputKey (100 + n), o) | o@(W.OutputId n) <- S.toList (sessionOutputs s)])

{- | Apply a step. A restart saves the core, restores it over a fresh core as
the next process does, then replays river's creation events for every open
output and window.
-}
advance :: [Int] -> Session -> PadStep -> (Session, [Intent])
advance _ s (PadEvent (EventStep _ e)) = (Session core windows' outputs', intents)
 where
  (core, intents) = drainCoreWithScratchpads definitions idHook [e] (sessionCore s)
  windows' = case e of
    WindowCreated w p -> M.insertWith (\_ old -> old) w p (sessionWindows s)
    WindowClosed w -> M.delete w (sessionWindows s)
    _ -> sessionWindows s
  outputs' = case e of
    OutputCreated o -> S.insert o (sessionOutputs s)
    OutputRemoved o -> S.delete o (sessionOutputs s)
    _ -> sessionOutputs s
advance ts s (PadInsert w)
  | M.member w (sessionWindows s) = advance ts s (PadEvent (EventStep "" (RunAction (windows (W.insertUp w)))))
  | otherwise = (s, [])
advance ts s PadRestart = (s{sessionCore = core}, intents)
 where
  inventory = sessionInventory s
  restored = fst (restoreCore inventory (saveCore inventory (sessionCore s)) (padStart ts))
  replay = map OutputCreated (S.toList (sessionOutputs s)) ++ [WindowCreated w p | (w, p) <- M.toList (sessionWindows s)]
  (core, intents) = drainCoreWithScratchpads definitions idHook replay restored

padStart :: [Int] -> CoreState Int DefaultLayout
padStart ts = configured (historyStart (EventHistory ts []))

propPadHistory :: PadHistory -> Property
propPadHistory (PadHistory ts steps) =
  checkCoverage
    . cover 20 (any (any isHidden . slots) sessions) "a hidden pad"
    . cover 20 (any (any isShown . slots) sessions) "a shown pad"
    . cover 10 (any (any isPending . slots) sessions) "a pending launch"
    . cover 5 (or [any (not . isPending) (slots before) | (before, PadRestart, _, _) <- transitions]) "a restart with an owned pad"
    . cover 5 (any (not . S.null . coreScratchpadWarnings . sessionCore) sessions) "a duplicate match"
    $ conjoin
      ( counterexample "initially" (padInvariant ts start)
          : [ counterexample ("after step " ++ show n ++ ", " ++ show step) (padInvariant ts next .&&. padTransition before step next intents)
            | (n, (before, step, next, intents)) <- zip [1 :: Int ..] transitions
            ]
      )
 where
  start = Session (padStart ts) M.empty S.empty
  sessions = scanl (\s step -> fst (advance ts s step)) start steps
  transitions = [(before, step, next, intents) | (before, step) <- zip sessions steps, let (next, intents) = advance ts before step]
  slots = M.elems . coreScratchpads . sessionCore
  isHidden = \case HiddenPad{} -> True; _ -> False
  isShown = \case ShownPad{} -> True; _ -> False
  isPending = \case LaunchPending{} -> True; _ -> False

-- | The core invariants, plus what scratchpad ownership adds to them.
padInvariant :: [Int] -> Session -> Property
padInvariant ts (Session st open _) =
  conjoin
    [ coreInvariant ts workspaces
    , counterexample "every slot names a definition" (M.keysSet (coreScratchpads st) `S.isSubsetOf` M.keysSet (coreScratchpadDefinitions st))
    , counterexample "no window has two owners" (owned === nub owned)
    , counterexample "a hidden pad is not managed, floating, fullscreen, raised, or under an op" (all detached hiddenPads)
    , counterexample "a shown pad is managed" (all (`elem` managedWindows) shownPads)
    , counterexample "pending launches have distinct generations the counter has reached" (pending === nub pending .&&. all (\g -> g >= 1 && g <= coreScratchpadGeneration st) pending)
    , counterexample "the open windows are the managed windows and the hidden pads" (sort (managedWindows ++ hiddenPads) === M.keys open)
    , counterexample "the raise order holds each float once" (sort (coreRaiseOrder st) === M.keys (coreFloating workspaces))
    , counterexample "every fullscreen window focuses its own workspace" (coreFullscreen st `S.isSubsetOf` S.fromList [W.focus s | Just s <- map W.stack (sortedWorkspaces workspaces)])
    , counterexample "syncing the pointer op again changes nothing" (syncPointerOp st === st)
    ]
 where
  workspaces = coreWorkspaces st
  managedWindows = concatMap (W.integrate' . W.stack) (sortedWorkspaces workspaces)
  owned = [w | s <- M.elems (coreScratchpads st), Just w <- [padOwner s]]
  hiddenPads = [w | HiddenPad w _ <- M.elems (coreScratchpads st)]
  shownPads = [w | ShownPad w _ <- M.elems (coreScratchpads st)]
  pending = [g | LaunchPending g <- M.elems (coreScratchpads st)]
  detached w =
    w `notElem` managedWindows
      && M.notMember w (coreFloating workspaces)
      && S.notMember w (coreFullscreen st)
      && w `notElem` coreRaiseOrder st
      && fmap opWindow (corePointerOp st) /= Just w
  padOwner = \case
    HiddenPad w _ -> Just w
    ShownPad w _ -> Just w
    LaunchPending _ -> Nothing

{- | A launch leaves an empty slot pending under its generation, and a restart
saves the same state it restored.
-}
padTransition :: Session -> PadStep -> Session -> [Intent] -> Property
padTransition before step next intents =
  conjoin
    [ counterexample "a launch fills an empty slot with its pending generation" (all launched launches .&&. map fst launches === nub (map fst launches))
    , case step of
        PadRestart ->
          let saved = saveCore inventory (sessionCore before)
           in conjoin
                [ counterexample "the saved state decodes from its encoding" (decodeRestoreState (encodeRestoreState saved) === Right saved)
                , counterexample "a restart saves the same state again" (saveCore inventory (sessionCore next) === saved)
                ]
        _ -> property True
    ]
 where
  inventory = sessionInventory before
  launches = [(n, g) | LaunchScratchpad n g _ <- intents]
  launched (n, g) = M.notMember n (coreScratchpads (sessionCore before)) && M.lookup n (coreScratchpads (sessionCore next)) == Just (LaunchPending g)
