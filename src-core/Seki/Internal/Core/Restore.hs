{-# LANGUAGE LambdaCase #-}

{- | The state a restart carries to the next seki process (M2-D06).

The saved form names windows by their river identifier and outputs by their
@wl_output@ global name, the two keys that survive a window-manager
reconnect. It has no 'WindowId' or 'OutputId' field, since those are wire
object ids that mean nothing to the next process. The file is a version
header followed by 'show' of a 'RestoreState'.
-}
module Seki.Internal.Core.Restore (
  WindowKey (..),
  OutputKey (..),
  SavedFloat (..),
  SavedWorkspace (..),
  RestoreState (..),
  SavedScratchpad (..),
  RestoreError (..),
  restoreVersion,
  restoreMagic,
  encodeRestoreState,
  decodeRestoreState,
  LiveInventory (..),
  saveCore,
  RestoreNote (..),
  describeRestoreNote,
  restoreCore,
) where

import Control.Monad (mfilter)
import Data.Foldable (find, toList)
import Data.Function (on)
import Data.List (nubBy, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Traversable (mapAccumL)
import Seki.Internal.Core.Geometry (OutputRect (..), Point (..), mkRect, mkSize, rectHeight, rectWidth, rectX, rectY)
import Seki.Internal.Core.Restore.Legacy qualified as Legacy
import Seki.Internal.Core.Restore.Types
import Seki.Internal.Core.Scratchpad (ownedWindow)
import Seki.Internal.Core.Scratchpad.Types (ScratchpadState (..))
import Seki.Internal.Core.StackSet (FloatGeom (..), OutputId, Screen (..), StackSet (..), WindowId, Workspace (..), mapMaybeStack)
import Seki.Internal.Core.StackSet qualified as W
import Seki.Internal.Core.State (CoreState (..), HeadlessWorkspaces (..), Workspaces (..), fromWorkspaces, manageWindow, normalizeCore, overWorkspaces, unmanageWindow)
import Text.Read (readMaybe)

-- | Why a saved file was not used. Either way seki starts fresh.
data RestoreError = RestoreUnknownVersion String | RestoreUnreadable
  deriving (Eq, Show)

restoreVersion :: Int
restoreVersion = 2

-- | The header line @seki-restore 2@, then 'show' of the state.
encodeRestoreState :: (Show i) => RestoreState i -> String
encodeRestoreState st = header ++ "\n" ++ show st

{- | Read a file written by 'encodeRestoreState'. A header naming another
version is 'RestoreUnknownVersion', and anything else that does not read is
'RestoreUnreadable'.
-}
decodeRestoreState :: (Read i) => String -> Either RestoreError (RestoreState i)
decodeRestoreState text = case break (== '\n') text of
  (line, '\n' : body)
    | ["seki-restore", version] <- words line ->
        case version of
          "2" -> maybe (Left RestoreUnreadable) Right (readMaybe body)
          "1" -> case readMaybe body of
            Nothing -> Left RestoreUnreadable
            Just old -> Right (RestoreState (Legacy.savedWorkspaces old) (Legacy.savedFloats old) (Legacy.savedFullscreen old) (Legacy.savedSpawnedOnce old) [])
          _ -> Left (RestoreUnknownVersion version)
  _ -> Left RestoreUnreadable

-- | How every state file starts, whatever its version.
restoreMagic :: String
restoreMagic = "seki-restore "

header :: String
header = restoreMagic ++ show restoreVersion

{- | The keys the live session knows when restore applies or the state is
saved: windows that have an identifier and outputs that have a @wl_output@
name. The runtime builds it, so the core never sees wire types.
-}
data LiveInventory = LiveInventory
  { liveWindows :: Map WindowKey WindowId
  , liveOutputs :: Map OutputKey OutputId
  }
  deriving (Eq, Show)

{- | Key the state by the inventory. A window with no identifier is left out
and gets normal placement after the restart, and a screen whose output has
no name is saved as hidden.
-}
saveCore :: (Show l) => LiveInventory -> CoreState i l -> RestoreState i
saveCore inventory st =
  RestoreState
    { savedWorkspaces = [SavedWorkspace (tag w) (o >>= (`Map.lookup` outputKeys)) (show (layout w)) (stack w >>= mapMaybeStack (`Map.lookup` windowKeys)) | (w, o) <- shownOn]
    , savedFloats = [(k, savedFloat geom) | w <- coreRaiseOrder st, Just geom <- [Map.lookup w floats], Just k <- [Map.lookup w windowKeys]]
    , savedFullscreen = Set.fromList (mapMaybe (`Map.lookup` windowKeys) (Set.toList (coreFullscreen st)))
    , savedScratchpads = mapMaybe savePad (Map.toList (coreScratchpads st))
    , savedSpawnedOnce = coreSpawnedOnce st
    }
 where
  windowKeys = invert (liveWindows inventory)
  outputKeys = invert (liveOutputs inventory)
  invert m = Map.fromList [(v, k) | (k, v) <- Map.toList m]
  (shownOn, floats) = case coreWorkspaces st of
    AttachedState ss _ -> ([(workspace s, Just (output s)) | s <- current ss : visible ss] ++ [(w, Nothing) | w <- hidden ss], floating ss)
    HeadlessState (HeadlessWorkspaces c hs f) -> ([(w, Nothing) | w <- c : hs], f)
  savePad (name, slot) = do
    w <- ownedWindow slot
    key <- Map.lookup w windowKeys
    case slot of
      HiddenPad _ geom -> Just (SavedScratchpad name key True (savedFloat geom) Nothing)
      ShownPad _ prior -> Just (SavedScratchpad name key False (savedFloat (Map.findWithDefault ClientSized w floats)) (prior >>= (`Map.lookup` windowKeys)))
      _ -> Nothing
  savedFloat ClientSized = SavedClientSized
  savedFloat (FloatAt (OutputRect r)) = SavedFloatAt (rectX r) (rectY r) (rectWidth r) (rectHeight r)

-- | What restore changed from the saved form, one log line each.
data RestoreNote i
  = -- | Saved but no longer configured: its windows go through the manage hook.
    TagDropped i
  | -- | Configured but not saved: it starts empty with the configured layout.
    TagAdded i
  | -- | The saved layout did not read as the configured layout type.
    LayoutFallback i
  | -- | No live output has this name, so its workspace stays hidden.
    OutputUnknown OutputKey
  | -- | This many saved windows are gone.
    WindowsGone Int
  | -- | The saved box was not a valid rectangle, so the float lets its client pick its size.
    FloatBoxInvalid WindowKey
  deriving (Eq, Show)

describeRestoreNote :: (Show i) => RestoreNote i -> String
describeRestoreNote = \case
  TagDropped t -> "workspace " <> show t <> " is no longer configured; its windows are placed as new windows"
  TagAdded t -> "workspace " <> show t <> " was not saved and starts empty"
  LayoutFallback t -> "the saved layout of workspace " <> show t <> " does not read as the configured layout type; using the configured layout"
  OutputUnknown (OutputKey n) -> "no output has wl_output name " <> show n <> "; its workspace stays hidden"
  WindowsGone n -> show n <> " saved windows are gone"
  FloatBoxInvalid (WindowKey k) -> "the saved float box of window " <> show k <> " is invalid; its client picks its size"

{- | Rebuild the core over a fresh one, whose workspaces supply the configured
tags and layout. Total: any saved state, including a hand-edited one with
repeated keys, tags, or outputs, yields a core that keeps every core
invariant, since the first claim of a tag, window, or output wins.

A workspace that was shown, or that a headless session remembered, gives its
place to the first configured workspace not already shown when its own tag is
no longer configured. The saved form does not record the configured order, so
the position of the old tag is unknown here.

Saved windows with no live window are dropped here, since no close event
would ever remove them. The next drain's creation events then change nothing
for restored windows and outputs, while every other window is placed
normally, its manage hook included.
-}
restoreCore :: (Eq i, Read l) => LiveInventory -> RestoreState i -> CoreState i l -> (CoreState i l, [RestoreNote i])
restoreCore inventory saved fresh = (normalizeCore restored restoredPads, walkNotes ++ map TagAdded added ++ gone ++ boxNotes ++ padBoxNotes)
 where
  restoredPads = fst (foldl' restorePad (restored, Set.empty) (savedScratchpads saved))
  padBoxNotes = [FloatBoxInvalid key | SavedScratchpad _ key _ geom _ <- savedScratchpads saved, floatGeom geom == Nothing]
  setFloat w geom = overWorkspaces $ \ws -> case ws of
    AttachedState ss waiting -> AttachedState (W.float w geom ss) waiting
    HeadlessState h -> HeadlessState h{headlessFloating = Map.insert w geom (headlessFloating h)}
  restorePad (st, seen) (SavedScratchpad name key isHidden savedGeom prior) = case Map.lookup key (liveWindows inventory) of
    Just w
      | w `Set.notMember` seen && Map.notMember name (coreScratchpads st) ->
          let geom = maybe ClientSized id (floatGeom savedGeom)
              reinserted = overWorkspaces (manageWindow id w) st
              released = setFloat w geom reinserted
              hasWorkspace = w `Set.member` restoredWindows
              shownBase = if hasWorkspace then st else reinserted
              shown = case (floatGeom savedGeom, hasWorkspace) of
                (Just valid@(FloatAt _), _) -> setFloat w valid shownBase
                (_, True) -> st
                (_, False) -> case lookup key (savedFloats saved) of
                  Just fallback -> setFloat w (maybe ClientSized id (floatGeom fallback)) shownBase
                  Nothing -> shownBase
              previous = prior >>= (`Map.lookup` liveWindows inventory)
              next = case Map.lookup name (coreScratchpadDefinitions fresh) of
                Nothing -> if isHidden then released else shown
                Just _ ->
                  if isHidden
                    then (overWorkspaces (unmanageWindow w) st){coreScratchpads = Map.insert name (HiddenPad w geom) (coreScratchpads st)}
                    else shown{coreScratchpads = Map.insert name (ShownPad w previous) (coreScratchpads shown)}
           in (next, Set.insert w seen)
    _ -> (st, seen)
  configured = case coreWorkspaces fresh of
    AttachedState ss _ -> map workspace (current ss : visible ss) ++ hidden ss
    HeadlessState (HeadlessWorkspaces c hs _) -> c : hs
  (claims, slots, walkNotes) = foldl' place (Claims [] Set.empty Set.empty, [], []) (zip (True : repeat False) (savedWorkspaces saved))
  place (cl, acc, notes) (isFirst, sw) = case find ((== savedTag sw) . tag) configured of
    Just base
      | savedTag sw `notElem` claimedTags cl ->
          let (windowClaims, marked) = maybe (claimedWindows cl, Nothing) (fmap Just . mapAccumL claimWindow (claimedWindows cl)) (savedStack sw)
              (l, layoutNotes) = maybe (layout base, [LayoutFallback (savedTag sw)]) (,[]) (readMaybe (savedLayout sw))
              outputNotes = [OutputUnknown k | Just k <- [savedOutput sw], Map.notMember k (liveOutputs inventory)]
           in ( Claims (savedTag sw : claimedTags cl) windowClaims outputClaims
              , acc ++ [(Just (Workspace (savedTag sw) l (marked >>= mapMaybeStack id)), shownOn)]
              , notes ++ layoutNotes ++ outputNotes
              )
    Just _ -> (cl, acc, notes)
    Nothing -> (cl{claimedOutputs = outputClaims}, acc ++ [(Nothing, shownOn) | isFirst || isJust (savedOutput sw)], notes ++ [TagDropped (savedTag sw)])
   where
    shownOn = mfilter (`Set.notMember` claimedOutputs cl) (savedOutput sw >>= (`Map.lookup` liveOutputs inventory))
    outputClaims = maybe id Set.insert shownOn (claimedOutputs cl)
  claimWindow claimed k = case Map.lookup k (liveWindows inventory) of
    Just w | w `Set.notMember` claimed -> (Set.insert w claimed, Just w)
    _ -> (claimed, Nothing)
  added = [tag w | w <- configured, tag w `notElem` claimedTags claims]
  sameTag a b = tag a == tag b
  placed = mapMaybe fst slots
  rebuilt = [fromMaybe w{stack = Nothing} (find (sameTag w) placed) | w <- configured]
  unshown = [w | w <- rebuilt, not (any (sameTag w) [v | (Just v, Just _) <- slots])]
  filled = catMaybes (snd (mapAccumL fill unshown slots))
  fill (w : ws) (Nothing, o) = (ws, Just (w, o))
  fill ws (slot, o) = (ws, (,o) <$> slot)
  (onOutput, offOutput) = partition (isJust . snd) filled
  everyWorkspace = nubBy (sameTag `on` fst) (onOutput ++ offOutput ++ map (,Nothing) rebuilt)
  gone = [WindowsGone n | let n = Set.size (Set.filter (`Map.notMember` liveWindows inventory) savedKeys), n > 0]
  savedKeys = Set.fromList (concatMap (maybe [] toList . savedStack) (savedWorkspaces saved))
  restoredWindows = claimedWindows claims
  (floats, boxNotes) = foldl' addFloat ([], []) (savedFloats saved)
  addFloat (fs, notes) (k, f) = case Map.lookup k (liveWindows inventory) of
    Just w | w `Set.member` restoredWindows && w `notElem` map fst fs -> case floatGeom f of
      Just geom -> (fs ++ [(w, geom)], notes)
      Nothing -> (fs ++ [(w, ClientSized)], notes ++ [FloatBoxInvalid k])
    _ -> (fs, notes)
  floatGeom SavedClientSized = Just ClientSized
  floatGeom (SavedFloatAt x y width height) = either (const Nothing) (Just . FloatAt . OutputRect) (mkSize width height >>= mkRect (Point x y))
  floatMap = Map.fromList floats
  workspaces' = case [(w, o) | (w, Just o) <- everyWorkspace] of
    (c, o) : vs -> AttachedState (StackSet (Screen c o) [Screen w o' | (w, o') <- vs] [w | (w, Nothing) <- everyWorkspace] floatMap) []
    [] -> case map fst everyWorkspace of
      c : hs -> HeadlessState (HeadlessWorkspaces c hs floatMap)
      [] -> coreWorkspaces fresh
  restored =
    (fromWorkspaces workspaces')
      { coreScratchpadDefinitions = coreScratchpadDefinitions fresh
      , coreSpawnedOnce = savedSpawnedOnce saved
      , coreRaiseOrder = map fst floats
      , coreFullscreen = Set.fromList [w | k <- Set.toList (savedFullscreen saved), Just w <- [Map.lookup k (liveWindows inventory)], w `Set.member` restoredWindows]
      }

-- | What earlier saved workspaces have taken.
data Claims i = Claims
  { claimedTags :: [i]
  , claimedWindows :: Set WindowId
  , claimedOutputs :: Set OutputId
  }
