{- | The core's workspaces across output hotplug, including the time when no
output exists. An attached state keeps an xmonad 'StackSet' unchanged; the
headless state stands in for it, since a StackSet always has a current
screen.

Every transition keeps these invariants:

* every configured workspace appears exactly once;
* every window appears in at most one workspace stack;
* current and visible screens have distinct outputs and workspaces;
* hidden workspaces have no output;
* the focused window, when present, is a member of the current workspace;
* an output waits unassigned only while no workspace is hidden.

Hotplug rules:

* The first output shows the remembered workspace. Each later output shows
  the first hidden workspace, appended after the visible screens, or waits
  unassigned in arrival order when none is hidden.
* Removing a screen's output puts its workspace at the front of the hidden
  workspaces, then pairs unassigned outputs with hidden workspaces in order.
  The first surviving screen becomes current. With no screen left the state
  goes headless and remembers the removed workspace.
* Adding a known output or removing an unknown one changes nothing.

Managing a window runs its manage hook in either state. Headless, the hook
sees the workspaces as a StackSet whose one screen shows the remembered
workspace on an output no river object can have, and the result maps back:
the current screen's workspace becomes the remembered one and every other
workspace is hidden, in order. So a hook places a window the same way whether
or not an output exists when it is created: @doShift@ to a hidden workspace
leaves it hidden until that workspace is shown.
-}
module Seki.Internal.Core.State (
  CoreState (..),
  Workspaces (..),
  HeadlessWorkspaces (..),
  WorkspaceTag (..),
  WorkspaceTagError (..),
  newCoreState,
  fromWorkspaces,
  overWorkspaces,
  asStackSet,
  onStackSet,
  addOutput,
  removeOutput,
  manageWindow,
  unmanageWindow,
  focusWindowIn,
  focusOutputIn,
  syncRaiseOrder,
  syncFullscreen,
  startPointerOp,
  applyOpInput,
  syncPointerOp,
  normalizeCore,
) where

import Control.Monad (mfilter)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Seki.Internal.Core.PointerOp (OpId, OpInput (..), OpOrigin (..), OpRequest (..), PointerOp (..), SeatId, firstOpId, nextOpId, opBox)
import Seki.Internal.Core.Scratchpad.Types (ScratchpadState (..))
import Seki.Internal.Core.StackSet (
  FloatGeom (..),
  OutputId (..),
  Screen (..),
  StackSet (..),
  WindowId,
  Workspace (..),
  delete,
  focusWindow,
  insertUp,
  member,
  peek,
  screens,
 )
import Seki.Internal.Core.StackSet qualified as StackSet

-- | Everything the core reduces events into.
data CoreState i l = CoreState
  { coreScratchpadDefinitions :: Map String (String, FloatGeom)
  , coreScratchpads :: Map String ScratchpadState
  , coreScratchpadGeneration :: Integer
  , coreScratchpadWarnings :: Set String
  , coreWorkspaces :: Workspaces i l
  , coreScreenOrder :: [OutputId]
  {- ^ river's outputs from left to right, which
  'Seki.Internal.Core.Action.screenWorkspace' counts. The policy sets it
  before each drain, since the core holds no output positions.
  -}
  , coreSpawnedOnce :: Set String
  -- ^ The commands 'Seki.Internal.Core.Action.spawnOnce' has launched.
  , coreRaiseOrder :: [WindowId]
  -- ^ Every floating window once, bottom to top. See 'syncRaiseOrder'.
  , coreFullscreen :: Set WindowId
  -- ^ The fullscreen windows. See 'syncFullscreen'.
  , corePointerOp :: Maybe PointerOp
  -- ^ At most one op, since seki drives a single seat (spec 3.6). See 'syncPointerOp'.
  , coreNextOpId :: OpId
  }
  deriving (Eq, Show)

-- | The core's workspaces, with or without outputs to show them on.
data Workspaces i l
  = HeadlessState (HeadlessWorkspaces i l)
  | -- | The outputs that have no workspace yet, in arrival order.
    AttachedState (StackSet i l) [OutputId]
  deriving (Eq, Show)

-- | Every workspace while no output exists, remembering the current one.
data HeadlessWorkspaces i l = HeadlessWorkspaces
  { headlessCurrent :: Workspace i l
  , headlessHidden :: [Workspace i l]
  , headlessFloating :: Map WindowId FloatGeom
  }
  deriving (Eq, Show)

-- | Workspace tag types whose individual tag values can be validated.
class (Eq i) => WorkspaceTag i where
  validWorkspaceTag :: i -> Bool
  validWorkspaceTag _ = True

instance WorkspaceTag Int

instance WorkspaceTag Char where
  validWorkspaceTag c = c /= '\0'

instance WorkspaceTag String where
  validWorkspaceTag tag = not (null tag) && '\0' `notElem` tag

instance WorkspaceTag Text where
  validWorkspaceTag tag = not (Text.null tag) && not (Text.any (== '\0') tag)

-- | Why a configured tag list was rejected.
data WorkspaceTagError i = NoWorkspaceTags | DuplicateWorkspaceTag i | InvalidWorkspaceTag i
  deriving (Eq, Show)

{- | Validate the configured tags and start headless on the first one, with
the rest hidden in order and every workspace empty.
-}
newCoreState :: (WorkspaceTag i) => l -> [i] -> Either (WorkspaceTagError i) (CoreState i l)
newCoreState _ [] = Left NoWorkspaceTags
newCoreState l tags@(t : ts)
  | Just invalid <- find (not . validWorkspaceTag) tags = Left (InvalidWorkspaceTag invalid)
  | Just repeated <- firstRepeat [] tags = Left (DuplicateWorkspaceTag repeated)
  | otherwise = Right (fromWorkspaces (HeadlessState (HeadlessWorkspaces (empty t) (map empty ts) Map.empty)))
 where
  empty i = Workspace i l Nothing
  firstRepeat _ [] = Nothing
  firstRepeat seen (x : xs)
    | x `elem` seen = Just x
    | otherwise = firstRepeat (x : seen) xs

-- | A core state over these workspaces with nothing else recorded yet.
fromWorkspaces :: Workspaces i l -> CoreState i l
fromWorkspaces ws = CoreState Map.empty Map.empty 0 Set.empty ws [] Set.empty [] Set.empty Nothing firstOpId

-- | Change the workspaces and keep the rest of the core state.
overWorkspaces :: (Workspaces i l -> Workspaces i l) -> CoreState i l -> CoreState i l
overWorkspaces f st = st{coreWorkspaces = f (coreWorkspaces st)}

{- | Give a new output the remembered workspace when headless, otherwise the
first hidden workspace, or leave it unassigned when none is hidden. Adding a
known output changes nothing.
-}
addOutput :: OutputId -> Workspaces i l -> Workspaces i l
addOutput o (HeadlessState (HeadlessWorkspaces c hs f)) = AttachedState (StackSet (Screen c o) [] hs f) []
addOutput o st@(AttachedState ss unassigned)
  | o `elem` map output (screens ss) || o `elem` unassigned = st
  | h : hs <- hidden ss = AttachedState ss{visible = visible ss ++ [Screen h o], hidden = hs} unassigned
  | otherwise = AttachedState ss (unassigned ++ [o])

{- | Forget an output. A removed screen's workspace becomes the first hidden
one, and unassigned outputs then take hidden workspaces in order. The first
surviving screen becomes current; with none left the state goes headless and
remembers the removed workspace. Removing an unknown output changes nothing.
-}
removeOutput :: OutputId -> Workspaces i l -> Workspaces i l
removeOutput _ st@HeadlessState{} = st
removeOutput o st@(AttachedState ss unassigned)
  | o `elem` unassigned = AttachedState ss (filter (/= o) unassigned)
  | otherwise = case break ((== o) . output) (screens ss) of
      (_, []) -> st
      (before, Screen w _ : after) ->
        let freed = w : hidden ss
            assigned = zipWith (flip Screen) unassigned freed
            n = length assigned
         in case before ++ after ++ assigned of
              [] -> HeadlessState (HeadlessWorkspaces w (hidden ss) (floating ss))
              c : vs -> AttachedState ss{current = c, visible = vs, hidden = drop n freed} (drop n unassigned)

{- | xmonad's manage: insert a window above the current workspace's focus and
focus it, then apply the manage hook's change. Headless, the remembered
current workspace takes it, so it shows when an output arrives. A window
already present anywhere changes nothing and skips the hook.
-}
manageWindow :: (StackSet i l -> StackSet i l) -> WindowId -> Workspaces i l -> Workspaces i l
manageWindow hook w = onStackSet (\ss -> if member w ss then ss else hook (insertUp w ss))

-- | The workspaces as a StackSet. Headless, its one screen shows the remembered workspace.
asStackSet :: Workspaces i l -> StackSet i l
asStackSet (AttachedState ss _) = ss
asStackSet (HeadlessState (HeadlessWorkspaces c hs fl)) = StackSet (Screen c headlessOutput) [] hs fl

-- | Change the workspaces as 'asStackSet' gives them. Headless, the current screen's workspace becomes the remembered one.
onStackSet :: (StackSet i l -> StackSet i l) -> Workspaces i l -> Workspaces i l
onStackSet f ws = case ws of
  AttachedState _ unassigned -> AttachedState ss unassigned
  HeadlessState _ -> HeadlessState (HeadlessWorkspaces (workspace (current ss)) (map workspace (visible ss) ++ hidden ss) (floating ss))
 where
  ss = f (asStackSet ws)

-- | The output headless workspaces stand on in 'asStackSet'. Wayland never allocates object id 0, so no river output has it.
headlessOutput :: OutputId
headlessOutput = OutputId 0

-- | xmonad's delete, from every workspace and the floating map, in either state.
unmanageWindow :: WindowId -> Workspaces i l -> Workspaces i l
unmanageWindow w (AttachedState ss unassigned) = AttachedState (delete w ss) unassigned
unmanageWindow w (HeadlessState (HeadlessWorkspaces c hs f)) =
  HeadlessState (HeadlessWorkspaces (remove c) (map remove hs) (Map.delete w f))
 where
  remove ws = ws{stack = stack ws >>= StackSet.filter (/= w)}

{- | Focus a window and view its workspace, making its output current. Headless
or for an unknown window, nothing changes.
-}
focusWindowIn :: (Eq i) => WindowId -> Workspaces i l -> Workspaces i l
focusWindowIn w (AttachedState ss unassigned) = AttachedState (focusWindow w ss) unassigned
focusWindowIn _ st@HeadlessState{} = st

{- | Make the screen showing this output current, keeping every workspace on
its screen. Headless, or for an unassigned or unknown output, nothing changes.
-}
focusOutputIn :: (Eq i) => OutputId -> Workspaces i l -> Workspaces i l
focusOutputIn o (AttachedState ss unassigned) =
  AttachedState (maybe ss (`StackSet.view` ss) (StackSet.lookupWorkspace o ss)) unassigned
focusOutputIn _ st@HeadlessState{} = st

-- | Focusing a tile leaves the raise order alone (M2-D02). Syncing twice changes nothing more.
syncRaiseOrder :: CoreState i l -> CoreState i l
syncRaiseOrder st = st{coreRaiseOrder = filter (not . isFocused) order ++ filter isFocused order}
 where
  (floats, focused) = case coreWorkspaces st of
    AttachedState ss _ -> (floating ss, peek ss)
    HeadlessState hw -> (headlessFloating hw, Nothing)
  kept = filter (`Map.member` floats) (coreRaiseOrder st)
  order = kept ++ filter (`notElem` kept) (Map.keys floats)
  isFocused w = Just w == focused

{- | Keep only fullscreen windows that are their own workspace's focus, shown
or hidden. So a focus change to another window on the same workspace exits
fullscreen (M2-D03), while viewing another workspace does not, and a window
that is not its workspace's focus cannot enter.
-}
syncFullscreen :: CoreState i l -> CoreState i l
syncFullscreen st = st{coreFullscreen = Set.intersection (coreFullscreen st) focuses}
 where
  focuses = Set.fromList [StackSet.focus s | Just s <- map stack allWorkspaces]
  allWorkspaces = case coreWorkspaces st of
    AttachedState ss _ -> map workspace (screens ss) ++ hidden ss
    HeadlessState hw -> headlessCurrent hw : headlessHidden hw

{- | Start an op unless one is running, the window is unmanaged, not shown,
or fullscreen, or a client asks to move or resize a tiled window (M2-D05). A
binding focuses the window. Nothing floats until the first nonzero delta, so
a binding press with no motion leaves a tile tiled, although river repeats a
zero delta with the release (M2-D07).
-}
startPointerOp :: (Eq i) => OpRequest -> CoreState i l -> CoreState i l
startPointerOp request st = case (corePointerOp st, reqShownBox request, coreWorkspaces st) of
  (Nothing, Just shown, AttachedState ss _)
    | member w ss
    , w `Set.notMember` coreFullscreen st
    , reqOrigin request == FromBinding || Map.member w (floating ss) ->
        focused
          { corePointerOp = Just (PointerOp (coreNextOpId st) (reqSeat request) w (reqKind request) shown (reqBounds request) False)
          , coreNextOpId = nextOpId (coreNextOpId st)
          }
  _ -> st
 where
  w = reqWindow request
  focused = if reqOrigin request == FromBinding then overWorkspaces (focusWindowIn w) st else st

{- | Apply input for the op river was running on the seat when the drain
began. Input for any other op, or with no river op, changes nothing.
-}
applyOpInput :: SeatId -> Maybe OpId -> OpInput -> CoreState i l -> CoreState i l
applyOpInput seat running input st = case corePointerOp st of
  Just op | opSeat op == seat && running == Just (opId op) -> case input of
    OpMoved 0 0 | not (opMoved op) -> st
    OpMoved dx dy ->
      (overWorkspaces (onStackSet (StackSet.float (opWindow op) (FloatAt (opBox op dx dy)))) st)
        { corePointerOp = Just op{opMoved = True}
        }
    OpReleased -> st{corePointerOp = Nothing}
  _ -> st

{- | Finish a change from the first state to the second: hide a deleted pad,
raise a focused float, drop fullscreen windows that no longer focus their
workspace, and end an op whose window no longer allows it. Normalizing twice
changes nothing more.
-}
normalizeCore :: CoreState i l -> CoreState i l -> CoreState i l
normalizeCore before = syncPointerOp . syncFullscreen . syncRaiseOrder . syncScratchpads before

{- | Hidden owners stay outside public StackSet operations. Deleting a shown
owner hides it. It keeps the box it still has, else the box it had before the
change, since 'delete' forgets it, else the box from its definition.
-}
syncScratchpads :: CoreState i l -> CoreState i l -> CoreState i l
syncScratchpads before st
  | Map.null (coreScratchpads st) = st
  | otherwise = (overWorkspaces (\ws -> foldl' (flip unmanageWindow) ws hiddenPads) st){coreScratchpads = slots}
 where
  slots = Map.mapWithKey sync (coreScratchpads st)
  hiddenPads = [w | HiddenPad w _ <- Map.elems slots]
  ss = asStackSet (coreWorkspaces st)
  floats = Map.union (floating ss) (floating (asStackSet (coreWorkspaces before)))
  sync name slot@(ShownPad w _)
    | not (member w ss) = HiddenPad w (Map.findWithDefault (maybe ClientSized snd (Map.lookup name (coreScratchpadDefinitions st))) w floats)
    | otherwise = slot
  sync _ slot = slot

{- | Keep the op only while its window is on a shown workspace, not fullscreen,
and floating or not yet moved. So a close, a switch that hides its workspace,
a sink after a move, or a fullscreen entry ends it. Syncing twice changes
nothing more.
-}
syncPointerOp :: CoreState i l -> CoreState i l
syncPointerOp st = st{corePointerOp = mfilter allowed (corePointerOp st)}
 where
  allowed op = case coreWorkspaces st of
    AttachedState ss _ ->
      any ((opWindow op `elem`) . StackSet.integrate' . stack . workspace) (screens ss)
        && opWindow op `Set.notMember` coreFullscreen st
        && (Map.member (opWindow op) (floating ss) || not (opMoved op))
    HeadlessState _ -> False
