{-# LANGUAGE LambdaCase #-}

{- | Reconcile pure selections against river's dimensions reports.

Every proposal records the inventory revision at submission. A newer report
settles it even when the accepted size differs or repeats the previous size.
River supplies no proposal correlation identifier.

A tile gets all four tiled edges and a float none. A float with no stored box
is proposed zero by zero, so its client picks its size, and every render
centers whatever size the client last committed. That size never becomes
stored geometry, so the window stays centered when its client resizes it.

A shown tile sits at its tile's top-left at the size its client last
committed, even while a newer proposal is pending. Under 'Crop' every such
render also sets a content clip box equal to the tile's content box, so
neither content nor border leaves the tile. 'Tolerate' never clips, and
proposes the tile clamped to the window's dimensions hint (M2-D04).

A fullscreen placement is river's native fullscreen. Each window remembers
what river and its client were last told, so entering, moving to another
output, and exiting each send only the requests that differ, in one manage
sequence. Entering drops the window's proposal state, so @dimensions@ while
fullscreen settle nothing and exit always proposes the tile or float again
(M2-D03). A hidden fullscreen window keeps what river and its client were
told, so a workspace switch sends no fullscreen request, and the window
covers no output because it is hidden. River exits fullscreen by itself when
the output is removed, so such a window is only sent @fullscreen@ for the
the output that later shows it, or informed if it leaves the set.

A pointer op is reconciled per seat the same way: the scene names the op river
should run, and each seat remembers the op river runs, so a manage sequence
sends @op_start_pointer@ or @op_end@ only where they differ. River keeps an op
until the sequence carrying @op_end@ finishes and ignores a start in it
(M2-D07), so replacing an op ends it in one sequence and starts the next one
in the following sequence. A window under a resize op is informed of the
resize before its first proposal, and every render anchors its committed size
at the far edges of the dragged ones.
-}
module Seki.Run.Reconcile (
  ReconcileState,
  emptyReconcileState,
  reconcileManage,
  reconcileRender,
  reconciledBoxes,
  reconciledOps,
  clampToHint,
) where

import Control.Monad (unless, when)
import Data.Either (fromRight)
import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Seki.Internal.Core.Geometry (Point (..), Rect, Size, mkRect, mkSize, rectHeight, rectOrigin, rectSize, rectWidth, rectX, rectY, sizeHeight, sizeWidth)
import Seki.Internal.Core.Layout (SizePolicy (..))
import Seki.Internal.Core.PointerOp (HEdge (..), OpId, ResizeEdges (..), SeatId (..), VEdge (..))
import Seki.Internal.Core.Scene (BorderColor (..), DesiredScene (..), Placement (..), SceneStyle (..), placementShown, stackWindows)
import Seki.Internal.Core.StackSet (OutputId (..), WindowId (..))
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Run.Backdrop (RiverOutputBackdrop (..))
import Seki.Run.Inventory (RiverDimensionsHint (..), RiverInventory, RiverOutputState (..), RiverSize (..), RiverWindowState (..), lookupRiverOutput, lookupRiverWindow, riverInventoryOutputs, riverInventoryWindows)
import Seki.Run.Phase (ManageM, RenderM, attachSurfaceBuffer, clearFocus, commitSurface, endPointerOp, exitWindowFullscreen, focusWindow, fullscreenWindow, hideWindow, informResizeEnd, informResizeStart, informWindowFullscreen, informWindowNotFullscreen, placeNodeBottom, placeNodeTop, proposeWindowDimensions, setDefaultLayerShellOutput, setNodePosition, setViewportDestination, setWindowBorders, setWindowCapabilities, setWindowContentClipBox, setWindowTiled, showWindow, startPointerOp, syncShellSurfaceNextCommit, useWindowSsd)
import Seki.Run.Runtime (RenderOutcome (..), RiverLayerFocus (..), RiverRuntimeSnapshot (..), RiverSeatBindings (..))
import Seki.Wire.Connection.ObjectTable (Object, objectId)
import Seki.Wire.Types (ObjectId, mkObjectId, objectIdValue)

data Proposal = NoProposal | AwaitingDimensions Size Integer deriving (Eq, Show)

-- | What river and the window's client were last told about fullscreen.
data FullscreenApplied
  = Windowed
  | FullscreenOn (Object River.RiverOutputV1)
  | -- | River dropped fullscreen with its output, and the client still believes it is fullscreen.
    Released
  deriving (Eq, Show)

-- | What a placement asks of fullscreen: none, whatever river and the client already have, or covering this output.
data FullscreenGoal = NotFullscreen | KeepFullscreen | CoverOutput (Object River.RiverOutputV1)

{- | What a render shows: nothing, a settled box with the content clip box it
needs ('Nothing' disables clipping), or river's fullscreen cover.
-}
data RenderTarget = Hidden | ShownAt Rect (Maybe Size) | Covering deriving (Eq, Show)

data Applied = Applied
  { appliedWindow :: Object River.RiverWindowV1
  , initialized :: Bool
  , tiled :: River.RiverWindowV1EdgesFlags
  , proposal :: Proposal
  , fullscreen :: FullscreenApplied
  , settledRequest :: Maybe Size
  , actual :: Maybe Size
  , appliedRect :: Maybe Rect
  , appliedClip :: Maybe Size
  -- ^ The content clip box river has, 'Nothing' while disabled as river starts.
  , appliedColor :: Maybe BorderColor
  , appliedBorderWidth :: Maybe Int32
  , appliedShown :: Maybe Bool
  , informedResize :: Bool
  -- ^ Whether the client was told of an interactive resize and not yet of its end.
  }
  deriving (Eq, Show)

-- | The seat, its layer focus revision, the focus seki last sent, whether it overrode layer focus, and the op river runs.
data SeatApplied = SeatApplied (Object River.RiverSeatV1) Integer (Maybe (Maybe WindowId)) Bool (Maybe OpId) deriving (Eq, Show)

-- | What river last received for one output's transparent backdrop shell surface.
data BackdropApplied = BackdropApplied
  { appliedBackdrop :: RiverOutputBackdrop
  , appliedBackdropPlaced :: Bool
  , appliedBackdropPosition :: Maybe Point
  , appliedBackdropSize :: Maybe Size
  }
  deriving (Eq, Show)

data ReconcileState = ReconcileState (Map WindowId Applied) (Map ObjectId SeatApplied) [Object River.RiverNodeV1] (Map ObjectId BackdropApplied) deriving (Eq, Show)
emptyReconcileState :: ReconcileState
emptyReconcileState = ReconcileState Map.empty Map.empty [] Map.empty

-- | Each window's content box as last rendered, less what its content clip box hides.
reconciledBoxes :: ReconcileState -> Map WindowId Rect
reconciledBoxes (ReconcileState applied _ _ _) = Map.mapMaybe shownBox applied
 where
  shownBox a = do
    r <- appliedRect a
    pure $ case appliedClip a of
      Nothing -> r
      Just c -> fromRight r (mkSize (min (rectWidth r) (sizeWidth c)) (min (rectHeight r) (sizeHeight c)) >>= mkRect (rectOrigin r))

-- | The op river runs on each seat: what seki last sent, not what the core wants.
reconciledOps :: ReconcileState -> Map SeatId OpId
reconciledOps (ReconcileState _ seats _ _) = Map.fromList [(seatIdOf seat, op) | SeatApplied seat _ _ _ (Just op) <- Map.elems seats]

seatIdOf :: Object River.RiverSeatV1 -> SeatId
seatIdOf = SeatId . objectIdValue . objectId

fresh :: RiverWindowState -> Applied
fresh window = Applied (riverWindowObject window) False River.RiverWindowV1EdgesFlagsNone NoProposal Windowed Nothing Nothing Nothing Nothing Nothing Nothing Nothing False

windowIdOf :: RiverWindowState -> WindowId
windowIdOf = WindowId . objectIdValue . objectId . riverWindowObject

liveStates :: RiverRuntimeSnapshot -> Map WindowId Applied -> Map WindowId Applied
liveStates snapshot old = Map.fromList [(windowIdOf w, release (settle w (previous w))) | w <- riverInventoryWindows inventory]
 where
  inventory = riverRuntimeInventory snapshot
  previous w = case Map.lookup (windowIdOf w) old of
    Just applied | appliedWindow applied == riverWindowObject w -> applied
    _ -> fresh w
  settle w a = case proposal a of
    AwaitingDimensions requested revision | riverWindowDimensionsRevision w > revision -> a{proposal = NoProposal, settledRequest = Just requested, actual = observed w}
    NoProposal -> a{actual = observed w}
    _ -> a
  observed w = riverWindowDimensions w >>= \(RiverSize width height) -> either (const Nothing) Just (mkSize width height)
  release a = case fullscreen a of
    FullscreenOn o | (riverOutputObject <$> lookupRiverOutput (objectId o) inventory) /= Just o -> a{fullscreen = Released}
    _ -> a

reconcileManage :: Bool -> DesiredScene -> RiverRuntimeSnapshot -> ReconcileState -> (ReconcileState, ManageM ())
reconcileManage reclaim scene snapshot (ReconcileState old oldSeats stacking backdrops) = (ReconcileState managed seats stacking backdrops, plan)
 where
  inventory = riverRuntimeInventory snapshot
  states = liveStates snapshot old
  windows = riverInventoryWindows inventory
  desired w = Map.findWithDefault Omitted (windowIdOf w) (sceneWindows scene)
  needsProposal w a = case (desired w, proposal a) of
    (placement, NoProposal) | Just size <- proposalSize w placement -> settledRequest a /= Just size
    _ -> False
  proposed = Map.fromList [(windowIdOf w, ()) | w <- windows, needsProposal w (states Map.! windowIdOf w)]
  fullscreenGoal w = case desired w of
    Fullscreen (OutputId o) -> maybe NotFullscreen (CoverOutput . riverOutputObject) (mkObjectId o >>= (`lookupRiverOutput` inventory))
    HiddenFullscreen -> KeepFullscreen
    _ -> NotFullscreen
  transitions = Map.fromList [(windowIdOf w, fullscreenTransition (riverWindowObject w) (fullscreen (states Map.! windowIdOf w)) (fullscreenGoal w)) | w <- windows]
  resizes = Map.fromList [(windowIdOf w, resizeTransition (riverWindowObject w) (informedResize (states Map.! windowIdOf w)) (desired w)) | w <- windows]
  update w =
    let a = states Map.! windowIdOf w
        next =
          a
            { initialized = True
            , tiled = tiledEdges (desired w) (tiled a)
            , proposal = case proposalSize w (desired w) of
                Just size | Map.member (windowIdOf w) proposed -> AwaitingDimensions size (riverWindowDimensionsRevision w)
                _ -> proposal a
            , fullscreen = fst (transitions Map.! windowIdOf w)
            , informedResize = fst (resizes Map.! windowIdOf w)
            }
     in case fullscreen next of
          FullscreenOn _ -> next{proposal = NoProposal, settledRequest = Nothing}
          _ -> next
  managed = Map.fromList [(windowIdOf w, update w) | w <- windows]
  eligible w = case (Map.lookup w states, Map.lookup w (sceneWindows scene)) of
    (Just a, Just placement)
      | placementShown placement ->
          appliedShown a == Just True
            && case placement of
              Fullscreen _ -> case fullscreen (managed Map.! w) of
                FullscreenOn _ -> True
                _ -> False
              _ -> isJust (settledRequest a)
    _ -> False
  focus = sceneFocus scene >>= \w -> if eligible w then Just w else Nothing
  seatSteps = map seatStep (riverRuntimeSeatBindings snapshot)
  seats = Map.fromList [(identifier, value) | (identifier, value, _, _) <- seatSteps]
  seatStep seat = (identifier, SeatApplied (riverBindingsSeat seat) revision nextFocus overridden nextOp, request, opRequest)
   where
    identifier = objectId (riverBindingsSeat seat)
    revision = riverSeatFocusRevision seat
    previous = Map.lookup identifier oldSeats
    (lastFocus, reclaimed) = case previous of
      Just (SeatApplied handle r f override _) | handle == riverBindingsSeat seat && r == revision -> (f, override)
      _ -> (Nothing, False)
    (nextOp, opRequest) = opTransition (riverBindingsSeat seat) (appliedOpOf oldSeats seat) (desiredOpOf scene seat)
    layer = riverSeatLayerFocus seat
    allowed = layer == RiverLayerFocusNone || (layer == RiverLayerFocusNonExclusive && (reclaim || reclaimed))
    send = allowed && (lastFocus /= Just focus || (reclaim && layer == RiverLayerFocusNonExclusive && not reclaimed))
    nextFocus = if send then Just focus else lastFocus
    overridden = reclaimed || (send && layer == RiverLayerFocusNonExclusive)
    request
      | not send = pure ()
      | otherwise = case focus >>= lookupWindow inventory of
          Just w -> focusWindow (riverBindingsSeat seat) (riverWindowObject w)
          Nothing -> clearFocus (riverBindingsSeat seat)
  initialize w = unless (initialized (states Map.! windowIdOf w)) $ do
    useWindowSsd (riverWindowObject w)
    setWindowCapabilities (riverWindowObject w) River.RiverWindowV1CapabilitiesFlagsFullscreen
  applyTiled w =
    let current = tiled (states Map.! windowIdOf w)
        edges = tiledEdges (desired w) current
     in when (edges /= current) (setWindowTiled (riverWindowObject w) edges)
  propose w = case proposalSize w (desired w) of
    Just size
      | Map.member (windowIdOf w) proposed ->
          proposeWindowDimensions (riverWindowObject w) (sizeWidth size) (sizeHeight size)
    _ -> pure ()
  plan = do
    mapM_ initialize windows
    mapM_ (snd . (transitions Map.!) . windowIdOf) windows
    mapM_ applyTiled windows
    mapM_ (snd . (resizes Map.!) . windowIdOf) windows
    mapM_ propose windows
    mapM_ setDefaultLayerShellOutput currentOutput
    mapM_ (\(_, _, request, _) -> request) seatSteps
    mapM_ (\(_, _, _, request) -> request) seatSteps
  currentOutput = sceneOutput scene >>= \(OutputId o) -> mkObjectId o >>= (`lookupRiverOutput` inventory) >>= riverOutputLayerShell

reconcileRender :: SceneStyle -> DesiredScene -> RiverRuntimeSnapshot -> ReconcileState -> (ReconcileState, RenderM RenderOutcome)
reconcileRender style scene snapshot (ReconcileState old seats oldStacking oldBackdrops) = (ReconcileState rendered seats stacking nextBackdrops, plan)
 where
  inventory = riverRuntimeInventory snapshot
  states = liveStates snapshot old
  windows = riverInventoryWindows inventory
  layerOwns seat = case Map.lookup (objectId (riverBindingsSeat seat)) seats of
    Just (SeatApplied handle revision _ override _) | handle == riverBindingsSeat seat && revision == riverSeatFocusRevision seat -> riverSeatLayerFocus seat /= RiverLayerFocusNone && not override
    _ -> riverSeatLayerFocus seat /= RiverLayerFocusNone
  layerFocused = any layerOwns (riverRuntimeSeatBindings snapshot)
  color w
    | not layerFocused && sceneFocus scene == Just w = sceneFocusedColor style
    | otherwise = sceneUnfocusedColor style
  settledTargetRect w a = do
    placement <- Map.lookup (windowIdOf w) (sceneWindows scene)
    _ <- settledRequest a
    size <- actual a
    _ <- riverWindowNode w
    origin <- topLeft placement size
    either (const Nothing) Just (mkRect origin size)
  target w a = case (Map.lookup (windowIdOf w) (sceneWindows scene), fullscreen a, riverWindowNode w) of
    (Just Fullscreen{}, FullscreenOn _, Just _) -> Covering
    (placement, _, _) -> maybe Hidden (`ShownAt` (placement >>= contentClip)) (settledTargetRect w a)
  targets = Map.fromList [(windowIdOf w, target w (states Map.! windowIdOf w)) | w <- windows]
  update w =
    let wid = windowIdOf w
        a = states Map.! wid
     in case targets Map.! wid of
          ShownAt rect clip -> a{appliedRect = Just rect, appliedClip = clip, appliedShown = Just True, appliedColor = Just (color wid), appliedBorderWidth = Just borderWidth}
          t -> a{appliedRect = Nothing, appliedShown = Just (t == Covering)}
  stableOrder = sceneWindowOrder scene ++ [windowIdOf w | w <- windows, windowIdOf w `notElem` sceneWindowOrder scene]
  liveOrder = [w | w <- stableOrder, Just window <- [lookupWindow inventory w], Just _ <- [riverWindowNode window]]
  shownWindows = [w | w <- liveOrder, Just t <- [Map.lookup w targets], t /= Hidden]
  covering = [w | w <- liveOrder, Map.lookup w targets == Just Covering]
  parents = Map.fromList [(windowIdOf w, WindowId . objectIdValue <$> riverWindowParent w) | w <- windows]
  stacking =
    mapMaybe (\wid -> lookupWindow inventory wid >>= riverWindowNode) $
      stackWindows liveOrder (sceneRaiseOrder scene) covering shownWindows (sceneFocus scene) parents
  rendered = Map.fromList [(windowIdOf w, update w) | w <- windows]
  changedFocusVisibility = case sceneFocus scene of
    Nothing -> False
    Just w -> (appliedShown =<< Map.lookup w states) /= Just True && (appliedShown =<< Map.lookup w rendered) == Just True
  focusRecovery = any needsFocus (riverRuntimeSeatBindings snapshot)
  needsFocus seat = case Map.lookup (objectId (riverBindingsSeat seat)) seats of
    Just (SeatApplied handle revision previous override _)
      | handle == riverBindingsSeat seat
      , revision == riverSeatFocusRevision seat
      , riverSeatLayerFocus seat == RiverLayerFocusNone || override -> case sceneFocus scene of
          Just w | Just a <- Map.lookup w rendered, appliedShown a == Just True -> previous /= Just (Just w)
          _ -> False
    _ -> False
  superseded =
    any
      ( \w -> case (Map.lookup (windowIdOf w) (sceneWindows scene), proposal (states Map.! windowIdOf w)) of
          (Just placement, NoProposal) | Just size <- proposalSize w placement -> settledRequest (states Map.! windowIdOf w) /= Just size
          _ -> False
      )
      windows
  opPending = any (\seat -> appliedOpOf seats seat /= desiredOpOf scene seat) (riverRuntimeSeatBindings snapshot)
  borderWidth = max 0 (sceneBorderWidth style)
  position w = case targets Map.! windowIdOf w of
    ShownAt rect _
      | appliedRect (states Map.! windowIdOf w) /= Just rect ->
          mapM_ (\node -> setNodePosition node (rectX rect) (rectY rect)) (riverWindowNode w)
    _ -> pure ()
  clipping w = case targets Map.! windowIdOf w of
    ShownAt _ clip
      | appliedClip (states Map.! windowIdOf w) /= clip ->
          setWindowContentClipBox (riverWindowObject w) 0 0 (maybe 0 sizeWidth clip) (maybe 0 sizeHeight clip)
    _ -> pure ()
  borders w = when changed $ do
    let BorderColor r g b alpha = color wid
    setWindowBorders (riverWindowObject w) (River.RiverWindowV1EdgesFlags 15) borderWidth r g b alpha
   where
    wid = windowIdOf w
    previous = states Map.! wid
    changed =
      isShownAt (targets Map.! wid)
        && (appliedColor previous /= Just (color wid) || appliedBorderWidth previous /= Just borderWidth)
  visibility w =
    unless (appliedShown (states Map.! windowIdOf w) == Just shown) $
      (if shown then showWindow else hideWindow) (riverWindowObject w)
   where
    shown = targets Map.! windowIdOf w /= Hidden
  backdropSteps = mapMaybe (reconcileBackdrop oldBackdrops) (riverInventoryOutputs inventory)
  nextBackdrops = Map.fromList [(ident, applied) | (ident, applied, _) <- backdropSteps]
  plan = do
    mapM_ position windows
    mapM_ clipping windows
    mapM_ (\(_, _, request) -> request) backdropSteps
    unless (stacking == oldStacking) $
      mapM_ placeNodeTop stacking
    mapM_ borders windows
    mapM_ visibility windows
    pure (RenderOutcome (changedFocusVisibility || focusRecovery || superseded || opPending))

reconcileBackdrop :: Map ObjectId BackdropApplied -> RiverOutputState -> Maybe (ObjectId, BackdropApplied, RenderM ())
reconcileBackdrop oldBackdrops output = do
  backdrop <- riverOutputBackdrop output
  let ident = objectId (riverOutputObject output)
      previous = case Map.lookup ident oldBackdrops of
        Just applied | appliedBackdrop applied == backdrop -> applied
        _ -> BackdropApplied backdrop False Nothing Nothing
      desired = do
        rect <- riverOutputUsableArea output
        if rectWidth rect > 0 && rectHeight rect > 0 then Just rect else Nothing
  pure $ case desired of
    Just rect ->
      let pos = rectOrigin rect
          sz = rectSize rect
          needsPlace = not (appliedBackdropPlaced previous)
          needsPos = appliedBackdropPosition previous /= Just pos
          needsCommit = appliedBackdropSize previous /= Just sz
          next =
            previous
              { appliedBackdropPlaced = True
              , appliedBackdropPosition = Just pos
              , appliedBackdropSize = Just sz
              }
          request = do
            when needsPlace (placeNodeBottom (backdropNode backdrop))
            when needsPos (setNodePosition (backdropNode backdrop) (pointX pos) (pointY pos))
            when needsCommit $ do
              syncShellSurfaceNextCommit (backdropShellSurface backdrop)
              attachSurfaceBuffer (backdropSurface backdrop) (Just (backdropBuffer backdrop)) 0 0
              setViewportDestination (backdropViewport backdrop) (sizeWidth sz) (sizeHeight sz)
              commitSurface (backdropSurface backdrop)
       in (ident, next, request)
    Nothing ->
      let wasMapped = isJust (appliedBackdropSize previous)
          next = previous{appliedBackdropSize = Nothing}
          request =
            when wasMapped $ do
              syncShellSurfaceNextCommit (backdropShellSurface backdrop)
              attachSurfaceBuffer (backdropSurface backdrop) Nothing 0 0
              setViewportDestination (backdropViewport backdrop) (-1) (-1)
              commitSurface (backdropSurface backdrop)
       in (ident, next, request)

isShownAt :: RenderTarget -> Bool
isShownAt = \case
  ShownAt _ _ -> True
  _ -> False

-- | A 'Crop' tile clips its content to the tile's content box; nothing else clips.
contentClip :: Placement -> Maybe Size
contentClip = \case
  Placed Crop r -> Just (rectSize r)
  _ -> Nothing

{- | Move what river and the client believe toward the goal: enter with both
requests, follow a moved workspace with @fullscreen@ alone, and exit with
both unless river already exited when the output went away. A hidden window
keeps its state, so one that asked while hidden enters when shown.
-}
fullscreenTransition :: Object River.RiverWindowV1 -> FullscreenApplied -> FullscreenGoal -> (FullscreenApplied, ManageM ())
fullscreenTransition window applied goal = case (applied, goal) of
  (_, KeepFullscreen) -> (applied, pure ())
  (FullscreenOn current, CoverOutput o) | current == o -> (applied, pure ())
  (Windowed, CoverOutput o) -> (FullscreenOn o, fullscreenWindow window o >> informWindowFullscreen window)
  (_, CoverOutput o) -> (FullscreenOn o, fullscreenWindow window o)
  (FullscreenOn _, NotFullscreen) -> (Windowed, exitWindowFullscreen window >> informWindowNotFullscreen window)
  (Released, NotFullscreen) -> (Windowed, informWindowNotFullscreen window)
  (Windowed, NotFullscreen) -> (Windowed, pure ())

appliedOpOf :: Map ObjectId SeatApplied -> RiverSeatBindings -> Maybe OpId
appliedOpOf seats seat = case Map.lookup (objectId (riverBindingsSeat seat)) seats of
  Just (SeatApplied handle _ _ _ op) | handle == riverBindingsSeat seat -> op
  _ -> Nothing

desiredOpOf :: DesiredScene -> RiverSeatBindings -> Maybe OpId
desiredOpOf scene seat = case scenePointerOp scene of
  Just (s, op) | s == seatIdOf (riverBindingsSeat seat) -> Just op
  _ -> Nothing

{- | Move the op river runs toward the desired one. Replacing an op only ends
it, since river ignores a start in the sequence that ends an op (M2-D07); the
render then asks for the sequence that starts the new one.
-}
opTransition :: Object River.RiverSeatV1 -> Maybe OpId -> Maybe OpId -> (Maybe OpId, ManageM ())
opTransition seat applied goal = case (applied, goal) of
  (Nothing, Nothing) -> (Nothing, pure ())
  (Nothing, Just d) -> (Just d, startPointerOp seat)
  (Just a, Just d) | a == d -> (applied, pure ())
  (Just _, _) -> (Nothing, endPointerOp seat)

-- | Tell the client a resize op starts when its window becomes 'Resizing', and ends when it leaves it.
resizeTransition :: Object River.RiverWindowV1 -> Bool -> Placement -> (Bool, ManageM ())
resizeTransition window informed placement = case (informed, placement) of
  (False, Resizing _ _) -> (True, informResizeStart window)
  (True, Resizing _ _) -> (True, pure ())
  (True, _) -> (False, informResizeEnd window)
  (False, _) -> (False, pure ())

lookupWindow :: RiverInventory -> WindowId -> Maybe RiverWindowState
lookupWindow inventory (WindowId w) = mkObjectId w >>= (`lookupRiverWindow` inventory)

{- | The size to propose: a box's size, a 'Tolerate' tile's size clamped to the
window's hint, or zero by zero so the client picks its own.
-}
proposalSize :: RiverWindowState -> Placement -> Maybe Size
proposalSize window = \case
  Omitted -> Nothing
  Placed Crop r -> Just (rectSize r)
  Placed Tolerate r -> Just (clampToHint (riverWindowDimensionsHint window) (rectSize r))
  Floating r -> Just (rectSize r)
  Resizing _ r -> Just (rectSize r)
  Centered _ -> either (const Nothing) Just (mkSize 0 0)
  Fullscreen _ -> Nothing
  HiddenFullscreen -> Nothing

{- | Clamp each axis to at least the hint's minimum and at most its maximum,
where a zero bound is no preference.
-}
clampToHint :: Maybe RiverDimensionsHint -> Size -> Size
clampToHint hint size = case hint of
  Nothing -> size
  Just (RiverDimensionsHint minWidth minHeight maxWidth maxHeight) ->
    fromRight size (mkSize (axis minWidth maxWidth (sizeWidth size)) (axis minHeight maxHeight (sizeHeight size)))
 where
  axis lo hi = (if hi > 0 then min hi else id) . max lo

tiledEdges :: Placement -> River.RiverWindowV1EdgesFlags -> River.RiverWindowV1EdgesFlags
tiledEdges placement current = case placement of
  Omitted -> current
  Placed _ _ -> River.RiverWindowV1EdgesFlags 15
  Floating _ -> River.RiverWindowV1EdgesFlagsNone
  Resizing _ _ -> River.RiverWindowV1EdgesFlagsNone
  Centered _ -> River.RiverWindowV1EdgesFlagsNone
  Fullscreen _ -> current
  HiddenFullscreen -> current

topLeft :: Placement -> Size -> Maybe Point
topLeft placement size = case placement of
  Omitted -> Nothing
  Placed _ r -> Just (rectOrigin r)
  Floating r -> Just (rectOrigin r)
  Resizing edges r -> Just (Point (anchor (nearH edges) (rectX r) (rectWidth r) (sizeWidth size)) (anchor (nearV edges) (rectY r) (rectHeight r) (sizeHeight size)))
  Fullscreen _ -> Nothing
  HiddenFullscreen -> Nothing
  Centered r -> Just (Point (centre (rectX r) (rectWidth r) (sizeWidth size)) (centre (rectY r) (rectHeight r) (sizeHeight size)))
 where
  centre origin extent len = origin + max 0 ((extent - len) `div` 2)
  anchor near origin extent len
    | near = fromInteger (max (toInteger (minBound :: Int32)) (toInteger origin + toInteger extent - toInteger len))
    | otherwise = origin
  nearH = \case
    Horizontal h -> h == LeftEdge
    Corner h _ -> h == LeftEdge
    Vertical _ -> False
  nearV = \case
    Vertical v -> v == TopEdge
    Corner _ v -> v == TopEdge
    Horizontal _ -> False
