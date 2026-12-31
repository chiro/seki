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

import Control.Monad (unless, when, (>=>))
import Data.Either (fromRight)
import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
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

-- | Whether river has the window's one-time @use_ssd@ and @set_capabilities@.
data WindowInit = WindowUninitialized | WindowInitialized deriving (Eq, Show)

-- | A proposed size, settled by a dimensions report newer than the revision it was sent at.
data PendingProposal = PendingProposal
  { pendingRequested :: !Size
  , pendingSentAtRevision :: !Integer
  }
  deriving (Eq, Show)

-- | The last settled proposal and the size the client last committed, which may differ.
data SettledSize = SettledSize
  { settledAccepted :: !Size
  , settledCommitted :: !Size
  }
  deriving (Eq, Show)

data FullscreenServerState
  = CoveringOutput !(Object River.RiverOutputV1)
  | -- | River dropped fullscreen with its output, and the client still believes it is fullscreen.
    ReleasedByOutputRemoval
  deriving (Eq, Show)

{- | Only a settled window can be shown at a rectangle, even while its next
proposal is pending. Fullscreen holds no proposal and no settled size, so an
exit always starts unsettled (M2-D03).
-}
data WindowSizingMode
  = WindowUnsettled !(Maybe PendingProposal)
  | WindowSettled !SettledSize !(Maybe PendingProposal)
  | WindowFullscreen !FullscreenServerState
  deriving (Eq, Show)

-- | What the last render showed. River shows a window until it is first told to hide it.
data RenderedVisibility
  = NeverRendered
  | RenderedHidden
  | RenderedFullscreen
  | RenderedWindowed !Rect
  deriving (Eq, Show)

-- | Window properties that river keeps while the window is hidden or fullscreen.
data WindowServerCache = WindowServerCache
  { cachedTiledEdges :: !River.RiverWindowV1EdgesFlags
  , cachedClip :: !(Maybe Size)
  -- ^ The content clip box river has, 'Nothing' while disabled as river starts.
  , cachedBorders :: !(Maybe (Int32, BorderColor))
  }
  deriving (Eq, Show)

data ResizeNoticeState = ResizeIdle | ResizeInformed deriving (Eq, Show)

-- | What a placement asks of fullscreen: none, whatever river and the client already have, or covering this output.
data FullscreenGoal = NotFullscreen | KeepFullscreen | CoverOutput (Object River.RiverOutputV1)

{- | What a render shows: nothing, a settled box with the content clip box it
needs ('Nothing' disables clipping), or river's fullscreen cover.
-}
data RenderTarget = Hidden | ShownAt Rect (Maybe Size) | Covering deriving (Eq, Show)

data Applied = Applied
  { appliedWindow :: !(Object River.RiverWindowV1)
  , appliedInit :: !WindowInit
  , appliedSizing :: !WindowSizingMode
  , appliedVisibility :: !RenderedVisibility
  , appliedCache :: !WindowServerCache
  , appliedResizeNotice :: !ResizeNoticeState
  }
  deriving (Eq, Show)

-- | Whether seki took keyboard focus back from a non-exclusive layer surface.
data LayerFocusClaim = RespectingLayer | ReclaimedNonExclusive deriving (Eq, Show)

-- | The focus seki last sent at the seat's focus revision, where 'Nothing' is @clear_focus@.
data SeatFocusState
  = FocusUnsent
  | FocusSynchronized !(Maybe WindowId) !LayerFocusClaim
  deriving (Eq, Show)

data SeatOpState = SeatOpIdle | SeatOpRunning !OpId deriving (Eq, Show)

data SeatApplied = SeatApplied
  { appliedSeat :: !(Object River.RiverSeatV1)
  , appliedFocusRevision :: !Integer
  , appliedFocus :: !SeatFocusState
  , appliedOp :: !SeatOpState
  }
  deriving (Eq, Show)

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
  shownBox a = case appliedVisibility a of
    RenderedWindowed r -> Just $ case cachedClip (appliedCache a) of
      Nothing -> r
      Just c -> fromRight r (mkSize (min (rectWidth r) (sizeWidth c)) (min (rectHeight r) (sizeHeight c)) >>= mkRect (rectOrigin r))
    _ -> Nothing

-- | The op river runs on each seat: what seki last sent, not what the core wants.
reconciledOps :: ReconcileState -> Map SeatId OpId
reconciledOps (ReconcileState _ seats _ _) = Map.fromList [(seatIdOf (appliedSeat s), op) | s <- Map.elems seats, SeatOpRunning op <- [appliedOp s]]

seatIdOf :: Object River.RiverSeatV1 -> SeatId
seatIdOf = SeatId . objectIdValue . objectId

fresh :: RiverWindowState -> Applied
fresh window =
  Applied
    { appliedWindow = riverWindowObject window
    , appliedInit = WindowUninitialized
    , appliedSizing = WindowUnsettled Nothing
    , appliedVisibility = NeverRendered
    , appliedCache = WindowServerCache River.RiverWindowV1EdgesFlagsNone Nothing Nothing
    , appliedResizeNotice = ResizeIdle
    }

windowIdOf :: RiverWindowState -> WindowId
windowIdOf = WindowId . objectIdValue . objectId . riverWindowObject

-- | Each live window, in window order, with its state after the latest dimensions reports and output removals.
liveStates :: RiverRuntimeSnapshot -> Map WindowId Applied -> [(RiverWindowState, Applied)]
liveStates snapshot old = [(w, a{appliedSizing = release (settle w (appliedSizing a))}) | w <- riverInventoryWindows inventory, let a = previous w]
 where
  inventory = riverRuntimeInventory snapshot
  previous w = case Map.lookup (windowIdOf w) old of
    Just applied | appliedWindow applied == riverWindowObject w -> applied
    _ -> fresh w
  settle w sizing = case sizing of
    WindowUnsettled (Just proposal) -> answer w proposal sizing
    WindowSettled _ (Just proposal) -> answer w proposal sizing
    WindowSettled settled Nothing | Just size <- observed w -> WindowSettled settled{settledCommitted = size} Nothing
    _ -> sizing
  answer w proposal waiting = case observed w of
    Just size | riverWindowDimensionsRevision w > pendingSentAtRevision proposal -> WindowSettled (SettledSize (pendingRequested proposal) size) Nothing
    _ -> waiting
  observed w = riverWindowDimensions w >>= \(RiverSize width height) -> either (const Nothing) Just (mkSize width height)
  release sizing = case sizing of
    WindowFullscreen (CoveringOutput o) | (riverOutputObject <$> lookupRiverOutput (objectId o) inventory) /= Just o -> WindowFullscreen ReleasedByOutputRemoval
    _ -> sizing

reconcileManage :: Bool -> DesiredScene -> RiverRuntimeSnapshot -> ReconcileState -> (ReconcileState, ManageM ())
reconcileManage reclaim scene snapshot (ReconcileState old oldSeats stacking backdrops) = (ReconcileState managed seats stacking backdrops, plan)
 where
  inventory = riverRuntimeInventory snapshot
  live = liveStates snapshot old
  desired w = Map.findWithDefault Omitted (windowIdOf w) (sceneWindows scene)
  fullscreenGoal w = case desired w of
    Fullscreen (OutputId o) -> maybe NotFullscreen (CoverOutput . riverOutputObject) (mkObjectId o >>= (`lookupRiverOutput` inventory))
    HiddenFullscreen -> KeepFullscreen
    _ -> NotFullscreen
  coverStep (w, a) = fullscreenTransition (riverWindowObject w) (appliedSizing a) (fullscreenGoal w)
  proposeStep (w, a) = case dueProposal w (desired w) covered of
    Just (size, awaiting) -> (awaiting, proposeWindowDimensions (riverWindowObject w) (sizeWidth size) (sizeHeight size))
    Nothing -> (covered, pure ())
   where
    covered = fst (coverStep (w, a))
  resizeStep (w, a) = resizeTransition (riverWindowObject w) (appliedResizeNotice a) (desired w)
  update (w, a) =
    a
      { appliedInit = WindowInitialized
      , appliedSizing = fst (proposeStep (w, a))
      , appliedCache = (appliedCache a){cachedTiledEdges = tiledEdges (desired w) (cachedTiledEdges (appliedCache a))}
      , appliedResizeNotice = fst (resizeStep (w, a))
      }
  managed = Map.fromList [(windowIdOf w, update (w, a)) | (w, a) <- live]
  eligible w = case (Map.lookup w managed, Map.lookup w (sceneWindows scene)) of
    (Just a, Just placement)
      | placementShown placement ->
          riverShows (appliedVisibility a) == Just True
            && case (placement, appliedSizing a) of
              (Fullscreen _, WindowFullscreen (CoveringOutput _)) -> True
              (Fullscreen _, _) -> False
              (_, WindowSettled _ _) -> True
              _ -> False
    _ -> False
  focus = sceneFocus scene >>= \w -> if eligible w then Just w else Nothing
  seatSteps = map seatStep (riverRuntimeSeatBindings snapshot)
  seats = Map.fromList [(identifier, value) | (identifier, value, _, _) <- seatSteps]
  seatStep seat = (identifier, SeatApplied (riverBindingsSeat seat) (riverSeatFocusRevision seat) nextFocus nextOp, request, opRequest)
   where
    identifier = objectId (riverBindingsSeat seat)
    lastFocus = fromMaybe FocusUnsent (appliedFocusOf oldSeats seat)
    reclaimed = claimsLayer lastFocus
    (nextOp, opRequest) = opTransition (riverBindingsSeat seat) (appliedOpOf oldSeats seat) (desiredOpOf scene seat)
    nonExclusive = riverSeatLayerFocus seat == RiverLayerFocusNonExclusive
    allowed = riverSeatLayerFocus seat == RiverLayerFocusNone || (nonExclusive && (reclaim || reclaimed))
    send = allowed && (not (synchronizedTo focus lastFocus) || (reclaim && nonExclusive && not reclaimed))
    nextFocus
      | send = FocusSynchronized focus (if nonExclusive then ReclaimedNonExclusive else RespectingLayer)
      | otherwise = lastFocus
    request
      | not send = pure ()
      | otherwise = case focus >>= lookupWindow inventory of
          Just w -> focusWindow (riverBindingsSeat seat) (riverWindowObject w)
          Nothing -> clearFocus (riverBindingsSeat seat)
  initialize (w, a) = when (appliedInit a == WindowUninitialized) $ do
    useWindowSsd (riverWindowObject w)
    setWindowCapabilities (riverWindowObject w) River.RiverWindowV1CapabilitiesFlagsFullscreen
  applyTiled (w, a) =
    let current = cachedTiledEdges (appliedCache a)
        edges = tiledEdges (desired w) current
     in when (edges /= current) (setWindowTiled (riverWindowObject w) edges)
  plan = do
    mapM_ initialize live
    mapM_ (snd . coverStep) live
    mapM_ applyTiled live
    mapM_ (snd . resizeStep) live
    mapM_ (snd . proposeStep) live
    mapM_ setDefaultLayerShellOutput currentOutput
    mapM_ (\(_, _, request, _) -> request) seatSteps
    mapM_ (\(_, _, _, request) -> request) seatSteps
  currentOutput = sceneOutput scene >>= \(OutputId o) -> mkObjectId o >>= (`lookupRiverOutput` inventory) >>= riverOutputLayerShell

reconcileRender :: SceneStyle -> DesiredScene -> RiverRuntimeSnapshot -> ReconcileState -> (ReconcileState, RenderM RenderOutcome)
reconcileRender style scene snapshot (ReconcileState old seats oldStacking oldBackdrops) = (ReconcileState rendered seats stacking nextBackdrops, plan)
 where
  inventory = riverRuntimeInventory snapshot
  windows = riverInventoryWindows inventory
  live = [(w, a, target w a) | (w, a) <- liveStates snapshot old]
  layerOwns seat = riverSeatLayerFocus seat /= RiverLayerFocusNone && not (any claimsLayer (appliedFocusOf seats seat))
  layerFocused = any layerOwns (riverRuntimeSeatBindings snapshot)
  color w
    | not layerFocused && sceneFocus scene == Just w = sceneFocusedColor style
    | otherwise = sceneUnfocusedColor style
  target w a = case (Map.lookup (windowIdOf w) (sceneWindows scene), appliedSizing a, riverWindowNode w) of
    (Just Fullscreen{}, WindowFullscreen (CoveringOutput _), Just _) -> Covering
    (Just placement, WindowSettled settled _, Just _)
      | Just origin <- topLeft placement (settledCommitted settled)
      , Right rect <- mkRect origin (settledCommitted settled) ->
          ShownAt rect (contentClip placement)
    _ -> Hidden
  targets = Map.fromList [(windowIdOf w, t) | (w, _, t) <- live]
  update (w, a, t) = case t of
    Hidden -> a{appliedVisibility = RenderedHidden}
    Covering -> a{appliedVisibility = RenderedFullscreen}
    ShownAt rect clip -> a{appliedVisibility = RenderedWindowed rect, appliedCache = (appliedCache a){cachedClip = clip, cachedBorders = Just (bordersOf w)}}
  bordersOf w = (max 0 (sceneBorderWidth style), color (windowIdOf w))
  stableOrder = sceneWindowOrder scene ++ [windowIdOf w | w <- windows, windowIdOf w `notElem` sceneWindowOrder scene]
  liveOrder = [w | w <- stableOrder, Just window <- [lookupWindow inventory w], Just _ <- [riverWindowNode window]]
  shownWindows = [w | w <- liveOrder, Just t <- [Map.lookup w targets], t /= Hidden]
  covering = [w | w <- liveOrder, Map.lookup w targets == Just Covering]
  parents = Map.fromList [(windowIdOf w, WindowId . objectIdValue <$> riverWindowParent w) | w <- windows]
  stacking =
    mapMaybe (lookupWindow inventory >=> riverWindowNode) $
      stackWindows liveOrder (sceneRaiseOrder scene) covering shownWindows (sceneFocus scene) parents
  rendered = Map.fromList [(windowIdOf w, update (w, a, t)) | (w, a, t) <- live]
  changedFocusVisibility = or [riverShows (appliedVisibility a) /= Just True && t /= Hidden | (w, a, t) <- live, sceneFocus scene == Just (windowIdOf w)]
  focusRecovery = any needsFocus (riverRuntimeSeatBindings snapshot)
  needsFocus seat = case (appliedFocusOf seats seat, sceneFocus scene) of
    (Just sent, Just w)
      | not (layerOwns seat)
      , Just a <- Map.lookup w rendered
      , riverShows (appliedVisibility a) == Just True ->
          not (synchronizedTo (Just w) sent)
    _ -> False
  superseded = any (\(w, a, _) -> isJust (dueProposal w (Map.findWithDefault Omitted (windowIdOf w) (sceneWindows scene)) (appliedSizing a))) live
  opPending = any (\seat -> appliedOpOf seats seat /= desiredOpOf scene seat) (riverRuntimeSeatBindings snapshot)
  position (w, a, t) = case t of
    ShownAt rect _
      | appliedVisibility a /= RenderedWindowed rect ->
          mapM_ (\node -> setNodePosition node (rectX rect) (rectY rect)) (riverWindowNode w)
    _ -> pure ()
  clipping (w, a, t) = case t of
    ShownAt _ clip
      | cachedClip (appliedCache a) /= clip ->
          setWindowContentClipBox (riverWindowObject w) 0 0 (maybe 0 sizeWidth clip) (maybe 0 sizeHeight clip)
    _ -> pure ()
  borders (w, a, t) = case t of
    ShownAt _ _
      | cachedBorders (appliedCache a) /= Just (width, wanted) ->
          setWindowBorders (riverWindowObject w) (River.RiverWindowV1EdgesFlags 15) width r g b alpha
    _ -> pure ()
   where
    (width, wanted@(BorderColor r g b alpha)) = bordersOf w
  visibility (w, a, t) =
    unless (riverShows (appliedVisibility a) == Just shown) $
      (if shown then showWindow else hideWindow) (riverWindowObject w)
   where
    shown = t /= Hidden
  backdropSteps = mapMaybe (reconcileBackdrop oldBackdrops) (riverInventoryOutputs inventory)
  nextBackdrops = Map.fromList [(ident, applied) | (ident, applied, _) <- backdropSteps]
  plan = do
    mapM_ position live
    mapM_ clipping live
    mapM_ (\(_, _, request) -> request) backdropSteps
    unless (stacking == oldStacking) $
      mapM_ placeNodeTop stacking
    mapM_ borders live
    mapM_ visibility live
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

-- | Whether river was last told to show the window, 'Nothing' before the first render.
riverShows :: RenderedVisibility -> Maybe Bool
riverShows = \case
  NeverRendered -> Nothing
  RenderedHidden -> Just False
  RenderedFullscreen -> Just True
  RenderedWindowed _ -> Just True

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
fullscreenTransition :: Object River.RiverWindowV1 -> WindowSizingMode -> FullscreenGoal -> (WindowSizingMode, ManageM ())
fullscreenTransition window sizing goal = case (sizing, goal) of
  (_, KeepFullscreen) -> (sizing, pure ())
  (WindowFullscreen (CoveringOutput current), CoverOutput o) | current == o -> (sizing, pure ())
  (WindowFullscreen _, CoverOutput o) -> (WindowFullscreen (CoveringOutput o), fullscreenWindow window o)
  (_, CoverOutput o) -> (WindowFullscreen (CoveringOutput o), fullscreenWindow window o >> informWindowFullscreen window)
  (WindowFullscreen (CoveringOutput _), NotFullscreen) -> (WindowUnsettled Nothing, exitWindowFullscreen window >> informWindowNotFullscreen window)
  (WindowFullscreen ReleasedByOutputRemoval, NotFullscreen) -> (WindowUnsettled Nothing, informWindowNotFullscreen window)
  (_, NotFullscreen) -> (sizing, pure ())

-- | The seat's focus state, 'Nothing' for a new seat or once river may have moved the focus since.
appliedFocusOf :: Map ObjectId SeatApplied -> RiverSeatBindings -> Maybe SeatFocusState
appliedFocusOf seats seat = case Map.lookup (objectId (riverBindingsSeat seat)) seats of
  Just applied | appliedSeat applied == riverBindingsSeat seat && appliedFocusRevision applied == riverSeatFocusRevision seat -> Just (appliedFocus applied)
  _ -> Nothing

claimsLayer :: SeatFocusState -> Bool
claimsLayer = \case
  FocusSynchronized _ ReclaimedNonExclusive -> True
  _ -> False

synchronizedTo :: Maybe WindowId -> SeatFocusState -> Bool
synchronizedTo focus = \case
  FocusSynchronized sent _ -> sent == focus
  FocusUnsent -> False

appliedOpOf :: Map ObjectId SeatApplied -> RiverSeatBindings -> SeatOpState
appliedOpOf seats seat = case Map.lookup (objectId (riverBindingsSeat seat)) seats of
  Just applied | appliedSeat applied == riverBindingsSeat seat -> appliedOp applied
  _ -> SeatOpIdle

desiredOpOf :: DesiredScene -> RiverSeatBindings -> SeatOpState
desiredOpOf scene seat = case scenePointerOp scene of
  Just (s, op) | s == seatIdOf (riverBindingsSeat seat) -> SeatOpRunning op
  _ -> SeatOpIdle

{- | Move the op river runs toward the desired one. Replacing an op only ends
it, since river ignores a start in the sequence that ends an op (M2-D07); the
render then asks for the sequence that starts the new one.
-}
opTransition :: Object River.RiverSeatV1 -> SeatOpState -> SeatOpState -> (SeatOpState, ManageM ())
opTransition seat applied goal = case (applied, goal) of
  (SeatOpIdle, SeatOpRunning _) -> (goal, startPointerOp seat)
  (SeatOpRunning _, _) | applied /= goal -> (SeatOpIdle, endPointerOp seat)
  _ -> (applied, pure ())

-- | Tell the client a resize op starts when its window becomes 'Resizing', and ends when it leaves it.
resizeTransition :: Object River.RiverWindowV1 -> ResizeNoticeState -> Placement -> (ResizeNoticeState, ManageM ())
resizeTransition window notice placement = case (notice, placement) of
  (ResizeIdle, Resizing _ _) -> (ResizeInformed, informResizeStart window)
  (ResizeInformed, Resizing _ _) -> (ResizeInformed, pure ())
  (ResizeInformed, _) -> (ResizeIdle, informResizeEnd window)
  (ResizeIdle, _) -> (ResizeIdle, pure ())

lookupWindow :: RiverInventory -> WindowId -> Maybe RiverWindowState
lookupWindow inventory (WindowId w) = mkObjectId w >>= (`lookupRiverWindow` inventory)

{- | The size to propose now and the state that awaits it, 'Nothing' while a
proposal is pending, once the placement's size has settled, in fullscreen, or
when the placement has no size.
-}
dueProposal :: RiverWindowState -> Placement -> WindowSizingMode -> Maybe (Size, WindowSizingMode)
dueProposal window placement sizing = do
  size <- proposalSize window placement
  let pending = Just (PendingProposal size (riverWindowDimensionsRevision window))
  awaiting <- case sizing of
    WindowUnsettled Nothing -> Just (WindowUnsettled pending)
    WindowSettled settled Nothing | settledAccepted settled /= size -> Just (WindowSettled settled pending)
    _ -> Nothing
  pure (size, awaiting)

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
