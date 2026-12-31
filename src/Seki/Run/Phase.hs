{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

-- | Phase-safe request plans for river manage and render sequences.
module Seki.Run.Phase (
  ManageM,
  RenderM,
  ManagePhase,
  RenderPhase,
  PhaseOp (..),
  inspectPhaseM,
  runManageM,
  runRenderM,
  closeWindow,
  proposeWindowDimensions,
  useWindowSsd,
  setWindowTiled,
  setWindowCapabilities,
  setWindowDimensionBounds,
  fullscreenWindow,
  exitWindowFullscreen,
  informWindowFullscreen,
  informWindowNotFullscreen,
  informResizeStart,
  informResizeEnd,
  setKeyBindingLayoutOverride,
  enableKeyBinding,
  disableKeyBinding,
  enablePointerBinding,
  startPointerOp,
  endPointerOp,
  focusWindow,
  clearFocus,
  setDefaultLayerShellOutput,
  hideWindow,
  showWindow,
  setWindowBorders,
  setWindowContentClipBox,
  setNodePosition,
  placeNodeTop,
  placeNodeBottom,
  placeNodeAbove,
  placeNodeBelow,
  syncShellSurfaceNextCommit,
  attachSurfaceBuffer,
  setViewportDestination,
  commitSurface,
)
where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Foldable (toList, traverse_)
import Data.Int (Int32)
import Data.Sequence (Seq, (><))
import Data.Sequence qualified as Seq
import Data.Word (Word32)
import Seki.Protocol.RiverLayerShellV1 qualified as LayerShell
import Seki.Protocol.RiverWindowManagementV1 qualified as River
import Seki.Protocol.RiverXkbBindingsV1 qualified as Xkb
import Seki.Protocol.Viewporter qualified as Viewporter
import Seki.Protocol.Wayland qualified as Wayland
import Seki.Wire.Binding (Interface, RequestEncoder)
import Seki.Wire.Connection (Connection, ConnectionError, submitRequest)
import Seki.Wire.Connection.ObjectTable (Object, objectId)
import Seki.Wire.Transport (OwnedFd)

data ManagePhase

data RenderPhase

-- | A pure, ordered plan containing only manage-sequence operations.
type ManageM = PhaseM ManagePhase

-- | A pure, ordered plan containing only render-sequence operations.
type RenderM = PhaseM RenderPhase

-- | One request that river accepts in the given phase.
data PhaseOp phase where
  CloseWindow :: Object River.RiverWindowV1 -> PhaseOp ManagePhase
  ProposeWindowDimensions :: Object River.RiverWindowV1 -> !Int32 -> !Int32 -> PhaseOp ManagePhase
  UseWindowSsd :: Object River.RiverWindowV1 -> PhaseOp ManagePhase
  SetWindowTiled :: Object River.RiverWindowV1 -> !River.RiverWindowV1EdgesFlags -> PhaseOp ManagePhase
  SetWindowCapabilities :: Object River.RiverWindowV1 -> !River.RiverWindowV1CapabilitiesFlags -> PhaseOp ManagePhase
  SetWindowDimensionBounds :: Object River.RiverWindowV1 -> !Int32 -> !Int32 -> PhaseOp ManagePhase
  FullscreenWindow :: Object River.RiverWindowV1 -> Object River.RiverOutputV1 -> PhaseOp ManagePhase
  ExitWindowFullscreen :: Object River.RiverWindowV1 -> PhaseOp ManagePhase
  InformWindowFullscreen :: Object River.RiverWindowV1 -> PhaseOp ManagePhase
  InformWindowNotFullscreen :: Object River.RiverWindowV1 -> PhaseOp ManagePhase
  InformResizeStart :: Object River.RiverWindowV1 -> PhaseOp ManagePhase
  InformResizeEnd :: Object River.RiverWindowV1 -> PhaseOp ManagePhase
  SetKeyBindingLayoutOverride :: Object Xkb.RiverXkbBindingV1 -> !Word32 -> PhaseOp ManagePhase
  EnableKeyBinding :: Object Xkb.RiverXkbBindingV1 -> PhaseOp ManagePhase
  DisableKeyBinding :: Object Xkb.RiverXkbBindingV1 -> PhaseOp ManagePhase
  EnablePointerBinding :: Object River.RiverPointerBindingV1 -> PhaseOp ManagePhase
  StartPointerOp :: Object River.RiverSeatV1 -> PhaseOp ManagePhase
  EndPointerOp :: Object River.RiverSeatV1 -> PhaseOp ManagePhase
  FocusWindow :: Object River.RiverSeatV1 -> Object River.RiverWindowV1 -> PhaseOp ManagePhase
  ClearFocus :: Object River.RiverSeatV1 -> PhaseOp ManagePhase
  SetDefaultLayerShellOutput :: Object LayerShell.RiverLayerShellOutputV1 -> PhaseOp ManagePhase
  HideWindow :: Object River.RiverWindowV1 -> PhaseOp RenderPhase
  ShowWindow :: Object River.RiverWindowV1 -> PhaseOp RenderPhase
  SetWindowBorders :: Object River.RiverWindowV1 -> !River.RiverWindowV1EdgesFlags -> !Int32 -> !Word32 -> !Word32 -> !Word32 -> !Word32 -> PhaseOp RenderPhase
  SetWindowContentClipBox :: Object River.RiverWindowV1 -> !Int32 -> !Int32 -> !Int32 -> !Int32 -> PhaseOp RenderPhase
  SetNodePosition :: Object River.RiverNodeV1 -> !Int32 -> !Int32 -> PhaseOp RenderPhase
  PlaceNodeTop :: Object River.RiverNodeV1 -> PhaseOp RenderPhase
  PlaceNodeBottom :: Object River.RiverNodeV1 -> PhaseOp RenderPhase
  PlaceNodeAbove :: Object River.RiverNodeV1 -> Object River.RiverNodeV1 -> PhaseOp RenderPhase
  PlaceNodeBelow :: Object River.RiverNodeV1 -> Object River.RiverNodeV1 -> PhaseOp RenderPhase
  SyncShellSurfaceNextCommit :: Object River.RiverShellSurfaceV1 -> PhaseOp RenderPhase
  AttachSurfaceBuffer :: Object Wayland.WlSurface -> !(Maybe (Object Wayland.WlBuffer)) -> !Int32 -> !Int32 -> PhaseOp RenderPhase
  SetViewportDestination :: Object Viewporter.WpViewport -> !Int32 -> !Int32 -> PhaseOp RenderPhase
  CommitSurface :: Object Wayland.WlSurface -> PhaseOp RenderPhase

deriving instance Eq (PhaseOp phase)
deriving instance Show (PhaseOp phase)

data PhaseM phase a = PhaseM (Seq (PhaseOp phase)) a

instance Functor (PhaseM phase) where
  fmap transform (PhaseM ops value) = PhaseM ops (transform value)

instance Applicative (PhaseM phase) where
  pure = PhaseM Seq.empty
  PhaseM firstOps transform <*> PhaseM secondOps value =
    PhaseM (firstOps >< secondOps) (transform value)

instance Monad (PhaseM phase) where
  PhaseM firstOps value >>= next =
    let PhaseM secondOps result = next value
     in PhaseM (firstOps >< secondOps) result

-- | A plan's requests in submission order, and its result.
inspectPhaseM :: PhaseM phase a -> ([PhaseOp phase], a)
inspectPhaseM (PhaseM ops result) = (toList ops, result)

{- | Execute a manage plan in request order. Runtime code calls this only while
the checked sequence state is 'Seki.Run.Sequence.Managing'.
-}
runManageM :: Connection -> ManageM a -> IO (Either ConnectionError a)
runManageM = runPhaseM

{- | Execute a render plan in request order. Runtime code calls this only while
the checked sequence state is 'Seki.Run.Sequence.Rendering'.
-}
runRenderM :: Connection -> RenderM a -> IO (Either ConnectionError a)
runRenderM = runPhaseM

runPhaseM :: Connection -> PhaseM phase a -> IO (Either ConnectionError a)
runPhaseM connection (PhaseM ops result) =
  runExceptT $ do
    traverse_ (ExceptT . submitPhaseOp connection) ops
    pure result

submitPhaseOp :: Connection -> PhaseOp phase -> IO (Either ConnectionError ())
submitPhaseOp connection = \case
  CloseWindow window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1Close
  ProposeWindowDimensions window width height -> submit River.riverWindowV1Interface window (River.encodeRiverWindowV1ProposeDimensions width height)
  UseWindowSsd window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1UseSsd
  SetWindowTiled window edges -> submit River.riverWindowV1Interface window (River.encodeRiverWindowV1SetTiled edges)
  SetWindowCapabilities window capabilities -> submit River.riverWindowV1Interface window (River.encodeRiverWindowV1SetCapabilities capabilities)
  SetWindowDimensionBounds window maximumWidth maximumHeight -> submit River.riverWindowV1Interface window (River.encodeRiverWindowV1SetDimensionBounds maximumWidth maximumHeight)
  FullscreenWindow window output -> submit River.riverWindowV1Interface window (River.encodeRiverWindowV1Fullscreen (objectId output))
  ExitWindowFullscreen window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1ExitFullscreen
  InformWindowFullscreen window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1InformFullscreen
  InformWindowNotFullscreen window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1InformNotFullscreen
  InformResizeStart window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1InformResizeStart
  InformResizeEnd window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1InformResizeEnd
  SetKeyBindingLayoutOverride binding layout -> submit Xkb.riverXkbBindingV1Interface binding (Xkb.encodeRiverXkbBindingV1SetLayoutOverride layout)
  EnableKeyBinding binding -> submit Xkb.riverXkbBindingV1Interface binding Xkb.encodeRiverXkbBindingV1Enable
  DisableKeyBinding binding -> submit Xkb.riverXkbBindingV1Interface binding Xkb.encodeRiverXkbBindingV1Disable
  EnablePointerBinding binding -> submit River.riverPointerBindingV1Interface binding River.encodeRiverPointerBindingV1Enable
  StartPointerOp seat -> submit River.riverSeatV1Interface seat River.encodeRiverSeatV1OpStartPointer
  EndPointerOp seat -> submit River.riverSeatV1Interface seat River.encodeRiverSeatV1OpEnd
  FocusWindow seat window -> submit River.riverSeatV1Interface seat (River.encodeRiverSeatV1FocusWindow (objectId window))
  ClearFocus seat -> submit River.riverSeatV1Interface seat River.encodeRiverSeatV1ClearFocus
  SetDefaultLayerShellOutput layerShellOutput -> submit LayerShell.riverLayerShellOutputV1Interface layerShellOutput LayerShell.encodeRiverLayerShellOutputV1SetDefault
  HideWindow window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1Hide
  ShowWindow window -> submit River.riverWindowV1Interface window River.encodeRiverWindowV1Show
  SetWindowBorders window edges width red green blue alpha -> submit River.riverWindowV1Interface window (River.encodeRiverWindowV1SetBorders edges width red green blue alpha)
  SetWindowContentClipBox window x y width height -> submit River.riverWindowV1Interface window (River.encodeRiverWindowV1SetContentClipBox x y width height)
  SetNodePosition node x y -> submit River.riverNodeV1Interface node (River.encodeRiverNodeV1SetPosition x y)
  PlaceNodeTop node -> submit River.riverNodeV1Interface node River.encodeRiverNodeV1PlaceTop
  PlaceNodeBottom node -> submit River.riverNodeV1Interface node River.encodeRiverNodeV1PlaceBottom
  PlaceNodeAbove node other -> submit River.riverNodeV1Interface node (River.encodeRiverNodeV1PlaceAbove (objectId other))
  PlaceNodeBelow node other -> submit River.riverNodeV1Interface node (River.encodeRiverNodeV1PlaceBelow (objectId other))
  SyncShellSurfaceNextCommit shellSurface -> submit River.riverShellSurfaceV1Interface shellSurface River.encodeRiverShellSurfaceV1SyncNextCommit
  AttachSurfaceBuffer surface buffer x y -> submit Wayland.wlSurfaceInterface surface (Wayland.encodeWlSurfaceAttach (objectId <$> buffer) x y)
  SetViewportDestination viewport width height -> submit Viewporter.wpViewportInterface viewport (Viewporter.encodeWpViewportSetDestination width height)
  CommitSurface surface -> submit Wayland.wlSurfaceInterface surface Wayland.encodeWlSurfaceCommit
 where
  submit :: Interface interface -> Object interface -> RequestEncoder OwnedFd -> IO (Either ConnectionError ())
  submit = submitRequest connection

phaseOp :: PhaseOp phase -> PhaseM phase ()
phaseOp op = PhaseM (Seq.singleton op) ()

-- | Ask a window to close. This modifies window-management state.
closeWindow :: Object River.RiverWindowV1 -> ManageM ()
closeWindow window = phaseOp (CloseWindow window)

proposeWindowDimensions :: Object River.RiverWindowV1 -> Int32 -> Int32 -> ManageM ()
proposeWindowDimensions window width height = phaseOp (ProposeWindowDimensions window width height)

useWindowSsd :: Object River.RiverWindowV1 -> ManageM ()
useWindowSsd window = phaseOp (UseWindowSsd window)

setWindowTiled :: Object River.RiverWindowV1 -> River.RiverWindowV1EdgesFlags -> ManageM ()
setWindowTiled window edges = phaseOp (SetWindowTiled window edges)

setWindowCapabilities ::
  Object River.RiverWindowV1 ->
  River.RiverWindowV1CapabilitiesFlags ->
  ManageM ()
setWindowCapabilities window capabilities = phaseOp (SetWindowCapabilities window capabilities)

setWindowDimensionBounds :: Object River.RiverWindowV1 -> Int32 -> Int32 -> ManageM ()
setWindowDimensionBounds window maximumWidth maximumHeight = phaseOp (SetWindowDimensionBounds window maximumWidth maximumHeight)

fullscreenWindow :: Object River.RiverWindowV1 -> Object River.RiverOutputV1 -> ManageM ()
fullscreenWindow window output = phaseOp (FullscreenWindow window output)

exitWindowFullscreen :: Object River.RiverWindowV1 -> ManageM ()
exitWindowFullscreen window = phaseOp (ExitWindowFullscreen window)

informWindowFullscreen :: Object River.RiverWindowV1 -> ManageM ()
informWindowFullscreen window = phaseOp (InformWindowFullscreen window)

informWindowNotFullscreen :: Object River.RiverWindowV1 -> ManageM ()
informWindowNotFullscreen window = phaseOp (InformWindowNotFullscreen window)

informResizeStart :: Object River.RiverWindowV1 -> ManageM ()
informResizeStart window = phaseOp (InformResizeStart window)

informResizeEnd :: Object River.RiverWindowV1 -> ManageM ()
informResizeEnd window = phaseOp (InformResizeEnd window)

-- | Pin a binding to an XKB layout index.
setKeyBindingLayoutOverride :: Object Xkb.RiverXkbBindingV1 -> Word32 -> ManageM ()
setKeyBindingLayoutOverride binding layout = phaseOp (SetKeyBindingLayoutOverride binding layout)

-- | Enable a configured XKB binding.
enableKeyBinding :: Object Xkb.RiverXkbBindingV1 -> ManageM ()
enableKeyBinding binding = phaseOp (EnableKeyBinding binding)

-- | Disable an XKB binding without destroying it.
disableKeyBinding :: Object Xkb.RiverXkbBindingV1 -> ManageM ()
disableKeyBinding binding = phaseOp (DisableKeyBinding binding)

enablePointerBinding :: Object River.RiverPointerBindingV1 -> ManageM ()
enablePointerBinding binding = phaseOp (EnablePointerBinding binding)

-- | Start a pointer op on the seat. River ignores it while an op is in progress.
startPointerOp :: Object River.RiverSeatV1 -> ManageM ()
startPointerOp seat = phaseOp (StartPointerOp seat)

-- | End the seat's pointer op once this manage sequence finishes.
endPointerOp :: Object River.RiverSeatV1 -> ManageM ()
endPointerOp seat = phaseOp (EndPointerOp seat)

focusWindow :: Object River.RiverSeatV1 -> Object River.RiverWindowV1 -> ManageM ()
focusWindow seat window = phaseOp (FocusWindow seat window)

clearFocus :: Object River.RiverSeatV1 -> ManageM ()
clearFocus seat = phaseOp (ClearFocus seat)

-- | Make this output the default for layer surfaces that name no output.
setDefaultLayerShellOutput :: Object LayerShell.RiverLayerShellOutputV1 -> ManageM ()
setDefaultLayerShellOutput layerShellOutput = phaseOp (SetDefaultLayerShellOutput layerShellOutput)

hideWindow :: Object River.RiverWindowV1 -> RenderM ()
hideWindow window = phaseOp (HideWindow window)

showWindow :: Object River.RiverWindowV1 -> RenderM ()
showWindow window = phaseOp (ShowWindow window)

setWindowBorders ::
  Object River.RiverWindowV1 ->
  River.RiverWindowV1EdgesFlags ->
  Int32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  Word32 ->
  RenderM ()
setWindowBorders window edges width red green blue alpha = phaseOp (SetWindowBorders window edges width red green blue alpha)

setWindowContentClipBox ::
  Object River.RiverWindowV1 ->
  Int32 ->
  Int32 ->
  Int32 ->
  Int32 ->
  RenderM ()
setWindowContentClipBox window x y width height = phaseOp (SetWindowContentClipBox window x y width height)

setNodePosition :: Object River.RiverNodeV1 -> Int32 -> Int32 -> RenderM ()
setNodePosition node x y = phaseOp (SetNodePosition node x y)

placeNodeTop :: Object River.RiverNodeV1 -> RenderM ()
placeNodeTop node = phaseOp (PlaceNodeTop node)

placeNodeBottom :: Object River.RiverNodeV1 -> RenderM ()
placeNodeBottom node = phaseOp (PlaceNodeBottom node)

placeNodeAbove :: Object River.RiverNodeV1 -> Object River.RiverNodeV1 -> RenderM ()
placeNodeAbove node other = phaseOp (PlaceNodeAbove node other)

placeNodeBelow :: Object River.RiverNodeV1 -> Object River.RiverNodeV1 -> RenderM ()
placeNodeBelow node other = phaseOp (PlaceNodeBelow node other)

-- | Synchronize the shell surface's next commit with this render sequence's @render_finish@.
syncShellSurfaceNextCommit :: Object River.RiverShellSurfaceV1 -> RenderM ()
syncShellSurfaceNextCommit shellSurface = phaseOp (SyncShellSurfaceNextCommit shellSurface)

-- | Attach (or detach with 'Nothing') a buffer to a shell surface before committing it in a render sequence.
attachSurfaceBuffer :: Object Wayland.WlSurface -> Maybe (Object Wayland.WlBuffer) -> Int32 -> Int32 -> RenderM ()
attachSurfaceBuffer surface buffer x y = phaseOp (AttachSurfaceBuffer surface buffer x y)

-- | Set a shell surface's viewport destination size before committing it in a render sequence.
setViewportDestination :: Object Viewporter.WpViewport -> Int32 -> Int32 -> RenderM ()
setViewportDestination viewport width height = phaseOp (SetViewportDestination viewport width height)

-- | Commit a shell surface's pending buffer and viewport state during a render sequence.
commitSurface :: Object Wayland.WlSurface -> RenderM ()
commitSurface surface = phaseOp (CommitSurface surface)
