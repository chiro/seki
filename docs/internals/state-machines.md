# Explicit state machines and model checking

**Design · Issues [#194](https://github.com/chiro/seki/issues/194), [#195](https://github.com/chiro/seki/issues/195), [#196](https://github.com/chiro/seki/issues/196), [#197](https://github.com/chiro/seki/issues/197), [#198](https://github.com/chiro/seki/issues/198)**

This document describes the hidden state machines in seki's session lifecycle
and scene reconciler, how to make their states and transitions explicit in
Haskell, and how to verify them with a zero-dependency finite-state model
checker inside `seki-test`.

## Existing verification baseline

Several lower layers already model their state transitions explicitly:

| Layer | Explicit state / verification | Implementation |
| --- | --- | --- |
| C socket shim (`SCM_RIGHTS`) | Bounded model checking with CBMC across six harnesses (bounds, FD leaks, adversarial `cmsghdr`) | [`ci/check-cbits-cbmc.sh`](../../ci/check-cbits-cbmc.sh), [`proofs/cbmc/`](../../proofs/cbmc) |
| Receive buffer & object table | `BufferPhase` and `ObjectOrigin` × `ObjectLifecycle` (`ObjectActive`, `ObjectRetired`, `ObjectDestroyedByEvent`) | [`Buffer.hs`](../../src/Seki/Wire/Connection/Buffer.hs), [`ObjectTable.hs`](../../src/Seki/Wire/Connection/ObjectTable.hs) |
| River sequence ordering | Pure `RiverSequencePhase` transitions paired with phantom-typed `ManageM` and `RenderM` plans | [`Sequence.hs`](../../src/Seki/Run/Sequence.hs), [`Phase.hs`](../../src/Seki/Run/Phase.hs), [`ci/check-phase-types.sh`](../../ci/check-phase-types.sh) |
| Wake and build workers | `WakePhase` (`Starting`, `Running`, `Quiescing`) and pure `transitionBuild` | [`ManageWake.hs`](../../src/Seki/Run/ManageWake.hs), [`BuildSession.hs`](../../src/Seki/Run/BuildSession.hs) |
| Pure core | `stepCore` / `normalizeCore` and generated `EventHistory` / `PadHistory` properties | [`Event.hs`](../../src-core/Seki/Internal/Core/Event.hs), [`State.hs`](../../src-core/Seki/Internal/Core/State.hs), [`ScratchpadTest.hs`](../../test/Seki/Internal/Core/ScratchpadTest.hs) |

Above those layers, [`Policy.hs`](../../src/Seki/Run/Policy.hs) and
[`Reconcile.hs`](../../src/Seki/Run/Reconcile.hs) coordinate multi-sequence
handshakes with river—initial handover, asynchronous dimension settlement,
fullscreen across output hotplug, layer-shell focus arbitration, and
two-sequence pointer-op replacement. There, state is currently spread across
product records of `Bool`s, `Maybe`s, revision counters, and separate component
flags.

## Session, sequence, and handover lifecycle

A running session's lifecycle is currently split across four state holders:

1. `RiverSequencePhase` in [`Sequence.hs`](../../src/Seki/Run/Sequence.hs)
   (`AwaitingInitialManage`, `Managing`, `AwaitingRequiredRender`, `Rendering`,
   `AwaitingManageOrRender`).
2. `Lifecycle` in [`Runtime.hs`](../../src/Seki/Run/Runtime.hs) (`Managing`,
   `Stopping`, `Finished Bool`).
3. Initialization and restart fields in `PolicyState`
   ([`Policy.hs`](../../src/Seki/Run/Policy.hs)): `stateLifecycle`,
   `statePendingStartup`, and transient `ManageFollowUp`.
4. `ExternalIngress` in [`External.hs`](../../src/Seki/Run/External.hs): an
   `open` flag plus a 256-slot FIFO drained in batches of at most 32 inputs per
   manage sequence.

Examining the product of these four machines surfaced two concrete seam bugs.
The first is fixed:

### 1. `render_start` before the first `manage_start` ([#194](https://github.com/chiro/seki/issues/194))

River keeps one sequence state across window-manager connections, so a new
manager that binds while its predecessor's render sequence was pending can
receive `render_start` before its first `manage_start` (M2-D08). `Sequence.hs`
allows `AwaitingInitialManage -> Rendering`, but `PolicyState` had no
corresponding pre-first-manage state: the saved state and queued creation
events had not run yet, and the scene was an empty `DesiredScene`.

If river had already enumerated surviving windows into `RiverInventory` when
that early `render_start` arrived, `prepareRenderPlan` ran `reconcileRender`
against the empty `DesiredScene`, classified every enumerated window as
`Hidden`, emitted `river_window_v1.hide` for each one, recorded
`appliedShown = Just False` in `stateReconcile`, and returned
`RenderOutcome False` (sending no `manage_dirty`). `PolicyLifecycle` now has an
`AwaitingFirstManage` state, in which a render does none of this and requests a
manage sequence.

### 2. `RecordedTarget` handover bypassing `sealExternal` ([#195](https://github.com/chiro/seki/issues/195))

`External.sealExternal` closes admission atomically only when the queue is
empty, so stopping a session cannot discard already-`Accepted` IPC commands.
`prepareManagePlan` gates `CheckedTarget` restarts on `sealExternal`, but
`seal RecordedTarget` returns `pure True`:

- When `canBuild` is `False`, `CheckedTarget` is unused and `Restart` is a
  one-shot `Intent` (`planRestart`) with no persistent state in `PolicyState`.
- If more than 32 IPC commands were `Accepted` before `manage_start` (with
  `restart` in the first batch of 32), or if a command is `Accepted`
  concurrently between `drainExternal` and `quiesceWakes`, `prepareManagePlan`
  returns `StopManaging` immediately. `Runtime` then calls `closeIngress`,
  dropping the remaining `Accepted` commands without filling their receipts or
  saving their effects in `readRestoreState`.

### Explicit policy lifecycle

Both defects disappear when `PolicyState` models its initialization and
handover states explicitly. `PolicyLifecycle` exists without its `HandoverGoal`,
which #195 adds:

```haskell
data PolicyLifecycle i
  = AwaitingFirstManage (Maybe (RestoreState i))
  | ActiveSession !Integer DesiredScene HandoverGoal

data HandoverGoal
  = KeepRunning
  | DrainForRecordedRestart
```

Transition rules:

- **Before the first `manage_start` (`AwaitingFirstManage`):**
  `prepareRenderPlan` leaves `stateReconcile` untouched, sends no window or
  backdrop render requests, and returns `RenderOutcome True` so `Runtime`
  requests `manage_dirty` after `render_finish` while `Lifecycle == Managing`.
- **First `manage_start`:** applies `Maybe (RestoreState i)` once against
  `liveInventoryOf inventory`, drains queued events and external commands,
  computes the first `DesiredScene`, and enters `ActiveSession 1 scene goal`.
- **Handover draining (`DrainForRecordedRestart` and `BuildReady`):**
  a `Restart` intent when `canBuild == False` transitions `HandoverGoal` to
  `DrainForRecordedRestart`. At the end of `prepareManagePlan`, both
  `DrainForRecordedRestart` (`RecordedTarget`) and `BuildReady`
  (`CheckedTarget`) run `policyCheckRestart`:
  - on `Left refusal`, log the refusal, clear `DrainForRecordedRestart` back to
    `KeepRunning` (or mark `TargetRefused` in `BuildSession`), and return
    `KeepManaging`;
  - on `Right ()`, call `sealExternal (policyIngress policy)`. If `False`
    (accepted inputs remain queued, and `drainExternal` or `submitExternal` has
    kept `wake` signaled), keep `DrainForRecordedRestart` (or `BuildReady`) and
    return `KeepManaging` until a subsequent manage sequence drains the queue
    and seals admission atomically.
  - `ExitSession` always takes precedence over any pending handover.

## Explicit reconciler state machines ([#197](https://github.com/chiro/seki/issues/197))

In [`Reconcile.hs`](../../src/Seki/Run/Reconcile.hs), per-window state is
currently a 13-field record (`Applied`) and per-seat state is a 5-argument
positional constructor (`SeatApplied`). Factoring each into orthogonal sum
types eliminates unrepresentable combinations and makes every protocol
handshake local to one transition function.

### Per-window sub-machines

`Applied` decomposes into four independent state machines plus river's sticky
window property cache:

1. **Initialization (`WindowInit`):**
   ```haskell
   data WindowInit = WindowUninitialized | WindowInitialized
     deriving (Eq, Ord, Show)
   ```
   Controls one-time `use_ssd` and `set_capabilities(fullscreen)` emission in
   `reconcileManage`.

2. **Sizing and fullscreen mode (`WindowSizingMode`):**
   `proposal`, `settledRequest`, `actual`, and `fullscreen` are not
   independent: a settled window always has an observed size, and entering
   fullscreen drops any pending or settled windowed proposal so `dimensions`
   commits while fullscreen settle nothing (M2-D03).
   ```haskell
   data PendingProposal = PendingProposal
     { pendingRequested :: !Size
     , pendingSentAtRev :: !Integer
     }
     deriving (Eq, Ord, Show)

   data FullscreenServerState
     = CoveringOutput !(Object River.RiverOutputV1)
     | ReleasedByOutputRemoval
     deriving (Eq, Show)

   data WindowSizingMode
     = WindowUnsettled
         { unsettledObserved :: !(Maybe Size)
         , unsettledProposal :: !(Maybe PendingProposal)
         }
     | WindowSettled
         { settledAccepted :: !Size
         , settledCommitted :: !Size
         , settledProposal :: !(Maybe PendingProposal)
         }
     | WindowFullscreen
         { fullscreenServer :: !FullscreenServerState
         , fullscreenObserved :: !(Maybe Size)
         }
     deriving (Eq, Show)
   ```
   - `WindowUnsettled`: never shown or focused. Transitions to `WindowSettled`
     when `riverWindowDimensionsRevision > pendingSentAtRev` with a valid
     `RiverSize`.
   - `WindowSettled`: shown and focus-eligible when placed, even while
     `settledProposal` is `Just _` (using `settledCommitted` at the target
     placement, clipped under `Crop`).
   - `WindowFullscreen`: structurally carries no windowed `settledAccepted` or
     `PendingProposal`. If `CoveringOutput o` loses `o` from `RiverInventory`,
     `liveStates` transitions to `ReleasedByOutputRemoval` (river exited
     fullscreen with the output, while the client still believes it is
     fullscreen). Exiting fullscreen transitions back to `WindowUnsettled` and
     proposes the target tile or float in the same manage sequence.

3. **Rendered visibility vs. sticky compositor cache (`RenderedVisibility` and
   `WindowServerCache`):**
   Today `appliedRect :: Maybe Rect` both caches `setNodePosition` deltas and
   decides which windows appear in `reconciledBoxes` (used to start pointer
   ops), relying on `Hidden` and `Covering` clearing `appliedRect = Nothing`
   while leaving `appliedClip`, `appliedColor`, and `appliedBorderWidth` intact
   because river retains those properties across `hide` and `fullscreen`.
   Separating rendered visibility from cached server properties makes both
   invariants explicit:
   ```haskell
   data RenderedVisibility
     = NeverRendered
     | RenderedHidden
     | RenderedFullscreen
     | RenderedWindowed !Rect
     deriving (Eq, Show)

   data WindowServerCache = WindowServerCache
     { cachedTiledEdges :: !River.RiverWindowV1EdgesFlags
     , cachedClip :: !(Maybe Size)
     , cachedBorders :: !(Maybe (Int32, BorderColor))
     }
     deriving (Eq, Show)
   ```
   `reconciledBoxes` then matches directly on `RenderedWindowed rect` (clamped
   by `cachedClip`), and focus eligibility checks whether `RenderedVisibility`
   is `RenderedWindowed _` (with `WindowSettled`) or `RenderedFullscreen` (with
   `WindowFullscreen (CoveringOutput _)`).

4. **Interactive resize notice (`ResizeNoticeState`):**
   ```haskell
   data ResizeNoticeState = ResizeIdle | ResizeInformed
     deriving (Eq, Ord, Show)
   ```
   Emits `inform_resize_start` before the first proposal under `Resizing`, and
   `inform_resize_end` on the manage sequence that leaves `Resizing`.

### Per-seat sub-machines

`SeatApplied` decomposes into keyboard focus arbitration and river's active
pointer operation:

```haskell
data LayerFocusClaim = RespectingLayer | ReclaimedNonExclusive
  deriving (Eq, Ord, Show)

data SeatFocusState
  = FocusUnsent !Integer
  | FocusSynchronized
      { focusEpoch :: !Integer
      , focusTarget :: !(Maybe WindowId)
      , focusLayerClaim :: !LayerFocusClaim
      }
  deriving (Eq, Ord, Show)

data SeatOpState
  = SeatOpIdle
  | SeatOpRunning !OpId
  deriving (Eq, Ord, Show)
```

- Any change to `riverSeatFocusRevision` (layer-shell focus events or
  `session_unlocked`) resets `SeatFocusState` to `FocusUnsent newRev`, forcing
  the next allowed manage sequence to re-establish focus.
- Replacing `SeatOpRunning old` with `Just new` (`old /= new`) transitions
  `SeatOpRunning old --[endPointerOp]--> SeatOpIdle` in manage sequence $n$,
  sets `opPending = True` (`RenderOutcome True` -> `manage_dirty`) in render
  sequence $n$, and transitions
  `SeatOpIdle --[startPointerOp]--> SeatOpRunning new` in manage sequence
  $n + 1$ (M2-D07).

## Inspectable phase plans ([#196](https://github.com/chiro/seki/issues/196))

[`Phase.hs`](../../src/Seki/Run/Phase.hs) enforces river's phase separation at
compile time with phantom tags `ManagePhase` and `RenderPhase`, verified by
[`ci/check-phase-types.sh`](../../ci/check-phase-types.sh). Internally,
however, `PhaseM` currently lowers every call immediately into an existential
`PlannedRequest` holding a `RequestEncoder OwnedFd`.

Because `RequestEncoder` is an opaque byte-serialization closure, `ManageM ()`
and `RenderM RenderOutcome` cannot derive `Eq` or `Show` and cannot be
inspected without sending frames over a `Connection`. That is why
[`ReconcileTraceTest.hs`](../../test/Seki/Run/ReconcileTraceTest.hs) runs its
properties over OS `socketpair`s with a mock server thread (`withMaxSuccess 30`)
and matches raw numeric opcodes.

Backing `PhaseM phase` with a phase-indexed GADT `PhaseOp phase` keeps the
exact same public smart constructors and phantom-phase safety while turning
every plan into inspectable pure data:

```haskell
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
  SetWindowBorders ::
    Object River.RiverWindowV1 ->
    !River.RiverWindowV1EdgesFlags ->
    !Int32 ->
    !Word32 ->
    !Word32 ->
    !Word32 ->
    !Word32 ->
    PhaseOp RenderPhase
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

inspectPhaseM :: PhaseM phase a -> ([PhaseOp phase], a)
```

`runPhaseM` interprets each `PhaseOp phase` into its generated `RequestEncoder`
at submission time. Socket-pair tests remain for wire integration, while pure
model checking drives `stepManage` and `reconcileRender` directly in memory.

## Zero-dependency finite-state model checking ([#198](https://github.com/chiro/seki/issues/198))

Randomized QuickCheck generators remain the right tool for algebraic data
structures (`StackSet`, geometry bounds, codecs). For multi-sequence protocol
control logic, however, random walks miss low-probability multi-step races and
cannot directly prove graph-wide convergence (absence of infinite
`Manage -> Render -> manage_dirty` loops).

With `PhaseOp` plans and explicit `Policy` / `Reconcile` state types, we can
embed an explicit-state model checker directly in `seki-test` using only
`base` and `containers` (`Data.Set`, `Data.Map.Strict`, `Data.Sequence`).

### 1. Closed-loop product automaton: `AbstractRiverModel × SekiModel`

A model-checking state pairs an explicit specification of river's window-manager
protocol (`AbstractRiverModel`) with seki's pure state
(`RiverSequenceState`, `PolicyState`, `RiverInventory`, `RiverSeatBindings`):

```text
WorldState = (AbstractRiverModel, SekiSessionModel)
```

`AbstractRiverModel` codifies both the XML specification and seki's empirically
verified compositor probes:

- **Sequence discipline:** starts in either `ServerAwaitingManage` or
  `ServerPendingRender` (M2-D08), requires `manage_finish` then at least one
  `render_finish`, and schedules a follow-up `manage_start` whenever
  `serverManageDirty` is set (by a server event or client `manage_dirty`).
- **Asynchronous client settlement:** a window's `propose_dimensions` or
  `fullscreen` request marks a pending configure on the server; in the next or
  a delayed render boundary, the client non-deterministically commits either
  the proposed size or a mismatched hint/fixed size, incrementing
  `riverWindowDimensionsRevision`.
- **Sticky server window state:** per-window visibility (`shown` by default on
  creation), position, content clip box, borders, tiled edges, server
  fullscreen output, and client-observed fullscreen/resize notices. Removing an
  output clears server fullscreen on that output without informing the client
  (M2-D08).
- **Pointer-op discipline:** `op_end` takes effect when its manage sequence
  finishes; `op_start_pointer` sent in the same manage sequence as `op_end` or
  while an op is active is ignored by river (M2-D07).
- **Layer-shell focus & session lock:** non-deterministic transitions across
  `FocusNone`, `FocusNonExclusive`, `FocusExclusive`, and `SessionUnlocked`,
  each advancing the seat's focus revision and updating who actually holds
  keyboard focus in the compositor.

Applying a `[PhaseOp ManagePhase]` or `[PhaseOp RenderPhase]` plan steps
`AbstractRiverModel`, returning `Left ProtocolViolation` if any request
violates river's protocol preconditions or `seki`'s protocol contracts (for
example, sending `inform_resize_start` twice without `inform_resize_end`, or
sending `op_start_pointer` in the same sequence as `op_end`).

### 2. Small-scope universe and state canonicalization

By the small-scope hypothesis, protocol and reconciliation bugs reproduce
within a compact finite universe:

- $W \in \{0, 1, 2\}$ windows (covering parent/child, tile/float, and focus
  transfers),
- $O \in \{0, 1, 2\}$ outputs (covering headless $\leftrightarrow$ single
  $\leftrightarrow$ dual-output hotplug and `OutputArea` degenerate/normal
  transitions),
- $T = 2$ workspace tags, 1 seat, and a representative layout (`Full`, `Tall`,
  `tolerant Tall`).

Without normalization, monotone counters (`riverWindowDimensionsRevision`,
`riverSeatFocusRevision`, `coreNextOpId`, `stateRevision`) would make the
reachable graph infinite even when the underlying control states repeat. A
`canonicalize :: WorldState -> WorldState` projection maps each state to its
bisimilar normal form before inserting into the `visited :: Set WorldState`
table:

- Window dimension revisions normalize per window to `0` when no proposal is
  pending, or `(0, 1)` depending on whether `currentRev > pendingSentAtRev`.
- Seat focus revisions normalize to `0` when `SeatFocusState` matches the seat's
  current revision, or `(0, 1)` when stale.
- Active `OpId` values renumber densely (`0`, `1`) in order of appearance across
  `corePointerOp` and `SeatOpState`, resetting `coreNextOpId` to the next free
  slot.
- `Policy` revision numbers collapse to `AwaitingFirstManage` vs.
  `ActiveSession`.

### 3. Safety (BFS) and bounded quiescence (SCC)

The checker runs two passes over the finite state graph in `cabal test`:

1. **Breadth-first safety exploration (shortest counterexamples):**
   Explores all reachable `(WorldState, TransitionLabel)` edges from initial
   fresh, handover-restore, and early-`render_start` states. At every step it
   asserts:
   - `AbstractRiverModel` accepts every `PhaseOp` without a
     `ProtocolViolation`;
   - `coreInvariant` holds on `stateCore`;
   - no hidden or unsettled window ever holds compositor keyboard focus;
   - under `Crop`, every shown tile's effective compositor clip box prevents
     content and borders from leaving its tile;
   - `inform_resize_start` / `inform_resize_end` and
     `inform_fullscreen` / `inform_not_fullscreen` match client belief in all
     non-`ReleasedByOutputRemoval` states.
   Because exploration is breadth-first, any failure reconstructs the exact
   shortest sequence of compositor events, user actions, and emitted `PhaseOp`
   lists from the initial state.

2. **Quiescence and liveness check (Tarjan SCC on settlement edges):**
   Restricts transitions from every reachable state to **settlement-only steps**
   (no new external user actions or hotplug events; pending client configures
   commit their `dimensions`, and sequences run only while the compositor or
   `renderNeedsManage` / `ManageWake` demands them):
   - **No livelock / oscillation:** Tarjan's strongly connected components
     algorithm verifies that the settlement subgraph contains **no cycles**
     (and specifically bounds convergence to at most two manage-render rounds).
   - **Exact scene convergence at terminal states:** at every settlement sink
     (no sequence pending and `renderNeedsManage == False`), the compositor's
     observable state matches `DesiredScene`:
     - `riverWindowShown w == placementShown (desired w)` (for every window with
       a positive target placement),
     - `riverSeatFocusedWindow == desiredEligibleFocus` whenever
       `RiverLayerFocus == FocusNone` or non-exclusive focus was reclaimed,
     - `riverActivePointerOp == scenePointerOp`,
     - `riverWindowFullscreen w` matches `Fullscreen OutputId` /
       `HiddenFullscreen`, and any `ReleasedByOutputRemoval` window on a shown
       or exited placement has healed.

## Extending the pattern to M4 and `Input`

Establishing this kernel for `Policy` and `Reconcile` first creates a template
for two upcoming areas without expanding initial scope:

- **M4 timers, submaps, and focus-follows-mouse ([`docs/m4-plan.md`](../m4-plan.md)):**
  per-chord binding enablement (`Disabled`, `Enabled`, `HeldPendingRelease`
  from M4-D03), single-shot `ensure_next_key_eaten` re-arming, the
  `cancel_ensure_next_key_eaten` vs. `ate_unbound_key` wire race, and core
  timer deadlines can plug directly into `AbstractRiverModel × SekiSessionModel`
  as pure `PhaseOp ManagePhase` transitions before wiring timer threads.
- **Multi-facet input configuration ([`Input.hs`](../../src/Seki/Run/Input.hs)):**
  splitting `SettingOutcome` into per-domain state machines (generic, libinput
  request/result and curve chains, XKB keymap upload and gated dependents) can
  later extract a pure `stepInput` Mealy machine checked by the same finite
  BFS/SCC engine.

## Implementation order

1. **Fix the two verified lifecycle seams ([#194](https://github.com/chiro/seki/issues/194), [#195](https://github.com/chiro/seki/issues/195))**
   with regression traces in `ReconcileTraceTest` / `PolicyTest`.
2. **Introduce `PhaseOp phase` and `inspectPhaseM` in `Seki.Run.Phase` ([#196](https://github.com/chiro/seki/issues/196))**,
   keeping `ci/check-phase-types.sh` and wire output unchanged.
3. **Refactor `ReconcileState` (`Applied`, `SeatApplied`) into explicit sum types ([#197](https://github.com/chiro/seki/issues/197))**
   verified by existing trace and pure-latency suites.
4. **Add `AbstractRiverModel` and the BFS/SCC finite-state model checker to `seki-test` ([#198](https://github.com/chiro/seki/issues/198))**,
   validating failure reporting against planted protocol/convergence bugs.
