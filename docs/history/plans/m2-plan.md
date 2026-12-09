# M2 Practical Implementation Plan

Status: **Complete** / Last updated: 2026-10-25

This document turns the M2 row in the specification into an ordered, testable
implementation plan. It builds on the completed [M1 plan](m1-plan.md) and
narrows the spec's original M2 row to the work that a ported xmonad
configuration needs, plus the floating, restart, and size-mismatch behavior
that daily use hits first.

Design questions are tracked in [Open design issues](#9-open-design-issues).
All eight are **Verified** against their required regressions, and the
[coverage ledger](#91-regression-coverage-and-closeout) links the evidence.
The [closeout checks](#91-regression-coverage-and-closeout) record which
[exit criteria](#6-exit-criteria) were checked, when, and with which
toolchain.

## 1. Outcome

M2 makes seki able to run a ported personal xmonad configuration. The reference
configuration is the maintainer's `xmonad.hs`, which uses a custom terminal and
border colors, `Tall ||| Mirror Tall ||| Full` under `avoidStruts`, a
`className`-based `manageHook` with `doShift`, a `startupHook` built from
`spawnOnce`, `ewmhFullscreen`, and modifier-less media and brightness keys
added with `additionalKeys`.

At the end of M2, the default `seki` process and the public `Seki` API must:

1. run a pure `ManageHook` on every new window, with `appId`, `title`,
   `isDialog`, `composeAll`, `(-->)`, `(=?)`, `doShift`, `doFloat`, and
   `doSink`;
2. run a `startupHook` once per session, with `spawnOnce` that does not
   repeat after a restart;
3. provide `additionalKeys` and `removeKeys`, and accept bindings with no
   modifier;
4. place floating windows above the tiled layer in output-relative logical
   coordinates, float dialogs by default, and expose `float` and `sink`
   actions;
5. move and resize floating windows with mod plus a pointer drag, and honor
   client move and resize requests for floating windows;
6. honor client fullscreen requests and provide a `toggleFullscreen` action;
7. apply a per-layout `Crop` or `Tolerate` policy when a client commits
   dimensions other than the proposed tile; and
8. restart into a new seki binary without losing workspaces, stack order,
   floating geometry, or layout state, by matching windows on river's
   version 4 identifier.

The ported reference configuration compiles against the public API and runs
in the release integration suite.

### 1.1 M1 work reused as complete

- The StackSet already holds the `floating` map with internal `float` and
  `sink`, and its properties pass.
- The inventory already stores each window's version 4 identifier, app_id,
  title, parent, and dimension hints.
- `setWindowCapabilities`, `setWindowContentClipBox`, and `setWindowClipBox`
  already have phase-safe wrappers.
- The real-river harness, the virtual-pointer probe, and the latency harness
  are release-gated.

### 1.2 Moved out of M2

These items were in the spec's M2 row or M1's deferral list. The reference
configuration does not use them.

| Item | New milestone | Reason |
|---|---|---|
| `inputRules` and the three input protocols | M3 | Laptop touchpad and keyboard settings are a daily-use need, not a porting need |
| `seki --recompile`, `--check`, and the configuration skeleton | M3 | M3 already owns the skeleton; M2 restarts into a binary the user built |
| Submaps and binding repeat | M4 onwards | They need a WM-side wake source that no other M2 feature needs |
| Focus-follows-mouse and the `focusModel` field | M4 onwards | The reference configuration sets `focusFollowsMouse = False` |
| Layer-shell focus arbitration beyond M1-D01 | M4 onwards | No design is recorded yet |

Bar output through EWMH, which the reference configuration gets from `ewmh`,
remains M3's IPC work. Session locking stays delegated to river and an
external locker.

## 2. Reference Baseline and Compatibility Rules

### 2.1 xmonad baseline

Port semantics from **xmonad 0.18.1**, the M1 pin, and from
**xmonad-contrib 0.18.1** for `ManageHook` combinators, `EZConfig`'s
`additionalKeys` and `removeKeys`, `SpawnOnce`, and `ewmhFullscreen`'s
`doFullFloat` behavior. Record the contrib tarball SHA-256 beside the M1 pin.

Port the xmonad ManageHook and Floating property suites where they apply.
Neither release archive has a ManageHook property suite, so WP2's properties
are written from `XMonad.ManageHook`'s definitions: `(=?)`, `(-->)`, and
`composeAll` against the Endos they build, and `doShift` and `doSink` against
`shiftWin` and `sink`. The
X11 resize and aspect-hint properties that M1 excluded return only where river
supplies the input. River supplies minimum and maximum dimensions and no
aspect ratio or size increment, so the aspect and increment properties stay
excluded with that reason recorded.

### 2.2 River baseline

The baseline remains river 0.4.5 or later with window management version 4.
M2 binds no new globals. Restoration requires version 4 identifiers. Against
version 3 it places every window with the normal initial-placement rules.

### 2.3 Semantic deviations must be named

Each deviation from xmonad gets a test and a module-doc note:

- `className =?` has no direct equivalent. Wayland clients report `app_id`,
  Xwayland clients report their class through the same field, and either may
  be absent;
- `isDialog` means "has a parent window", because river reports no window
  type; and
- `spawnOnce` state survives a seki restart through the state file, not
  through xmonad's extensible-state serialization.

## 3. Target Architecture

### 3.1 Data path

```text
river events -> Inventory -> CoreEvent (WindowCreated carries WindowProps)
             -> stepCore: ManageHook, Action, pointer op
             -> CoreState (StackSet + fullscreen set + pointer op + spawned-once set)
             -> planScene: tiles, floats, fullscreen
             -> reconcileManage / reconcileRender
```

### 3.2 New core types

- `WindowProps` holds `appId :: Maybe Text`, `title :: Maybe Text`,
  `parent :: Maybe WindowId`, and the dimension hints. The runtime fills it
  from the inventory at `manage_start`, after river guarantees these events
  have arrived.
- `Query a` is a reader over `WindowProps`. `ManageHook = Query (Endo
  StackSet)`, as in xmonad. It is pure and has no IO.
- `Placement` gains `Floating Rect`, `Centered Rect` for a float with no
  stored box, and `Fullscreen OutputId` beside `Omitted` and `Placed Rect`.
- `CoreState` gains a fullscreen set, the float raise order (M2-D02), an
  optional in-progress pointer operation, and a spawned-once set. These live beside the StackSet, not in it,
  so the ported StackSet properties remain unchanged.
- `SizePolicy = Crop | Tolerate` is a `LayoutClass` method with a `Crop`
  default and a `tolerant` modifier.
- `RestoreState` is a versioned record of identifier-keyed window entries,
  workspace layout state, output assignment by `wl_output` name, floating
  geometry, the float raise order, the fullscreen set, and the spawned-once
  set.

## 4. Work Packages

Each package lands with its unit tests, its real-river scenario, and its
documentation. A package is done only when all three land.

### WP1. Harness extensions

Deliverables:

- a scenario filter for the integration runner, so one scenario runs alone;
- probe windows that set `app_id`, set a parent, set minimum and maximum
  size, request `set_fullscreen` and `move`, and commit a size other than
  the configured one on demand; and
- probe pointer steps for press, absolute motion, and release with a held
  modifier, for mod plus drag.

Tests:

- the existing 14 scenarios pass unchanged, alone and as a suite; and
- a probe self-test checks each new request against river's echoed state.

### WP2. Window properties and ManageHook

Deliverables:

- `WindowProps` and `Query`, with `appId`, `title`, `isDialog`, `(=?)`,
  `(-->)`, `composeAll`, `doShift`, `doSink`, and `idHook`;
- a `manageHook` field in `Config` and `PolicyConfig`, run by `stepCore` in
  place of the bare `manageWindow` insert; and
- `def`'s `manageHook = idHook` until WP4 adds `isDialog --> doFloat`.

Tests:

- ported xmonad ManageHook properties and composition-order examples;
- a hook keyed on a missing `app_id` does not match;
- `doShift` to a hidden workspace hides the new window and keeps focus; and
- real-river scenario `m2-manage-shift`.

### WP3. Startup hook and key helpers

Deliverables:

- `startupHook :: Action l ()`, run once when the first output attaches;
- `spawnOnce`, which records its command string in the spawned-once set;
- `additionalKeys` and `removeKeys` over `keys`; and
- a public-API test that builds a configuration with modifier-less
  `Keysym 0x1008FF13`.

Tests:

- the startup hook runs exactly once across headless detach and reattach;
- `spawnOnce` with the same command spawns once;
- `additionalKeys` replaces a duplicate identity instead of failing
  validation; and
- real-river scenario `m2-startup-keys` presses an unmodified key and sees
  its spawn.

### WP4. Floating placement

Depends on M2-D01 and M2-D02.

Deliverables:

- `planScene` removes floating windows from the stack given to the layout
  and places them as `Floating Rect`, translated from output-relative to
  global coordinates;
- clamping and normalization per spec 3.5 on workspace moves and output
  resizes;
- floats stack above tiles, families stay together, and the focused float's
  family is on top;
- initial float size through `propose_dimensions(0, 0)`, centered on the
  output when no geometry is stored;
- public `float`, `sink`, and `doFloat`; and
- `def`'s `manageHook = isDialog --> doFloat`, which supersedes M1-D06.

Tests:

- ported xmonad Floating properties;
- generated scene properties: every float is inside its output after
  clamping, and no float is passed to a layout;
- the M1-D06 trace test changes on purpose: under `Full`, refocusing the
  parent leaves the dialog shown above it; and
- real-river scenario `m2-float-dialog`.

### WP5. Pointer operations

Depends on WP4 and M2-D05.

Deliverables:

- phase-safe wrappers for the pointer binding's `enable`, `op_start_pointer`,
  `op_end`, and `inform_resize_start` and `inform_resize_end`, each covered
  by `ci/check-phase-types.sh`. `get_pointer_binding` is not manage-only, so
  the runtime creates bindings per seat outside the manage phase, as it
  does key bindings, and enables them in the next manage sequence;
- a `pointerBindings` field with mod plus button 1 to move and mod plus
  button 3 to resize, which floats a tiled window first;
- core events for `op_delta` and `op_release`, using the cumulative offset;
  and
- client `pointer_move_requested` and `pointer_resize_requested` handling
  per M2-D05.

Tests:

- a pure reducer trace for move and resize, including a release after the
  window closed;
- a resize never produces a dimension below the window's minimum hint or one;
  and
- real-river scenario `m2-pointer-drag` drags and resizes by pixels.

### WP6. Fullscreen

Depends on M2-D03.

Deliverables:

- the `fullscreen` capability advertised to every new window, replacing
  M1's empty set;
- wrappers for `fullscreen(output)`, `exit_fullscreen`, `inform_fullscreen`,
  and `inform_not_fullscreen`;
- the fullscreen set, `toggleFullscreen`, and handling of
  `fullscreen_requested` and `exit_fullscreen_requested`;
- exit and output-removal handling that proposes and positions the window in
  the same manage sequence; and
- exit on any focus change to another window on the same output (M2-D03).

Tests:

- the unsupported-request test changes on purpose: fullscreen requests now
  change state, and maximize and minimize still do not;
- removing the fullscreen window's output places it where its workspace went
  in one sequence: fullscreen on the output that now shows the workspace, or
  hidden with no request when the workspace is hidden. River has already
  exited fullscreen, so seki sends no `exit_fullscreen`;
- a hidden workspace's fullscreen window covers no output: it is hidden, and
  a workspace switch sends no fullscreen request. Showing the workspace on
  another output sends `fullscreen` alone, and a window that leaves the set
  while hidden exits fullscreen at once; and
- real-river scenario `m2-fullscreen`.

### WP7. Crop and Tolerate

Depends on M2-D04.

Deliverables:

- `sizePolicy` in `LayoutClass`, `tolerant`, and `ModifiedLayout`;
- `Crop` sends `set_content_clip_box` so content plus border stays inside the
  tile, including while a proposal is pending; and
- `Tolerate` places the actual size at the tile's top-left and honors the
  minimum and maximum hints when proposing.

Tests:

- generated reconcile traces: under `Crop` no content pixel leaves its tile
  for any commit size;
- the M1 accepted-oversized-commit test changes on purpose; and
- real-river scenario `m2-size-policy` with an oversized probe window under
  both policies.

### WP8. Restart and restoration

Depends on WP4, WP6, and M2-D06.

Deliverables:

- `Read` and `Show` for `Tall`, `Full`, `Choose`, `Mirror`, and the
  `ModifiedLayout` from WP7, plus a `Read` superclass for `LayoutClass`;
- `RestoreState` with a version number, written atomically under
  `$XDG_RUNTIME_DIR/seki/`;
- a `restart` action that checks the target is an executable file, sends
  `stop`, waits for `finished`, writes the state, closes the connection, and
  calls `executeFile` on the executable path recorded at startup, passing
  `--restore <file>` (M2-D06);
- reconnection and restoration in the same process when `executeFile`
  fails;
- `seki --restore <file>` and restoration on startup; and
- a `Mod-q` default binding.

Tests:

- `RestoreState` round-trips through `show` and `read` for generated states;
- a restore drops entries whose windows are gone and places new windows
  normally;
- an unknown state version starts fresh and logs why;
- a missing or non-executable target refuses the restart before `stop`, and a
  failing `executeFile` reconnects and restores in-process; and
- real-river scenario `m2-restart` restarts with floats, a non-default layout,
  and windows on two workspaces, then compares pixels before and after.

Status (2026-10-25): implemented. `Seki.Internal.Core.Restore` holds the saved
form, keyed only by window identifier and `wl_output` name, and
`restoreCore` owns every saved-versus-live rule. The runtime sends `stop`
after the `manage_finish` of a sequence whose restart check passed, and
`finished` ends the session after `destroy`. `Seki.Run.Restart` and
`runSessions` write the state, exec, and fall back in-process. Beyond the
list above, the handover spike (M2-D08) added three changes: the runtime
accepts a `render_start` before the first `manage_start`, the state is keyed
by the inventory of the last drain, and `launchDetached` double-forks so a
launched program is never seki's child after an exec. A custom layout must
now derive `Read`.

### WP9. Reference configuration port

Deliverables:

- `test-public/PortedConfig.hs`, a port of the reference configuration that
  compiles against the public API only; and
- the integration suite runs it as `m2-reference-config`.

Tests:

- the port compiles with `-Werror`;
- its `manageHook` shifts an `Emacs` app_id window to `emacs`; and
- its startup hook spawns each command once across a restart.

Status (2026-10-25): implemented. `seki-public` checks the port's modifier,
terminal, workspaces, borders, layouts, and added keys, and the
`seki-reference-config` executable builds it with `-Werror`. The
`m2-reference-config` scenario runs that executable on real river with
logging stubs on `PATH` and covers the three tests above, the click, the
terminal, volume, and lock bindings, and the bindings after a restart. The
port's module documentation names each deviation from the oracle.

### WP10. Latency evidence and closeout

Deliverables:

- rerun the latency harness with floats, a fullscreen window, and the
  `Crop` clip box in the workload;
- update the spec milestone table, README, `wire-protocol.md`,
  `reconciliation.md`, and `integration-testing.md`; and
- the coverage ledger in this plan.

Tests:

- the M1 budgets still hold;
- all M1 and M2 scenarios pass in the pinned release command.

Status (2026-10-25): implemented. `seki-latency` takes a required workload.
`m2` opens six tiles and two parent-hinted dialogs, which the default dialog
hook floats over each other, and each group changes focus, sends Shrink or
Expand so every `Crop` tile gets a new clip box, may request client
fullscreen, views the empty workspace and back, and may request the exit. The
pure model `Seki.Latency.Workload` states what the probe must observe after
each action and what the output must show, and every action waits for the
keyboard owner and committed sizes it predicts. Pictures are checked only
outside the measured interval. Five alternating trial pairs met every budget,
with medians of 0.06 ms pure p99, 0.17 ms manage p99, 0.24 ms render p99, and
a 2.2 ms largest stop-the-world pause; see the [M2 report](../latency/m2/report.md).
The probe now counts only live buffers against its limit of 128, since the
m2 workload resizes every tile 225 times per run, which exhausted the old
lifetime limit within 120 actions. The pure workload
adds fullscreen, a dialog click, and a client-sized float, and its checksum
now forces the fullscreen set, the pointer op, and each tile's size policy.
The ManageHook and floating properties run at 1000 QuickCheck cases.

## 5. Dependency and Merge Order

1. WP1 harness extensions.
2. WP2 ManageHook and WP3 startup hook and keys, in either order.
3. WP4 floating.
4. WP5 pointer operations, WP6 fullscreen, and WP7 size policy, in any order.
5. WP8 restart and restoration.
6. WP9 reference configuration port.
7. WP10 latency and closeout.

WP1 lands first because every later package adds a real-river scenario.
WP4 lands before WP5 because a drag needs a float layer. WP8 lands after
WP4, WP6, and WP7 because it serializes the state they add.

## 6. Exit Criteria

M2 is complete only when all of the following are true:

- every design issue in section 9 is **Verified** with linked evidence;
- the ManageHook and Floating property suites pass at 1000 QuickCheck cases;
- the reference configuration port compiles against the public API and
  passes `m2-reference-config`;
- dialogs float by default and the M1-D06 test asserts the new behavior;
- mod plus drag moves and resizes a float on real river;
- a client fullscreen request covers the output, and exit restores the tile
  in one sequence;
- under `Crop` no content leaves its tile, and under `Tolerate` the window
  keeps its committed size;
- a restart on real river preserves workspaces, stack order, focus, float
  geometry, and layout state for every surviving window;
- all 14 M1 scenarios and every M2 scenario pass;
- the latency report meets the M1 budgets with the M2 workload; and
- `cabal build all`, `cabal test all`, `fourmolu --mode check`,
  `ci/check-package.sh`, `ci/check-phase-types.sh`, and the pinned release
  integration command pass.

## 7. Risks and Early Spikes

| Risk | Early check | Mitigation |
|---|---|---|
| River does not keep version 4 identifiers across a WM reconnect | A WP8 spike before any restore code: stop seki, start a second instance, compare identifiers on real river | Fall back to version 3 placement and record the gap in spec 3.7 |
| `executeFile` from a non-threaded runtime leaks the Wayland socket or child reapers | The same spike execs a trivial binary and checks open fds | Close the connection explicitly before exec and set close-on-exec on every fd |
| A rebuilt binary crashes at startup and leaves river unmanaged | WP8 scenario restarts into a binary that exits immediately | Document the river init loop (M2-D06); a precheck refuses a missing target |
| `set_content_clip_box` does not cover the pending-proposal frame | A WP7 mock trace with a delayed `dimensions` event | Send the clip box with every render position, not only after settlement |
| Fullscreen exit conflicts with M1's one-proposal-in-flight rule | A WP6 mock trace that exits fullscreen while a proposal is pending | Resolve in M2-D03 before WP6 |
| Probe changes destabilize the M1 scenarios | WP1 runs the 14 scenarios alone and together | Keep the old probe defaults and add requests behind arguments |
| Holding a media key no longer repeats, unlike xmonad on X11 | Note it in the reference port | Binding repeat is in M4 onwards; pull it into M3 if daily use shows the gap |

## 8. Planning Decisions

1. **Use the maintainer's xmonad.hs as the acceptance oracle.** The spec's
   criterion "the main parts of my own xmonad.hs can be ported" becomes a
   compiled test file instead of a judgment call.
2. **Split the spec's M2 row.** `inputRules`, recompile, submaps, binding
   repeat, and focus-follows-mouse move out, because the reference
   configuration does not need them and two of them need a wake source no
   other M2 feature uses.
3. **Keep floating, restart, and Crop/Tolerate in M2.** Tiled dialogs,
   losing state on every configuration change, and overflowing clients are
   the first problems daily use hits.
4. **Keep new state beside the StackSet.** The fullscreen set, pointer
   operation, and spawned-once set live in `CoreState`, so the ported
   StackSet properties stay as they are.
5. **Restart into a prebuilt binary.** M2 adds no build orchestration. M3's
   recompile workflow reuses the M2 restart path.

## 9. Open Design Issues

Status lifecycle and rules follow [M1 section 9](m1-plan.md#9-open-design-issues).

| ID | Issue | Priority | Status | Affected work |
|---|---|---|---|---|
| M2-D01 | Float geometry and the border | P1 | Verified | WP4, WP5 |
| M2-D02 | Float stacking against families | P2 | Verified | WP4 |
| M2-D03 | Fullscreen representation and exit | P1 | Verified | WP6, WP8 |
| M2-D04 | Crop while a proposal is pending | P1 | Verified | WP7 |
| M2-D05 | Client move and resize requests | P3 | Verified | WP5 |
| M2-D06 | Restore state contents and output mapping | P1 | Verified | WP8 |
| M2-D07 | Pointer operation lifecycle on river | P1 | Verified | WP5 |
| M2-D08 | Window-manager handover on river | P1 | Verified | WP8 |

### M2-D01. Float geometry and the border

- **Problem:** M1-D07 makes a tile include the border and insets content.
  Spec 3.5 stores `FloatGeom = Rect` without saying whether it includes the
  border. The StackSet comment says global coordinates, while spec 3.5 says
  output-relative.
- **Proposed resolution:** a float `Rect` is the content box in
  output-relative logical coordinates, and the border is drawn outside it.
  A drag moves the content box. Fix the StackSet comment.
- **Decision (2026-10-18):** adopt the proposed resolution. Proposals,
  committed dimensions, size hints, `set_position`, and `op_delta` all address
  the content box, so storing content needs no conversion, and a border-width
  change does not move content. Tiles include the border only because layouts
  partition space. Rejected: the outer box including the border, which converts
  by twice the border width at every request; and xmonad's `RationalRect`,
  which rescales floats on a differently sized output and reverses spec 3.5.
- **Affected text:** spec 3.5, and the `FloatGeom` comment in
  `src-core/Seki/Internal/Core/StackSet.hs`.
- **Required regression:** a scene test that a float's content rectangle
  equals its stored geometry plus the output origin.
- **Verified (WP4):** "M2-D01: a float's content rectangle is its stored
  geometry plus the output origin" in
  [SceneTest](../../../test/Seki/Internal/Core/SceneTest.hs). The `FloatGeom`
  comment in `StackSet.hs` and spec 3.5 now describe the output-relative
  content box. A float with no stored box is `ClientSized`, proposed 0 × 0
  and centered at its committed size; the committed size never becomes
  stored geometry.

### M2-D02. Float stacking against families

- **Problem:** M1-D03 raises the focused window's family. It does not say
  where floats sit when a tiled parent has a floating child, or which float
  is on top when focus moves to a tile.
- **Proposed resolution:** all tiled families first, then floating families
  in a remembered raise order, with the focused float's family last. A
  floating child of a tiled parent stacks with the floats.
- **Decision (2026-10-18):** adopt the proposed resolution. `CoreState`
  keeps the float raise order beside the StackSet. Focusing or clicking a
  float moves its family to the top of that order; focusing a tile leaves it
  unchanged. A focused tile never rises above a float, as in xmonad. Parent
  adjacency from M1-D03 holds within each tier only. WP8 serializes the raise
  order. Rejected: StackSet order with only the focused float raised, which
  reshuffles overlapping floats whenever focus leaves them; and M1-D03
  unchanged, which lets a focused tile cover floats.
- **Affected text:** spec 3.1 stacking order, and plan sections 3.2 and
  M2-D06.
- **Required regression:** scene tests for a floating dialog over its tiled
  parent and for focus moving to a tile while two floats overlap.
- **Verified (WP4):** "M2-D02: a floating dialog stacks over its tiled parent,
  focused or not" and "M2-D02: focus moving to a tile leaves two overlapping
  floats in their order" in
  [SceneTest](../../../test/Seki/Internal/Core/SceneTest.hs), the raise-order
  reducer tests and generated property in
  [EventTest](../../../test/Seki/Internal/Core/EventTest.hs), the M1-D06 trace in
  [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs), and the
  real-river scenario `m2-float-dialog`. The raise order is
  `coreRaiseOrder :: [WindowId]`, bottom to top. Floating families follow
  the raise order of their most recently raised member.

### M2-D03. Fullscreen representation and exit

- **Problem:** the StackSet has no fullscreen field. Exit needs a proposal in
  the same sequence, while M1 keeps one proposal in flight per window.
- **Evidence:** river's `fullscreen` request makes the compositor own the
  window's position and size, hides its border, and answers with a
  `dimensions` event. After `exit_fullscreen` the position and size are
  undefined until a manage sequence sends `propose_dimensions` and
  `set_position`, which river asks for in the same sequence as the exit.
- **Proposed resolution:** a fullscreen set in `CoreState` keyed by window.
  A fullscreen window on a visible workspace is placed as `Fullscreen` on that
  workspace's output and stacked on top. Exit supersedes the pending proposal
  for that window. Fullscreen is serialized by WP8.
- **Decision (2026-10-18):**
  - Representation: river's native fullscreen with a fullscreen set in
    `CoreState`. The window keeps its StackSet position, its tile slot, and
    its float state. When its workspace moves to another output, seki sends
    `fullscreen` for the new output. While its workspace is hidden the window
    stays in the set and is hidden like any other window.
  - Stacking: a fullscreen window is placed as `Fullscreen` and stacks above
    both tiers from M2-D02.
  - Focus: any StackSet focus change from a fullscreen window to another window
    on the same output exits fullscreen in the same manage sequence. This
    includes a key binding, a click, and a new window that the ManageHook
    inserts and focuses there. Switching workspaces keeps the window in the
    set.
  - Refinement (WP6, 2026-10-20): the focus rule is an invariant that
    `syncFullscreen` restores after every core event. A window stays in the
    set only while it is managed and is its own workspace's focus, on a shown
    or hidden workspace. A fullscreen request from a window that is not its
    workspace's focus is dropped, so a client request never steals focus.
    The output hint in `fullscreen_requested` is ignored: the window goes
    fullscreen on its own workspace's output, since honoring the hint would
    move the window to another workspace.
  - Hidden workspace: the window stays fullscreen in river on its last
    output and its client stays informed, so a workspace switch sends no
    fullscreen request. It is hidden, so it covers no output and the
    workspace shown there stays visible. Showing its workspace on the same
    output sends nothing fullscreen-related, and on another output
    `fullscreen` alone. A window that leaves the set while hidden gets
    `exit_fullscreen` and `inform_not_fullscreen` at once, so river and the
    client never hold a fullscreen state the core has dropped.
  - Output removal: river exits fullscreen itself, as if `exit_fullscreen`
    were made in the manage sequence that reports the removal. In that
    sequence seki sends `fullscreen` for the output that now shows the
    window's workspace. When the workspace becomes hidden seki sends
    nothing, since the client still believes it is fullscreen, and showing
    the workspace later sends `fullscreen` alone. A window that leaves the
    set before then gets `inform_not_fullscreen` alone.
  - Proposals: entering fullscreen drops the window's proposal state, and
    `dimensions` events while fullscreen settle nothing. Exit sends a new
    proposal for the window's tile or float in the same sequence, regardless
    of any earlier pending proposal. `set_position` is rendering state, which
    river applies at the next `render_finish` whichever sequence carries it.
    Seki sends it in the render sequence once the client commits the proposed
    size, as it does for every tile.
  - Rejected: xmonad's `doFullFloat` and `sink`, which returns a previously
    floating window to the tiled layer and draws the border itself; leaving
    the fullscreen window above a newly focused window, which sends keyboard
    input to a covered window; and drawing the focused window above the
    fullscreen window.
- **Affected text:** spec 4.1 fullscreen row and 4.2 request policy; plan
  sections 3.2 and WP6.
- **Required regression:** a mock trace that exits fullscreen with a
  proposal pending and settles to the tile, and a reducer test that a focus
  change on the same output exits fullscreen while a workspace switch does
  not.
- **Verified (WP6):** "M2-D03: exiting fullscreen with a proposal pending
  proposes the tile again and settles to it" in
  [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs), and "M2-D03:
  a focus change on the same output exits fullscreen while a workspace switch
  does not" in [EventTest](../../../test/Seki/Internal/Core/EventTest.hs). The
  generated property "the fullscreen set holds only managed windows that
  focus their own workspace" checks the invariant. "M2-D03: a fullscreen
  tile keeps its slot and covers its workspace's output above both tiers" in
  [SceneTest](../../../test/Seki/Internal/Core/SceneTest.hs) checks placement and
  stacking. The output-removal and hidden-workspace traces, and the
  real-river scenario `m2-fullscreen`, check the rest. The set is
  `coreFullscreen :: Set WindowId`. A hidden workspace's member is placed
  `HiddenFullscreen`, distinct from `Omitted`, so the reconciler keeps its
  fullscreen state while hidden. The reconciler records per window
  whether river has it fullscreen on an output, or dropped it with a removed
  output while the client still believes it is fullscreen.

### M2-D04. Crop while a proposal is pending

- **Problem:** M1 shows a window at its last settled size at the new
  top-left while a proposal is pending, which can overflow the tile.
- **Proposed resolution:** under `Crop` every render position also sends a
  content clip box equal to the tile's content box.
- **Decision (2026-10-18):**
  - `Crop`, the default, sends a content clip box equal to the tile's content
    box on every render, including while a proposal is pending. Content and
    border never leave the tile.
  - `Tolerate` never clips. It proposes the tile clamped to the window's
    minimum and maximum hints and shows the committed size at the tile's
    top-left, so an oversized client may overlap its neighbors. This matches
    the default placement of xmonad's `layoutHints`.
  - Under either policy a commit smaller than the tile leaves a gap, because a
    clip box cannot enlarge content. Floats and fullscreen windows take no
    size policy.
  - Rejected: clipping only after settlement, which lets the pending frame
    overflow; hiding a window while its proposal is pending, which blinks on
    every layout change; centering under `Tolerate`; and clipping oversized
    commits under `Tolerate`, which would leave it different from `Crop` only
    in its proposals.
- **Affected text:** spec 3.3 mismatch policy; `reconciliation.md`.
- **Required regression:** a generated trace asserting that the clip box is
  inside the tile at every render under `Crop`, and that `Tolerate` sends no
  clip box and keeps the committed size.
- **Verified (WP7):** the generated Full, Tall, and Mirror Tall traces in
  [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs) generate commit
  sizes above and below each proposal and delayed `dimensions` events. They
  assert that every render showing a `Crop` tile has a clip box equal to the
  tile's content box in effect at the tile's top-left, so no committed
  content pixel leaves its tile, including while a proposal is pending.
  Dropping the clip request while a proposal is pending fails all three.
  "M2-D04: generated Tolerate traces never clip, keep the committed size, and
  propose within the hints" and its Full variant check `Tolerate` with
  generated `dimensions_hint` events. "M2-D04: a Crop tile's clip box is
  untouched while fullscreen and fits its new tile after exit" and the
  tile-to-float trace cover the windows that take no policy, and the
  real-river scenario `m2-size-policy` checks both policies in pixels. The
  policy is `sizePolicy :: l -> SizePolicy` on `LayoutClass`; the scene
  places a tile as `Placed SizePolicy Rect` from its workspace's layout, and
  `tolerant` wraps a layout in `ModifiedLayout Tolerant`, named apart from
  the `Tolerate` constructor. The reconciler records the clip box river has
  and sends `set_content_clip_box` only when it changes, leaving it untouched
  for a hidden or covering window. The spec's planned `sizePolicyDefault`
  configuration field is dropped, since `tolerant` applied to `layoutHook`
  does the same.

### M2-D05. Client move and resize requests

- **Problem:** spec 4.2 allows either starting an operation or ignoring the
  request.
- **Proposed resolution:** start the operation for a floating window and
  ignore the request for a tiled window.
- **Decision (2026-10-18):** adopt the proposed resolution. A client-drawn
  title bar or edge drag moves or resizes a float through the same operation
  as mod plus drag, and never floats a tiled window. Rejected: floating a
  tiled window on a title-bar drag, which a small accidental drag triggers;
  and ignoring every request, which leaves client title bars on floats inert.
- **Affected text:** spec 3.5 and the 4.2 `pointer_move/resize_requested` row.
- **Required regression:** a reducer test for both cases.
- **Verified (WP5):** "M2-D05: a client request on a tiled window is ignored
  and the window stays tiled" and "M2-D05: a client request on a float starts
  the op without changing focus" in
  [EventTest](../../../test/Seki/Internal/Core/EventTest.hs). The left-edge resize
  and op swap traces in
  [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs) drive the same
  op from `pointer_resize_requested` and `pointer_move_requested` through the
  policy. Spec 3.5 and the 4.2 rows describe the op. River's handling of a
  client op is recorded in M2-D07.

### M2-D06. Restore state contents and output mapping

- **Problem:** spec 3.7 lists tag, floating state, and stack position.
  The StackSet also holds focus, the output assignment, and per-workspace
  layout state. `OutputId` values are Wayland object IDs and change across a
  reconnect.
- **Proposed resolution:** serialize every workspace's stack by identifier,
  each workspace's layout, the current and visible assignment keyed by the
  output's `wl_output` global name, floats, the float raise order, the
  fullscreen set, and the spawned-once set. Unknown output names leave their workspaces hidden. The
  inventory stores that registry name as a `Word32`, not the connector name.
  The WP8 spike checks that it is stable across a WM reconnect; if it is not,
  bind `wl_output` version 4 and key by connector name.
- **Decision (2026-10-18):**
  - Contents: adopt the proposed resolution. The file is `Read`/`Show` text
    behind a version header, written atomically. An unknown version starts
    fresh and logs why. Against window management version 3 no window
    matches, so every window gets normal placement.
  - Restart target: seki records its executable path at startup and execs
    that path, so a build replaced in place runs on restart. `/proc/self/exe`
    is rejected because it refers to the old file after a rebuild replaces it.
  - `spawnOnce`: the spawned-once set is serialized, as in xmonad-contrib's
    `SpawnOnce`. Rejected: an `isRestart` flag, which never runs a command
    added to the configuration after the session's first start.
  - Failure: the restart action refuses before `stop` when the target is not
    an executable file. If `executeFile` fails, the same process reconnects
    and restores from the state file it wrote. A new binary that crashes at
    startup is covered by a documented river init loop that starts seki again.
    Rejected: a shipped fallback binary under a supervisor, which overlaps
    M3's configuration skeleton.
- **Affected text:** spec 3.7 and 5.2; plan WP8; README requirements once WP8
  lands.
- **Required regression:** the `m2-restart` scenario and a round-trip
  property.
- **Verified (WP8):** "a saved state decodes from its encoding", "a saved
  generated core decodes from its encoding", "survivors keep their place,
  gone windows are dropped, and new windows place normally", "any saved state
  restores over any inventory to a valid core", and the unknown-output,
  headless, dropped-tag, layout-fallback, and no-identifier cases in
  [RestoreTest](../../../test/Seki/Internal/Core/RestoreTest.hs); the restart
  check and state-file cases in
  [RestartTest](../../../test/Seki/Run/RestartTest.hs); "a refused restart logs
  why and sends no stop" and "a restore keeps saved windows in their tile and
  places the rest by the manage hook" in
  [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs); "a failed
  exec reconnects on the socket path and restores in the same process" and
  the unknown-version run in [SessionsTest](../../../test/Seki/Run/SessionsTest.hs);
  and the real-river scenarios `m2-restart` and `m2-restart-fallback`.

### M2-D07. Pointer operation lifecycle on river

- **Problem:** the protocol does not say which window a pointer binding's
  press targets, whether a client op can start with no button held, how
  `op_release` and the binding's `released` are ordered, whether
  `op_start_pointer` works in the sequence that carries `op_end`, whether an
  op survives its window closing, or whether `pointer_enter` follows
  `op_end`. The WP5 design depends on each answer.
- **Evidence (river 0.5.0, 2026-10-24):** a throwaway real-river scenario
  logged every seat, window, and pointer binding event in order:
  - `pointer_enter(W)` arrives when the pointer first lies over W, long
    before a press. A press that a binding consumes sends no
    `window_interaction`; an unbound press does.
  - A client `xdg_toplevel.move` with no button held never reaches the
    window manager: river sends no `pointer_move_requested`. With the button
    held it does. The spike also saw `op_release` with the first `op_delta`
    while the button was still held. Seki's own op does not reproduce that
    (see the 2026-10-26 correction below).
  - Releasing the button of a binding op delivers `op_delta`, `op_release`,
    and then the binding's `released`, all before one `manage_start`. The
    `op_delta` repeats the last cumulative offset, so a press with no motion
    delivers `op_delta(0, 0)`. The `m2-pointer-drag` scenario found this.
  - `op_end` and `op_start_pointer` in one manage sequence leave the old op
    running: later `op_delta` events stay cumulative from the old start and
    no new `op_release` follows.
  - A window closing mid-op does not end the op. `op_delta` keeps coming,
    and `op_release` follows the button release.
  - River sends no `pointer_leave` at op start. After `op_end` it sends
    `pointer_leave` and `pointer_enter` only when the window under the
    pointer changed, so the last `pointer_enter` still names it.
- **Decision (2026-10-24):**
  - A binding targets the window of the seat's last `pointer_enter`, which
    the runtime tracks per seat and clears on `pointer_leave` or close. A
    press with no such window starts nothing.
  - A client op ends on `op_release` like any other. No fallback ends it on a
    later interaction, since river never forwards a request without a held
    button.
  - The binding's `released` also ends a binding op. It arrives after
    `op_release`, so it is normally a no-op.
  - A tiled window floats at the first nonzero delta, so the repeated
    `op_delta(0, 0)` of a click leaves it tiled.
  - Replacing an op sends `op_end` in one manage sequence and
    `op_start_pointer` in the next.
  - A window that closes mid-op ends the op in the core, so seki sends
    `op_end` in the manage sequence that reports the close.
  - Hover needs no re-resolution after `op_end`.
- **Affected text:** spec 3.5; `reconciliation.md`.
- **Verified (WP5):** the spike outcomes above; the spike code was deleted
  after the run. "a binding press with no motion, whose release repeats a zero
  delta, leaves a tile tiled" and "a release after the window closed changes
  nothing" in [EventTest](../../../test/Seki/Internal/Core/EventTest.hs), "an op
  that replaces another starts in the sequence after the one that ends it" in
  [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs), the hover
  test in [RuntimeTest](../../../test/Seki/Run/RuntimeTest.hs), and the real-river
  scenario `m2-pointer-drag`.
- **Correction (2026-10-26, issue #24):** a client-drawn title bar drag
  follows every motion until the release on river 0.5.0. The real-river
  scenario `m2-client-move` moves a probe dialog by two motions with the
  button held, and a throwaway run with zenity 4.2.2 followed nine motions.
  River 0.5.0 sends `op_release` only after a release in op mode leaves no
  button held (`Cursor.zig` `processButton`), so the spike's early
  `op_release` did not come from the held drag itself.

### M2-D08. Window-manager handover on river

- **Problem:** a restart hands river from one seki connection to the next.
  The protocol does not say whether river sends more sequences between
  `stop` and `finished`, how soon a new manager can bind, what a new manager
  sees first, or which window state river keeps across managers. The WP8
  design depends on each answer.
- **Evidence (river 0.5.0, 2026-10-25):** a throwaway real-river scenario
  opened a tile, a dialog with a parent, and a fullscreen window, stopped
  the manager, and connected a second one in the same process, logging
  every manager event with its time. River's source explains each result.
  - `stop` sent inside an open manage sequence drew `finished` 0.3 ms later
    and no other manager event. River ends an open sequence itself, makes
    every object inert, and sends `finished` in the same dispatch, so a
    request after `stop` changes nothing.
  - A second manager that bound 17 ms after the first sent `destroy` got
    `output`, `window`, `seat`, and `manage_start` in that order, and no
    `unavailable`.
  - A second manager that bound 0.02 ms after `stop` got no `unavailable`
    either, but its first sequence was a `render_start`, and the runtime
    failed with an out-of-order sequence error. River's manage and render
    state belongs to the compositor, not to the manager, so a render that
    was pending when the old manager left goes to the new one.
  - Window identifiers and `wl_output` names were equal across the two
    managers. The dialog's `parent` event was not sent again, and its
    parent was still unset 1.5 s later: river compares `parent` with what
    it last sent, and keeps that across managers.
  - River clears each window's fullscreen state when its manager goes. The
    window that covered the output before showed as a tile under the
    second manager.
  - River sends `closed` for every window when it processes `stop`, before
    `finished`. The first in-process fallback run saved a state that named
    no window, since the inventory had none left when the session ended.
  - After an exec from the non-threaded runtime, the new image held fds 0
    to 2, its own timerfd, its new Wayland socket, and one socket the test
    harness passed when it spawned seki. No descriptor of the old image
    survived. A bare `seki` found on PATH through a symlink was recorded
    and execed as that symlink's path, and the bindings worked after the
    exec.
  - Five crash restarts, each a `SIGKILL` followed at once by a new seki,
    and every exec restart in the scenarios bound without `unavailable`.
  - `ci/run-integration.sh` runs the integration binary directly, not
    through `cabal test`, so the `build-tool-depends` `seki` is not on
    PATH; the script passes its path in `SEKI_EXECUTABLE`.
- **Decision (2026-10-25):**
  - The runtime answers a `render_start` that comes before the first
    `manage_start`.
  - seki sends `stop` after `manage_finish` and answers any sequence that
    arrives before `finished` as usual.
  - A restored window keeps its float state from the saved file. An
    unmatched dialog after a restart has no parent in river and is placed
    as a window without one.
  - A restored fullscreen window starts from a fresh reconcile state, so
    seki sends `fullscreen` again when its workspace is shown.
  - The saved state is keyed by the inventory of the last drain, which
    names exactly the windows the core holds.
  - The bounded `unavailable` retry stays, for a crash restart that races
    river's teardown, although it never fired here.
- **Affected text:** spec 3.7; plan WP8; `wire-protocol.md` 7.6.
- **Verified (WP8):** "M2-D08: answers a render sequence that comes before
  the first manage sequence" and "a manage plan that asks to stop sends stop
  once after manage_finish, then destroy on finished" in
  [RuntimeTest](../../../test/Seki/Run/RuntimeTest.hs); the fallback trace in
  [SessionsTest](../../../test/Seki/Run/SessionsTest.hs), which sends the closes
  river sends; and `m2-restart`, whose fullscreen window covers workspace 2
  again after the restart. The spike code was deleted after the run.

### 9.1 Regression coverage and closeout

Each entry below names the tests and scenarios that assert its required and
additional regressions. WP10 added the latency workload, which drives
M2-D02, M2-D03, and M2-D04 on real river.

| Decision | Regression evidence |
|---|---|
| M2-D01 | "M2-D01: a float's content rectangle is its stored geometry plus the output origin" and the generated property "every float lies inside its output with its border, and no float reaches a layout" in [SceneTest](../../../test/Seki/Internal/Core/SceneTest.hs). The `m2-float-dialog` scenario in [M2.hs](../../../integration/Seki/Integration/M2.hs) checks a client-sized dialog centered at its own size, and `m2-pointer-drag` checks that a drag moves the stored content box by exact pixels. |
| M2-D02 | "M2-D02: a floating dialog stacks over its tiled parent, focused or not" and "M2-D02: focus moving to a tile leaves two overlapping floats in their order" in [SceneTest](../../../test/Seki/Internal/Core/SceneTest.hs). The raise-order reducer tests and the generated property "the raise order holds each float once, with a focused float on top" in [EventTest](../../../test/Seki/Internal/Core/EventTest.hs). The M1-D06 trace "Full focuses a new child and hides it when its parent is refocused" in [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs) now keeps the dialog shown. `m2-float-dialog` checks it in pixels, and the M2 [latency workload](../../internals/latency.md) checks the final order of two overlapping dialogs after it raised them 24 times. |
| M2-D03 | "M2-D03: exiting fullscreen with a proposal pending proposes the tile again and settles to it" and the output-removal and hidden-workspace traces in [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs). "M2-D03: a focus change on the same output exits fullscreen while a workspace switch does not" and the generated property "the fullscreen set holds only managed windows that focus their own workspace" in [EventTest](../../../test/Seki/Internal/Core/EventTest.hs). "M2-D03: a fullscreen tile keeps its slot and covers its workspace's output above both tiers" in [SceneTest](../../../test/Seki/Internal/Core/SceneTest.hs). The `m2-fullscreen` and `m2-restart` scenarios, and the latency workload's 90 client fullscreen entries per trial, each confirmed by the committed size, with exits by focus, by request, and across a workspace switch. |
| M2-D04 | The generated Full, Tall, and Mirror Tall traces, "M2-D04: generated Tolerate traces never clip, keep the committed size, and propose within the hints", and "M2-D04: a Crop tile's clip box is untouched while fullscreen and fits its new tile after exit" in [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs). "M2-D04: each workspace's tiles take its layout's size policy, and floats and fullscreen windows take none" in [SceneTest](../../../test/Seki/Internal/Core/SceneTest.hs). `m2-size-policy` checks both policies in pixels, and the latency workload resizes all six `Crop` tiles 225 times per trial. |
| M2-D05 | "M2-D05: a client request on a tiled window is ignored and the window stays tiled" and "M2-D05: a client request on a float starts the op without changing focus" in [EventTest](../../../test/Seki/Internal/Core/EventTest.hs). The left-edge resize and op swap traces in [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs) drive the op from client requests through the policy. |
| M2-D06 | "a saved state decodes from its encoding", "a saved generated core decodes from its encoding", "survivors keep their place, gone windows are dropped, and new windows place normally", and "any saved state restores over any inventory to a valid core" in [RestoreTest](../../../test/Seki/Internal/Core/RestoreTest.hs). The restart check and state-file cases in [RestartTest](../../../test/Seki/Run/RestartTest.hs). "a refused restart logs why and sends no stop" and "a restore keeps saved windows in their tile and places the rest by the manage hook" in [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs). "a failed exec reconnects on the socket path and restores in the same process" and the unknown-version run in [SessionsTest](../../../test/Seki/Run/SessionsTest.hs). The scenarios `m2-restart`, `m2-restart-fallback`, and `m2-reference-config` in [Restart.hs](../../../integration/Seki/Integration/Restart.hs) and [Reference.hs](../../../integration/Seki/Integration/Reference.hs). |
| M2-D07 | "a binding press with no motion, whose release repeats a zero delta, leaves a tile tiled" and "a release after the window closed changes nothing" in [EventTest](../../../test/Seki/Internal/Core/EventTest.hs). "an op that replaces another starts in the sequence after the one that ends it" and the generated property "generated pointer traces never repeat an op start or a resize start without the end between" in [ReconcileTraceTest](../../../test/Seki/Run/ReconcileTraceTest.hs). The hover test in [RuntimeTest](../../../test/Seki/Run/RuntimeTest.hs) and the `m2-pointer-drag` scenario. |
| M2-D08 | "M2-D08: answers a render sequence that comes before the first manage sequence" and "a manage plan that asks to stop sends stop once after manage_finish, then destroy on finished" in [RuntimeTest](../../../test/Seki/Run/RuntimeTest.hs). The fallback trace in [SessionsTest](../../../test/Seki/Run/SessionsTest.hs), which sends the closes river sends. `m2-restart`, whose fullscreen window covers workspace 2 again after the restart. |

The ManageHook properties, the StackSet floating properties, the float scene
property, and the hotplug float property run at 1000 QuickCheck cases in
`cabal test all`, beside the StackSet invariant, hotplug history, and
generated event-sequence properties.

Maintainer decisions recorded at closeout:

- a refused restart is reported on stderr only, and seki keeps running;
- an unreadable or undecodable `--restore` file is not fatal: seki logs why
  and starts fresh;
- `launchDetached` double-forks, so a launched program is never seki's child
  after an exec, and this is accepted; and
- `test-public/PortedConfig.hs` is a reference port, to be tuned in daily use.

Known limitation: a restored dialog loses its family stacking. Parent links
are not saved across a restart, and river does not send `parent` again to the
new manager (M2-D08), so a restored dialog keeps its float state but stacks as
a window without a parent.

WP10 ran these closeout checks on 2026-10-25 with GHC 9.6.7, Cabal 3.10, and
system river 0.5.0, through `-w ghc-9.6.7 --offline`:

- `cabal build all` and `cabal test all` pass;
- `python3 tools/latency/test_report.py` passes;
- `fourmolu --mode check` reports no changes in the changed Haskell files;
- `ci/check-package.sh` validates the source distribution and Haddock;
- `bash ci/check-phase-types.sh` rejects every wrong-phase request;
- `WLR_RENDERER=pixman ci/run-integration.sh` passes all 14 M1 and 10 M2
  scenarios and verifies the complete manifest; and
- five alternating trial pairs of the m2 latency workload meet every budget,
  as the [M2 report](../latency/m2/report.md) records.

These local runs did not use the pinned GHC 9.6.6 Nix environment. CI's
`integration` job runs the pinned command
`nix develop --no-write-lock-file .#ci --command ci/run-integration.sh` on
the WP10 change.
