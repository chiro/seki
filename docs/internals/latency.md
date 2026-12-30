# Latency and collector measurements

The opt-in `seki-latency` diagnostic and the `tools/latency/run.py` runner
measure manage/render sequence latency and GC behavior in repeated trials and
generate a report. They do not change production configuration or the
executable's RTS defaults. Three reviewed reports keep compact evidence. The
M1 [reference report](../history/latency/baseline/report.md) of 2026-10-18 and the M2
[workload report](../history/latency/m2/report.md) of 2026-10-25 alternate five trials
per collector. The M3 [campaign report](../history/latency/m3/report.md) interleaves five
trunk and head m2 trials per collector and adds the m3 workload at head. Its
hand-written [notes](../history/latency/m3/notes.md) scope the noise floor and name the
limiters.
Ordinary unit CI does not enforce timing budgets.

## Run a comparison

Use the pinned `ci` environment for river, wtype, wlr-randr, python3, and
GHC 9.10.3:

```sh
nix develop --no-write-lock-file .#ci --command python3 tools/latency/test_report.py
nix develop --no-write-lock-file .#ci --command python3 tools/latency/run.py artifacts/latency/m2 --workload m2 --compiler ghc
nix develop --no-write-lock-file .#ci --command python3 tools/latency/run.py artifacts/latency/m2 --report-only
```

`--workload` is required to collect trials, and you can repeat it. `m2` is the
M2 gate. `m3` times the M3 command paths. `m1` is the M1 workload, still
runnable on current code for comparison. Report-only mode reads the workloads
from `manifest.json` and accepts only the schema the runner writes, schema 5.
It needs the full trial directories, so it cannot regenerate a retained
compact report. It rewrites `report.md` and `summary.json` and leaves any
other file in the directory alone.

## Compare two revisions

Give each revision a clean worktree and name it with `--revision`:

```sh
git worktree add --detach ../seki-trunk main
git worktree add --detach ../seki-head HEAD
python3 tools/latency/run.py artifacts/latency/m3 --workload m2 --workload m3 \
  --revision trunk=../seki-trunk --revision head=../seki-head
```

The runner builds `seki-latency` in each worktree before the first trial. The
executables link the seki libraries dynamically, so a binary copied out of its
worktree still loads the libraries of the last build there. Building in place
keeps each revision's code separate. The runner refuses a revision with
uncommitted tracked changes or with an untracked `cabal.project*` file at the
repository root, ignored or not, such as `cabal.project.local`. Either would
change the build without appearing in the manifest. A user-level cabal
config, such as
`~/.config/cabal/config` or the file that `CABAL_CONFIG` names, can also
change the build, for example with `ghc-options`, and the manifest does not
record it. Every revision in one run reads the same config, so it cannot make
two revisions differ, but it can make two runs differ. Keep build settings out
of it when you collect a report. The runner also refuses a binary that loads a
seki library from outside its worktree. It records each revision's commit,
binary hash, and the hash of every linked seki library, and checks those
hashes again after the last trial. Those library hashes verify only that a
revision's build stayed unchanged during the trials; they cannot confirm the
source comparison across worktrees, because any shared library that depends on
another local library (such as `seki-wire` on `seki-core`, or
`layer-surface-fixture` on `seki-wire`) embeds its worktree path in ELF
`RUNPATH`, which also shifts `.plt` and PLT call displacements when the path
lengths differ.

Before any trial, the runner runs a one-event pure probe of each requested
workload on each binary. A binary that rejects the workload name skips that
workload, and `manifest.json` records the rejection under `unsupported`. Each
round runs the normal collector and then the nonmoving collector. Each
collector runs every workload at each revision that supports it. Odd rounds
reverse the order of the revisions.

The runner compares two groups of build inputs across the revisions. It calls
a group identical only when none of the group's inputs differ. The runtime
group builds `library`, `library seki-core`, and `library seki-wire` from
`src`, `src-core`, `src-public`, `src-generated`, and `cbits`. The latency
driver group builds `executable seki-latency` and `library layer-surface-fixture`
from `tools/latency`, `integration`, `tools/layer-surface-fixture/src`, and
`tools-generated/layer-surface-fixture`. For each group, the runner also
compares these inputs:

- Every `cabal.project*` file at the repository root.
- Every top-level field and stanza of `seki.cabal`, with comments dropped,
  except the metadata fields such as `description` and `extra-source-files`
  and the `source-repository` stanza.
- For the test suites, benchmarks, other executables, and the other group's
  components, only what they give Cabal's dependency solve: their
  dependencies on other packages, their imports, and any field not known to
  be local to the stanza. Cabal solves one version of each dependency for the
  whole package, so a bound in a test suite can change what a library links.
  Each entry also records what enables its stanza: `tests:`, `benchmarks:`,
  or nothing. A disabled stanza adds nothing to the solve, so moving a bound
  between a disabled stanza and an enabled one changes the solve. A stanza
  with a conditional or a `buildable` field is compared whole.
- Each executable of this package that a compared stanza names in
  `build-tool-depends`. The group's build runs that executable, so the
  runner compares its stanza whole.
- Every source directory and source file that a compared stanza names. A
  library, executable, test suite, or benchmark without an unconditional
  `hs-source-dirs` can build from the package root, so its group compares the
  whole tree.
- Every directory that a project file names in a field such as
  `extra-include-dirs`.

Both groups count as different in the cases below, because the runner cannot
tell what the build reads. The report names the reason.

- A project file uses `import:`. The runner does not compare the imported file.
- A `packages:` or `optional-packages:` field in a project file names a
  package other than `.`. The runner does not compare the other package.
- A project file contains a `{` outside a comment. The runner does not parse
  brace sections.
- `seki.cabal` or a root `cabal.project*` file is a symbolic link. Git records
  the link text, not a change to its target.
- `seki.cabal` builds through a setup script, with a `build-type` other than
  `Simple` or a `custom-setup` stanza. The runner does not compare `Setup.hs`.
- `seki.cabal` uses brace layout, with a `{` outside a comment, or indents its
  first field. The runner parses only stanza headers at column 0 with
  indented bodies.

One group counts as different in the cases below, when the case applies to its
own inputs. The report names the reason.

- A compared path is a symbolic link, contains one, or is reached through one.
- A `*-options` field in a compared stanza or a project file holds an option
  that can name a file, such as `cc-options: -Iheaders`. The runner accepts
  only options that it knows name no file: `-W`, `-O`, `-f`, `-X`, and `-D`
  options, `-threaded`, `-rtsopts`, and `-with-rtsopts`. Use `include-dirs`
  for a header directory, because the runner compares the directories it names.
- A worktree holds an untracked file in a compared path, whether or not Git
  ignores the file. Such a file can shadow a tracked module or header. Files
  under `dist-newstyle` and `__pycache__` do not count.

The runner does not read the sources, so it misses a file outside the compared
paths that a source names itself, such as `#include "../headers/size.h"` in a C
file. A change to that file can still read as identical.

Some changes count as different even though they cannot change a binary. A
warning flag in `common warnings`, a comment in `cabal.project`, and an edit
to an integration test under `integration` are examples. So are a bound that
moves from a test suite to an executable while `tests: true` is set, and a
dependency set such as `seki:{seki-core, seki-wire}`, whose brace reads as
brace layout. Such a false difference only withholds the noise-floor claim.

When the runtime group is
identical, the report calls the m2 manage and render differences a noise
floor and claims no speedup or regression. The pure interval also runs the
driver's checksum fold, so the report extends the noise floor to pure m2 only
when both groups are identical. Matching pure checksums show that the output
is the same, not that the cost is.

The M1 and M2 reports used local GHC 9.6.7 and Cabal 3.10. The M2 report ran
`WLR_RENDERER=pixman python3 tools/latency/run.py artifacts/latency/m2-2026-10-25 --workload m2 --compiler ghc-9.6.7`
with system-installed runtime dependencies. This is a local command, not the
pinned release toolchain.
For collection and profile runs, pass `--compiler` explicitly; the runner
defaults to `ghc-9.10.3`. Report-only mode does not use a compiler. The M3
report ran on a host without nix. It used the GHC 9.10.3 bindist on `PATH`,
the system river 0.5.0, wtype, and wlr-randr. The live driver always starts
river with `WLR_RENDERER=pixman`.

The runner builds each revision once with `--enable-optimization=2` into
`dist-newstyle/latency` of that revision's worktree, or of the checkout when no
revision is named. Every trial runs `+RTS -N1 -T -s`; only the nonmoving side
adds `--nonmoving-gc`. Like the production executables, the diagnostic links the
threaded RTS on one capability by default; unlike them, it links with `-rtsopts`
(whereas production executables keep GHC's default `-rtsopts=some`). GHC 9.10
needs no `-eventlog` link option for eventlog output. Do not compile
concurrently with trials.

For a short feasibility check, use a new directory and
`--trials 1 --live-steps 3 --pure-steps 512` with `--workload m1`,
`--live-steps 120` with `--workload m2`, since an M2 trial is valid only when it
exercised every M2 feature, or `--live-steps 6` with `--workload m3`, the
shortest measured slice that reaches a recompile and so times every m3
endpoint. A supplied `--binary PATH` skips
building, records its hash and embedded compiler family, and marks its
compiler patch version and dependency optimization flags as unverified. A
short check is exploratory, not the five-trial report gate. Existing artifact directories are never replaced.

The runner starts only private headless river instances with the pixman renderer.
It owns the separate WM, native client/driver, keyboard keeper, and river process
groups. Their PID/start-time ownership records support cleanup after a driver
failure. It never attaches to an existing compositor session.

## Workloads and endpoints

The live workloads run on one 800 by 600 output under Tall with the default
`Crop` policy, seed 1909, and 24 warmup actions. m1 and m2 draw their plans
from the seed, and the m3 plan does not use it. m1 and m2 measure 1023
actions, and m3 measures 2500. The pure model in
`tools/latency/Seki/Latency/Workload.hs` names the windows, the plan, what the
probe and an IPC subscriber observe after each action, and the expected
picture; `test/Seki/Run/LatencyWorkloadTest.hs` checks it without river.

- **m1** opens eight solid-color tiles. Each group selects a seeded focus
  direction, views the empty workspace, then restores the populated workspace.
- **m2** opens six tiles and then two parent-hinted dialogs of the first tile,
  which the WM's `isDialog --> doFloat` hook floats at their fixed 300 by 200
  and 200 by 300 sizes, overlapping each other. Each group changes focus, which
  raises a focused dialog and exits fullscreen; sends Shrink or Expand, so every
  tile gets a new size and a new content clip box; may request client
  fullscreen on a focused tile; views the empty workspace and back, which hides
  and restores a fullscreen window; and may request the fullscreen exit. Over
  the measured actions it makes 225 resizes, 90 fullscreen entries, 58 exits by
  focus, 32 exits by request, 90 hidden-fullscreen views, and 24 dialog raises.
- **m3** opens two tiles and then a window with the scratchpad's app ID, which
  the WM adopts as its pad and shows at a fixed 400 by 300 box. The WM also
  serves IPC and holds a build session. Each round views the empty workspace
  and back, shows and hides the pad, and recompiles. The driver sends every
  action as an IPC command after a 1 ms idle gap, with no physical input. The
  measured actions time four endpoints from the command's send:
  - `external_wake`: 1000 workspace commands, each to the probe's keyboard
    owner change.
  - `ipc_update`: the same commands, each to the subscriber line whose
    revision applied it. That line must publish the requested workspace.
  - `scratchpad_toggle`: 1001 toggles, each to the probe's keyboard owner
    change between the pad and the focused tile.
  - `recompile_completion`: 499 recompiles, each to the subscriber line that
    reports that build generation as failed. The stub compiler succeeds, and
    its candidate fails `--check` with a fixed message that the driver
    requires. The build therefore runs every step and keeps the session. The
    build worker polls each of its subprocesses every 10 ms, so this endpoint
    measures that polling as well.

  Probe outcomes are polled every 0.1 ms and fail the trial after 10 s.
  Subscriber lines are stamped when the driver's reader thread takes them,
  which can trail their arrival by one probe poll because the driver runs on
  one capability. Each `driver.json` records
  the idle gap and the poll interval, and the report prints them from there.
  The WM writes the socket path it serves to `wm.ipc`, and the driver connects
  to that path. Wakes, IPC updates, and toggles must meet a p99 below 50 ms,
  the ceiling M3-01 set. No earlier target covers a failed build. The report
  gives no ratio between m2 sequences and m3 endpoints.

  The latency fixture cannot measure two M3 paths, and the report records
  both. River (observed on 0.5.0) lists no input device for the fixture's wtype virtual
  keyboard, so input rule results have no device to report on;
  `m3-input-perf` measures them with the preloaded fixture backend. A
  validated build makes the WM exec its target, which ends the process that
  owns the trial's samples. The `m3-daily-build` integration lane covers the
  exec into a copied candidate and the restore; `m3-recompile` only holds and
  fails builds.

Every action waits until the probe observes the expected keyboard owner and the
size every window last committed. The plan's tests prove that each action
changes that observation, so no barrier passes without waiting. The barrier is
the client's commit, not a fresh frame. Pictures are polled and checked against
every pixel before the measured interval, after it, and after the restoring
actions: content shows its window's exact color, and borders and background
show no probe color. Final keyboard delivery must reach only the focused
client. No capture runs inside the interval, so captures add no render
sequences to the quantiles. An explicit WM checkpoint waits for the
completed-render idle phase after the last action, before the driver closes
the measurement interval. Checkpoint signal/file overhead lies inside this
broad driver interval, outside individual sequence timers.

The fixture acknowledges every configure and commits it. Unchanged dimensions
reuse current surface content. Genuine resizes allocate a new buffer, and a
buffer river releases is freed, so the fixture's limit of 128 counts live
buffers. The workloads do not measure more than eight native windows, pointer
operations, or a restart.

The runtime optionally keeps at most 100,000 strict sequence samples. Disabled
instrumentation reads no clocks and stores no samples. A sample starts at
`runSequence` entry before sequence-state validation and ends immediately after
a successful finish-request submission returns. It excludes the later state
write, `manage_dirty`, recording insertion, compositor acknowledgment and visible
presentation. Returned errors and handler exceptions count as failures; exception
propagation is preserved. Capacity overflow is visible and invalidates a trial.

Driver and WM timestamps use Linux's shared monotonic clock. Raw WM samples
include startup, warmup, measured actions and cleanup. Quantiles include only
samples wholly inside the driver interval. The validator requires both manage
and render counts to cover every acknowledged action, checks sample ordering,
and requires the entire interval to lie inside the WM sample history.

Pure mode uses 32 windows, 20,000 events, and 128 warmup events with the same seed.
It exercises focus, swaps, workspace changes, shifts, Tall sizing/master counts,
Tall/Mirror/Full selection, floating bookkeeping and intents. The m2 workload
starts with the two newest windows as client-sized dialog floats of window 1,
planned with those parent links, and adds a fullscreen toggle on the focus, a
client fullscreen request, a click on a dialog, and floating window 3. The m3
workload starts as m2 with one more window held as a hidden pad, and adds a
pad toggle and a restart request. An empty pad map adds nothing to the
checksum, so m1 and m2 keep their checksums. Concrete random
operation codes and initial state are forced before measurement. Every timed
iteration runs production `drainCore` and `planScene`, then a strict structural
checksum fold over all state, layout, tag, stack, floating, fullscreen,
pointer-op, intent and scene fields, including each tile's size policy. The next iteration therefore receives an already forced state. Fold
overhead is included. Membership, tag, focus, stacking and geometry invariants run after
each timer; a separate replay must produce the same retained checksum.

## Artifacts and interpretation

Each trial retains `wm.json`, `wm.rts`, `driver.json`, `pure.json`, `pure.rts`,
process identities, two WM RTS checkpoints, and process logs. An m3
`driver.json` also keeps every endpoint sample. `manifest.json`
records machine/CPU, each revision's commit, binary and library hashes,
compiler, and build command, the source comparison, the river version, RTS
flags, seed, workloads, unsupported workloads, trial order and host load. `summary.json` contains
per-trial quantiles, counts, collector statistics, exercise counts, endpoint
quantiles and budget outcomes; `report.md` gives medians and ranges for each
workload, revision, and collector, a per-trial budget table, a generated
list that names each miss with its value, the m3 endpoint distributions,
manage and render sequences per measured action, and the m2 exercise counts. Keep the compact summary
with the reviewed report. Bulk raw artifacts may remain under ignored
`artifacts/latency/`.

WM allocation and maximum residency come from that WM process's lifetime RTS
summary, including startup/shutdown. Driver/native-client and river allocations
are separate. The `-s` generation `colls` maxima and nonmoving `syncs` maxima are
stop-the-world observations with 0.1 ms printed resolution. Nonmoving concurrent
cycle duration is not a pause. No forced final GC is used. Boundary signal
checkpoints provide `GHC.Stats` counter deltas around the measured workload;
these counters update at collection boundaries and are not exact allocation
per operation. A trial without a major collection during this interval gives
limited collector evidence. Lifetime maxima cannot be subtracted to produce
interval maxima.

Budgets are pure p99 below 2 ms, complete-sequence p99 below 10 ms and maximum
observed stop-the-world GC pause below 10 ms. They do not establish a river
response-time guarantee or a compositor timeout margin. The report keeps
per-trial distributions rather than pooling away noisy trials. It does not
select a collector winner without repeatable evidence and an identified limiter.

## Separate profile run

```sh
nix develop --no-write-lock-file .#ci --command python3 tools/latency/run.py artifacts/latency/profile --workload m2 --compiler ghc --profile
```

Profile mode runs one normal-collector live workload with eventlog output and
periodic `/proc/PID/stat` CPU observations for WM, river, driver and keyboard
keeper. `wm.eventlog`, `cpu.json`, wall timestamps, and RTS data can distinguish
CPU consumption, collection, and waiting/scheduling classes. The profile is
excluded from the comparison. Source-level hot spots require additional
profiling evidence; process CPU totals alone do not identify an algorithm.
No eventlog parser is required for ordinary trial collection or reporting.
