# CLI & Launcher Reference

This reference specifies the command-line interfaces, state directories, environment variables, resource limits, and upgrade mechanics for the installed `config-delivery` executables (`seki`, `seki-default`, `sekictl`) and compiled user configurations.

For a task-oriented walkthrough, see [Getting Started](../guides/getting-started.md).

## `seki` (installed launcher)

The installed `bin/seki` wrapper manages user configuration projects under `$XDG_CONFIG_HOME/seki` (default `~/.config/seki`) and build state under `$XDG_STATE_HOME/seki` (default `~/.local/state/seki`).

### Invocation modes

| Invocation | Behavior |
| --- | --- |
| `seki` | Starts a session without building. If `$XDG_STATE_HOME/seki/profile` exists, execs that symlink directly (preserving its path as `argv[0]` for restart). Otherwise logs a diagnostic and execs `seki-default --startup-build`, which manages windows immediately, builds generation 1 after the first manage sequence, updates `profile`, and hands over. |
| `seki --check` | Generates missing starter files in `$XDG_CONFIG_HOME/seki`, builds `exe:seki-user` offline, copies the binary to a private generation, and runs it with `--check`. Exits `0` only on valid policy. Never modifies `profile`, opens Wayland, runs hooks, or falls back to `seki-default`. |
| `seki --build` | Same as `--check`, then atomically updates the `profile` symlink on success without starting a session or opening Wayland. Useful after upgrades or to recover from a crashing configuration. |
| `seki --recompile` | Sends `{"op":"recompile"}` to the running IPC owner in `$XDG_RUNTIME_DIR/seki/ipc.sock` without opening Wayland. |
| `seki --resources` | Prints `SEKI_CONFIG_<NAME>=<path>` lines for the compiler, Cabal, build environment, and templates shipped by this delivery. |
| `seki --restore FILE` | Execs the existing `profile` symlink with `--restore FILE` without generating, compiling, or checking anything. |

### Project generation & preservation

- Missing files (`Main.hs`, `seki-user.cabal`, `cabal.project`) are copied from the delivery templates (`examples/config`).
- Existing files—including partial files—are never overwritten, except that `cabal.project` is updated in place to point at the installed compiler path (and removes any legacy quoted `seki-<version>.tar.gz` archive path), preserving every other byte.
- Builds run completely offline against the prebuilt `seki` library shipped with the delivery compiler; Cabal never queries Hackage or searches for a source checkout.
- The starter `seki-user.cabal` links `-threaded` without `-rtsopts` (matching `seki` and `seki-default` on GHC's default `-rtsopts=some`, one capability by default). Custom RTS flags that should persist across `Mod-q` restarts can be embedded via `-with-rtsopts=...`.

### State directory & pruning

Under `$XDG_STATE_HOME/seki`:

- `profile` — symlink to the active validated candidate executable.
- `resources-<candidate>` — recorded `SEKI_CONFIG_*` paths for each candidate, passed back on startup when `SEKI_CONFIG_LAUNCHER` is set so delivery mismatches remain visible in `sekictl snapshot`.
- Build logs and failed `list-bin` / `--resources` logs (`resources*.log`).
- Private Cabal config, cache, and store managed by the launcher.

Retention rules:

- Each build keeps the **10 newest** build logs and the **10 newest** failed `list-bin` / `--resources` logs.
- Each validated build prunes old candidate binaries and their `resources-<candidate>` files, retaining only the target of `profile`, the currently running session's executable, and the newly validated candidate.

## Compiled user executables & `seki-default`

Direct execution of a compiled user binary (any program calling `Seki.seki config`) or `seki-default`:

| Arguments | Behavior |
| --- | --- |
| *(none)* | Validates policy and connects to river. |
| `--check` | Runs runtime policy guards and allocates policy state, then exits `0` (valid) or `1` (invalid policy or arguments). Does not open Wayland, start IPC, read restore files, run hooks, or spawn commands. Has no timeout on direct invocation. |
| `--restore FILE` | Restores window, workspace, layout, float, fullscreen, scratchpad, and `spawnOnce` state from `FILE` under `$XDG_RUNTIME_DIR/seki/`. Unreadable or undecodable files are logged and seki starts fresh; files lacking the `seki-restore` header are left untouched. |
| `--startup-build` | (`seki-default` only) Launches background generation-1 build after the first manage sequence and hands over via restore when validated. |

`--check` cannot be combined with `--restore`.

> **Security note:** User configurations are trusted Haskell code, not a sandbox. `--check` validates configuration values; arbitrary IO or non-terminating evaluation in user code is not prevented, and startup crashes after `exec` are not automatically caught by the previous process.

## `sekictl`

```text
sekictl snapshot
sekictl subscribe
sekictl recompile
sekictl scratchpad NAME
sekictl scratchpad-reset NAME
sekictl workspace TAG
sekictl spawn COMMAND
sekictl layout {next|shrink|expand|inc-master|dec-master}
```

### Exit codes

| Code | Meaning |
| --- | --- |
| `0` | Success |
| `1` | Server returned an `error` reply |
| `64` | CLI usage error or request exceeds 65,536-byte line limit |
| `69` | Transport error, unexpected disconnect, invalid response, or no reply within 10 s |

### Reconnect & retry policy

- `sekictl subscribe` writes server error replies and disconnect diagnostics to stderr, keeps reading across non-fatal errors (such as `snapshot_too_large`), and reconnects on disconnect with exponential backoff starting at **50 ms** and capped at **1 s** (resetting to 50 ms after any connection that receives a valid reply).
- All other commands make **one attempt** and never automatically replay after an ambiguous disconnect. They wait at most **10 s** for the reply. That is longer than the server's own 5 s waits, so the server's `unavailable` reply normally arrives first. If the deadline passes, the command's application is unknown.

## Subprocess & diagnostic limits

| Operation | Timeout | Output cap | Notes |
| --- | --- | --- | --- |
| Cabal compilation | None | Unlimited (to private log) | Failure diagnostics retain the last **8 KiB**. |
| Candidate `--check` | 10 s | 1 MiB (sampled every 10 ms) | Child process group is killed after completion or refusal. |
| `cabal list-bin` | 30 s | 64 KiB | Child process group is killed after completion or refusal. |
| `seki --resources` | 30 s | 64 KiB | Failure output is saved to `resources*.log`. |

## Recompile and handover lifecycle

1. At most **one build** runs per session, with **one queued** rebuild slot. Additional requests coalesce and invalidate any earlier in-flight result.
2. Cabal's resolved binary is copied before `--check` runs so later builds cannot overwrite a validated candidate.
3. On validation success, seki saves session state before updating `profile`, then performs the stop/finished handover and `exec`s the new binary with `--restore FILE`.
4. If `exec` fails immediately, seki rolls back `profile` and reconnects with the previous in-memory configuration and saved state.
5. Build or validation failures leave the running session and `profile` intact.

## Environment variables

The installed Nix wrapper supplies immutable store paths for these variables:

| Variable | Purpose |
| --- | --- |
| `SEKI_CONFIG_LAUNCHER` | Path through which `seki` was invoked (typically a symlink). Sessions query `<path> --resources` at startup and before each build so rebuilt deliveries are picked up automatically. |
| `SEKI_CONFIG_GHC` | Absolute path to the delivery GHC with prebuilt `seki` and dependencies. |
| `SEKI_CONFIG_CABAL` | Absolute path to `cabal`. |
| `SEKI_CONFIG_ENV` | Path to the provisioned build environment (`seki-config-env`). |
| `SEKI_CONFIG_TEMPLATES` | Directory containing starter config templates. |
| `SEKI_CONFIG_DEFAULT` | Absolute path to `seki-default`. |
| `SEKI_CONFIG_CABAL_CONFIG` | Optional developer override for Cabal config (explicitly cleared by the installed Nix wrapper). |

Direct development runs (`cabal run exe:seki-default`) have no `SEKI_CONFIG_GHC`: they keep direct target restart behavior and refuse IPC `recompile` requests. Do not use a second launcher invocation to replace a running session.

## Delivery upgrades & versioning

- **Upgrade discovery**: When a rebuilt Nix delivery replaces the symlink target of `SEKI_CONFIG_LAUNCHER`, the running session's next `seki --recompile` (or `Mod-q`) queries `--resources` and links against the new prebuilt `seki` library. The first line of each build log records the compiler path used.
- **Mismatch warnings**: If the launcher cannot be queried, or if the installed delivery ships different resources than the running session, the IPC `build.warning` field reports the reason (and the session falls back to its own resources if the query failed).
- **Restore schema compatibility**: If a newer `seki` library cannot decode an older restore file version after upgrade, it logs the reason and starts fresh; open windows remain alive in river and are managed as new windows.
- **PVP versioning**: `seki.cabal` follows the Haskell Package Versioning Policy (`A.B.C.D`). Version bumps are only for releases—between commits, each Nix delivery gives `SEKI_CONFIG_GHC` a new store path so Cabal automatically reconfigures and relinks `seki-user`.
- **Unbounded `seki-user.cabal`**: The generated `seki-user.cabal` uses `build-depends: base, seki` without version bounds so routine `seki` or GHC upgrades never fail Cabal's solver against the single pinned delivery compiler. Existing configs pinning `seki ==0.1.0.0` can safely drop the bound.

### Verification scripts (developers)

- **Installed smoke check (CI)**: `ci/check-product.py` runs against `.#config-delivery` in a fresh `HOME` and state directory without a dev shell, exercising offline builds, checks, failure paths, `--build` promotion, `--startup-build` fallback, and `--resources`.
- **Live delivery upgrade check (manual)**: `python3 ci/check-delivery-upgrade.py FIRST SECOND` tests a live `seki --recompile` upgrade between two `config-delivery` outputs on real river.
