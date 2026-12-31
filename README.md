# seki

A tiling window manager for [river](https://codeberg.org/river/river) written in Haskell, bringing xmonad's semantics and Haskell-as-configuration model to Wayland.

> **Status:** Daily-use complete (M3). The maintainer runs seki daily in place of xmonad. See [milestones](docs/internals/spec.md#62-milestones) and the active [M4 release plan](docs/m4-plan.md).

## Why seki

River 0.4+ splits the compositor from the window manager. River handles DRM/KMS, rendering, input devices, Xwayland, and screen locking, while delegating window-management policy to a separate Wayland client over `river-window-management-v1`.

seki is that window manager:

- **Your configuration is a Haskell program.** Import `Seki`, customize `def`, and compile—just like xmonad.
- **xmonad semantics on Wayland.** Shared workspace pool across outputs (`greedyView`), `Tall` / `Mirror` / `Full` layouts, pure `ManageHook` and `Action`, floating windows, fullscreen, and in-place restart.
- **No `libwayland` dependency.** Native Haskell Wayland wire transport and XML binding generator.
- **Survives crashes and restarts.** Because river owns the compositor and windows, seki can restart or rebuild your config in place without closing applications.

> **Note:** Automatic client urgency is currently unavailable because river does not yet expose a signal for it.

## Quick start

### 1. Build the installed launcher (Nix)

From a checkout of this repository, build the `config-delivery` output and add its `bin/` directory to `PATH`:

```sh
nix build --no-write-lock-file .#config-delivery -o ~/.local/share/seki-delivery
export PATH="$HOME/.local/share/seki-delivery/bin:$PATH"
```

This provides `seki` (the launcher), `seki-default` (the fallback WM), and `sekictl` (the IPC CLI). Keep the symlink so Nix retains the closure.

### 2. Start seki from river

Add `seki` to `~/.config/river/init` in a restart loop so river always has a window manager even if a custom binary exits:

```sh
#!/bin/sh
export PATH="$HOME/.local/share/seki-delivery/bin:$PATH"
export XDG_CURRENT_DESKTOP=river
dbus-update-activation-environment --systemd WAYLAND_DISPLAY DISPLAY XDG_CURRENT_DESKTOP XDG_SESSION_TYPE
log="${XDG_STATE_HOME:-$HOME/.local/state}/seki/session.log"
mkdir -p "${log%/*}"
while true; do seki >> "$log" 2>&1; sleep 1; done &
```

On first start, `seki` launches `seki-default` right away so your windows are managed immediately while it generates `~/.config/seki/` and builds your configuration in the background. Once the build passes validation, seki hands over to your configuration automatically.

See the [Getting Started guide](docs/guides/getting-started.md) for the full walkthrough, editing/rebuilding workflow, and a complete daily-use example.

## Configuration

Your configuration lives in `~/.config/seki/Main.hs`:

```haskell
import Seki

main :: IO ()
main = seki def
  { modMask    = Mod4
  , terminal   = "foot"
  , workspaces = map show [1..9 :: Int]
  , layoutHook = tall ||| Mirror tall ||| Full
  }
  where
    tall = Tall 1 (3/100) (1/2)
```

After editing, validate or apply changes without leaving your session:

```sh
seki --check       # compile and validate config without touching the running session
seki --recompile   # rebuild in the background and hot-swap (or press Mod-q)
```

For layouts, keybindings, pointer drags, hooks, and xmonad migration, see the [Configuration guide](docs/guides/configuration.md). For the full public API, generate Haddock with `cabal haddock seki`.

## Default bindings

Default modifier: `Mod4` (Super).

### Keyboard

| Binding | Action |
| --- | --- |
| `Mod-Shift-Return` | Launch `terminal` (`foot` by default) |
| `Mod-Shift-c` | Close focused window |
| `Mod-Space` | Cycle layout (`Tall`, `Mirror Tall`, `Full`) |
| `Mod-j` / `Mod-k` | Focus next / previous window |
| `Mod-Tab` / `Mod-Shift-Tab` | Focus next / previous window |
| `Mod-m` | Focus master window |
| `Mod-Return` | Swap focused window with master |
| `Mod-Shift-j` / `Mod-Shift-k` | Swap focused window with next / previous window |
| `Mod-h` / `Mod-l` | Shrink / expand master area |
| `Mod-,` / `Mod-.` | Increase / decrease master window count |
| `Mod-t` | Push floating window back into tiling |
| `Mod-1` .. `Mod-9` | Switch to workspace (`greedyView`) |
| `Mod-Shift-1` .. `Mod-Shift-9` | Move focused window to workspace |
| `Mod-w` / `Mod-e` / `Mod-r` | Focus screen 1 / 2 / 3 (left to right) |
| `Mod-Shift-w` / `e` / `r` | Move focused window to screen 1 / 2 / 3 |
| `Mod-q` | Recompile and restart seki in place |
| `Mod-Shift-q` | Exit the river session |

### Pointer

| Binding | Action |
| --- | --- |
| `Mod + Left drag` | Float (on move) and drag window |
| `Mod + Right drag` | Float (on move) and resize window from bottom-right |

## Requirements

- **river 0.4.5+** (`river 0.5.2` is release-tested in CI)
- **Nix** for the installed `config-delivery` workflow, or **GHC 9.10.3** and **cabal-install 3.10+** for local development

## Documentation

### User guides
- [Getting Started](docs/guides/getting-started.md) — installing `config-delivery`, river init setup, rebuilding, upgrades, and starting from the daily-use config.
- [Configuration](docs/guides/configuration.md) — layouts, key/pointer bindings, floating, fullscreen, hooks, restarts, and migrating from xmonad.
- [Input Devices](docs/guides/input.md) — keyboard repeat, XKB keymaps, and touchpad/pointer rules.
- [Scratchpads](docs/guides/scratchpads.md) — named floating terminal scratchpads, matching, and recovery.
- [Status Bars & IPC](docs/guides/bar-and-ipc.md) — using `sekictl`, setting up Waybar, and writing custom scripts.

### Reference
- [CLI & Launcher Reference](docs/reference/cli.md) — `seki`, `seki-default`, and `sekictl` flags, environment variables, timeouts, and upgrade mechanics.
- [IPC Protocol Reference](docs/reference/ipc.md) — Unix socket contract, JSON Lines framing, request/reply/snapshot schemas, and limits.
- **Public API Reference** — generated via Haddock (`cabal haddock seki`).

### Internals & development
- [Design Specification](docs/internals/spec.md) — core design, protocol mapping, and milestones.
- [Wire Protocol & Scanner](docs/internals/wire-protocol.md) — native Wayland transport, codec, and XML code generator.
- [Scene Reconciliation](docs/internals/reconciliation.md) — manage/render sequences, proposals, focus, pointer ops, and fullscreen.
- [State Machines & Model Checking](docs/internals/state-machines.md) — explicit session/reconciler state machines, `PhaseOp` plans, and finite-state model checking.
- [Integration Testing](docs/internals/integration-testing.md) — running, filtering, and maintaining the real-river test suite.
- [Latency & GC Benchmarks](docs/internals/latency.md) — measuring sequence latency and GC pauses.

### History & plans
- [M4 Release Plan](docs/m4-plan.md) — active plan for `0.1.0`.
- [Window control for agents and scripts](docs/agent-cli.md) — proposal for discovering and controlling windows by ID with `sekictl`.
- Completed milestone plans: [M1](docs/history/plans/m1-plan.md), [M2](docs/history/plans/m2-plan.md), [M3](docs/history/plans/m3-plan.md).
- Latency reports: [M1 baseline](docs/history/latency/baseline/report.md), [M2](docs/history/latency/m2/report.md), [M3](docs/history/latency/m3/report.md) ([notes](docs/history/latency/m3/notes.md)).

## Development

Build, test, and run checks from a checkout (with GHC 9.10.3 and Cabal 3.10+, or inside `nix develop .#ci`):

```sh
cabal build all
cabal test all
ci/check-package.sh          # sdist + public Haddock coverage
```

Run the real-river integration suite in the pinned Nix environment:

```sh
nix develop --no-write-lock-file .#ci --command ci/run-integration.sh
```

Run the default WM directly against an active Wayland display (`WAYLAND_DISPLAY` / `XDG_RUNTIME_DIR`):

```sh
cabal run exe:seki-default
```

Format and lint Haskell sources:

```sh
fourmolu --mode inplace src src-core src-public test test-public tools integration
hlint src src-core src-public test test-public tools integration
```

To regenerate committed protocol bindings after updating vendored XML, see `ci/check-generated.sh` and [Wire Protocol & Scanner](docs/internals/wire-protocol.md).

## Related projects

- [xmonad](https://xmonad.org/) — whose `StackSet` and layout algebra seki ports.
- [river](https://codeberg.org/river/river) — the Wayland compositor and window-management protocol seki targets.

## License

MIT. See [LICENSE](LICENSE). Vendored protocol definitions retain their upstream notices; see [THIRD_PARTY_NOTICES.md](THIRD_PARTY_NOTICES.md).
