# Getting Started

This guide walks through installing seki with Nix, launching it from river, editing your configuration, and optionally starting from a full daily-use setup.

## Prerequisites

- **river 0.4.5 or later** (`river 0.5.0` is release-tested)
- **Nix** with the Nix daemon running (network access is needed for the initial build or substitute fetch; user config builds afterwards run offline)

If your `nix.conf` does not enable flakes globally, pass `--extra-experimental-features 'nix-command flakes'` to `nix build`.

## 1. Install `config-delivery`

From a checkout of the seki repository, build the `config-delivery` flake output and link it to a permanent location so Nix garbage collection keeps its closure:

```sh
nix build --no-write-lock-file .#config-delivery -o ~/.local/share/seki-delivery
export PATH="$HOME/.local/share/seki-delivery/bin:$PATH"
```

This directory ships three executables:

- `seki` — the session launcher and configuration builder.
- `seki-default` — the fallback window manager used while your first configuration builds.
- `sekictl` — the IPC client used by scripts and status bars.

> User configuration binaries dynamically link against the `config-delivery` closure. Keep `~/.local/share/seki-delivery` (or another Nix GC root) intact while using compiled configurations.

## 2. Start seki from river

Create or edit `~/.config/river/init` and make it executable (`chmod +x ~/.config/river/init`):

```sh
#!/bin/sh
export PATH="$HOME/.local/share/seki-delivery/bin:$PATH"
export XDG_CURRENT_DESKTOP=river
dbus-update-activation-environment --systemd \
  WAYLAND_DISPLAY DISPLAY XDG_CURRENT_DESKTOP XDG_SESSION_TYPE

log="${XDG_STATE_HOME:-$HOME/.local/state}/seki/session.log"
mkdir -p "${log%/*}"
while true; do seki >> "$log" 2>&1; sleep 1; done &
```

Why the init script looks like this:

- **Explicit `PATH`**: Display managers start river without your interactive shell profile.
- **`dbus-update-activation-environment`**: Exports Wayland display variables to D-Bus and `systemd --user` so portal backends (such as file dialogs via `xdg-desktop-portal-gtk`) can connect.
- **Restart loop**: If a custom configuration crashes on startup, river stays alive and the loop brings seki back. When you log out with `Mod-Shift-q`, river 0.5.0 stops the init script's process group and exits cleanly.

If you use an input method such as `fcitx5`, also export `GTK_IM_MODULE=fcitx QT_IM_MODULE=fcitx XMODIFIERS=@im=fcitx` and include those three variables in `dbus-update-activation-environment`.

## 3. First start

Choose the river session from your display manager (or launch `river` from a TTY).

On the first run, no compiled configuration profile exists yet:

1. `seki` starts `seki-default` immediately so windows are managed right away.
2. In the background, it creates starter files in `~/.config/seki/` (`Main.hs`, `seki-user.cabal`, `cabal.project`) if any are missing, compiles your configuration offline, and validates it.
3. Once validation succeeds, it saves the current window state, switches the active profile symlink, and seamlessly hands over to your configuration.

If the background build fails, `seki-default` keeps managing windows and reports the error and log path in `sekictl snapshot`.

## 4. Everyday workflow

Your configuration project lives in `$XDG_CONFIG_HOME/seki` (default `~/.config/seki`). Build logs and the active `profile` symlink live in `$XDG_STATE_HOME/seki` (default `~/.local/state/seki`).

| Goal | Command |
| --- | --- |
| Validate edits without changing the running session | `seki --check` |
| Rebuild and hot-swap the running session | `seki --recompile` (or press `Mod-q`) |
| Pre-build and update `profile` outside a running session | `seki --build` |
| Inspect build status or errors | `sekictl snapshot` |
| Log out of river | Press `Mod-Shift-q` |

Key things to know:

- **Rebuilds never interrupt your session.** Window focus and layouts stay responsive while `seki --recompile` compiles in the background. If compilation or policy validation fails, your running session and existing profile remain untouched.
- **Configuration code is trusted.** `seki --check` validates policy settings (duplicate bindings, empty workspace lists, invalid input rules, etc.), not arbitrary Haskell execution. If a custom config crashes immediately after exec, run `seki --build` after fixing it (or remove `~/.local/state/seki/profile` to fall back to `seki-default`).
- **Existing files are preserved.** `seki --check` and `seki --build` never overwrite an existing `Main.hs` or `seki-user.cabal`; they only create missing files and keep `cabal.project` pointed at the installed compiler.

## 5. Upgrading seki

When you update your checkout and rebuild `config-delivery`:

```sh
nix build --no-write-lock-file .#config-delivery -o ~/.local/share/seki-delivery
seki --recompile   # or press Mod-q
```

The running session queries `seki --resources` through the updated symlink, compiles your configuration against the new prebuilt `seki` library, and restarts into it. You do not need to edit version bounds in `seki-user.cabal` (it intentionally uses `build-depends: base, seki`).

See the [CLI & Launcher Reference](../reference/cli.md) for details on delivery mismatches, log retention, and environment variables.

## Starting from the daily-use example

[`test-public/PortedConfig.hs`](../../test-public/PortedConfig.hs) contains `dailyConfig`, a complete working configuration ported from xmonad. It configures Waybar, `swaybg`, `swayidle`/`swaylock`, `fcitx5`, an Alacritty scratchpad on `` Mod-` ``, keyboard/touchpad input rules, and extra xmonad-style bindings (`Mod-p`, `Mod-Shift-j`/`k`, `Mod-Tab`).

> **Note:** `dailyConfig` includes example commands (`waybar`, `swaybg`, `swayidle`, `swaylock`, `fcitx5`, `alacritty`, `wmenu-run`/`dmenu_run`, `amixer`, `brightnessctl`) plus a specific wallpaper path, touchpad name, and font size. Install the tools you want and edit those values in your copy.

To use it as a starting point:

1. Compile an XKB keymap file (adjust layout/options for your keyboard):

   ```sh
   mkdir -p ~/.config/seki
   xkbcli compile-keymap --rules evdev --model pc105 --layout us --options ctrl:nocaps \
     > ~/.config/seki/keymap.xkb
   ```

2. Optionally install the Waybar module (see [Status Bars & IPC](bar-and-ipc.md)):

   ```sh
   mkdir -p ~/.config/waybar
   cp examples/waybar/config.jsonc examples/waybar/seki.py ~/.config/waybar/
   ```

3. Generate the starter Cabal project if it does not exist yet:

   ```sh
   seki --check
   ```

4. Copy the example modules into `~/.config/seki/`:

   ```sh
   cp test-public/PortedConfig.hs ~/.config/seki/
   cp test-public/DailyConfigMain.hs ~/.config/seki/Main.hs
   ```

5. Add `other-modules: PortedConfig` to the `executable seki-user` stanza in `~/.config/seki/seki-user.cabal`.

6. Customize `~/.config/seki/PortedConfig.hs` for your terminal, wallpaper, and touchpad name, then verify:

   ```sh
   seki --check
   ```

7. Start river (or run `seki --recompile` / press `Mod-q` if already in a session).

## Next steps

- [Configuration](configuration.md) — learn how to customize layouts, keys, pointer drags, and hooks.
- [Input Devices](input.md) — configure keyboard repeat, keymaps, and touchpads.
- [Scratchpads](scratchpads.md) — add named floating terminal scratchpads.
- [Status Bars & IPC](bar-and-ipc.md) — connect Waybar or script seki with `sekictl`.
