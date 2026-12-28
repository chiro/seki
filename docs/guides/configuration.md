# Configuration

In seki, your configuration is a Haskell program (`~/.config/seki/Main.hs`) that imports `Seki` and calls `seki` with a `Config l` value.

This guide covers the concepts and common patterns. For the complete list of exported types, functions, and documentation comments, build and browse Haddock:

```sh
cabal haddock seki
```

The public modules are `Seki`, `Seki.Input`, `Seki.Core.StackSet`, `Seki.Core.Layout`, `Seki.Core.Geometry`, `Seki.Layout.Tall`, and `Seki.Layout.Full`.

## Basic structure

Start from `def` and override the fields you want to change:

```haskell
import Seki

main :: IO ()
main = seki def
  { modMask    = Mod4
  , terminal   = "foot"
  , workspaces = ["1", "2", "3", "4", "5", "6", "7", "8", "9"]
  , borders    = BorderConfig
      { borderWidth          = 2
      , focusedBorderColor   = BorderColor 0 0x80000000 0xffffffff 0xffffffff
      , unfocusedBorderColor = BorderColor 0x40000000 0x40000000 0x40000000 0xffffffff
      }
  }
```

Link any hand-written Cabal executable calling `seki` with `ghc-options: -threaded` (already set in the generated `seki-user.cabal`) so background keymap loads and configuration builds do not stall Wayland event dispatch.

### Configuration validation

Before connecting to river, seki validates your configuration and exits with an error if it finds:

- duplicate key or pointer bindings, or locked/unknown modifier bits;
- an empty `workspaces` list, duplicate workspace tags, or empty/NUL workspace tags;
- negative `borderWidth`, or `BorderColor` channels whose RGB values exceed alpha (`BorderColor` uses unsigned 32-bit premultiplied RGBA);
- invalid `inputRules` or `scratchpads` definitions.

### Pure `Action` model

Actions (`Action l ()`) are pure: they update window/workspace state and record effects (`spawn`, `spawnOnce`, `kill`, `restart`, `exitSession`) that seki executes afterwards. Arbitrary `IO` is not part of `Action`.

For the full `StackSet` operation set without clashing with `Config`'s `workspaces` field, import `Seki.Core.StackSet` qualified.

## Layouts

The default `layoutHook` is `tall ||| Mirror tall ||| Full`, where `tall = Tall 1 (3/100) (1/2)`.

### Handling non-conforming window sizes (`Crop` vs `tolerant`)

By default, if a tiled client commits a size larger than its tile, seki crops it to the tile so it cannot overlap neighbors.

Wrap a layout in `tolerant` to show such clients at their own size from the tile's top-left and clamp size proposals to the client's min/max hints (similar to xmonad's `layoutHints`):

```haskell
layoutHook = tolerant (tall ||| Full)
```

### Changing the layout type

`Config l` is parameterized by your layout type `l`. Because `keys`, `manageHook`, and `startupHook` mention `l`, changing `layoutHook` to a different type requires re-supplying those fields in the same record update:

```haskell
main = seki def
  { layoutHook  = Full
  , keys        = defaultKeys
  , manageHook  = defaultManageHook
  , startupHook = pure ()
  }
```

### Custom layouts

Custom `LayoutClass` implementations must derive both `Show` and `Read` so seki can save and restore per-workspace layout state across restarts:

```haskell
data Spiral = Spiral Rational deriving (Show, Read)
```

If a saved layout fails to `read` after a configuration change, that workspace falls back to `layoutHook`.

## Keybindings

`keys` has type `Config l -> Bindings l` and receives the final `Config`, so changing `modMask`, `terminal`, or `workspaces` automatically updates `defaultKeys`.

Use `additionalKeys` and `removeKeys` (modeled on xmonad-contrib's `EZConfig`) to adjust defaults cleanly:

```haskell
main = seki $ additionalKeys
  def { terminal = "alacritty" }
  [ (KeyBinding (Mod4 .|. Shift) (Keysym 0x6c), spawn "swaylock")
  , (KeyBinding (Mods 0) (Keysym 0x1008FF13),   spawn "amixer set Master 5%+")
  , (KeyBinding Mod4 (Keysym 0x66),             withFocused toggleFullscreen)
  ]
```

Keybinding details:

- **Modifiers**: Combine `Shift`, `Control`, `Mod1`, `Mod3`, `Mod4`, and `Mod5` with `(.|.)`. Use `Mods 0` for modifier-free keys (such as volume or brightness keys). `Mod2` (Num Lock) is omitted because river excludes locked modifiers.
- **Keysyms**: Use XKB keysym numbers (for example, `Keysym 0xff0d` for Return, `Keysym 0x66` for `f`).
- **Fixed layout**: `bindingsUseFixedLayout = True` (the default) matches keysyms in group 0 so bindings stay on the same physical keys regardless of your active keyboard layout.
- **Multi-monitor switching**: Use `screenWorkspace` to target outputs ordered left-to-right (0-indexed), e.g., `screenWorkspace 1 >>= mapM_ (windows . view)`.

## Pointer bindings

`pointerBindings` maps a `PointerBinding` (modifiers + button) to `MoveWindow` or `ResizeWindow`. The default (`defaultPointerBindings`) binds:

- `Mod + Button1` (left) → `MoveWindow`
- `Mod + Button3` (right) → `ResizeWindow`

Example adding `Mod-Shift + Left` to resize:

```haskell
main = seki def
  { pointerBindings = \c ->
      (PointerBinding (modMask c .|. Shift) Button1, ResizeWindow)
        : defaultPointerBindings c
  }
```

Behavior notes:

- Both actions focus the window under the pointer.
- A tiled window floats at its current position once the pointer actually moves; a Mod-click without motion leaves it tiled.
- Resizing respects the window's minimum size hint.
- `Button1`, `Button2`, and `Button3` are left, middle, and right; `Button` accepts any Linux input event code.
- Client-drawn titlebars and resize handles work on floating windows and are ignored on tiled windows.

## Floating, fullscreen, and `manageHook`

### `manageHook`

`manageHook` runs on each newly managed window. The default is `defaultManageHook`, which floats dialogs (`isDialog --> doFloat`).

Compose your own rules with `composeAll` and keep `defaultManageHook` in the list if you still want dialogs floated:

```haskell
manageHook = composeAll
  [ appId =? "mpv"     --> doFloat
  , appId =? "firefox" --> doShift "2"
  , title =? "Picture-in-Picture" --> doFloat
  , defaultManageHook
  ]
```

Available predicates and actions include `askWindow`, `appId`, `title`, `isDialog`, `(=?)`, `(-->)`, `doF`, `doFloat`, `doSink`, `doShift`, and `idHook`. See Haddock (`Seki`) for exact types.

### Floating and fullscreen actions

- **Floating**: Floating windows sit above all tiled windows at the size their client requests, centered on the output. Use `withFocused float` to float a window and `withFocused sink` (`Mod-t` by default) to tile it again.
- **Fullscreen**: Client fullscreen requests use river's native fullscreen above all other windows. Use `withFocused toggleFullscreen` to toggle it from a keybinding. Only a workspace's focused window can stay fullscreen—focusing another window on that workspace exits fullscreen, while switching workspaces preserves it.

## Startup hook and restarts

### `startupHook`

`startupHook` runs once per seki process when the first output arrives. Use `spawnOnce` for daemons that should not launch again after an in-place restart:

```haskell
startupHook = do
  spawnOnce "waybar"
  spawnOnce "swaybg -m fill -i ~/Pictures/wallpaper.png"
```

### In-place restart (`restart`)

`restart` (`Mod-q` by default) saves workspaces, window stacks, focus, layouts, floats, fullscreen state, scratchpad ownership, and `spawnOnce` history, then replaces the running process.

- In an **installed `seki` session**, `restart` triggers an asynchronous recompile and hot-swaps only if the new build validates.
- In a **direct development run**, `restart` re-execs the executable path seki was started with.
- If the workspace shown on an output is missing from the new configuration, that output shows the first configured workspace that no other output shows. Windows from a missing workspace pass through `manageHook` again.
- Windows opened during the handover pass through `manageHook`; closed windows are dropped. Restored dialogs stay floating, though river does not resend parent stacking links after handover.

## Migrating from xmonad

[`test-public/PortedConfig.hs`](../../test-public/PortedConfig.hs) is a full real-world port of an `xmonad.hs` using only the public API. Here is what changes when porting:

| xmonad | seki | Notes |
| --- | --- | --- |
| `className =? "Foo"` | `appId =? "Foo"` | Covers both Wayland `app_id` and Xwayland `class`. |
| `avoidStruts`, `docks`, `manageDocks` | *(not needed)* | seki tiles river's non-exclusive layer-shell area automatically. |
| `ewmh` | *(not needed)* | Bars read state over [IPC](bar-and-ipc.md) (`sekictl subscribe`). |
| `ewmhFullscreen` | *(not needed)* | Native river fullscreen is handled out of the box. |
| `focusFollowsMouse = False` | *(default behavior)* | Click-to-focus is built in; clicks also pass through to the client. |
| `manageHook` dialogs | Keep `defaultManageHook` | Dialog floating is explicit in `manageHook`. |
| Held key auto-repeat | Runs once per press | Held keys (e.g. volume/brightness) do not currently repeat. |
| Urgency hooks / borders | *(unavailable)* | River does not yet expose an urgency signal. |

## Related guides

- [Input Devices](input.md) — configuring `inputRules` for keyboards and touchpads.
- [Scratchpads](scratchpads.md) — configuring `scratchpads` and `toggleScratchpad`.
- [Status Bars & IPC](bar-and-ipc.md) — integrating Waybar and `sekictl`.
- [CLI & Launcher Reference](../reference/cli.md) — `--check`, `--build`, `--recompile`, and environment details.
