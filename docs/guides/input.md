# Input Devices

Configure keyboards, touchpads, mice, and tablets with ordered `inputRules` in your `Config`.

For the complete list of `InputSetting` constructors, enums, and `validateInputSetting`, see Haddock for `Seki.Input`.

## Quick example

```haskell
{-# LANGUAGE OverloadedStrings #-}
import Seki

main :: IO ()
main = do
  let rules = do
        kbd <- compileDevicePattern "*keyboard*"
        pad <- compileDevicePattern "*Touchpad*"
        pure
          [ InputRule kbd (Just Keyboard)
              [ RepeatInfo 37 410
              , Keymap "/home/you/.config/seki/keymap.xkb"
              ]
          , InputRule pad (Just Pointer)
              [ Tap True
              , NaturalScroll True
              , DisableWhileTyping True
              ]
          ]
  case rules of
    Left err -> fail (show err)
    Right rs -> seki def { inputRules = rs }
```

## How matching works

- **Pattern syntax**: `compileDevicePattern` matches the entire, case-sensitive device name. `*` matches any sequence of characters and `?` matches a single character. Backslash (`\`) escapes `*`, `?`, and `\`. Patterns over 256 characters or with malformed escapes return `Left`.
- **Device type filter**: Pass `Just Keyboard`, `Just Pointer`, `Just Touch`, `Just Tablet`, or `Nothing` to match all device types.
- **Declaration order**: Rules run in order. A later matching setting replaces only that specific field without clearing other fields set by earlier rules.
- **Default**: `inputRules = []` leaves all compositor defaults untouched.

> **Tip:** Touchpads are matched as `Just Pointer` in river's input protocol. Run `sekictl snapshot` to see the exact device names and types river reports on your machine.

## Available settings

| Category | Constructors (`Seki.Input`) |
| --- | --- |
| **Keyboard** | `RepeatInfo`, `Keymap`, `ActiveLayout`, `CapsLock`, `NumLock`, `ScrollLock` |
| **Pointer & Touchpad** | `Tap`, `TapButtonMap`, `Drag`, `DragLock`, `ThreeFingerDrag`, `NaturalScroll`, `LeftHanded`, `MiddleEmulation`, `ClickMethod`, `ClickfingerButtonMap`, `ScrollMethod`, `ScrollButton`, `ScrollButtonLock`, `ScrollFactor`, `AccelSpeed`, `Acceleration`, `DisableWhileTyping`, `DisableWhileTrackpoint`, `SendEvents` |
| **Touch & Tablet** | `MapOutput`, `MapRectangle`, `CalibrationMatrix`, `Rotation` |

## Compiling an XKB keymap

To load a custom keymap with `Keymap "/path/to/keymap.xkb"`, generate it with `xkbcli`:

```sh
mkdir -p ~/.config/seki
xkbcli compile-keymap --rules evdev --model pc105 --layout us --options ctrl:nocaps \
  > ~/.config/seki/keymap.xkb
```

Keymap files are loaded asynchronously so disk I/O does not block window management.

## Validation, troubleshooting, and limits

- **Up-front validation**: Invalid numeric values, matrices, acceleration curves, or selectors fail before seki connects to river. You can also check individual settings with `validateInputSetting`.
- **Non-fatal runtime failures**: Missing optional compositor protocols or unsupported device capabilities never crash seki. Inspect per-device defaults, current values, and setting results (`applied`, `sent`, `observed`, `rejected_invalid`, `unavailable`, `unsupported`) with `sekictl snapshot`. See the [IPC Protocol Reference](../reference/ipc.md#input-devices) for status meanings.
- **Status log**: With `inputRules` set, seki logs an `input:` line to stderr when a device or a setting result changes. Layout switches and lock keys do not log one.
- **Missing keymap files**: If a `Keymap` path fails to load, seki records it as `unavailable` and does not poll or retry automatically. Fix the file and restart seki (or change the path) to retry.
- **Protocol bounds**:
  - `MapRectangle (Just (InputRectangle x y width height))` requires positive `width` and `height` whose far edges `x + width` and `y + height` fit in `Int32`. Use `MapRectangle Nothing` to clear a mapping.
  - Custom acceleration curves accept 2–64 finite, non-negative points with a positive finite step.
  - XKB layout names must fit within 4083 UTF-8 bytes.
