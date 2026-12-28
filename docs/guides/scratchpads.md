# Named Scratchpads

A named scratchpad is a single owned floating window—typically a drop-down terminal—that you can toggle from any workspace. When hidden, it sits completely outside normal workspace navigation, layouts, focus, and status bar occupancy.

## Quick example

Give each scratchpad application a distinct `app_id` so seki can identify it unambiguously:

```haskell
import Seki

main :: IO ()
main = case mkSize 640 480 >>= mkRect (Point 80 60) of
  Left err -> fail (show err)
  Right rect -> seki $ additionalKeys
    def
      { scratchpads =
          [ Scratchpad
              "term"
              "foot --app-id=seki-term"
              (appId =? "seki-term")
              (OutputRect rect)
          ]
      }
    [ (KeyBinding Mod4 (Keysym 0x60), toggleScratchpad "term") ]
```

- `OutputRect rect` specifies logical pixels relative to whichever output shows the scratchpad. Placement is clamped inside the output and border, while keeping your configured size for larger outputs.
- Duplicate or blank names, blank commands, and empty rectangles fail configuration validation before connecting to river.

## Toggling a scratchpad

Trigger a scratchpad from a keybinding (`toggleScratchpad "term"`) or from the CLI (`sekictl scratchpad term`):

| Current state | What toggle does |
| --- | --- |
| **Absent** (no window) | Launches the shell command; state becomes `pending`. |
| **Pending** (launching) | Coalesces—does not launch a second copy. |
| **Hidden** | Shows the scratchpad floating on the current workspace (exiting fullscreen if active). |
| **Shown on current workspace** | Hides the scratchpad. If the scratchpad had focus, the previously focused window gets it back when it is still eligible, or a neighboring window takes it. If another window had focus, it keeps it. |
| **Shown on another workspace** | Brings it to the current workspace and output. |

With no output connected, the workspace that the next output will show counts as the current one.

Closing the owned window clears ownership so the next toggle launches it again.

## Window matching rules

- Definitions are checked in configuration order; the first matching query wins even if that scratchpad already owns a window.
- The first matching new window becomes the scratchpad's owner and bypasses your `manageHook`.
- Extra windows that also match the same query go through your ordinary `manageHook` as normal windows (seki logs one ambiguity diagnostic per definition per session).
- Matching runs only when a window is first created—later `appId` or `title` changes never rematch an existing window, and launch PIDs are not used.

## Recovering a stuck launch

If a scratchpad command fails to start or never opens a matching window, its state stays `pending` so repeated toggles do not spawn runaway processes.

After confirming the old command is gone (and cleaning it up yourself if needed), reset the pending attempt:

```sh
sekictl scratchpad-reset term
```

Or bind `resetScratchpad "term"` in your configuration.

> `scratchpad-reset` only clears an unresolved `pending` state. It does **not** kill processes, and it leaves an already-owned `shown` or `hidden` scratchpad intact.

## Restarts and configuration changes

- **Restarts preserve owned scratchpads**: Visibility, float geometry, and prior focus survive `seki --recompile` / `Mod-q`.
- **Changed queries or commands**: Already-owned windows keep their ownership across restarts without re-matching.
- **Removed definitions**: If you remove a scratchpad from your config and restart, any hidden window it owned is released onto an ordinary workspace as a floating window so it is never stranded out of reach.
- **Pending launches are not persisted**: After a restart, a previously pending (unmatched) scratchpad returns to absent and can launch again.

Inspect live scratchpad states (`pending`, `shown`, `hidden`) anytime via `sekictl snapshot`. See the [IPC Protocol Reference](../reference/ipc.md#snapshot-schema) for details.
