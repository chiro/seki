# Window control for agents and scripts

**Proposal · [Issue #151](https://github.com/chiro/seki/issues/151)**

The commands below are design examples. See [Status Bars & IPC](guides/bar-and-ipc.md)
for the commands available today. This proposal has no release milestone.

## A first useful task

A user is typing in an editor on workspace `1`. Two browser windows have the
same title. The user wants one of them moved to workspace `3` for review.
An agent should be able to inspect both windows, move the one the user chose,
and verify its destination without switching workspaces or sending keystrokes.

Today `sekictl snapshot` exposes workspace summaries and the focused title.
A script that cycles focus to find a window interrupts the user and can act on
the wrong window if focus changes. Giving each window an address lets scripts
operate directly and leaves the choice to bring it forward to the user.

## Proposed CLI

Keep the existing JSON Lines format and exit codes. Start with two queries,
then add two commands.

| Command | Effect |
| --- | --- |
| `sekictl windows` | List managed windows across all workspaces in one consistent view. |
| `sekictl window get ID` | Read one window, including its current workspace. |
| `sekictl window move ID --workspace TAG` | Move the window while keeping the current workspace selected. |
| `sekictl window focus ID` | View the window's workspace and select the window. This can change the active output. |

For example, after the user selects the window with ID `a8f32c` from the list,
the agent can move it and check the result.

```sh
sekictl windows
id='a8f32c'
sekictl window move "$id" --workspace 3
sekictl window get "$id" | jq -e --arg id "$id" \
  '.result.window | .id == $id and .workspace == "3"'
```

A possible reply to the final query follows. Workspace `3` is hidden, so the
window has no output or layout rectangle.

```json
{
  "version": 1,
  "id": "sekictl",
  "result": {
    "session": "s1",
    "revision": 108,
    "window": {
      "id": "a8f32c",
      "app_id": "firefox",
      "title": "Review",
      "workspace": "3",
      "output": null,
      "focused": false,
      "floating": false,
      "fullscreen": false,
      "geometry": null
    }
  }
}
```

The list uses `result.windows` with the same records and one shared
`session` and `revision`. The envelope's `id` correlates requests and replies.
Use a separate `window_id` field in requests that target a window.

### What the fields mean

- **Identity.** Use river's [v4 identifier](../protocol/river/river-window-management-v1.xml)
  as an opaque string. It survives a seki restart for a live window and river
  never reuses it. seki already uses it for restoration. If absent or ambiguous,
  expose `id: null` and disable targeting for that entry. Keep Wayland object
  IDs internal. Titles and app IDs can be null, change, or match several windows.
- **Placement.** Report the workspace tag and its output name when known.
  Propose output-local logical coordinates for the desired content rectangle,
  excluding borders. Return `null` when the layout omits the window, including
  under `Full`. A tile can differ from the pixels currently shown while a
  resize is pending. See [Scene reconciliation](internals/reconciliation.md).
- **Focus.** `focused` identifies the current policy selection. A layer surface
  can still own keyboard focus. Never use this flag as proof of input delivery.
- **Special cases.** Start with windows in workspace stacks, including hidden
  workspaces. Keep hidden scratchpads under the existing scratchpad API.
  In a headless session, report workspace membership with no output, geometry
  or focus and reject operations that require an attached screen.

## Applying commands while the desktop changes

Resolve the identifier against the live inventory when policy processes the
command, after queued window events. Check membership and the destination then.
If the target closed, return a structured error such as `window_not_found`.
Never fall back to the focused window or another window with the same title.

Reuse [`focusWindow` and `shiftWin`](../src-core/Seki/Internal/Core/StackSet.hs).
Moving a background window should preserve the active editor and leave layer
focus alone. Moving the focused window away necessarily lets the source stack
choose a successor. The moved window becomes the destination stack's selection.
Repeating a move to the same workspace should succeed without reordering it.

Two details matter for the implementation.

1. [`Action.windows`](../src-core/Seki/Internal/Core/Action.hs) requests focus
   even for an identity change. A background move needs a path that can update
   the stack without requesting focus.
2. [Policy](../src/Seki/Run/Policy.hs) currently acknowledges each command in
   a manage sequence with the same revision. Carry an individual success or
   error back to each caller so a stale target cannot look like a successful
   no-op. A successful receipt still describes policy application. Rendering
   and client responses can come later.

After a timeout, read state before retrying. Compare revisions only within a
session. If the session changes, refresh the inventory and recheck the target.
A fresh query can also reveal that the user moved the window again.

## Keeping IPC usable for bars and scripts

Add dedicated queries to [IPC v1](reference/ipc.md). Keep full window titles
and geometry out of the default snapshot and subscription. Build the window
view from the inventory, core state and desired scene for the same revision.
Avoid serializing it on every manage cycle when nobody requests it.

The 65,536-byte line limit applies to the entire encoded reply. For the first
version, return an explicit size error if the list cannot fit. Never silently
omit windows. If large sessions need paging, bind each cursor to a session
and revision and restart the query if that view expires.

## Where this could lead

| Next step | Example | Design question |
| --- | --- | --- |
| Explicit state changes | `sekictl window float ID --on`, `sekictl window fullscreen ID --off` | How should a request report a conflict with the workspace's focus or layout? |
| Close and wait | `sekictl window close ID`, `sekictl wait --window ID --closed --timeout 10s` | A client can prompt before closing. How should callers distinguish a pending close from a vanished window? |
| Background launch | `sekictl spawn --workspace 3 --no-focus --wait-window -- firefox` | A running browser may reuse a process. What evidence links a launch to a new window? |
| Named actions | `sekictl action run prepare-code-review` | Which Haskell actions does the user's configuration expose, and how can callers discover them? |
| Layout control | `sekictl layout set Tall --workspace 3` | How can custom layouts advertise the operations and parameters they support? |

For waits, a dedicated window subscription could deliver an initial view and
then updates. Evaluate the condition on every view, including the first one.
Slow subscribers can miss intermediate revisions, so a wait for a transient
event would need stronger guarantees. An ambiguous launch should time out
without moving an unrelated window.

Named actions would let a user define a review layout in Haskell, publish it
as `prepare-code-review`, and change its implementation without updating every
agent prompt. An action list could include a short description and whether
the action may change focus, close windows or launch processes.

### GUI testing in a separate workspace

The longer-term experiment is to launch an app on a workspace named `agent`,
inspect its UI, exercise it, and bring it forward only when the user wants to
review the result. Window management handles placement and selection. Two
further capabilities need independent experiments.

- **Capture.** river's identifier matches the foreign toplevel identifier when
  the corresponding protocol is available. Check whether river also provides
  per-window capture and what happens when the window is hidden. The existing
  [test probe](../tools/layer-surface-fixture/src/Seki/Fixture/Probe.hs)
  captures an output. Silently capturing the whole desktop could expose
  unrelated windows.
- **Input.** Verify where events go if the user changes focus during a test.
  A virtual pointer alone provides no guarantee of window-specific delivery.
  If independent input is required, try a [nested river session](internals/integration-testing.md)
  with its own display and runtime directory before offering background clicks
  or typing on a shared desktop.

A workspace provides organization. It shares the session's authority. The
current IPC socket already allows shell execution through `spawn`. For a
restricted agent, consider a separate endpoint with an explicit allowlist and
no access to the original socket. Review named actions for indirect effects
such as launching commands. Treat titles and app IDs as untrusted data, never
as instructions or shell fragments.

## How to verify the first steps

- Test CLI parsing and JSON round trips, including null fields, escaped titles,
  and an oversized list. Confirm that existing Waybar snapshots still work.
- In nested river, give two windows identical titles. Change focus between
  lookup and move. Verify only the requested ID moves, the editor stays
  focused, and repeating the move preserves stack order.
- Close a target before policy applies its command. Check that the request
  fails and a second valid command in the same sequence still succeeds.
- Restart seki with a surviving window. Check that its identifier persists,
  the IPC session changes, and a fresh query finds the window.
