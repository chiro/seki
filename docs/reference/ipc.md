# IPC Protocol Reference (v1)

This document specifies seki's version 1 Unix domain socket protocol, message framing, snapshot schema, input-device status reporting, build status reporting, and resource limits.

For practical `sekictl` usage and Waybar setup, see [Status Bars & IPC](../guides/bar-and-ipc.md).

## Socket and ownership

- **Path**: `$XDG_RUNTIME_DIR/seki/ipc.sock`
- **Permissions**: The `$XDG_RUNTIME_DIR/seki` directory belongs to the effective user with mode `0700`. Clients run with that user's authority, including executing shell commands via `spawn`.
- **Single owner per runtime directory**: Only one IPC server binds the path per `$XDG_RUNTIME_DIR`. If setup fails (for example, another owner is active), seki logs the error and continues window management without IPC. Use a separate `XDG_RUNTIME_DIR` for isolated test sessions.
- **Path length**: The encoded path must fit in 107 bytes. A longer `$XDG_RUNTIME_DIR` makes IPC setup fail, so seki logs the error and runs without IPC, and `sekictl` exits `69`.
- **Startup guard**: An exclusive `flock(2)` on `$XDG_RUNTIME_DIR/seki/ipc.sock.lock` serializes server startup and cleanup. Only the directory's owner can open the lockfile, and it stays in place after the server exits. Stale sockets are replaced only after a connection-refused liveness probe; successful, timed-out, or errored probes refuse replacement, and foreign regular files or symlinks are rejected. Cleanup removes only the inode bound by this server.

## Framing and requests

Messages are UTF-8 JSON Lines (one JSON object terminated by `\n`).

- **Maximum line length**: `65536` bytes excluding LF (`\r` counts toward the limit).
- **Fatal framing errors**: Invalid UTF-8, malformed JSON, or oversized lines terminate the client connection.
- **Request fields**:
  - `version` (integer): must be `1`.
  - `id` (string): at most 128 Unicode characters, echoed in replies for correlation within a connection (not deduplicated by the server).
  - `op` (string): operation name (see below). Unknown fields unused by an operation are ignored.

### Operations

| `op` | Extra fields | Description |
| --- | --- | --- |
| `snapshot` | — | Return the current state snapshot. |
| `subscribe` | — | Stream an initial snapshot followed by updated snapshots until EOF. |
| `workspace` | `tag` (string) | Switch to workspace `tag`. |
| `layout` | `action` (string) | One of `next`, `shrink`, `expand`, `inc-master`, `dec-master`. |
| `spawn` | `command` (string, non-empty) | Launch a shell command. |
| `scratchpad` | `name` (string) | Toggle named scratchpad `name`. |
| `scratchpad-reset` | `name` (string) | Clear an unresolved `pending` scratchpad launch. |
| `recompile` | — | Trigger an asynchronous rebuild in an installed session. |

Example requests:

```json
{"version":1,"id":"42","op":"snapshot"}
{"version":1,"id":"43","op":"subscribe"}
{"version":1,"id":"44","op":"workspace","tag":"3"}
{"version":1,"id":"45","op":"spawn","command":"foot"}
{"version":1,"id":"46","op":"layout","action":"next"}
{"version":1,"id":"47","op":"scratchpad","name":"term"}
{"version":1,"id":"48","op":"scratchpad-reset","name":"term"}
{"version":1,"id":"49","op":"recompile"}
```

## Replies and error codes

Every reply contains `version`, `id`, and either `result` or `error` (`{code, message}`). Diagnostic `message` strings are capped at 1024 characters.

- **Command receipt** (`workspace`, `layout`, `spawn`, `scratchpad`, `scratchpad-reset`, `recompile`): `result` contains `revision` (session-local integer). A receipt confirms the policy reducer applied the command (including a no-op) and scheduled its intents—**not** that a frame rendered, a child process succeeded, or a build/activation completed. External input FIFO does not establish a total order with Wayland protocol events.
- **Error ID handling**: Valid string request IDs are echoed when JSON decodes; malformed JSON or invalid IDs use `""`.

| Error `code` | Meaning | Connection stays open? |
| --- | --- | --- |
| `invalid_request` | Schema error, unknown `op`, unsupported `version`, unknown layout `action`, or empty `spawn` command | Yes |
| `invalid_command` | Unknown workspace tag, unknown scratchpad name, or `recompile` in a direct runtime without installed build resources | Yes |
| `overloaded` | Session ingress queue is full | Yes |
| `unavailable` | Session ingress is closed, a command timed out waiting for its application receipt (application outcome is unknown), or a `snapshot` request arrived before the session finished its first manage sequence | Yes |
| `snapshot_too_large` | Encoded snapshot exceeds 65,536 bytes (returned instead of a partial snapshot; retains subscription's `id`) | Yes |

## Subscription semantics

- `subscribe` occupies its connection until EOF. It does not accept further requests; any subsequent client bytes are discarded until EOF without signalling disconnect.
- Subscribers receive an initial snapshot and then immutable projected updates. Each subscriber holds at most one replaceable pending snapshot, so intermediate revisions may be skipped for slow readers.
- Application replies on command connections use per-command result cells and cannot be replaced by snapshots.
- On EOF (for example, during a WM restart), subscribers reconnect with backoff and send a new `subscribe` request; revisions reset for the new session.
- **Escaping**: JSON escaping does **not** escape Pango markup or shell metacharacters. Clients must escape titles and device names for their UI toolkit and never interpolate them into shell commands.

## Snapshot schema

Returned in `result.snapshot` for `snapshot` and `subscribe` replies.

| Field | Type | Description |
| --- | --- | --- |
| `revision` | integer | Session-local monotonically increasing revision. |
| `session` | string | Opaque identifier for the running IPC session (changes across restarts). |
| `outputs` | array | Connected outputs (`name` is nullable connector name from `wl_output` v4; wire IDs are session-local). |
| `workspaces` | array | Configured workspaces in order. Each entry has `tag`, `occupied`, `visible`, `focused`, and `layout`. (No `urgent` flag; river provides no urgency signal.) |
| `focused_title` | string \| null | Title of the focused window. |
| `keyboard_available` | boolean | Layer focus and seat keyboard availability (separate from workspace policy focus). |
| `scratchpads` | array | Entries of `{name, state}` where `state` is `pending`, `shown`, or `hidden`. Absent scratchpads have no entry. |
| `xkb` | object \| null | Bounded keyboard layout collection (see [Input devices](#input-devices)). |
| `input` | object | Input device inventory, defaults, current settings, and rule results (see [Input devices](#input-devices)). |
| `build` | object \| null | Build/upgrade lifecycle status in installed sessions; `null` in direct runtimes (see [Build status](#build-status)). |

Text fields are never truncated (river already caps protocol strings at 4096 bytes), and workspace tags are never truncated. Only `input.devices` (24,000 bytes) and `xkb` (8,000 bytes) enforce byte budgets.

## Input devices

### `input` object

- `availability`: `"available"` or `"unavailable"` (missing optional input protocols never stop window management).
- When `unavailable`: includes `requested_rule_count` and `requested_rules` (`name_pattern` in escaped source form, nullable `type`, and `settings` with status `"unavailable"`).
- When `available`: includes `devices: {items, count, truncated}`.
  - `count` is the total live inventory size; `items` is a deterministic generation-ordered prefix capped at **24,000 encoded bytes**. No removal history is retained.
  - Each device has:
    - `identity`: `{generation}` (unique within the IPC session). `wire_id` is an ephemeral diagnostic and may be reused—never treat it as a stable identity.
    - `name` (nullable), `type`, `lifecycle` (`discovering`, `ready`, `removed`), libinput availability, and per-device `xkb`.
    - `defaults` and `current`: arrays of `{setting, value}`. Absent settings are unknown, never assumed defaults (generic input management has no default/current feedback; XKB has no defaults).
    - `results`: array of `{setting, requested, revision, status}`.
    - `diagnostics`: array of message strings (capped at 16 XKB and 16 libinput messages per device).

### Setting result statuses

| Status | Meaning |
| --- | --- |
| `pending` | Request not yet sent, or awaiting keymap load, compilation, or libinput acknowledgement (including when the device never reported whether it supports the capability) |
| `applied` | Libinput acknowledged success |
| `sent` | Sent over a protocol without success feedback (generic input management, or keymap assignment after compilation succeeded) |
| `observed` | Matching XKB layout/lock feedback observed from compositor |
| `rejected_invalid` | Compositor rejected the value or failed to compile keymap |
| `unavailable` | Protocol missing, or local keymap file failed to load |
| `unsupported` | Device does not support the capability |
| `removed` | Device was removed |

### `xkb` collection

`xkb` at snapshot top level is `null` when input management is unavailable; otherwise a bounded collection (**8,000 encoded item bytes**, with `items`, `count`, `truncated`) of `{identity, name, state}` for keyboards.

Each `state` holds `availability`, nullable `layout_index` / `layout_name`, `caps_lock`, `num_lock`, and `scroll_lock` (unknown locks are `null`, including `scroll_lock` before protocol v3). Keyboards retain independent states rather than a single global indicator.

### Setting value encodings

Used in `requested`, `defaults`, and `current` (non-finite numbers encode as `null`; `keymap` never serializes file contents; `null` clear requests are distinct from absent unknown values):

| Setting | JSON value |
| --- | --- |
| `repeat_info` | `{rate, delay}` (integers) |
| `scroll_factor`, `accel_speed` | finite number |
| `map_output` | `null` to clear, or `{name}` |
| `map_rectangle` | `null` to clear, or `[x, y, width, height]` |
| `send_events` | `"events_enabled"`, `"events_disabled"`, `"events_disabled_on_external_mouse"` |
| `tap`, `drag`, `natural_scroll`, `left_handed`, `middle_emulation`, `scroll_button_lock`, `disable_while_typing`, `disable_while_trackpoint` | boolean |
| `tap_button_map`, `clickfinger_button_map` | `"left_right_middle"` or `"left_middle_right"` |
| `drag_lock` | `"drag_lock_disabled"`, `"drag_lock_timeout"`, `"drag_lock_sticky"` |
| `three_finger_drag` | `"three_finger_drag_disabled"`, `"three_finger_drag_enabled"`, `"four_finger_drag_enabled"` |
| `calibration_matrix` | array of 6 numbers in protocol order |
| `acceleration` | `"accel_none"`, `"accel_flat"`, `"accel_adaptive"`, `"accel_custom"`, or array of custom curves `{type, step, points}` (`type`: `"curve_fallback"`, `"curve_motion"`, `"curve_scroll"`; max 64 points) |
| `click_method` | `"click_none"`, `"click_button_areas"`, `"click_finger"` |
| `scroll_method` | `"scroll_none"`, `"scroll_two_finger"`, `"scroll_edge"`, `"scroll_on_button"` |
| `scroll_button` | unsigned button code |
| `rotation` | unsigned degrees (`< 360`) |
| `keymap` | `{path}` |
| `active_layout` | `{index}` or `{name}` |
| `caps_lock`, `num_lock`, `scroll_lock` | boolean |

## Build status

`build` is `null` in direct runtimes. In installed sessions (including `seki-default --startup-build`), it reports:

- `state`: `"idle"`, `"building"`, `"validated"`, or `"failed"` (`"validated"` means the candidate passed `--check`, not that handover has finished; a refused restart transitions to `"failed"` with `"restart refused: <reason>"`).
- `generation` and optional `queued` generation.
- `error` and full on-disk log path.
- `warning`: `null` while running the installed delivery; otherwise a message explaining that `seki --resources` could not be read or that the installed delivery ships different build resources than the running session.

See [CLI & Launcher Reference](cli.md#recompile-and-handover-lifecycle) for build queueing, pruning, and rollback behavior.

## Concurrency, queues, and timeouts

| Limit | Value | Notes |
| --- | --- | --- |
| Max concurrent connections | 32 | Each command connection handles one request/reply at a time; a disconnected handler awaiting its receipt retains its slot until completion or session stop. |
| Session ingress queue | 256 inputs | Shared across external producers; returns `overloaded` when full. |
| Ingress drain per manage sequence | 32 inputs | Prevents starvation of compositor events. |
| Client read timeout | 60 s per request line | Counted from when the server starts waiting for the line, not per read, so a client that sends one byte at a time still hits it. Slow clients never block policy dispatch. |
| Client write timeout | 5 s | Failed writes abandon replies without cancelling admitted work. |
| Command application receipt timeout | 5 s | Returns `unavailable` (application unknown); does not undo or replay the command. |
| First snapshot wait | 5 s | A `snapshot` request before the first manage sequence returns `unavailable` after this wait. |

The runtime owns a single wake worker: ingress callbacks coalesce into one pending flag without blocking on Wayland transport. Normal stop closes ingress and drains any in-flight wake before `stop`/`destroy`; session abort cancels and joins the wake worker before closing the Wayland connection.
