# Status Bars & IPC

seki exposes a local Unix domain socket at `$XDG_RUNTIME_DIR/seki/ipc.sock` for status bars, scripts, and CLI control.

The `config-delivery` package ships `sekictl` to talk to this socket without writing raw JSON.

## Controlling seki with `sekictl`

| Command | What it does |
| --- | --- |
| `sekictl snapshot` | Print the current WM state as a single JSON line |
| `sekictl subscribe` | Stream JSON state snapshots whenever state changes (auto-reconnects) |
| `sekictl workspace TAG` | Switch to workspace `TAG` |
| `sekictl layout next` | Cycle to the next layout (`next`, `shrink`, `expand`, `inc-master`, `dec-master`) |
| `sekictl spawn COMMAND` | Launch a shell command through seki |
| `sekictl scratchpad NAME` | Toggle named scratchpad `NAME` |
| `sekictl scratchpad-reset NAME` | Clear a stuck `pending` scratchpad launch |
| `sekictl recompile` | Rebuild and hot-swap an installed configuration |

Example: inspect the current focused workspace and title with `jq`:

```sh
sekictl snapshot | jq '.result.snapshot | {focused_title, workspaces: [.workspaces[] | select(.focused)]}'
```

### Exit codes

`sekictl` exits with `0` on success, `1` on a server error reply, `64` on usage or request-size errors, and `69` on transport or invalid-response errors.

## Setting up Waybar

The repository includes a ready-to-use Waybar module in [`examples/waybar/`](../../examples/waybar/) that displays the focused workspace, active layout, focused window title, and per-keyboard XKB layouts.

1. Ensure `sekictl` is on your `PATH` (included in `config-delivery/bin`).
2. Copy the example files into your Waybar config directory:

   ```sh
   mkdir -p ~/.config/waybar
   cp examples/waybar/config.jsonc examples/waybar/seki.py ~/.config/waybar/
   ```

3. Merge the `"custom/seki"` block from [`examples/waybar/config.jsonc`](../../examples/waybar/config.jsonc) into your own Waybar configuration if you already have one:

   ```jsonc
   {
     "modules-left": ["custom/seki"],
     "custom/seki": {
       "exec": "exec python3 ~/.config/waybar/seki.py",
       "return-type": "json",
       "format": "{}",
       "restart-interval": 2
     }
   }
   ```

4. Launch `waybar` from your `startupHook` (`spawnOnce "waybar"`).

`seki.py` runs `sekictl subscribe`, formats each snapshot, escapes Pango markup, and cleanly terminates its child process on `SIGTERM`.

## Writing your own bar or script

For custom integrations, you can either spawn `sekictl subscribe` and parse its stdout JSON lines, or connect directly to `$XDG_RUNTIME_DIR/seki/ipc.sock`.

Keep three things in mind:

1. **Escape markup separately from JSON.** Window titles and device names are arbitrary strings. JSON encoding does not escape Pango markup (Waybar, etc.), and you must never interpolate untrusted titles into shell commands.
2. **Expect reconnects and skipped revisions.** Subscribers receive an initial snapshot followed by updated snapshots; slow readers may skip intermediate revisions. On EOF (such as during a `seki` restart), reconnect and send a fresh `subscribe` request (`sekictl subscribe` handles reconnect backoff automatically).
3. **Receipts mean applied, not rendered.** A command reply with `{"revision": N}` confirms seki's policy applied the request—not that a child process succeeded or a compositor frame has rendered.

See the [IPC Protocol Reference](../reference/ipc.md) for the complete JSON Lines framing, request/reply/snapshot schemas, input status fields, and limits.
