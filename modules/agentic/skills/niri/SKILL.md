---
name: niri
description: "Drives the niri Wayland compositor from the command line with `niri msg`. Use when taking a screenshot of an application window or the screen, capturing what a GUI app, game, or browser window renders, or finding a window's ID, app ID, or workspace. Triggers: 'take a screenshot', 'screenshot the window', 'capture the app', 'what does it look like', 'niri msg', 'niri window ID'. Do NOT use on X11, other Wayland compositors, or for headless captures under Xvfb."
compatibility: Requires a running niri session (NIRI_SOCKET set) and jq on PATH.
---

# niri

## Screenshots

Never run `niri msg action screenshot`.
It opens the interactive region picker and blocks until the user drags a selection.
Capture a window or a whole output instead; neither needs the user.

### Capture one window

```bash
wid=$(niri msg --json windows | jq -r 'first(.[] | select(.app_id == "APP_ID") | .id) // empty')
[ -n "$wid" ] || echo "no window with that app ID" >&2
out=/tmp/shot-$wid.png
rm -f "$out"
niri msg action screenshot-window --id "$wid" --path "$out"
for _ in $(seq 50); do [ -s "$out" ] && break; sleep 0.1; done
[ -s "$out" ] || echo "no screenshot written" >&2
```

Then open `$out` with the Read tool to look at it.

- Find the app ID or title with `niri msg --json windows | jq -c '.[] | {id, app_id, title, workspace_id}'`.
  Match on `.title` with `test("regex")` when several windows share an app ID.
- `--path` must be absolute.
  Without it the file goes to the `screenshot-path` from the niri config, under a timestamped name you would have to search for.
- The command returns before the file exists, so poll for it as above.
- It exits 0 even when the window ID does not exist; the only sign of failure is that no file appears.
- The window does not need focus or to be on the visible workspace.
- The screenshot also lands in the clipboard; pass `--write-to-disk false` only if you want the clipboard alone.

### Capture a just-launched app

A window appears in `niri msg windows` only after the app maps it.
Start the app in the background, poll until a window with its app ID shows up, then give it a moment to draw its first frames before capturing:

```bash
for _ in $(seq 100); do
  wid=$(niri msg --json windows | jq -r 'first(.[] | select(.app_id == "APP_ID") | .id) // empty')
  [ -n "$wid" ] && break
  sleep 0.1
done
sleep 1
```

### Capture the whole output

`niri msg action screenshot-screen --path /abs/path.png` captures the focused output, with the same polling and exit-code caveats.
It includes the pointer by default; add `--show-pointer false` to hide it.

### A black screenshot

A window matched by a `block-out-from "screen-capture"` or `block-out-from "screencast"` rule in the niri config captures as solid black.
Check with `grep -n -B3 block-out ~/.config/niri/config.kdl`.
Do not edit the rule to get around it; tell the user the window is blocked from capture.
