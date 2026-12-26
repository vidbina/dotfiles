#!/usr/bin/env python3
"""rigfit: re-fit the calling seat's tmux window to its client.

TEMPORARY. Remove once OpenRig stops pinning window-size. OpenRig's herdr
tiles set each seat's tmux window to `window-size manual` at the tile's
size, so a seat zoomed in herdr later stays cramped. Run `! rigfit` from
inside the seat to fix that one window (VID-863).

What it does, on the caller's own window only:
1. `resize-window -A` fits the window to its largest attached client now.
   tmux sets window-size to manual as a side effect of that command.
2. `set-option -wu window-size` then removes the window's own setting, so
   the window follows its clients again (the session/global value applies).
   Unsetting must come second, or step 1 would pin the window again.

It finds the window through $TMUX_PANE, on the server named by the socket
path in $TMUX. It never guesses a session by name, never touches another
window and never runs a server-wide command.
"""

import subprocess
import sys

USAGE = "usage: rigfit\nRe-fit this seat's tmux window to its client (run inside tmux)."
WINDOW_FORMAT = "#{window_id}\t#{session_name}:#{window_index}\t#{window_width}x#{window_height}"


class RigfitError(Exception):
    pass


def socket_path(tmux_env):
    """The server socket from $TMUX ("socket,pid,session-id")."""
    path = (tmux_env or "").split(",")[0]
    if not path:
        raise RigfitError("not inside tmux: $TMUX is unset. Run it from a seat's pane, e.g. `! rigfit`.")
    return path


def pane_id(pane_env):
    pane = pane_env or ""
    if not pane.startswith("%"):
        raise RigfitError("not inside tmux: $TMUX_PANE is unset. Run it from a seat's pane, e.g. `! rigfit`.")
    return pane


def tmux(socket, *args, run=subprocess.run):
    """Run one tmux command on the caller's server and return its stdout."""
    try:
        result = run(["tmux", "-S", socket, *args], capture_output=True, text=True)
    except OSError as error:
        raise RigfitError(f"cannot run tmux: {error}") from error
    if result.returncode != 0:
        detail = result.stderr.strip() or f"exit {result.returncode}"
        raise RigfitError(f"tmux {args[0]} failed: {detail}")
    return result.stdout


def window_info(socket, target, run=subprocess.run):
    """(window id, session:index, WxH) for the window holding target."""
    out = tmux(socket, "display-message", "-p", "-t", target, WINDOW_FORMAT, run=run).strip()
    parts = out.split("\t")
    if len(parts) != 3 or not parts[0].startswith("@"):
        raise RigfitError(f"unexpected tmux output: {out!r}")
    return parts[0], parts[1], parts[2]


def fit(env, run=subprocess.run):
    """Re-fit the caller's window and return the one-line report."""
    socket = socket_path(env.get("TMUX"))
    pane = pane_id(env.get("TMUX_PANE"))
    window, name, before = window_info(socket, pane, run=run)
    tmux(socket, "resize-window", "-A", "-t", window, run=run)
    tmux(socket, "set-option", "-w", "-u", "-t", window, "window-size", run=run)
    _, _, after = window_info(socket, window, run=run)
    return f"rigfit: {name} ({window}) {before} -> {after}"


def main(argv, env, run=subprocess.run, out=sys.stdout, err=sys.stderr):
    if argv:
        print(USAGE, file=out if argv[0] in ("-h", "--help") else err)
        return 0 if argv[0] in ("-h", "--help") else 2
    try:
        print(fit(env, run=run), file=out)
    except RigfitError as error:
        print(f"rigfit: {error}", file=err)
        return 1
    return 0


if __name__ == "__main__":
    import os

    sys.exit(main(sys.argv[1:], os.environ))
