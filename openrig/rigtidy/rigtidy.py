#!/usr/bin/env python3
"""herdr-tidy: clean up herdr spaces after a rigwake / restore.

What it does (dry run by default; pass --apply to act):
  1. Close stale spaces: a space whose panes run no agent (only bare shells)
     AND whose name duplicates a live space, or whose name starts with "old ".
     A space that has any agent pane is never closed.
  2. Rename "name (2)" style spaces to "name" once no other space holds that name.

Usage:
  herdr-tidy            # show what it would do
  herdr-tidy --apply    # do it

Only closes spaces with no agent panes, so running agents are never touched.
Closing a space whose panes are tmux attach clients only detaches views; the
OpenRig seats keep running in tmux.
"""
import json
import re
import subprocess
import sys

APPLY = "--apply" in sys.argv[1:]
DUP_SUFFIX = re.compile(r"^(?P<base>.+?) \(\d+\)$")


def herdr(*args):
    out = subprocess.run(["herdr", *args], capture_output=True, text=True, check=True).stdout
    return json.loads(out)["result"]


def base_name(label):
    label = label.strip()
    if label.startswith("old "):
        label = label[4:]
    m = DUP_SUFFIX.match(label)
    return m.group("base") if m else label


def agent_seats(ws_id):
    """Titles (OpenRig seat addresses, e.g. dev-lead@dotfiles) of panes running an agent."""
    panes = herdr("pane", "list", "--workspace", ws_id)["panes"]
    return {p.get("terminal_title_stripped") or p["pane_id"] for p in panes if p.get("agent")}


def main():
    spaces = herdr("workspace", "list")["workspaces"]
    live = {}
    info = []
    for ws in spaces:
        seats = agent_seats(ws["workspace_id"])
        info.append((ws, seats))
        if seats:
            live.setdefault(base_name(ws["label"]), []).append(ws)

    to_close = []
    for ws, seats in info:
        label = ws["label"]
        if not seats:
            # Bare shells only: stale if it's marked old or duplicates another space's name.
            if label.startswith("old ") or base_name(label) in live or DUP_SUFFIX.match(label):
                to_close.append(ws)
            continue
        # Agent views: a duplicate if every agent it shows is also shown in another
        # space that isn't itself marked old. Closing it only detaches the view.
        others = set()
        for other, other_seats in info:
            if other["workspace_id"] != ws["workspace_id"] and not other["label"].startswith("old "):
                others |= other_seats
        if seats <= others and (label.startswith("old ") or DUP_SUFFIX.match(label)):
            ws["_why"] = "duplicate view of agents shown elsewhere"
            to_close.append(ws)

    closing_ids = {ws["workspace_id"] for ws in to_close}
    remaining_labels = {ws["label"] for ws, _ in info if ws["workspace_id"] not in closing_ids}

    to_rename = []
    for ws, agent in info:
        if ws["workspace_id"] in closing_ids:
            continue
        label = ws["label"]
        m = DUP_SUFFIX.match(label)
        if m and m.group("base") not in remaining_labels:
            to_rename.append((ws, m.group("base")))
            remaining_labels.discard(label)
            remaining_labels.add(m.group("base"))

    verb = "Closing" if APPLY else "Would close"
    for ws in to_close:
        why = ws.get("_why", "no agents")
        print(f"{verb}: {ws['label']} ({ws['workspace_id']}, {ws['pane_count']} panes, {why})")
        if APPLY:
            herdr("workspace", "close", ws["workspace_id"])
    verb = "Renaming" if APPLY else "Would rename"
    for ws, new in to_rename:
        print(f"{verb}: {ws['label']} -> {new} ({ws['workspace_id']})")
        if APPLY:
            herdr("workspace", "rename", ws["workspace_id"], new)
    if not to_close and not to_rename:
        print("Nothing to tidy.")
    elif not APPLY:
        print("\nDry run. Run with --apply to do this.")


if __name__ == "__main__":
    main()
