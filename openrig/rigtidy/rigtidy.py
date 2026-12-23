#!/usr/bin/env python3
"""rigtidy: clean up duplicate herdr spaces after a rigwake / restore.

What it does (dry run by default; pass --apply to act):
  1. Find stale spaces. Only namesakes are compared: "x", "x (n)" and
     "old x". "team" and "team-0834" are separate rigs, never grouped.
     - an agent space whose seats are a strict subset of a namesake's seats
       (that namesake not marked "old "): a newer, fuller view replaced it;
     - an agent space marked "old " or "(n)" whose seats all show in its
       namesakes;
     - a space with no agents named "old ...", "name (n)" or like a live
       agent space.
  2. Close a stale space only if every pane in it is an agent view. A plain
     shell (a pane with no agent) lives only in its own space, so closing the
     space would end it; such a space is flagged instead and left open.
  3. Rename "name (2)" style spaces to "name" once no other space holds that
     name. A flagged space keeps its name, so its twin keeps the "(2)".

Usage:
  rigtidy            # show what it would do
  rigtidy --apply    # do it

Inside an OpenRig seat (OPENRIG_NODE_ID set) only the dry run is allowed:
closing spaces can end the views other seats and the owner rely on.
Closing a space whose panes are tmux attach clients only detaches views; the
OpenRig seats keep running in tmux.
"""
import json
import os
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


def is_old(ws):
    return ws["label"].startswith("old ")


def panes_of(ws_id):
    """(agent seats, plain shell count) for a space.

    Seats are the titles (OpenRig seat addresses, e.g. dev-lead@dotfiles) of
    panes running an agent. Any other pane is a plain shell: it has no
    identity another space could show, so it counts as unshared.
    """
    panes = herdr("pane", "list", "--workspace", ws_id)["panes"]
    seats = {p.get("terminal_title_stripped") or p["pane_id"] for p in panes if p.get("agent")}
    shells = sum(1 for p in panes if not p.get("agent"))
    return seats, shells


def stale_reason(ws, seats, info, live):
    """Why a space is stale, or None."""
    label = ws["label"]
    if not seats:
        if is_old(ws) or base_name(label) in live or DUP_SUFFIX.match(label):
            return "no agents"
        return None
    # Only namesakes count: "x", "x (n)" and "old x" share a base name.
    # "team" and "team-0834" are separate rigs and are never compared.
    base = base_name(label)
    others = [
        (o, s) for o, s, _ in info
        if o["workspace_id"] != ws["workspace_id"] and not is_old(o) and base_name(o["label"]) == base
    ]
    for other, other_seats in others:
        if seats < other_seats:
            return f"its agents all show in {other['label']} ({other['workspace_id']}), which has more"
    union = set().union(*(s for _, s in others)) if others else set()
    if seats <= union and (is_old(ws) or DUP_SUFFIX.match(label)):
        return "duplicate view of agents shown elsewhere"
    return None


def main():
    if APPLY and os.environ.get("OPENRIG_NODE_ID"):
        print("rigtidy: --apply is refused inside an OpenRig seat; run it from a plain terminal.", file=sys.stderr)
        print("A dry run (rigtidy without --apply) is fine here.", file=sys.stderr)
        sys.exit(1)

    spaces = herdr("workspace", "list")["workspaces"]
    info = []
    live = set()
    for ws in spaces:
        seats, shells = panes_of(ws["workspace_id"])
        info.append((ws, seats, shells))
        if seats:
            live.add(base_name(ws["label"]))

    to_close, flagged = [], []
    for ws, seats, shells in info:
        why = stale_reason(ws, seats, info, live)
        if why is None:
            continue
        if shells:
            flagged.append((ws, why, shells))
        else:
            to_close.append((ws, why))

    closing_ids = {ws["workspace_id"] for ws, _ in to_close}
    remaining_labels = {ws["label"] for ws, _, _ in info if ws["workspace_id"] not in closing_ids}

    to_rename = []
    for ws, _, _ in info:
        if ws["workspace_id"] in closing_ids:
            continue
        label = ws["label"]
        m = DUP_SUFFIX.match(label)
        if m and m.group("base") not in remaining_labels:
            to_rename.append((ws, m.group("base")))
            remaining_labels.discard(label)
            remaining_labels.add(m.group("base"))

    verb = "Closing" if APPLY else "Would close"
    for ws, why in to_close:
        print(f"{verb}: {ws['label']} ({ws['workspace_id']}, {ws['pane_count']} panes, {why})")
        if APPLY:
            herdr("workspace", "close", ws["workspace_id"])
    verb = "Renaming" if APPLY else "Would rename"
    for ws, new in to_rename:
        print(f"{verb}: {ws['label']} -> {new} ({ws['workspace_id']})")
        if APPLY:
            herdr("workspace", "rename", ws["workspace_id"], new)
    for ws, why, shells in flagged:
        noun = "plain shell" if shells == 1 else "plain shells"
        print(
            f"Left open: {ws['label']} ({ws['workspace_id']}, {why}): it holds {shells} {noun} "
            "that closing would end. Close the shell yourself, then run rigtidy again."
        )
    if not to_close and not to_rename and not flagged:
        print("Nothing to tidy.")
    elif not APPLY and (to_close or to_rename):
        print("\nDry run. Run with --apply to do this.")


if __name__ == "__main__":
    main()
