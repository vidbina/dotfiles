#!/usr/bin/env python3
"""rigtidy: clean up duplicate herdr spaces after a rigwake / restore.

What it does (dry run by default; pass --apply to act):
  1. Group agent spaces by the rig in their seat titles (seat@rig). Labels
     never group: "team" and "team-0834" hold different rigs, so they never
     meet. A space whose seats name no rig, or more than one, joins no group.
  2. Within a rig the newest space wins: the highest workspace id, with the
     seat superset as the tiebreak when ids can't be compared. Every older
     space of that rig is stale, unless it shows a seat the newest lacks;
     that one is left open and reported.
  3. A space with no agents is judged by its label: "old x", "x (n)", or a
     label like a live agent space's, makes it stale.
  4. Close a stale space only if every pane in it is an agent view. A plain
     shell (a pane with no agent) lives only in its own space, so closing the
     space would end it; such a space is flagged instead and left open.
  5. Rename "name (2)" style spaces to "name" once no other space holds that
     name. A flagged space keeps its name, so its twin keeps the "(2)".

It first lists every space with its rig, when that rig was created (the time
in its ULID, from `rig ps --json --include-archived`; "unknown" when no rig
matches) and whether the rig is live or archived.

Usage:
  rigtidy                  # show what it would do
  rigtidy --sort created   # same, listing the newest rigs first
  rigtidy --apply          # do it

Inside an OpenRig seat (OPENRIG_NODE_ID set) only the dry run is allowed:
closing spaces can end the views other seats and the owner rely on.
Closing a space whose panes are tmux attach clients only detaches views; the
OpenRig seats keep running in tmux.
"""
import argparse
import datetime
import json
import os
import re
import subprocess
import sys

DUP_SUFFIX = re.compile(r"^(?P<base>.+?) \(\d+\)$")
CROCKFORD = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"
WS_ID = re.compile(r"^w([0-9A-HJKMNP-TV-Z]+)$")


def herdr(*args):
    out = subprocess.run(["herdr", *args], capture_output=True, text=True, check=True).stdout
    return json.loads(out)["result"]


def crockford(text):
    """A Crockford base-32 string as a number; ValueError if it isn't one."""
    n = 0
    for c in text:
        n = n * 32 + CROCKFORD.index(c)
    return n


def id_order(ws_id):
    """A herdr workspace id as a number, or None if it has another shape.

    herdr documents ids as opaque. Observed on 2026-12-23: "w" plus a
    Crockford base-32 counter that only goes up (w1Z is followed by w21, w2H
    by w2J, skipping I), and every "x (2)" a rigwake made has a higher id
    than its original. So a higher id is a newer space.
    """
    m = WS_ID.match(ws_id)
    return crockford(m.group(1)) if m else None


def ulid_time(rig_id):
    """The creation time in a ULID (first 10 characters), or None."""
    try:
        ms = crockford(rig_id[:10].upper())
    except ValueError:
        return None
    if len(rig_id) < 10:
        return None
    return datetime.datetime.fromtimestamp(ms / 1000, tz=datetime.timezone.utc)


def rig_table():
    """{rig name: (created, "live" | "archived")}, or None without rig ps.

    A name can have several rig ids (archived runs and the live one). The live
    one wins; otherwise the newest archived one.
    """
    try:
        out = subprocess.run(
            ["rig", "ps", "--json", "--include-archived"],
            capture_output=True, text=True, check=True, timeout=30,
        ).stdout
        rows = json.loads(out)
    except (OSError, subprocess.SubprocessError, ValueError):
        return None
    table = {}
    for row in rows:
        name = row.get("rigName") or row.get("name")
        created = ulid_time(row.get("rigId") or "")
        if not name or created is None:
            continue
        state = "archived" if row.get("isArchived") else "live"
        current = table.get(name)
        if current is None or (state == "live", created) > (current[1] == "live", current[0]):
            table[name] = (created, state)
    return table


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


def rig_of(seats):
    """The one rig a space's seats belong to, or None (no seats, a seat with
    no "@rig", or seats from more than one rig)."""
    if not seats or not all("@" in s for s in seats):
        return None
    rigs = {s.rsplit("@", 1)[1] for s in seats}
    return rigs.pop() if len(rigs) == 1 else None


def newest(members):
    """The newest (ws, seats) of one rig's spaces, or None if unclear.

    Highest workspace id wins. When an id can't be read, fall back to a space
    whose seats are a strict superset of every other's.
    """
    orders = [id_order(ws["workspace_id"]) for ws, _ in members]
    if None not in orders:
        return max(members, key=lambda m: id_order(m[0]["workspace_id"]))
    for cand in members:
        if all(seats < cand[1] for ws, seats in members if ws is not cand[0]):
            return cand
    return None


def plan(info):
    """(stale {workspace_id: why}, notes [line]) for the spaces in info."""
    stale, notes = {}, []
    groups = {}
    for ws, seats, _ in info:
        rig = rig_of(seats)
        if rig:
            groups.setdefault(rig, []).append((ws, seats))
    for rig, members in groups.items():
        if len(members) < 2:
            continue
        winner = newest(members)
        if winner is None:
            spaces = ", ".join(f"{ws['label']} ({ws['workspace_id']})" for ws, _ in members)
            notes.append(f"Unsure: rig {rig} shows in {spaces}; can't tell which is newest, so all stay.")
            continue
        top, top_seats = winner
        for ws, seats in members:
            if ws is top:
                continue
            missing = sorted(seats - top_seats)
            if missing:
                notes.append(
                    f"Left open: {ws['label']} ({ws['workspace_id']}, an older view of rig {rig}): "
                    f"it shows {', '.join(missing)}, which the newest, {top['label']} "
                    f"({top['workspace_id']}), lacks."
                )
            else:
                stale[ws["workspace_id"]] = (
                    f"an older view of rig {rig}; the newest is {top['label']} ({top['workspace_id']})"
                )
    live = {base_name(ws["label"]) for ws, seats, _ in info if seats}
    for ws, seats, _ in info:
        label = ws["label"]
        if not seats and (is_old(ws) or DUP_SUFFIX.match(label) or base_name(label) in live):
            stale[ws["workspace_id"]] = "no agents"
    return stale, notes


def print_table(info, rigs, verdicts, sort_created):
    rows = []
    for ws, seats, _ in info:
        rig = rig_of(seats)
        created, state = (rigs or {}).get(rig, (None, None)) if rig else (None, None)
        rows.append((
            ws["workspace_id"], ws["label"],
            rig or ("-" if not seats else "?"),
            created, state or "-", verdicts.get(ws["workspace_id"], "keep"),
        ))
    if sort_created:
        epoch = datetime.datetime.min.replace(tzinfo=datetime.timezone.utc)
        rows.sort(key=lambda r: (r[3] is not None, r[3] or epoch), reverse=True)
    header = ("ID", "SPACE", "RIG", "CREATED", "RIG STATE", "PLAN")
    cells = [header] + [
        (i, label, rig, created.strftime("%Y-%m-%d %H:%M UTC") if created else "unknown", state, verdict)
        for i, label, rig, created, state, verdict in rows
    ]
    widths = [max(len(row[col]) for row in cells) for col in range(len(header))]
    for row in cells:
        print("  ".join(cell.ljust(w) for cell, w in zip(row, widths)).rstrip())
    if rigs is None:
        print("(rig ps --json --include-archived didn't answer, so every created time is unknown.)")
    print()


def main():
    parser = argparse.ArgumentParser(prog="rigtidy", description="Clean up duplicate herdr spaces.")
    parser.add_argument("--apply", action="store_true", help="close and rename instead of only showing")
    parser.add_argument("--sort", choices=["herdr", "created"], default="herdr",
                        help="list order: herdr's own (default) or newest rig first")
    args = parser.parse_args()
    APPLY = args.apply

    if APPLY and os.environ.get("OPENRIG_NODE_ID"):
        print("rigtidy: --apply is refused inside an OpenRig seat; run it from a plain terminal.", file=sys.stderr)
        print("A dry run (rigtidy without --apply) is fine here.", file=sys.stderr)
        sys.exit(1)

    spaces = herdr("workspace", "list")["workspaces"]
    info = []
    for ws in spaces:
        seats, shells = panes_of(ws["workspace_id"])
        info.append((ws, seats, shells))

    stale, notes = plan(info)
    to_close, flagged = [], []
    for ws, seats, shells in info:
        why = stale.get(ws["workspace_id"])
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

    verdicts = {ws["workspace_id"]: "close" for ws, _ in to_close}
    verdicts.update({ws["workspace_id"]: "left open (shell)" for ws, _, _ in flagged})
    verdicts.update({ws["workspace_id"]: f"rename to {new}" for ws, new in to_rename})
    print_table(info, rig_table(), verdicts, args.sort == "created")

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
    for line in notes:
        print(line)
    if not to_close and not to_rename and not flagged and not notes:
        print("Nothing to tidy.")
    elif not APPLY and (to_close or to_rename):
        print("\nDry run. Run with --apply to do this.")


if __name__ == "__main__":
    main()
