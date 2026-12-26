#!/usr/bin/env python3
"""rigtidy: keep one herdr space per rig, holding every seat.

After a rigwake, a restore or a seat relaunch, herdr can show one rig in two
spaces ("x" and "x (2)"). rigtidy folds them back into one. It is a dry run
by default; pass --apply to act.

  1. A seat is a pane running an agent whose title is a seat address
     (seat@rig, e.g. dev-lead@dotfiles). Every other pane is an *extra*: a
     plain shell, or an agent started by hand (a Grok or Claude session with
     its own title). Extras never decide which rig a space belongs to.
  2. Spaces group by the rig of their seats, never by label: "team" and
     "team-9001" hold different rigs. A space whose seats name more than one
     rig joins no group and is reported.
  3. Within a rig, the space showing the most of its seats is kept; on a tie
     the newest (highest workspace id). Every other space of that rig is
     folded into the kept one:
       - a seat the kept space lacks is moved there, so no seat loses its
         only view;
       - every extra is moved there too, in its own tab, so no shell or
         hand-run session is ever ended;
       - then the emptied space is closed. Its remaining panes are only
         duplicate views of seats the kept space already shows (tmux attach
         clients), and closing them leaves the seats running.
     If a move fails, that space is left open and the reason printed.
  4. A space with no seats is judged by its label ("old x", "x (n)", or the
     name of a live space). Empty, it closes; holding a shell, it stays open
     and is reported, since there is no rig space to move the shell into.
  5. "x (n)" is renamed to "x" once no other space holds "x".

Every run lists each space with its rig, when that rig was created (from
`rig ps --json --include-archived`) and the plan, then one line per action
or refusal with its reason. Running it again on a tidy layout prints
"Nothing to tidy."

Usage:
  rigtidy                  # show what it would do
  rigtidy --sort created   # same, listing the newest rigs first
  rigtidy --apply          # do it

Inside an OpenRig seat (OPENRIG_NODE_ID set) only the dry run is allowed:
closing spaces changes the views other seats and the owner rely on.
"""
import argparse
import datetime
import json
import os
import re
import subprocess
import sys

DUP_SUFFIX = re.compile(r"^(?P<base>.+?) \(\d+\)$")
SEAT = re.compile(r"^[A-Za-z0-9._-]+@[A-Za-z0-9._-]+$")
CROCKFORD = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"
WS_ID = re.compile(r"^w([0-9A-HJKMNP-TV-Z]+)$")


class HerdrError(Exception):
    pass


def herdr(*args):
    proc = subprocess.run(["herdr", *args], capture_output=True, text=True)
    if proc.returncode != 0:
        msg = (proc.stderr or proc.stdout).strip().splitlines()
        raise HerdrError(msg[-1] if msg else f"exit {proc.returncode}")
    return json.loads(proc.stdout)["result"]


def crockford(text):
    """A Crockford base-32 string as a number; ValueError if it isn't one."""
    n = 0
    for c in text:
        n = n * 32 + CROCKFORD.index(c)
    return n


def id_order(ws_id):
    """A herdr workspace id as a number, or None if it has another shape.

    herdr documents ids as opaque. Observed since 2026-12-23: "w" plus a
    Crockford base-32 counter that only goes up (w1Z is followed by w21),
    and every "x (2)" has a higher id than its original.
    """
    m = WS_ID.match(ws_id)
    return crockford(m.group(1)) if m else None


def ulid_time(rig_id):
    """The creation time in a ULID (first 10 characters), or None."""
    if len(rig_id) < 10:
        return None
    try:
        ms = crockford(rig_id[:10].upper())
    except ValueError:
        return None
    return datetime.datetime.fromtimestamp(ms / 1000, tz=datetime.timezone.utc)


def rig_table():
    """{rig name: (created, "live" | "archived")}, or None without rig ps."""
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


def seat_of(pane):
    """The seat address a pane shows, or None for an extra."""
    title = (pane.get("terminal_title_stripped") or "").strip()
    return title if pane.get("agent") and SEAT.match(title) else None


class Space:
    def __init__(self, ws, panes):
        self.ws = ws
        self.id = ws["workspace_id"]
        self.label = ws["label"]
        self.seat_panes = {}   # seat -> pane id (first pane showing it)
        self.extras = []       # pane ids of shells and hand-run agents
        for p in panes:
            seat = seat_of(p)
            if seat:
                self.seat_panes.setdefault(seat, p["pane_id"])
            else:
                self.extras.append(p["pane_id"])
        self.pane_count = len(panes)

    @property
    def seats(self):
        return set(self.seat_panes)

    def rigs(self):
        return {s.rsplit("@", 1)[1] for s in self.seats}

    def name(self):
        return f"{self.label} ({self.id})"


def pick_keeper(members):
    """The space to keep among one rig's spaces, or None if unclear.

    Most seats wins; on a tie, the highest workspace id. If an id can't be
    read, only a space whose seats are a strict superset of every other's
    can win.
    """
    if all(id_order(s.id) is not None for s in members):
        return max(members, key=lambda s: (len(s.seats), id_order(s.id)))
    for cand in members:
        if all(s.seats < cand.seats for s in members if s is not cand):
            return cand
    return None


def plan(spaces):
    """Work out the tidy. Returns a dict of lists, in the order they run."""
    out = {"moves": [], "closes": [], "renames": [], "refused": [], "notes": []}
    groups = {}
    for s in spaces:
        rigs = s.rigs()
        if len(rigs) == 1:
            groups.setdefault(rigs.pop(), []).append(s)
        elif len(rigs) > 1:
            out["notes"].append(
                f"Left alone: {s.name()} shows seats of several rigs ({', '.join(sorted(rigs))}), "
                "so it belongs to none."
            )
    keepers = {}
    for rig, members in groups.items():
        if len(members) < 2:
            keepers[rig] = members[0]
            continue
        keeper = pick_keeper(members)
        if keeper is None:
            names = ", ".join(s.name() for s in members)
            out["notes"].append(f"Unsure: rig {rig} shows in {names}; can't tell which to keep, so all stay.")
            continue
        keepers[rig] = keeper
        shown = set(keeper.seats)
        for s in members:
            if s is keeper:
                continue
            moves = []
            for seat in sorted(s.seats - shown):
                moves.append((s.seat_panes[seat], f"seat {seat}, which {keeper.name()} lacks"))
                shown.add(seat)
            for pane in s.extras:
                moves.append((pane, "not a seat view: a shell or a hand-run session"))
            for pane, why in moves:
                out["moves"].append((s, pane, keeper, why))
            dup = len(s.seats) - sum(1 for _, why in moves if why.startswith("seat "))
            out["closes"].append((s, f"another view of rig {rig}; {dup} duplicate seat view(s) close, "
                                     f"the seats keep running; kept: {keeper.name()}"))
    live = {base_name(s.label) for s in spaces if s.seats}
    for s in spaces:
        if s.seats:
            continue
        stale = s.label.startswith("old ") or DUP_SUFFIX.match(s.label) or base_name(s.label) in live
        if not stale:
            continue
        if s.pane_count == 0:
            out["closes"].append((s, "no panes, and its name marks it stale"))
        else:
            n = s.pane_count
            out["refused"].append(
                f"Left open: {s.name()}: its name marks it stale, but it holds {n} "
                f"{'pane' if n == 1 else 'panes'} with no seat (a shell, most likely) and no rig space "
                "to move them to. Close it yourself if nothing in it is needed."
            )
    closing = {s.id for s, _ in out["closes"]}
    taken = {s.label for s in spaces if s.id not in closing}
    for s in spaces:
        if s.id in closing:
            continue
        m = DUP_SUFFIX.match(s.label)
        if m and m.group("base") not in taken:
            out["renames"].append((s, m.group("base")))
            taken.discard(s.label)
            taken.add(m.group("base"))
    out["keepers"] = keepers
    return out


def print_table(spaces, rigs, verdicts, sort_created):
    rows = []
    for s in spaces:
        r = s.rigs()
        rig = r.pop() if len(r) == 1 else ("-" if not r else "several")
        created, state = (rigs or {}).get(rig, (None, None))
        rows.append((s.id, s.label, rig, created, state or "-", verdicts.get(s.id, "keep")))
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
    parser = argparse.ArgumentParser(prog="rigtidy", description="Keep one herdr space per rig.")
    parser.add_argument("--apply", action="store_true", help="move, close and rename instead of only showing")
    parser.add_argument("--sort", choices=["herdr", "created"], default="herdr",
                        help="list order: herdr's own (default) or newest rig first")
    args = parser.parse_args()
    apply = args.apply

    if apply and os.environ.get("OPENRIG_NODE_ID"):
        print("rigtidy: --apply is refused inside an OpenRig seat (OPENRIG_NODE_ID is set); "
              "run it from your own terminal.", file=sys.stderr)
        print("A dry run (rigtidy without --apply) is fine here.", file=sys.stderr)
        sys.exit(1)

    try:
        workspaces = herdr("workspace", "list")["workspaces"]
        spaces = [Space(ws, herdr("pane", "list", "--workspace", ws["workspace_id"])["panes"])
                  for ws in workspaces]
    except (HerdrError, OSError, ValueError, KeyError) as e:
        print(f"rigtidy: couldn't read herdr's spaces: {e}", file=sys.stderr)
        sys.exit(1)

    p = plan(spaces)
    verdicts = {s.id: "close" for s, _ in p["closes"]}
    verdicts.update({s.id: f'rename to "{new}"' for s, new in p["renames"]})
    for s, _, keeper, _ in p["moves"]:
        verdicts.setdefault(keeper.id, "keep (receives panes)")
    print_table(spaces, rig_table(), verdicts, args.sort == "created")

    failed = set()   # spaces whose panes couldn't all be moved: never closed
    did = refused = 0

    def act(line, *call):
        nonlocal did
        if not apply:
            print(f"Would {line}")
            return True
        try:
            herdr(*call)
        except (HerdrError, OSError, ValueError) as e:
            print(f"Refused {line}: herdr said: {e}")
            return False
        print(f"Did {line}")
        did += 1
        return True

    for s, pane, keeper, why in p["moves"]:
        if s.id in failed:
            continue
        ok = act(f"move: pane {pane} from {s.name()} to {keeper.name()}, new tab ({why})",
                 "pane", "move", pane, "--workspace", keeper.id, "--new-tab", "--no-focus")
        if not ok:
            failed.add(s.id)
    closed = set()
    for s, why in p["closes"]:
        if s.id in failed:
            print(f"Left open: {s.name()}: a pane in it couldn't be moved, so closing it could end that pane.")
            refused += 1
            continue
        if act(f"close: {s.name()}, {s.pane_count} panes ({why})", "workspace", "close", s.id):
            closed.add(s.id)
        else:
            refused += 1
    for s, new in p["renames"]:
        # A rename whose name another space still holds would collide.
        clash = [o for o, _ in p["closes"] if o.label == new and o.id not in closed and apply]
        if clash:
            print(f'Left as is: {s.name()}: "{new}" is still taken by {clash[0].name()}, which stayed open.')
            refused += 1
            continue
        act(f'rename: {s.name()} to "{new}"', "workspace", "rename", s.id, new)
    for line in p["refused"] + p["notes"]:
        print(line)
    refused += len(p["refused"]) + len(p["notes"])

    acts = len(p["moves"]) + len(p["closes"]) + len(p["renames"])
    if not acts and not refused:
        print("Nothing to tidy.")
    elif not apply:
        print(f"\nDry run: {len(p['moves'])} moves, {len(p['closes'])} closes, "
              f"{len(p['renames'])} renames, {refused} left alone. Run with --apply to do this.")
    else:
        print(f"\nDone: {did} actions, {refused} left alone.")
        if refused:
            sys.exit(2)


if __name__ == "__main__":
    main()
