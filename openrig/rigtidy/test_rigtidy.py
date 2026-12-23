"""Tests for rigtidy.py (VID-841), against herdr's state of 2026-12-22.

A fake `herdr` on PATH serves `workspace list` and `pane list --workspace`
from fixtures/herdr-2026-12-22.json and logs `workspace close` / `workspace
rename` calls instead of acting. A fake `rig` serves `rig ps --json
--include-archived` from the fixture's "rig_ps" key, or fails when there is
none. Nothing here talks to the real herdr or rig.

On 12-22 five spaces had a newer "X (2)" twin that shows every agent the
original shows, and more. The script as first moved in printed "Nothing to
tidy." These tests pin down what it does since the fix:
- kb and sales: close the original, rename "X (2)" to "X".
- admin, dotfiles, flashy: the original also holds a plain shell (no agent).
  Closing the space would end that shell, which may be the owner's, so the
  original is flagged, not closed, and "X (2)" keeps its name.
- other-team is never acted on.
- --apply refuses inside an OpenRig seat (OPENRIG_NODE_ID set); the dry run
  is allowed there.

Since the owner's design of 12-23, spaces group by the rig in their seat
titles (seat@rig), the newest space of a rig wins, labels only judge spaces
with no agents, and every run lists each space's rig, its creation time and
whether it is live or archived.
"""

import datetime
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).parent
SCRIPT = HERE / "rigtidy.py"
FIXTURE = HERE / "fixtures" / "herdr-2026-12-22.json"

FAKE_HERDR = r'''#!/usr/bin/env python3
import json, os, sys
state = json.load(open(os.environ["RIGTIDY_FIXTURE"]))
args = sys.argv[1:]
if args == ["workspace", "list"]:
    print(json.dumps(state["workspace_list"]))
elif args[:3] == ["pane", "list", "--workspace"]:
    print(json.dumps(state["pane_lists"][args[3]]))
elif args[:2] in (["workspace", "close"], ["workspace", "rename"]):
    with open(os.environ["RIGTIDY_CALLS"], "a") as f:
        f.write(" ".join(args) + "\n")
    print(json.dumps({"result": {}}))
else:
    sys.exit("fake herdr: unexpected call: " + " ".join(args))
'''

FAKE_RIG = r'''#!/usr/bin/env python3
import json, os, sys
state = json.load(open(os.environ["RIGTIDY_FIXTURE"]))
if sys.argv[1:] == ["ps", "--json", "--include-archived"] and "rig_ps" in state:
    print(json.dumps(state["rig_ps"]))
else:
    sys.exit("fake rig: no rig ps here")
'''

PAIRS_CLEAN = {"kb": ("w25", "w2D"), "sales": ("w28", "w2F")}
PAIRS_WITH_SHELL = {"admin": ("w1T", "w2E"), "dotfiles": ("w1Z", "w2G"), "flashy": ("w10", "w2J")}
OTHER_TEAM = "w2H"
ACTIONS = ("Would close", "Would rename", "Closing", "Renaming", "Left open", "Unsure")

CROCKFORD = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"


def ulid_at(when):
    """A ULID whose time part is `when` (the random part is all zeros)."""
    ms = int(when.timestamp() * 1000)
    time_part = ""
    for _ in range(10):
        time_part = CROCKFORD[ms % 32] + time_part
        ms //= 32
    return time_part + "0" * 16


def utc(*args):
    return datetime.datetime(*args, tzinfo=datetime.timezone.utc)


def agent(ws_id, n, title):
    return {"pane_id": f"{ws_id}:p{n}", "agent": "claude", "terminal_title_stripped": title}


def shell(ws_id, n):
    return {"pane_id": f"{ws_id}:p{n}"}


def fixture_of(spaces, rig_ps=None):
    """spaces: [(workspace_id, label, panes)]."""
    state = {
        "workspace_list": {"result": {"workspaces": [
            {"workspace_id": i, "label": label, "pane_count": len(p)} for i, label, p in spaces
        ]}},
        "pane_lists": {i: {"result": {"panes": p}} for i, _, p in spaces},
    }
    if rig_ps is not None:
        state["rig_ps"] = rig_ps
    return state


def actions(stdout):
    return [l for l in stdout.splitlines() if l.startswith(ACTIONS)]


def table_row(stdout, ws_id):
    rows = [l for l in stdout.splitlines() if l.split()[:1] == [ws_id]]
    return rows[0] if rows else None


class RigtidyTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        bin_dir = self.tmp / "bin"
        bin_dir.mkdir()
        for name, body in (("herdr", FAKE_HERDR), ("rig", FAKE_RIG)):
            tool = bin_dir / name
            tool.write_text(body)
            tool.chmod(0o755)
        self.calls_file = self.tmp / "calls"
        self.env = {
            "HOME": str(self.tmp),
            "PATH": f"{bin_dir}:{os.environ['PATH']}",
            "RIGTIDY_FIXTURE": str(FIXTURE),
            "RIGTIDY_CALLS": str(self.calls_file),
        }

    def tearDown(self):
        shutil.rmtree(self.tmp)

    def run_tidy(self, *args, seat=False, fixture=None):
        env = dict(self.env)
        if fixture is not None:
            path = self.tmp / "fixture.json"
            path.write_text(json.dumps(fixture))
            env["RIGTIDY_FIXTURE"] = str(path)
        if seat:
            env["OPENRIG_NODE_ID"] = "seat-under-test"
        return subprocess.run(
            [sys.executable, str(SCRIPT), *args], env=env,
            capture_output=True, text=True, timeout=30,
        )

    def calls(self):
        return self.calls_file.read_text().splitlines() if self.calls_file.exists() else []

    # Guards: these held before the fix too.

    def test_fixture_is_scrubbed(self):
        text = FIXTURE.read_text()
        for key in ('"cwd"', '"foreground_cwd"', "/Users/"):
            self.assertNotIn(key, text)

    def test_other_team_is_never_touched(self):
        dry = self.run_tidy()
        self.assertEqual(dry.returncode, 0, dry.stderr)
        self.assertFalse([l for l in actions(dry.stdout) if OTHER_TEAM in l or "other-team" in l])
        self.assertTrue(table_row(dry.stdout, OTHER_TEAM).endswith("keep"))
        applied = self.run_tidy("--apply")
        self.assertEqual(applied.returncode, 0, applied.stderr)
        self.assertFalse([c for c in self.calls() if OTHER_TEAM in c])

    def test_dry_run_is_allowed_in_a_seat(self):
        r = self.run_tidy(seat=True)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.calls(), [])

    # The fix (VID-841): these failed on the script as moved in.

    def test_dry_run_closes_clean_originals_and_renames_twins(self):
        r = self.run_tidy()
        self.assertEqual(r.returncode, 0, r.stderr)
        for base, (orig, twin) in PAIRS_CLEAN.items():
            self.assertIn(f"Would close: {base} ({orig}", r.stdout)
            self.assertIn(f"Would rename: {base} (2) -> {base} ({twin})", r.stdout)

    def test_dry_run_flags_originals_with_a_plain_shell(self):
        r = self.run_tidy()
        self.assertEqual(r.returncode, 0, r.stderr)
        for base, (orig, twin) in PAIRS_WITH_SHELL.items():
            flagged = [l for l in actions(r.stdout) if f"({orig}" in l]
            self.assertTrue(flagged, f"{base} ({orig}) is not mentioned")
            self.assertFalse([l for l in flagged if l.startswith("Would close")])
            self.assertTrue([l for l in flagged if "shell" in l.lower()])
            self.assertNotIn(f"-> {base} ({twin})", r.stdout)

    def test_apply_closes_and_renames_only_the_clean_pairs(self):
        r = self.run_tidy("--apply")
        self.assertEqual(r.returncode, 0, r.stderr)
        expected = set()
        for base, (orig, twin) in PAIRS_CLEAN.items():
            expected.add(f"workspace close {orig}")
            expected.add(f"workspace rename {twin} {base}")
        self.assertEqual(set(self.calls()), expected)

    def test_spaces_holding_only_shells_stay_open(self):
        # Leftovers with no agent at all, named like the live kb: closing
        # either would end its shell, so both stay open and "kb (3)" keeps
        # its name, since kb is taken. Chosen by operator-agent 12-23 07:09Z.
        fixture = fixture_of([
            ("k1", "kb", [agent("k1", 1, "kb-lead@kb")]),
            ("k2", "old kb", [shell("k2", 1)]),
            ("k3", "kb (3)", [shell("k3", 1), shell("k3", 2)]),
        ])
        dry = self.run_tidy(fixture=fixture)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        for label, ws_id in (("old kb", "k2"), ("kb (3)", "k3")):
            lines = [l for l in actions(dry.stdout) if f"({ws_id}" in l]
            self.assertTrue(lines, f"{label} ({ws_id}) is not mentioned")
            for l in lines:
                self.assertTrue(l.startswith(f"Left open: {label} ({ws_id}"), l)
                self.assertIn("shell", l)
        self.assertNotIn("Would close", dry.stdout)
        self.assertNotIn("Would rename", dry.stdout)
        applied = self.run_tidy("--apply", fixture=fixture)
        self.assertEqual(applied.returncode, 0, applied.stderr)
        self.assertEqual(self.calls(), [])

    def test_hyphen_number_names_are_separate_rigs(self):
        # Owner's rule, 12-23 08:36Z: "team" and "team-0834" are separate
        # rigs. The newer space shows more agents, under the same seat names,
        # but its seats belong to other-team-0834: nothing is closed, flagged
        # or renamed, whichever id is higher.
        for older, newer in (("w30", "w31"), ("w31", "w30")):
            with self.subTest(other_team=older, other_team_0834=newer):
                fixture = fixture_of([
                    (older, "other-team", [agent(older, 1, "lead@other-team")]),
                    (newer, "other-team-0834", [
                        agent(newer, 1, "lead@other-team-0834"),
                        agent(newer, 2, "builder@other-team-0834"),
                    ]),
                ])
                dry = self.run_tidy(fixture=fixture)
                self.assertEqual(dry.returncode, 0, dry.stderr)
                self.assertEqual(actions(dry.stdout), [])
                self.assertIn("Nothing to tidy.", dry.stdout)
                applied = self.run_tidy("--apply", fixture=fixture)
                self.assertEqual(applied.returncode, 0, applied.stderr)
                self.assertEqual(self.calls(), [])

    def test_apply_refuses_inside_a_seat(self):
        r = self.run_tidy("--apply", seat=True)
        self.assertNotEqual(r.returncode, 0)
        self.assertEqual(self.calls(), [])
        self.assertIn("seat", r.stderr.lower())

    # Identity grouping, the owner's design of 12-23.

    def test_spaces_group_by_seat_rig_not_label(self):
        # Two spaces with unrelated names both show rig crew: the older one
        # is a stale view, whatever it's called. No "(n)", so no rename.
        fixture = fixture_of([
            ("w30", "alpha", [agent("w30", 1, "lead@crew")]),
            ("w31", "beta", [agent("w31", 1, "lead@crew"), agent("w31", 2, "builder@crew")]),
        ])
        dry = self.run_tidy(fixture=fixture)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        self.assertEqual(actions(dry.stdout), [
            "Would close: alpha (w30, 1 panes, an older view of rig crew; the newest is beta (w31))",
        ])
        applied = self.run_tidy("--apply", fixture=fixture)
        self.assertEqual(self.calls(), ["workspace close w30"])

    def test_newest_space_wins_on_equal_seats(self):
        # Same agents in both; the higher id is newer. Crockford order:
        # w1Z (63) is older than w21 (65), though "Z" sorts after "2".
        fixture = fixture_of([
            ("w21", "crew (2)", [agent("w21", 1, "lead@crew")]),
            ("w1Z", "crew", [agent("w1Z", 1, "lead@crew")]),
        ])
        dry = self.run_tidy(fixture=fixture)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        self.assertIn("Would close: crew (w1Z", dry.stdout)
        self.assertIn("Would rename: crew (2) -> crew (w21)", dry.stdout)
        applied = self.run_tidy("--apply", fixture=fixture)
        self.assertEqual(self.calls(), ["workspace close w1Z", "workspace rename w21 crew"])

    def test_older_space_showing_more_stays_open(self):
        # The older space shows an agent the newest lacks: it is not closed.
        fixture = fixture_of([
            ("w30", "crew", [agent("w30", 1, "lead@crew"), agent("w30", 2, "builder@crew")]),
            ("w31", "crew (2)", [agent("w31", 1, "lead@crew")]),
        ])
        dry = self.run_tidy(fixture=fixture)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        self.assertEqual(actions(dry.stdout), [
            "Left open: crew (w30, an older view of rig crew): it shows builder@crew, "
            "which the newest, crew (2) (w31), lacks.",
        ])
        applied = self.run_tidy("--apply", fixture=fixture)
        self.assertEqual(self.calls(), [])

    def test_unreadable_ids_fall_back_to_superset(self):
        fixture = fixture_of([
            ("a", "crew", [agent("a", 1, "lead@crew")]),
            ("b", "crew (2)", [agent("b", 1, "lead@crew"), agent("b", 2, "builder@crew")]),
        ])
        dry = self.run_tidy(fixture=fixture)
        self.assertIn("Would close: crew (a", dry.stdout)
        equal = fixture_of([
            ("a", "crew", [agent("a", 1, "lead@crew")]),
            ("b", "crew (2)", [agent("b", 1, "lead@crew")]),
        ])
        dry = self.run_tidy(fixture=equal)
        self.assertEqual(actions(dry.stdout), [
            "Unsure: rig crew shows in crew (a), crew (2) (b); can't tell which is newest, so all stay.",
        ])
        self.run_tidy("--apply", fixture=equal)
        self.assertEqual(self.calls(), [])

    def test_seatless_old_space_is_stale(self):
        # Owner: "old x" with no agents is stale, even with no live x. Its
        # shell keeps it open; a seatless space with no panes closes.
        fixture = fixture_of([
            ("w30", "old crew", [shell("w30", 1)]),
            ("w31", "old gone", []),
            ("w32", "notes", [shell("w32", 1)]),
        ])
        dry = self.run_tidy(fixture=fixture)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        self.assertIn("Left open: old crew (w30, no agents)", dry.stdout)
        self.assertIn("Would close: old gone (w31, 0 panes, no agents)", dry.stdout)
        self.assertFalse([l for l in actions(dry.stdout) if "notes" in l])

    def test_created_and_state_columns(self):
        crew, retired = utc(2026, 12, 20, 10, 0), utc(2026, 12, 1, 9, 30)
        fixture = fixture_of(
            [
                ("w30", "retired", [agent("w30", 1, "lead@retired")]),
                ("w31", "ghost", [agent("w31", 1, "lead@ghost")]),
                ("w32", "crew", [agent("w32", 1, "lead@crew")]),
                ("w33", "scratch", [shell("w33", 1)]),
            ],
            rig_ps=[
                {"rigId": ulid_at(utc(2026, 11, 1)), "rigName": "crew", "isArchived": True},
                {"rigId": ulid_at(crew), "rigName": "crew", "isArchived": False},
                {"rigId": ulid_at(retired), "rigName": "retired", "isArchived": True},
            ],
        )
        r = self.run_tidy(fixture=fixture)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("2026-12-20 10:00 UTC", table_row(r.stdout, "w32"))
        self.assertIn("live", table_row(r.stdout, "w32"))
        self.assertIn("2026-12-01 09:30 UTC", table_row(r.stdout, "w30"))
        self.assertIn("archived", table_row(r.stdout, "w30"))
        self.assertIn("unknown", table_row(r.stdout, "w31"))
        self.assertIn("unknown", table_row(r.stdout, "w33"))
        # Listing order: herdr's by default, newest rig first with --sort created.
        def order(stdout):
            ids = ("w30", "w31", "w32", "w33")
            return [l.split()[0] for l in stdout.splitlines() if l.split()[:1] and l.split()[0] in ids]
        self.assertEqual(order(r.stdout), ["w30", "w31", "w32", "w33"])
        by_created = self.run_tidy("--sort", "created", fixture=fixture)
        self.assertEqual(by_created.returncode, 0, by_created.stderr)
        self.assertEqual(order(by_created.stdout), ["w32", "w30", "w31", "w33"])

    def test_without_rig_ps_created_is_unknown(self):
        r = self.run_tidy()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("unknown", table_row(r.stdout, "w2D"))
        self.assertIn("didn't answer", r.stdout)


if __name__ == "__main__":
    unittest.main()
