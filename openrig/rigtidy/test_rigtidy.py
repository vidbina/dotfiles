"""Tests for rigtidy.py (VID-841, VID-869), against fake herdr layouts.

A fake `herdr` on PATH serves `workspace list` and `pane list --workspace`
from a copy of a fixture, and applies `pane move`, `workspace close` and
`workspace rename` to that copy (logging each call), so a second run sees
the result of the first. RIGTIDY_FAIL makes one call fail. A fake `rig`
serves `rig ps --json --include-archived` from the fixture's "rig_ps" key, or
fails when there is none. Nothing here talks to the real herdr or rig.

fixtures/herdr-2026-12-26.json is the layout the owner's last rigtidy left:
six rigs in two spaces each ("x" and "x (2)"). Before VID-869 three of them
stayed: a hand-run Grok pane (title not seat@rig) hid dotfiles' rig, and one
plain shell each kept old admin and old flashy open. Now all six fold into one
space per rig, every shell and hand-run pane is moved rather than ended, and a
second run has nothing to do.

fixtures/herdr-2026-12-22.json is the layout VID-841 was written against.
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
FIXTURE_1222 = HERE / "fixtures" / "herdr-2026-12-22.json"
FIXTURE_1226 = HERE / "fixtures" / "herdr-2026-12-26.json"

FAKE_HERDR = r'''#!/usr/bin/env python3
import json, os, sys
path = os.environ["RIGTIDY_STATE"]
state = json.load(open(path))
args = sys.argv[1:]
spaces = state["workspace_list"]["result"]["workspaces"]
panes = state["pane_lists"]

def log():
    with open(os.environ["RIGTIDY_CALLS"], "a") as f:
        f.write(" ".join(args) + "\n")
    if os.environ.get("RIGTIDY_FAIL") and " ".join(args).startswith(os.environ["RIGTIDY_FAIL"]):
        sys.exit("fake herdr: refused " + " ".join(args))

def save():
    for ws in spaces:
        ws["pane_count"] = len(panes[ws["workspace_id"]]["result"]["panes"])
    json.dump(state, open(path, "w"))
    print(json.dumps({"result": {}}))

if args == ["workspace", "list"]:
    print(json.dumps(state["workspace_list"]))
elif args[:3] == ["pane", "list", "--workspace"]:
    print(json.dumps(panes[args[3]]))
elif args[:2] == ["workspace", "close"]:
    log()
    state["workspace_list"]["result"]["workspaces"] = [w for w in spaces if w["workspace_id"] != args[2]]
    spaces = state["workspace_list"]["result"]["workspaces"]
    del panes[args[2]]
    save()
elif args[:2] == ["workspace", "rename"]:
    log()
    for w in spaces:
        if w["workspace_id"] == args[2]:
            w["label"] = args[3]
    save()
elif args[:2] == ["pane", "move"]:
    log()
    pane_id, target = args[2], args[args.index("--workspace") + 1]
    for wid, pl in panes.items():
        for p in pl["result"]["panes"]:
            if p["pane_id"] == pane_id:
                pl["result"]["panes"].remove(p)
                panes[target]["result"]["panes"].append(p)
                save()
                sys.exit(0)
    sys.exit("fake herdr: no pane " + pane_id)
else:
    sys.exit("fake herdr: unexpected call: " + " ".join(args))
'''

FAKE_RIG = r'''#!/usr/bin/env python3
import json, os, sys
state = json.load(open(os.environ["RIGTIDY_STATE"]))
if sys.argv[1:] == ["ps", "--json", "--include-archived"] and "rig_ps" in state:
    print(json.dumps(state["rig_ps"]))
else:
    sys.exit("fake rig: no rig ps here")
'''

SIX = ("kb", "admin", "sales", "dotfiles", "flashy", "asabina-de")
ACTIONS = ("Would ", "Did ", "Refused ", "Left open", "Left alone", "Left as is", "Unsure")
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


def agent(ws_id, n, title, kind="claude"):
    return {"pane_id": f"{ws_id}:p{n}", "agent": kind, "terminal_title_stripped": title}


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


def seats_by_rig(state):
    """{rig: set of seats shown anywhere}, from a fixture state."""
    out = {}
    for pl in state["pane_lists"].values():
        for p in pl["result"]["panes"]:
            t = p.get("terminal_title_stripped", "")
            if p.get("agent") and "@" in t and " " not in t:
                out.setdefault(t.rsplit("@", 1)[1], set()).add(t)
    return out


def all_panes(state):
    return {p["pane_id"] for pl in state["pane_lists"].values() for p in pl["result"]["panes"]}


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
        self.state_file = self.tmp / "state.json"
        self.env = {
            "HOME": str(self.tmp),
            "PATH": f"{bin_dir}:{os.environ['PATH']}",
            "RIGTIDY_STATE": str(self.state_file),
            "RIGTIDY_CALLS": str(self.calls_file),
        }
        # Under `make coverage`, let the script's own process be measured too.
        self.env.update({k: v for k, v in os.environ.items() if k.startswith("COVERAGE_")})
        self.load(FIXTURE_1226)

    def tearDown(self):
        shutil.rmtree(self.tmp)

    def load(self, fixture):
        """Start from a fixture file (Path) or a fixture dict."""
        text = fixture.read_text() if isinstance(fixture, Path) else json.dumps(fixture)
        self.state_file.write_text(text)
        if self.calls_file.exists():
            self.calls_file.unlink()

    def state(self):
        return json.loads(self.state_file.read_text())

    def run_tidy(self, *args, seat=False, fail=None):
        env = dict(self.env)
        if seat:
            env["OPENRIG_NODE_ID"] = "seat-under-test"
        if fail:
            env["RIGTIDY_FAIL"] = fail
        return subprocess.run(
            [sys.executable, str(SCRIPT), *args], env=env,
            capture_output=True, text=True, timeout=30,
        )

    def calls(self):
        return self.calls_file.read_text().splitlines() if self.calls_file.exists() else []

    # Guards.

    def test_fixtures_are_scrubbed(self):
        for fixture in (FIXTURE_1222, FIXTURE_1226):
            text = fixture.read_text()
            for key in ('"cwd"', '"foreground_cwd"', "/Users/"):
                self.assertNotIn(key, text, fixture.name)

    def test_dry_run_changes_nothing(self):
        before = self.state_file.read_text()
        r = self.run_tidy()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.calls(), [])
        self.assertEqual(self.state_file.read_text(), before)

    def test_dry_run_is_allowed_in_a_seat(self):
        r = self.run_tidy(seat=True)
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.calls(), [])

    def test_apply_refuses_inside_a_seat(self):
        r = self.run_tidy("--apply", seat=True)
        self.assertNotEqual(r.returncode, 0)
        self.assertEqual(self.calls(), [])
        self.assertIn("seat", r.stderr.lower())

    # The 2026-12-26 layout (VID-869).

    def test_dry_run_resolves_all_six(self):
        r = self.run_tidy()
        self.assertEqual(r.returncode, 0, r.stderr)
        for base in SIX:
            self.assertIn(f"Would close: {base} (", r.stdout, base)
            self.assertRegex(r.stdout, rf'Would rename: {base} \(2\) \(w\w+\) to "{base}"')
        self.assertIn("0 left alone", r.stdout)

    def test_hand_run_agent_does_not_hide_the_rig(self):
        # dotfiles (2) holds a hand-run Grok pane; before VID-869 its rig was "?".
        r = self.run_tidy()
        self.assertIn(" dotfiles ", table_row(r.stdout, "w2G"))

    def test_extras_are_moved_not_ended(self):
        r = self.run_tidy()
        for pane, keeper in (("w1T:p6", "w2E"), ("w1Z:p8", "w2G"), ("w10:p5", "w2J")):
            self.assertRegex(r.stdout, rf"Would move: pane {pane} from .* to .*\({keeper}\), new tab")

    def test_apply_leaves_one_space_per_rig_and_loses_nothing(self):
        before = self.state()
        r = self.run_tidy("--apply")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        after = self.state()
        labels = [w["label"] for w in after["workspace_list"]["result"]["workspaces"]]
        for base in SIX:
            self.assertEqual(labels.count(base), 1, base)
            self.assertNotIn(f"{base} (2)", labels)
        # Every seat still has a view, and every non-seat pane still exists.
        self.assertEqual(seats_by_rig(after), seats_by_rig(before))
        extras = {p["pane_id"] for pl in before["pane_lists"].values() for p in pl["result"]["panes"]
                  if not (p.get("agent") and "@" in p.get("terminal_title_stripped", "")
                          and " " not in p.get("terminal_title_stripped", ""))}
        self.assertLessEqual(extras, all_panes(after))
        # Unrelated spaces untouched.
        for wid in ("w26", "w2B", "w2H"):
            self.assertFalse([c for c in self.calls() if wid in c], wid)

    def test_second_run_has_nothing_to_do(self):
        self.run_tidy("--apply")
        self.calls_file.unlink()
        again = self.run_tidy("--apply")
        self.assertEqual(again.returncode, 0, again.stdout + again.stderr)
        self.assertEqual(self.calls(), [])
        self.assertIn("Nothing to tidy.", again.stdout)

    def test_failed_move_keeps_the_space_open(self):
        r = self.run_tidy("--apply", fail="pane move w1T:p6")
        self.assertEqual(r.returncode, 2)
        self.assertIn("Refused move: pane w1T:p6", r.stdout)
        self.assertIn("herdr said:", r.stdout)
        self.assertIn("Left open: admin (w1T)", r.stdout)
        self.assertNotIn("workspace close w1T", self.calls())
        self.assertNotIn("workspace rename w2E admin", self.calls())
        self.assertIn("w1T:p6", all_panes(self.state()))
        # The other five still resolve.
        self.assertIn("workspace close w25", self.calls())

    def test_failed_close_is_reported(self):
        r = self.run_tidy("--apply", fail="workspace close w28")
        self.assertEqual(r.returncode, 2)
        self.assertIn("Refused close: sales (w28)", r.stdout)
        self.assertIn('"sales" is still taken by sales (w28)', r.stdout)

    # The 2026-12-22 layout (VID-841).

    def test_1222_layout_folds_every_pair(self):
        self.load(FIXTURE_1222)
        before = self.state()
        r = self.run_tidy("--apply")
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        after = self.state()
        labels = [w["label"] for w in after["workspace_list"]["result"]["workspaces"]]
        for base in ("kb", "sales", "admin", "dotfiles", "flashy"):
            self.assertEqual(labels.count(base), 1, base)
        self.assertEqual(seats_by_rig(after), seats_by_rig(before))
        self.assertFalse([c for c in self.calls() if "w2H" in c])

    # Rules, on small layouts.

    def test_spaces_group_by_seat_rig_not_label(self):
        self.load(fixture_of([
            ("w30", "alpha", [agent("w30", 1, "lead@crew")]),
            ("w31", "beta", [agent("w31", 1, "lead@crew"), agent("w31", 2, "builder@crew")]),
        ]))
        self.run_tidy("--apply")
        self.assertEqual(self.calls(), ["workspace close w30"])

    def test_hyphen_number_names_are_separate_rigs(self):
        # Owner's rule, 12-23: "team" and "team-9001" are separate rigs.
        for older, newer in (("w30", "w31"), ("w31", "w30")):
            with self.subTest(other_team=older):
                self.load(fixture_of([
                    (older, "other-team", [agent(older, 1, "lead@other-team")]),
                    (newer, "other-team-9001", [
                        agent(newer, 1, "lead@other-team-9001"),
                        agent(newer, 2, "builder@other-team-9001"),
                    ]),
                ]))
                dry = self.run_tidy()
                self.assertEqual(actions(dry.stdout), [])
                self.assertIn("Nothing to tidy.", dry.stdout)

    def test_newest_space_wins_on_equal_seats(self):
        # Crockford order: w1Z (63) is older than w21 (65).
        self.load(fixture_of([
            ("w21", "crew (2)", [agent("w21", 1, "lead@crew")]),
            ("w1Z", "crew", [agent("w1Z", 1, "lead@crew")]),
        ]))
        self.run_tidy("--apply")
        self.assertEqual(self.calls(), ["workspace close w1Z", "workspace rename w21 crew"])

    def test_space_with_most_seats_is_kept(self):
        self.load(fixture_of([
            ("w30", "crew", [agent("w30", 1, "lead@crew"), agent("w30", 2, "builder@crew")]),
            ("w31", "crew (2)", [agent("w31", 1, "lead@crew")]),
        ]))
        self.run_tidy("--apply")
        self.assertEqual(self.calls(), ["workspace close w31"])

    def test_a_seat_only_the_closing_space_shows_is_moved_first(self):
        self.load(fixture_of([
            ("w30", "crew", [agent("w30", 1, "lead@crew"), agent("w30", 2, "builder@crew")]),
            ("w31", "crew (2)", [agent("w31", 1, "lead@crew"), agent("w31", 2, "reviewer@crew")]),
        ]))
        self.run_tidy("--apply")
        self.assertEqual(self.calls(), [
            "pane move w30:p2 --workspace w31 --new-tab --no-focus",
            "workspace close w30",
            "workspace rename w31 crew",
        ])
        self.assertEqual(seats_by_rig(self.state()), {"crew": {"lead@crew", "builder@crew", "reviewer@crew"}})

    def test_hand_run_agent_is_an_extra(self):
        self.load(fixture_of([
            ("w30", "crew", [agent("w30", 1, "lead@crew"), agent("w30", 2, "Fixing a bug - grok", "grok")]),
            ("w31", "crew (2)", [agent("w31", 1, "lead@crew"), agent("w31", 2, "builder@crew")]),
        ]))
        self.run_tidy("--apply")
        self.assertEqual(self.calls(), [
            "pane move w30:p2 --workspace w31 --new-tab --no-focus",
            "workspace close w30",
            "workspace rename w31 crew",
        ])

    def test_unreadable_ids_fall_back_to_superset(self):
        self.load(fixture_of([
            ("a", "crew", [agent("a", 1, "lead@crew")]),
            ("b", "crew (2)", [agent("b", 1, "lead@crew"), agent("b", 2, "builder@crew")]),
        ]))
        self.assertIn("Would close: crew (a)", self.run_tidy().stdout)
        self.load(fixture_of([
            ("a", "crew", [agent("a", 1, "lead@crew")]),
            ("b", "crew (2)", [agent("b", 1, "lead@crew")]),
        ]))
        dry = self.run_tidy()
        self.assertEqual(actions(dry.stdout), [
            "Unsure: rig crew shows in crew (a), crew (2) (b); can't tell which to keep, so all stay.",
        ])
        self.run_tidy("--apply")
        self.assertEqual(self.calls(), [])

    def test_space_with_several_rigs_is_left_alone(self):
        self.load(fixture_of([
            ("w30", "mixed", [agent("w30", 1, "lead@crew"), agent("w30", 2, "lead@other")]),
            ("w31", "crew", [agent("w31", 1, "lead@crew")]),
        ]))
        dry = self.run_tidy()
        self.assertIn("Left alone: mixed (w30) shows seats of several rigs (crew, other)", dry.stdout)
        self.run_tidy("--apply")
        self.assertEqual(self.calls(), [])

    def test_spaces_holding_only_shells_stay_open(self):
        # No rig space to move their shells into: both stay open, reported.
        self.load(fixture_of([
            ("k1", "kb", [agent("k1", 1, "kb-lead@kb")]),
            ("k2", "old kb", [shell("k2", 1)]),
            ("k3", "kb (3)", [shell("k3", 1), shell("k3", 2)]),
        ]))
        dry = self.run_tidy()
        for label, ws_id in (("old kb", "k2"), ("kb (3)", "k3")):
            lines = [l for l in actions(dry.stdout) if f"({ws_id})" in l]
            self.assertEqual(len(lines), 1, lines)
            self.assertTrue(lines[0].startswith(f"Left open: {label} ({ws_id})"), lines[0])
            self.assertIn("shell", lines[0])
        self.run_tidy("--apply")
        self.assertEqual(self.calls(), [])

    def test_empty_stale_space_closes(self):
        self.load(fixture_of([
            ("w30", "old crew", [shell("w30", 1)]),
            ("w31", "old gone", []),
            ("w32", "notes", [shell("w32", 1)]),
        ]))
        dry = self.run_tidy()
        self.assertIn("Left open: old crew (w30)", dry.stdout)
        self.assertIn("Would close: old gone (w31), 0 panes", dry.stdout)
        self.assertFalse([l for l in actions(dry.stdout) if "notes" in l])

    def test_created_and_state_columns(self):
        crew, retired = utc(2026, 12, 20, 10, 0), utc(2026, 12, 1, 9, 30)
        self.load(fixture_of(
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
        ))
        r = self.run_tidy()
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("2026-12-20 10:00 UTC", table_row(r.stdout, "w32"))
        self.assertIn("live", table_row(r.stdout, "w32"))
        self.assertIn("archived", table_row(r.stdout, "w30"))
        self.assertIn("unknown", table_row(r.stdout, "w31"))
        self.assertIn("unknown", table_row(r.stdout, "w33"))

        def order(stdout):
            ids = ("w30", "w31", "w32", "w33")
            return [l.split()[0] for l in stdout.splitlines() if l.split()[:1] and l.split()[0] in ids]
        self.assertEqual(order(r.stdout), ["w30", "w31", "w32", "w33"])
        self.assertEqual(order(self.run_tidy("--sort", "created").stdout), ["w32", "w30", "w31", "w33"])

    def test_without_rig_ps_created_is_unknown(self):
        r = self.run_tidy()
        self.assertIn("unknown", table_row(r.stdout, "w2D"))
        self.assertIn("didn't answer", r.stdout)


if __name__ == "__main__":
    unittest.main()
