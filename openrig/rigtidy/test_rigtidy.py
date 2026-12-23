"""Tests for rigtidy.py (VID-841), against herdr's state of 2026-12-22.

A fake `herdr` on PATH serves `workspace list` and `pane list --workspace`
from fixtures/herdr-2026-12-22.json and logs `workspace close` / `workspace
rename` calls instead of acting. Nothing here talks to the real herdr.

On 12-22 five spaces had a newer "X (2)" twin that shows every agent the
original shows, and more. The script as first moved in printed "Nothing to
tidy." These tests pin down what it does since the fix:
- kb and sales: close the original, rename "X (2)" to "X".
- admin, dotfiles, flashy: the original also holds a plain shell (no agent).
  Closing the space would end that shell, which may be the owner's, so the
  original is flagged, not closed, and "X (2)" keeps its name.
- other-team is never touched.
- --apply refuses inside an OpenRig seat (OPENRIG_NODE_ID set); the dry run
  is allowed there.
"""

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

PAIRS_CLEAN = {"kb": ("w25", "w2D"), "sales": ("w28", "w2F")}
PAIRS_WITH_SHELL = {"admin": ("w1T", "w2E"), "dotfiles": ("w1Z", "w2G"), "flashy": ("w10", "w2J")}
OTHER_TEAM = "w2H"


class RigtidyTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        bin_dir = self.tmp / "bin"
        bin_dir.mkdir()
        herdr = bin_dir / "herdr"
        herdr.write_text(FAKE_HERDR)
        herdr.chmod(0o755)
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
        self.assertNotIn(OTHER_TEAM, dry.stdout)
        self.assertNotIn("other-team", dry.stdout)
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
            flagged = [l for l in r.stdout.splitlines() if f"({orig}" in l]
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
        def space(ws_id, label, panes):
            return ws_id, {"workspace_id": ws_id, "label": label, "pane_count": len(panes)}, panes
        spaces = [
            space("k1", "kb", [{"pane_id": "k1:p1", "agent": "claude", "terminal_title_stripped": "kb-lead@kb"}]),
            space("k2", "old kb", [{"pane_id": "k2:p1"}]),
            space("k3", "kb (3)", [{"pane_id": "k3:p1"}, {"pane_id": "k3:p2"}]),
        ]
        fixture = {
            "workspace_list": {"result": {"workspaces": [ws for _, ws, _ in spaces]}},
            "pane_lists": {i: {"result": {"panes": p}} for i, _, p in spaces},
        }
        dry = self.run_tidy(fixture=fixture)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        for label, ws_id in (("old kb", "k2"), ("kb (3)", "k3")):
            lines = [l for l in dry.stdout.splitlines() if f"({ws_id}" in l]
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
        # Owner's rule, 12-23 08:36Z: only "x" vs "x (n)" are duplicates.
        # "other-team-0834" shows every agent "other-team" shows and more,
        # but it is a separate rig: nothing is closed, flagged or renamed.
        agent = lambda ws_id, n, title: {"pane_id": f"{ws_id}:p{n}", "agent": "claude", "terminal_title_stripped": title}
        spaces = [
            ("t1", "other-team", [agent("t1", 1, "lead@crew")]),
            ("t2", "other-team-0834", [agent("t2", 1, "lead@crew"), agent("t2", 2, "builder@crew")]),
        ]
        fixture = {
            "workspace_list": {"result": {"workspaces": [
                {"workspace_id": i, "label": label, "pane_count": len(p)} for i, label, p in spaces
            ]}},
            "pane_lists": {i: {"result": {"panes": p}} for i, _, p in spaces},
        }
        dry = self.run_tidy(fixture=fixture)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        self.assertEqual(dry.stdout.strip(), "Nothing to tidy.")
        applied = self.run_tidy("--apply", fixture=fixture)
        self.assertEqual(applied.returncode, 0, applied.stderr)
        self.assertEqual(self.calls(), [])

    def test_apply_refuses_inside_a_seat(self):
        r = self.run_tidy("--apply", seat=True)
        self.assertNotEqual(r.returncode, 0)
        self.assertEqual(self.calls(), [])
        self.assertIn("seat", r.stderr.lower())


if __name__ == "__main__":
    unittest.main()
