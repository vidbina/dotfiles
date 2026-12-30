"""Tests for rigawake.sh (VID-842), with a stub osascript on PATH.

The stub keeps a fake Amphetamine session in files under the test's folder:
`running` (true/false), `remaining` (seconds, or Amphetamine's codes -3, -2,
-1, 0) and `denied` (present = Automation access refused). Every script it is
asked to run is appended to `calls`. Nothing here talks to the real app.
"""

import json
import os
import shutil
import subprocess
import tempfile
import time
import unittest
from pathlib import Path

SCRIPT = Path(__file__).with_name("rigawake.sh")

STUB = r"""#!/usr/bin/env bash
set -eu
dir="$RIGAWAKE_STUB"
script="$2"
printf '%s\n' "$script" >>"$dir/calls"
if [ -f "$dir/denied" ]; then
  echo "execution error: Not authorized to send Apple events to Amphetamine. (-1743)" >&2
  exit 1
fi
case "$script" in
  *"is running"*) cat "$dir/running" ;;
  *"session time remaining"*) cat "$dir/remaining" ;;
  *"start new session"*)
    if [ -f "$dir/fail_start" ]; then
      echo "execution error: Amphetamine got an error. (-2700)" >&2
      exit 1
    fi
    n=$(printf '%s' "$script" | sed -E 's/.*duration:([0-9]+).*/\1/')
    echo $((n * 60)) >"$dir/remaining" ;;
  *"end session"*) echo -3 >"$dir/remaining" ;;
  *) echo "stub: unexpected script: $script" >&2; exit 1 ;;
esac
"""

# Stands in for caffeinate: logs when it takes and drops its assertion, in
# the same `calls` file as osascript, so a test can read the order.
CAFFEINATE_STUB = r"""#!/usr/bin/env bash
dir="$RIGAWAKE_STUB"
printf 'caffeinate start %s\n' "$*" >>"$dir/calls"
sleep 300 &
child=$!
trap 'kill "$child" 2>/dev/null; echo "caffeinate end" >>"$dir/calls"; exit 0' TERM
wait "$child"
"""


class RigawakeTest(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        self.home = self.tmp / "home"
        self.home.mkdir()
        self.stub = self.tmp / "stub"
        self.stub.mkdir()
        bin_dir = self.tmp / "bin"
        bin_dir.mkdir()
        osascript = bin_dir / "osascript"
        osascript.write_text(STUB)
        osascript.chmod(0o755)
        caffeinate = bin_dir / "caffeinate"
        caffeinate.write_text(CAFFEINATE_STUB)
        caffeinate.chmod(0o755)
        self.env = {
            "HOME": str(self.home),
            "PATH": f"{bin_dir}:{os.environ['PATH']}",
            "RIGAWAKE_STUB": str(self.stub),
            # Keep the extend bridge short; its order is what's tested.
            "RIGAWAKE_BRIDGE_SECONDS": "0",
        }
        self.state = self.home / ".openrig" / "rigawake-state.json"
        self.set_session(running=True, remaining=-3)

    def tearDown(self):
        shutil.rmtree(self.tmp)

    def set_session(self, running=True, remaining=-3):
        (self.stub / "running").write_text("true\n" if running else "false\n")
        (self.stub / "remaining").write_text(f"{remaining}\n")

    def remaining(self):
        return int((self.stub / "remaining").read_text())

    def calls(self):
        path = self.stub / "calls"
        return path.read_text().splitlines() if path.exists() else []

    def started(self):
        return [c for c in self.calls() if "start new session" in c]

    def ended(self):
        return [c for c in self.calls() if c.endswith("end session")]

    def write_ours(self, minutes, started_ago):
        """A state file for a session rigawake started `started_ago` s ago."""
        self.state.parent.mkdir(parents=True, exist_ok=True)
        self.state.write_text(json.dumps({
            "started_at": "2026-12-22T00:00:00Z",
            "started_epoch": int(time.time()) - started_ago,
            "duration": minutes,
            "reason": "earlier",
        }))
        self.set_session(remaining=minutes * 60 - started_ago)

    def run_cmd(self, *args):
        return subprocess.run(
            ["bash", str(SCRIPT), *args], env=self.env,
            capture_output=True, text=True, timeout=30,
        )

    # hold

    def test_hold_starts_a_session_when_none_runs(self):
        r = self.run_cmd("hold", "30", "--reason", "ci run")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(len(self.started()), 1)
        self.assertIn("duration:30, interval:minutes, displaySleepAllowed:true", self.started()[0])
        state = json.loads(self.state.read_text())
        self.assertEqual(state["duration"], 30)
        self.assertEqual(state["reason"], "ci run")
        self.assertIn("started_at", state)

    def test_hold_extends_a_shorter_session_of_ours(self):
        self.write_ours(minutes=10, started_ago=300)  # 300 s left
        r = self.run_cmd("hold", "30", "--reason", "longer job")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(len(self.started()), 1)
        self.assertEqual(self.remaining(), 1800)
        self.assertEqual(json.loads(self.state.read_text())["reason"], "longer job")
        self.assertIn("Extended", r.stdout)

    def test_extend_bridges_the_restart_with_caffeinate(self):
        # VID-883: Amphetamine drops the old assertion before the new
        # session holds, so caffeinate must hold before the restart and
        # let go only after it. The old order (restart, nothing bridging)
        # fails here.
        self.write_ours(minutes=10, started_ago=300)
        r = self.run_cmd("hold", "30", "--reason", "longer job")
        self.assertEqual(r.returncode, 0, r.stderr)
        calls = self.calls()
        caf_start = [i for i, c in enumerate(calls) if c.startswith("caffeinate start")]
        caf_end = [i for i, c in enumerate(calls) if c == "caffeinate end"]
        restart = [i for i, c in enumerate(calls) if "start new session" in c]
        self.assertEqual(len(caf_start), 1, calls)
        self.assertEqual(len(caf_end), 1, calls)
        self.assertEqual(len(restart), 1, calls)
        self.assertLess(caf_start[0], restart[0], calls)
        self.assertLess(restart[0], caf_end[0], calls)
        self.assertIn("-i", calls[caf_start[0]].split())

    def test_extend_ends_the_bridge_when_the_restart_fails(self):
        self.write_ours(minutes=10, started_ago=300)
        (self.stub / "fail_start").write_text("")
        r = self.run_cmd("hold", "30")
        self.assertEqual(r.returncode, 5)
        self.assertIn("caffeinate end", self.calls())

    def test_first_start_needs_no_bridge(self):
        r = self.run_cmd("hold", "30")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertFalse(any(c.startswith("caffeinate") for c in self.calls()))

    def test_owner_session_gets_no_bridge(self):
        self.set_session(remaining=600)
        r = self.run_cmd("hold", "30")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertFalse(any(c.startswith("caffeinate") for c in self.calls()))

    def test_hold_leaves_a_longer_session_of_ours(self):
        self.write_ours(minutes=60, started_ago=60)  # 3540 s left
        r = self.run_cmd("hold", "30")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.started(), [])
        self.assertEqual(self.ended(), [])
        self.assertEqual(json.loads(self.state.read_text())["reason"], "earlier")

    def test_hold_never_ends_a_shorter_owner_session(self):
        self.set_session(remaining=600)  # no state file: the owner's
        r = self.run_cmd("hold", "30")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.started(), [])
        self.assertEqual(self.ended(), [])
        self.assertEqual(self.remaining(), 600)
        self.assertIn("Not covered", r.stdout)
        self.assertFalse(self.state.exists())

    def test_hold_leaves_a_covering_owner_session(self):
        self.set_session(remaining=7200)
        r = self.run_cmd("hold", "30")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.started(), [])
        self.assertIn("Covered", r.stdout)

    def test_hold_leaves_endless_trigger_and_app_sessions(self):
        for code in (0, -1, -2):
            with self.subTest(code=code):
                (self.stub / "calls").unlink(missing_ok=True)
                self.set_session(remaining=code)
                r = self.run_cmd("hold", "30")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(self.started(), [])
                self.assertEqual(self.ended(), [])

    def test_hold_treats_a_stale_state_file_as_not_ours(self):
        # Our state says 10 min, but the session has 2 h left: the owner
        # replaced it, so it is theirs now and the stale file goes.
        self.write_ours(minutes=10, started_ago=60)
        self.set_session(remaining=7200)
        r = self.run_cmd("hold", "30")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.started(), [])
        self.assertFalse(self.state.exists())

    def test_hold_rejects_a_bad_duration(self):
        for args in (["hold"], ["hold", "0"], ["hold", "abc"], ["hold", "5", "6"]):
            with self.subTest(args=args):
                r = self.run_cmd(*args)
                self.assertEqual(r.returncode, 2)
        self.assertEqual(self.calls(), [])

    # release

    def test_release_ends_our_session(self):
        self.write_ours(minutes=30, started_ago=60)
        r = self.run_cmd("release")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(len(self.ended()), 1)
        self.assertEqual(self.remaining(), -3)
        self.assertFalse(self.state.exists())

    def test_release_never_ends_an_owner_session(self):
        for code in (600, 0, -1, -2):
            with self.subTest(code=code):
                (self.stub / "calls").unlink(missing_ok=True)
                self.set_session(remaining=code)
                r = self.run_cmd("release")
                self.assertEqual(r.returncode, 0, r.stderr)
                self.assertEqual(self.ended(), [])
                self.assertEqual(self.remaining(), code)

    def test_release_with_no_session_changes_nothing(self):
        r = self.run_cmd("release")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(self.ended(), [])

    # status

    def test_status_reports_ours(self):
        self.write_ours(minutes=30, started_ago=60)
        r = self.run_cmd("status")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("active: yes", r.stdout)
        self.assertIn("seconds left: 1740", r.stdout)
        self.assertIn("owner: rigawake (earlier)", r.stdout)

    def test_status_reports_an_owner_session(self):
        self.set_session(remaining=3475)
        r = self.run_cmd("status")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("owner: not rigawake", r.stdout)

    def test_status_reports_no_session(self):
        r = self.run_cmd("status")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("active: no", r.stdout)

    # errors

    def test_amphetamine_not_running(self):
        self.set_session(running=False)
        for args in (["status"], ["hold", "30"], ["release"]):
            with self.subTest(args=args):
                r = self.run_cmd(*args)
                self.assertEqual(r.returncode, 3)
                self.assertIn("isn't running", r.stderr)
        # Only "is running" was asked: nothing that would launch the app.
        self.assertTrue(all("is running" in c for c in self.calls()))

    def test_automation_permission_denied(self):
        (self.stub / "denied").write_text("")
        for args in (["status"], ["hold", "30"], ["release"]):
            with self.subTest(args=args):
                r = self.run_cmd(*args)
                self.assertEqual(r.returncode, 4)
                self.assertIn("Automation", r.stderr)

    def test_runs_inside_a_seat(self):
        self.env["OPENRIG_NODE_ID"] = "seat-under-test"
        r = self.run_cmd("hold", "15")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(len(self.started()), 1)

    def test_help_says_seats_may_run_it(self):
        r = self.run_cmd("--help")
        self.assertEqual(r.returncode, 0)
        self.assertIn("may run inside an OpenRig seat", r.stdout)

    def test_unknown_command(self):
        r = self.run_cmd("nap")
        self.assertEqual(r.returncode, 2)


if __name__ == "__main__":
    unittest.main()
