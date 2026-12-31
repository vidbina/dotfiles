"""Tests for rigawake_auto.py (VID-871).

Unit tests feed rig-shaped JSON straight into pending() and decide(). The
end-to-end tests run whole ticks against stub `rig`, `rigawake` and `pmset`
scripts in a temp folder (named by the RIG, RIGAWAKE and PMSET variables),
with HOME pointing there too. Nothing talks to the real daemon or app.
"""

import io
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from datetime import datetime, timedelta, timezone
from pathlib import Path

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import rigawake_auto as auto  # noqa: E402

NOW = datetime(2026, 12, 27, 1, 0, tzinfo=timezone.utc)
POLICY = dict(auto.DEFAULTS)


def iso(dt):
    return dt.strftime("%Y-%m-%dT%H:%M:%S.000Z")


def in_progress(qid="q-work", pickup="working"):
    return {"qitemId": qid, "state": "in-progress",
            "pickup": {"state": pickup}}


def blocked(qid="q-park", mechanism="watchdog:01TIMER", due=None,
            blocked_on="external:ci"):
    return {"qitemId": qid, "state": "blocked", "blockedOn": blocked_on,
            "pickup": {"state": "parked"},
            "waiting": {"nextBackstop": {
                "mechanism": mechanism,
                "dueAt": iso(due) if due else None}}}


def seat(name="dev-lead@dotfiles", activity="working"):
    return {"canonicalSessionName": name,
            "activityState": {"activity": activity}}


class Pending(unittest.TestCase):
    def kinds(self, rows=(), nodes=()):
        return [(k, n) for k, n, _ in auto.pending(list(rows), list(nodes),
                                                   NOW, POLICY)]

    def test_in_progress_row_counts(self):
        self.assertEqual(self.kinds([in_progress()]), [("row", "q-work")])

    def test_row_at_a_permission_prompt_does_not(self):
        self.assertEqual(self.kinds([in_progress(pickup="needs-input")]), [])

    def test_timer_within_the_lookahead_counts(self):
        row = blocked(due=NOW + timedelta(hours=5))
        self.assertEqual(self.kinds([row]), [("timer", "q-park")])

    def test_timer_beyond_the_lookahead_does_not(self):
        self.assertEqual(self.kinds([blocked(due=NOW + timedelta(hours=7))]),
                         [])

    def test_overdue_timer_counts_as_due_now(self):
        items = auto.pending([blocked(due=NOW - timedelta(minutes=3))], [],
                             NOW, POLICY)
        self.assertEqual(items, [("timer", "q-park", NOW)])

    def test_stuck_sweep_backstop_does_not_count(self):
        # Point (design, dev-lead 12-22): it recurs hourly and would keep
        # the Mac up forever.
        row = blocked(mechanism="queue-stuck-sweep:unclaimed",
                      due=NOW + timedelta(minutes=10))
        self.assertEqual(self.kinds([row]), [])

    def test_external_blocker_without_a_timer_does_not_count(self):
        # Point B (operator-agent, 12-27).
        row = blocked(mechanism="blocker-transition / queue-stuck-sweep",
                      blocked_on="external:owner-decision")
        self.assertEqual(self.kinds([row]), [])

    def test_row_waiting_on_a_person_does_not_count(self):
        row = blocked(mechanism="", blocked_on="david@external")
        self.assertEqual(self.kinds([row]), [])

    def test_working_seat_counts_and_idle_does_not(self):
        nodes = [seat(), seat("dev-builder@dotfiles", "idle-at-prompt"),
                 seat("x@y", "needs-input")]
        self.assertEqual(self.kinds(nodes=nodes),
                         [("seat", "dev-lead@dotfiles")])

    def test_junk_is_ignored(self):
        self.assertEqual(self.kinds(["x", {"state": "blocked"}], [None, {}]),
                         [])


class HoldMinutes(unittest.TestCase):
    def test_work_now_holds_the_margin(self):
        self.assertEqual(auto.hold_minutes([("row", "q", None)], NOW, POLICY),
                         15)

    def test_timer_holds_until_due_plus_margin(self):
        items = [("timer", "q", NOW + timedelta(minutes=50))]
        self.assertEqual(auto.hold_minutes(items, NOW, POLICY), 65)

    def test_capped_at_the_chunk(self):
        items = [("timer", "q", NOW + timedelta(hours=5))]
        self.assertEqual(auto.hold_minutes(items, NOW, POLICY), 120)


class Decide(unittest.TestCase):
    WORK = [("row", "q-work", None)]

    def decide(self, items=(), state=None, on_ac=True, napping=False,
               policy=None):
        return auto.decide(list(items), state or {}, NOW, on_ac, napping,
                           policy or POLICY)

    def test_work_on_ac_holds(self):
        action = self.decide(self.WORK)
        self.assertEqual(action[:2], ("hold", 15))
        self.assertIn("q-work", action[2])

    def test_napping_skips(self):
        self.assertEqual(self.decide(self.WORK, napping=True)[0], "skip")

    def test_battery_skips_and_releases_ours(self):
        self.assertEqual(self.decide(self.WORK, on_ac=False),
                         ("skip", "on battery"))
        self.assertEqual(self.decide(self.WORK, {"holding": True},
                                     on_ac=False),
                         ("release", "on battery"))

    def test_battery_allowed_when_policy_says_so(self):
        policy = dict(POLICY, require_ac_power=False)
        self.assertEqual(self.decide(self.WORK, on_ac=False,
                                     policy=policy)[0], "hold")

    def test_unknown_power_skips(self):
        self.assertEqual(self.decide(self.WORK, on_ac=None)[0], "skip")

    def test_disabled_skips(self):
        policy = dict(POLICY, enabled=False)
        self.assertEqual(self.decide(self.WORK, policy=policy)[0], "skip")

    def test_grace_keeps_the_hold(self):
        state = {"holding": True,
                 "last_pending_at": iso(NOW - timedelta(minutes=10))}
        self.assertEqual(self.decide([], state)[0], "wait")

    def test_release_after_grace(self):
        state = {"holding": True,
                 "last_pending_at": iso(NOW - timedelta(minutes=16))}
        self.assertEqual(self.decide([], state)[0], "release")

    def test_nothing_to_release_when_not_holding(self):
        state = {"last_pending_at": iso(NOW - timedelta(hours=2))}
        self.assertEqual(self.decide([], state)[0], "wait")


class Policy(unittest.TestCase):
    def test_reads_values_and_keeps_defaults(self):
        with tempfile.TemporaryDirectory() as d:
            path = Path(d) / "policy.toml"
            path.write_text('margin_minutes = 5\nrequire_ac_power = "yes"\n'
                            'owner_session = "leave"\n')
            policy = auto.load_policy(path)
        self.assertEqual(policy["margin_minutes"], 5)
        # Wrong type: the default stands.
        self.assertIs(policy["require_ac_power"], True)
        self.assertEqual(policy["lookahead_hours"], 6)

    def test_missing_file_is_defaults(self):
        self.assertEqual(auto.load_policy("/nonexistent/policy.toml"),
                         auto.DEFAULTS)


class Parsing(unittest.TestCase):
    def test_first_json_ignores_a_trailing_notice(self):
        text = '[{"a": 1}]\nthis page stops at --limit 20\n'
        self.assertEqual(auto.first_json(text), [{"a": 1}])

    def test_entries_accepts_array_or_envelope(self):
        self.assertEqual(auto.entries([1]), [1])
        self.assertEqual(auto.entries({"entries": [2], "truncated": True}),
                         [2])
        self.assertEqual(auto.entries(None), [])


# Stubs for the end-to-end ticks. Each reads its canned answer from a file
# in $STUB and logs its arguments to $STUB/calls.
RIG = r"""#!/usr/bin/env python3
import os, sys
stub = os.environ["STUB"]
with open(os.path.join(stub, "calls"), "a") as f:
    f.write("rig " + " ".join(sys.argv[1:]) + "\n")
if os.path.exists(os.path.join(stub, "rig-down")):
    print("daemon not running", file=sys.stderr)
    sys.exit(1)
name = "rows.json" if sys.argv[1] == "queue" else "nodes.json"
print(open(os.path.join(stub, name)).read())
"""

RIGAWAKE = r"""#!/usr/bin/env python3
import os, sys
stub = os.environ["STUB"]
with open(os.path.join(stub, "calls"), "a") as f:
    f.write("rigawake " + " ".join(sys.argv[1:]) + "\n")
answer = os.path.join(stub, "rigawake-" + sys.argv[1])
print(open(answer).read().strip() if os.path.exists(answer) else "ok")
"""

PMSET = r"""#!/usr/bin/env python3
import os
print(open(os.path.join(os.environ["STUB"], "power")).read())
"""


class Tick(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, self.tmp)
        self.home = self.tmp / "home"
        (self.home / ".openrig/workspace/kernel").mkdir(parents=True)
        self.stub = self.tmp / "stub"
        self.stub.mkdir()
        bins = {}
        for name, text in (("rig", RIG), ("rigawake", RIGAWAKE),
                           ("pmset", PMSET)):
            path = self.tmp / name
            path.write_text(text)
            path.chmod(0o755)
            bins[name] = str(path)
        self.env = {"HOME": str(self.home), "STUB": str(self.stub),
                    "PATH": os.environ["PATH"],
                    "RIG": bins["rig"], "RIGAWAKE": bins["rigawake"],
                    "PMSET": bins["pmset"]}
        # Under `make coverage`, let the script's own process be measured too.
        self.env.update({k: v for k, v in os.environ.items() if k.startswith("COVERAGE_")})
        self.log =self.home / ".openrig/workspace/kernel/rigawake.log"
        self.state = self.home / ".openrig/rigawake-auto.json"
        self.set_rig(rows=[], nodes=[])
        self.set_power("Now drawing from 'AC Power'")
        self.answer("hold", "Started a 15m session (auto).")
        self.answer("release", "Released: ended rigawake's session.")

    def set_rig(self, rows, nodes):
        (self.stub / "rows.json").write_text(json.dumps(rows))
        # rig ps --limit answers with an envelope.
        (self.stub / "nodes.json").write_text(
            json.dumps({"entries": nodes, "truncated": False}))

    def set_power(self, text):
        (self.stub / "power").write_text(text + "\n")

    def answer(self, verb, text):
        (self.stub / f"rigawake-{verb}").write_text(text + "\n")

    def tick(self, now=NOW):
        out = io.StringIO()
        code = auto.main([], self.env, out, now)
        self.assertEqual(code, 0)
        return out.getvalue().strip()

    def calls(self, prefix="rigawake"):
        path = self.stub / "calls"
        lines = path.read_text().splitlines() if path.exists() else []
        return [line for line in lines if line.startswith(prefix)]

    def log_lines(self):
        return self.log.read_text().splitlines() if self.log.exists() else []

    def test_work_starts_a_hold_and_logs_it(self):
        self.set_rig([in_progress()], [seat()])
        line = self.tick()
        self.assertTrue(line.startswith("started: 15m for 1 row, 1 seat"),
                        line)
        self.assertEqual(len(self.calls()), 1)
        self.assertTrue(self.calls()[0].startswith("rigawake hold 15 --reason auto: "))
        self.assertIn("started: 15m", self.log_lines()[0])
        self.assertTrue(json.loads(self.state.read_text())["holding"])

    def test_rig_is_read_with_the_full_queue_and_all_rigs(self):
        self.tick()
        rig = self.calls("rig ")
        self.assertIn("rig queue list -A --state in-progress,blocked --full "
                      "--json --limit 1000", rig[0])
        self.assertIn("rig ps --nodes -A --json", rig[1])

    def test_full_cycle_hold_grace_release(self):
        self.set_rig([in_progress()], [])
        self.tick(NOW)
        self.set_rig([], [])
        self.assertTrue(self.tick(NOW + timedelta(minutes=5))
                        .startswith("wait"))
        self.assertTrue(self.tick(NOW + timedelta(minutes=20))
                        .startswith("release"))
        self.assertEqual(self.calls()[-1], "rigawake release")
        self.assertFalse(json.loads(self.state.read_text())["holding"])
        # A further idle tick releases nothing more.
        self.tick(NOW + timedelta(minutes=25))
        self.assertEqual(len([c for c in self.calls() if "release" in c]), 1)
        kinds = [line.split(" ", 1)[1].split(":")[0]
                 for line in self.log_lines()]
        self.assertEqual(kinds, ["started", "wait", "release", "wait"])

    def test_owner_session_is_not_counted_as_ours(self):
        self.answer("hold", "Not covered: a session rigawake didn't start "
                            "ends in 300s, short of 900s. It stays.")
        self.set_rig([in_progress()], [])
        self.assertTrue(self.tick().startswith("held: Not covered"))
        self.assertFalse(json.loads(self.state.read_text())["holding"])
        # Not ours, so grace ending never calls release.
        self.set_rig([], [])
        self.tick(NOW + timedelta(minutes=30))
        self.assertNotIn("rigawake release", self.calls())

    def test_repeated_identical_outcomes_log_once(self):
        self.answer("hold", "Covered: our session has 800s left; nothing changed.")
        self.set_rig([in_progress()], [])
        for minute in (0, 5, 10):
            self.tick(NOW + timedelta(minutes=minute))
        self.assertEqual(len(self.log_lines()), 1)

    def test_napping_reads_nothing(self):
        (self.home / ".openrig/rignap-state.json").write_text("{}")
        self.set_rig([in_progress()], [])
        self.assertTrue(self.tick().startswith("skip: the rigs are napping"))
        self.assertEqual(self.calls("rig"), [])

    def test_battery_does_not_hold(self):
        self.set_power("Now drawing from 'Battery Power'")
        self.set_rig([in_progress()], [])
        self.assertEqual(self.tick(), "skip: on battery")
        self.assertEqual(self.calls(), [])

    def test_daemon_down_skips_without_releasing(self):
        self.set_rig([in_progress()], [])
        self.tick()
        (self.stub / "rig-down").write_text("")
        line = self.tick(NOW + timedelta(minutes=30))
        self.assertTrue(line.startswith("skip: rig couldn't be read"), line)
        self.assertNotIn("rigawake release", self.calls())

    def test_hold_failure_is_reported_not_raised(self):
        (self.tmp / "rigawake").write_text(
            "#!/bin/sh\necho \"rigawake: Amphetamine isn't running.\" >&2\n"
            "exit 3\n")
        self.set_rig([in_progress()], [])
        line = self.tick()
        self.assertTrue(line.startswith("skip: rigawake hold failed"), line)

    def test_runs_as_a_script_with_isolated_mode(self):
        # The way the launchd agent runs it: python3 -I <file>.
        self.set_rig([in_progress()], [])
        script = Path(auto.__file__)
        done = subprocess.run([sys.executable, "-I", str(script)],
                              env=self.env, capture_output=True, text=True,
                              timeout=60)
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertTrue(done.stdout.startswith("started:"), done.stdout)


if __name__ == "__main__":
    unittest.main()
