import contextlib
import io
import json
import os
import tempfile
import time
import unittest
from pathlib import Path

import knockknock_monthly as kk
from testsupport import write_stub

SCAN = {
    "Launch Items": [{"name": "a", "path": "/Library/LaunchDaemons/a.plist"}],
    "Login Items": [{"name": "Rectangle"}],
}


class Parse(unittest.TestCase):
    def test_items(self):
        self.assertEqual(
            kk.parse_items(json.dumps(SCAN)),
            ["Launch Items\t/Library/LaunchDaemons/a.plist", "Login Items\tRectangle"],
        )

    def test_not_json(self):
        self.assertIsNone(kk.parse_items(""))
        self.assertIsNone(kk.parse_items("[1, 2]"))

    def test_diff(self):
        self.assertEqual(kk.diff_items(["a", "b"], ["b", "c"]), (["c"], ["a"]))

    def test_last_json_object(self):
        old, new = json.dumps({"Login Items": []}), json.dumps(SCAN, indent=2)
        self.assertEqual(kk.last_json_object(f"starting scan\n{old}\nnote {{ not json\n{new}\ndone\n"), new)
        self.assertEqual(kk.last_json_object("Operation not permitted\n"), "")
        self.assertEqual(kk.last_json_object("[1, 2]"), "")


class WaitForExport(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.path = Path(self.tmp.name) / "export.json"
        self.clock = [time.time()]
        self.sleeps = []

    def tearDown(self):
        self.tmp.cleanup()

    def wait(self, **env):
        def sleep(seconds):
            self.sleeps.append(seconds)
            self.clock[0] += seconds
        return kk.wait_for_export(self.path, env, now=lambda: self.clock[0], sleep=sleep)

    def test_a_fresh_file_is_read_at_once(self):
        self.path.write_text("{}")
        self.assertEqual(self.wait(), "{}")
        self.assertEqual(self.sleeps, [])

    def test_missing_empty_or_stale_waits_then_gives_up(self):
        self.assertIsNone(self.wait(KNOCKKNOCK_WAIT="60"))
        self.assertEqual(sum(self.sleeps), 60)
        self.path.write_text("")
        self.assertIsNone(self.wait(KNOCKKNOCK_WAIT="0"))
        self.path.write_text("{}")
        old = self.clock[0] - kk.EXPORT_MAX_AGE - 60
        os.utime(self.path, (old, old))
        self.assertIsNone(self.wait(KNOCKKNOCK_WAIT="0"))


class Run(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = self.root = Path(self.tmp.name)
        (root / "bin").mkdir()
        (root / "fix").mkdir()
        self.state = root / "state"
        self.export = root / "knockknock-export.json"
        self.export.write_text(json.dumps(SCAN) + "\n")
        self.env = {
            "SECURITY_WATCH_STATE": str(self.state),
            "KNOCKKNOCK": write_stub(root / "bin", "KnockKnock", "sys.exit('the script must not run KnockKnock')"),
            "KNOCKKNOCK_EXPORT": str(self.export),
            "KNOCKKNOCK_WAIT": "0",
        }

    def tearDown(self):
        self.tmp.cleanup()

    def summary(self):
        return (self.state / "knockknock-latest.summary").read_text()

    def run_main(self):
        """main(), with what it wrote to stderr (the job's log)."""
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            status = kk.main(self.env)
        return status, err.getvalue()

    def test_first_run_then_changes(self):
        self.assertEqual(self.run_main(), (0, ""))
        self.assertRegex(self.summary(), r"items=2 added=0 removed=0 report=")
        self.assertEqual(self.export.read_text(), "", "the export is emptied once read")
        scan = dict(SCAN, **{"Extensions": [{"path": "/x.appex"}]})
        del scan["Login Items"]
        self.export.write_text(json.dumps(scan))
        self.run_main()
        self.assertRegex(self.summary(), r"items=2 added=1 removed=1 ")
        diff = next((self.state / "reports").glob("knockknock-*.diff")).read_text()
        self.assertEqual(diff, "+ Extensions\t/x.appex\n- Login Items\tRectangle\n")
        self.assertIn("Login Items Rectangle", (self.state / "runs/knockknock-previous.txt").read_text())
        self.assertIn("Extensions /x.appex", (self.state / "runs/knockknock-latest.txt").read_text())
        self.assertTrue((self.state / "report/index.html").is_file())

    def test_default_export_path_is_in_the_state_folder(self):
        del self.env["KNOCKKNOCK_EXPORT"]
        self.state.mkdir()
        (self.state / "knockknock-export.json").write_text(json.dumps(SCAN))
        self.assertEqual(self.run_main()[0], 0)

    def test_not_installed(self):
        self.env["KNOCKKNOCK"] = str(self.root / "nope")
        status, log = self.run_main()
        self.assertEqual(status, 1)
        self.assertIn("FAILED (not installed)", self.summary())
        self.assertEqual((self.state / "runs/knockknock-latest.txt").read_text(), "FAILED (KnockKnock not installed)\n")
        self.assertRegex(log, r"^security-watch-knockknock \S+: FAILED: .*nope not found or not executable\n$")

    def test_no_fresh_export(self):
        self.export.write_text("")
        status, log = self.run_main()
        self.assertEqual(status, 1)
        self.assertIn("FAILED (no fresh export)", self.summary())
        self.assertIn("from security-watch-knockknock-export; did the export job run?", log)

    def test_no_json_without_full_disk_access(self):
        self.export.write_text("Operation not permitted\n")
        status, log = self.run_main()
        self.assertEqual(status, 1)
        self.assertIn("FAILED (no JSON; Full Disk Access granted?)", self.summary())
        self.assertIn("starts: 'Operation not permitted'", log)
        self.assertIn("Full Disk Access for /Applications/KnockKnock.app?", log)
        self.assertEqual(self.export.read_text(), "")


if __name__ == "__main__":
    unittest.main()
