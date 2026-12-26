import json
import tempfile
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


class Run(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = self.root = Path(self.tmp.name)
        (root / "bin").mkdir()
        (root / "fix").mkdir()
        (root / "fix/scan.json").write_text(json.dumps(SCAN))
        self.state = root / "state"
        self.env = {
            "SECURITY_WATCH_STATE": str(self.state),
            "KNOCKKNOCK": write_stub(root / "bin", "KnockKnock", "print((fix / 'scan.json').read_text())"),
        }

    def tearDown(self):
        self.tmp.cleanup()

    def summary(self):
        return (self.state / "knockknock-latest.summary").read_text()

    def test_first_run_then_changes(self):
        self.assertEqual(kk.main(self.env), 0)
        self.assertRegex(self.summary(), r"items=2 added=0 removed=0 report=")
        scan = dict(SCAN, **{"Extensions": [{"path": "/x.appex"}]})
        del scan["Login Items"]
        (self.root / "fix/scan.json").write_text(json.dumps(scan))
        kk.main(self.env)
        self.assertRegex(self.summary(), r"items=2 added=1 removed=1 ")
        diff = next((self.state / "reports").glob("knockknock-*.diff")).read_text()
        self.assertEqual(diff, "+ Extensions\t/x.appex\n- Login Items\tRectangle\n")
        self.assertIn("Login Items Rectangle", (self.state / "runs/knockknock-previous.txt").read_text())
        self.assertIn("Extensions /x.appex", (self.state / "runs/knockknock-latest.txt").read_text())
        self.assertTrue((self.state / "report/index.html").is_file())

    def test_not_installed(self):
        self.env["KNOCKKNOCK"] = str(self.root / "nope")
        self.assertEqual(kk.main(self.env), 1)
        self.assertIn("FAILED (not installed)", self.summary())
        self.assertEqual((self.state / "runs/knockknock-latest.txt").read_text(), "FAILED (KnockKnock not installed)\n")

    def test_no_json_without_full_disk_access(self):
        (self.root / "fix/scan.json").write_text("")
        self.assertEqual(kk.main(self.env), 1)
        self.assertIn("FAILED (no JSON; Full Disk Access granted?)", self.summary())


if __name__ == "__main__":
    unittest.main()
