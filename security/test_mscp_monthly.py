import contextlib
import io
import json
import tempfile
import unittest
from pathlib import Path

import mscp_monthly
from testsupport import mode_of, write_stub

MSCP_STUB = """
with (fix / "calls.jsonl").open("a") as f:
    f.write(json.dumps(args) + "\\n")
if "--non_compliant" in args:
    print("3 non-compliant")
else:
    print("os_firewall_enable: FAILED")
    sys.exit(1)
"""


class Mscp(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = self.root = Path(self.tmp.name)
        (root / "bin").mkdir()
        (root / "fix").mkdir()
        self.env = {
            "MSCP_COMPLIANCE": write_stub(root / "bin", "cis_lvl1_compliance.sh", MSCP_STUB),
            "SECURITY_WATCH_MONTHLY": str(root / "logs"),
        }

    def tearDown(self):
        self.tmp.cleanup()

    def run_main(self, argv=()):
        with contextlib.redirect_stderr(io.StringIO()):
            return mscp_monthly.main(list(argv), self.env)

    def calls(self):
        path = self.root / "fix/calls.jsonl"
        return [json.loads(l) for l in path.read_text().splitlines()] if path.exists() else []

    def test_never_remediates(self):
        for args in (mscp_monthly.CHECK_ARGS, mscp_monthly.COUNT_ARGS):
            self.assertNotIn("--fix", args)
            self.assertNotIn("--cfc", args)
        self.run_main()
        calls = self.calls()
        self.assertEqual(calls, [["--check", "--quiet=1"], ["--non_compliant"]])
        self.assertFalse(any(a in ("--fix", "--cfc") for call in calls for a in call))

    def test_refuses_arguments(self):
        self.assertEqual(self.run_main(["--fix"]), 2)
        self.assertEqual(self.calls(), [])

    def test_needs_the_script_path(self):
        del self.env["MSCP_COMPLIANCE"]
        self.assertEqual(self.run_main(), 2)

    def test_writes_a_readable_report_and_summary(self):
        self.assertEqual(self.run_main(), 0)
        logs = self.root / "logs"
        summary = (logs / "mscp-latest.summary").read_text()
        self.assertRegex(summary, r"^mscp \d{4}-\d{2}-\d{2} exit=1 3 non-compliant report=.*mscp-\d{4}-\d{2}\.txt\n$")
        report = next(logs.glob("mscp-*-*.txt"))
        self.assertIn("os_firewall_enable: FAILED", report.read_text())
        self.assertEqual(mode_of(report), 0o644)
        self.assertEqual(mode_of(logs / "mscp-latest.summary"), 0o644)
        self.assertEqual(mode_of(logs), 0o755)

    def test_empty_count(self):
        self.assertIn(" no count ", mscp_monthly.summary_line("d", 0, "\n", Path("r")))


if __name__ == "__main__":
    unittest.main()
