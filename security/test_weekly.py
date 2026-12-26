import contextlib
import io
import json
import tempfile
import unittest
from pathlib import Path

import weekly
from testsupport import RIG_STUB, mode_of, sent_rows, write_stub
from weekly import Finding

BREW = {
    "findings": [
        {"formula": "openssl@3", "vulnerabilities": [
            {"id": "CVE-1", "severity": "CRITICAL"},
            {"id": "CVE-2", "severity": "MEDIUM"},
        ]},
    ]
}
CSV_HEADER = "vuln_id,url,package,version_local,severity,grype,osv,vulnix,sum,sortcol\n"
NIX_CSV = CSV_HEADER + (
    '"CVE-10","u","redis","7.0","9.8","1","1","1","3","x"\n'
    '"CVE-11","u","curl","8.0","5.0","1","0","0","1","x"\n'
    '"CVE-12","u","zlib","1.3","","0","0","1","1","x"\n'
)
OSV = {"results": [{"packages": [{"package": {"name": "requests"}, "groups": [
    {"ids": ["GHSA-1"], "max_severity": "7.5"},
    {"ids": ["GHSA-2"], "max_severity": "4.0"},
    {"ids": ["GHSA-3"], "max_severity": ""},
]}]}]}


class Parsers(unittest.TestCase):
    def test_brew_keeps_high_and_critical(self):
        self.assertEqual(weekly.parse_brew(json.dumps(BREW)), [Finding("brew", "openssl@3", "CVE-1", "critical")])

    def test_brew_without_json_is_no_result(self):
        self.assertIsNone(weekly.parse_brew("Error: unknown command"))
        self.assertIsNone(weekly.parse_brew("{}"))

    def test_vulnxscan_scores(self):
        self.assertEqual(
            weekly.parse_vulnxscan(NIX_CSV),
            [Finding("nix", "redis", "CVE-10", "critical", "(cvss 9.8, 3 scanners)")],
        )
        self.assertIsNone(weekly.parse_vulnxscan(""))
        self.assertEqual(weekly.parse_vulnxscan(CSV_HEADER), [])

    def test_osv_scores(self):
        self.assertEqual(weekly.parse_osv(json.dumps(OSV)), [Finding("osv", "requests", "GHSA-1", "high")])
        self.assertIsNone(weekly.parse_osv("not json"))
        self.assertEqual(weekly.parse_osv("{}"), [])

    def test_cvss_bands(self):
        self.assertIsNone(weekly.severity_from_cvss(6.9))
        self.assertEqual(weekly.severity_from_cvss(7.0), "high")
        self.assertEqual(weekly.severity_from_cvss(9.0), "critical")


class Ranking(unittest.TestCase):
    def test_name_match(self):
        commands = weekly.listening_commands(["tcp redis-server all 6379", "udp mDNSResponder all 5353"])
        self.assertTrue(weekly.is_listening("redis", commands))
        self.assertTrue(weekly.is_listening("Redis-Server", commands))
        self.assertFalse(weekly.is_listening("re", commands))
        self.assertFalse(weekly.is_listening("curl", commands))

    def test_listening_first_and_unique(self):
        a = Finding("nix", "curl", "CVE-2", "high")
        b = Finding("nix", "redis", "CVE-1", "critical")
        ranked = weekly.rank([a, b, a], {"redis-server"})
        self.assertEqual([weekly.ranked_line(f, hit) for f, hit in ranked],
                         ["LISTENING nix redis CVE-1 critical", "nix curl CVE-2 high"])

    def test_key_ignores_the_score(self):
        self.assertEqual(Finding("nix", "p", "C", "high", "(cvss 7)").key,
                         Finding("nix", "p", "C", "critical", "(cvss 9)").key)


class Row(unittest.TestCase):
    RANKED = [(Finding("nix", "redis", "CVE-1", "critical"), True), (Finding("brew", "x", "CVE-2", "high"), False)]

    def test_baseline(self):
        title, body = weekly.compose_row(None, self.RANKED, [], "r.md", "h")
        self.assertEqual(title, "Security scan baseline on h")
        self.assertIn("LISTENING nix redis CVE-1 critical", body)

    def test_nothing_new_is_silent(self):
        self.assertIsNone(weekly.compose_row(["nix redis CVE-1", "brew x CVE-2"], self.RANKED, [], "r", "h"))

    def test_only_new_findings_are_listed(self):
        title, body = weekly.compose_row(["nix redis CVE-1"], self.RANKED, [], "r", "h")
        self.assertEqual(title, "Security scan: new high/critical findings on h")
        self.assertIn("brew x CVE-2 high", body)
        self.assertNotIn("redis", body)

    def test_scanner_error_alone_sends_a_row(self):
        title, body = weekly.compose_row(["nix redis CVE-1", "brew x CVE-2"], self.RANKED, ["brew vulns: no result (boom)"], "r", "h")
        self.assertEqual(title, "Security scan: a scanner failed on h")
        self.assertIn("brew vulns: no result (boom)", body)

    def test_report(self):
        text = weekly.render_report("2026-12-25", self.RANKED, ["e1"])
        self.assertIn("High or critical findings: 2", text)
        self.assertIn("## Scanner errors\n\n- e1", text)
        self.assertIn("- LISTENING nix redis CVE-1 critical", text)


class WeeklyRun(unittest.TestCase):
    """main() against stub scanners and a fake rig."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = self.root = Path(self.tmp.name)
        for d in ("bin", "fix", "npm", "state"):
            (root / d).mkdir()
        fix = self.fix = root / "fix"
        (fix / "brew.json").write_text(json.dumps(BREW))
        (fix / "vulns.csv").write_text(NIX_CSV)
        (fix / "osv.json").write_text(json.dumps(OSV))
        (root / "state/listeners.txt").write_text("tcp redis-server all 6379\n")
        bin_dir = root / "bin"
        self.env = {
            "HOME": str(root),
            "SECURITY_WATCH_STATE": str(root / "state"),
            "BREW": write_stub(bin_dir, "brew", "print((fix / 'brew.json').read_text())\nsys.exit(1)"),
            "VULNXSCAN": write_stub(bin_dir, "vulnxscan", "Path(args[args.index('--out') + 1]).write_text((fix / 'vulns.csv').read_text())"),
            "OSV_SCANNER": write_stub(bin_dir, "osv-scanner", "(fix / 'osv-args').write_text(json.dumps(args))\nprint((fix / 'osv.json').read_text())"),
            "NPM_GLOBAL_DIRS": f"{root}/npm:{root}/missing",
            "PIP_BINS": write_stub(bin_dir, "pip3", "print('requests==2.0')"),
            "RIG": write_stub(bin_dir, "rig", RIG_STUB),
        }

    def tearDown(self):
        self.tmp.cleanup()

    def run_weekly(self):
        with contextlib.redirect_stderr(io.StringIO()):
            return weekly.main(self.env)

    def test_baseline_then_silent_then_only_new_highs(self):
        self.assertEqual(self.run_weekly(), 0)
        rows = sent_rows(self.root)
        self.assertEqual(len(rows), 1)
        body = rows[0]["body"]
        self.assertTrue(rows[0]["summary"].startswith("Security scan baseline on"))
        for line in ("brew openssl@3 CVE-1 critical", "nix redis CVE-10 critical", "osv requests GHSA-1 high"):
            self.assertIn(line, body)
        for medium in ("CVE-2", "CVE-11", "GHSA-2"):
            self.assertNotIn(medium, body)
        listed = [l for l in body.splitlines() if l.startswith(("LISTENING", "brew", "nix", "osv"))]
        self.assertTrue(listed[0].startswith("LISTENING nix redis"))
        state = Path(self.env["SECURITY_WATCH_STATE"])
        recorded = (state / "runs/weekly-latest.txt").read_text().splitlines()
        self.assertEqual(recorded, listed)
        self.assertTrue((state / "report/index.html").is_file())

        osv_args = json.loads((self.fix / "osv-args").read_text())
        self.assertIn(f"{self.root}/npm", osv_args)
        self.assertNotIn(f"{self.root}/missing", osv_args)
        self.assertIn("-L", osv_args)

        reports = list((self.root / "state/reports").glob("weekly-*.md"))
        self.assertEqual(len(reports), 1)
        self.assertEqual(mode_of(reports[0]), 0o600)

        self.run_weekly()
        self.assertEqual(len(sent_rows(self.root)), 1)

        # A new medium finding stays quiet; a new high one sends a row with only it.
        (self.fix / "vulns.csv").write_text(NIX_CSV + '"CVE-20","u","zstd","1","5.5","1","0","0","1","x"\n')
        self.run_weekly()
        self.assertEqual(len(sent_rows(self.root)), 1)
        (self.fix / "vulns.csv").write_text(NIX_CSV + '"CVE-21","u","zstd","1","8.1","1","1","0","2","x"\n')
        self.run_weekly()
        rows = sent_rows(self.root)
        self.assertEqual(len(rows), 2)
        self.assertIn("nix zstd CVE-21 high", rows[-1]["body"])
        self.assertNotIn("CVE-10", rows[-1]["body"])

    def test_failing_scanner_is_reported(self):
        self.run_weekly()
        (self.fix / "brew.json").write_text("Error: vulns is not a brew command")
        self.run_weekly()
        rows = sent_rows(self.root)
        self.assertEqual(len(rows), 2)
        self.assertIn("brew vulns: no result", rows[-1]["body"])

    def test_failed_notify_keeps_keys(self):
        (self.fix / "rig-fails").write_text("")
        self.assertEqual(self.run_weekly(), 1)
        self.assertFalse((self.root / "state/weekly-keys.txt").exists())


if __name__ == "__main__":
    unittest.main()
