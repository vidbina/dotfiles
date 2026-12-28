import contextlib
import io
import json
import tempfile
import unittest
from datetime import date
from pathlib import Path

import weekly
from testsupport import RIG_STUB, mode_of, sent_rows, write_stub
from weekly import Advisory, Finding, Ignore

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
TODAY = date(2026, 12, 26)


def nix(package, id, severity="high", version="1.0", scanners=("grype", "vulnix")):
    return Finding("nix", package, id, severity, f"(v {version})", version, scanners)


def ignore(package, id, expires=date(2027, 6, 26), until_version=""):
    return Ignore(id, package, "r", "https://example.invalid", date(2026, 12, 26), expires, until_version)


def scan(ranked=(), unconfirmed=(), suppressed=0, review=(), errors=(), failed=()):
    return weekly.Scan(list(ranked), list(unconfirmed), suppressed, list(review), list(errors), tuple(failed))

# vulnxscan stub: while fix/vulnx-fails holds a number above 0, count it down
# and fail like the 12-28 osv.dev timeout (no CSV written).
VULNXSCAN_STUB = (
    "fails = fix / 'vulnx-fails'\n"
    "(fix / 'vulnx-calls').write_text(str(int((fix / 'vulnx-calls').read_text() or 0) + 1)"
    " if (fix / 'vulnx-calls').exists() else '1')\n"
    "if fails.exists() and int(fails.read_text()) > 0:\n"
    "    fails.write_text(str(int(fails.read_text()) - 1))\n"
    "    print('ReadTimeout: api.osv.dev')\n"
    "    sys.exit(1)\n"
    "Path(args[args.index('--out') + 1]).write_text((fix / 'vulns.csv').read_text())"
)


def one(finding, listening=False):
    return (Advisory((finding,)), listening)


class Parsers(unittest.TestCase):
    def test_brew_keeps_high_and_critical(self):
        self.assertEqual(weekly.parse_brew(json.dumps(BREW)), [Finding("brew", "openssl@3", "CVE-1", "critical")])

    def test_brew_keeps_the_installed_version_when_given(self):
        data = {"findings": [{"formula": "git", "version": "2.55.0", "vulnerabilities": [{"id": "CVE-9", "severity": "high"}]}]}
        self.assertEqual(weekly.parse_brew(json.dumps(data)),
                         [Finding("brew", "git", "CVE-9", "high", "(version 2.55.0)", "2.55.0")])

    def test_brew_without_json_is_no_result(self):
        self.assertIsNone(weekly.parse_brew("Error: unknown command"))
        self.assertIsNone(weekly.parse_brew("{}"))

    def test_vulnxscan_keeps_version_and_scanners(self):
        self.assertEqual(
            weekly.parse_vulnxscan(NIX_CSV),
            [Finding("nix", "redis", "CVE-10", "critical", "(cvss 9.8, version 7.0, grype+osv+vulnix)",
                     "7.0", ("grype", "osv", "vulnix"))],
        )
        self.assertIsNone(weekly.parse_vulnxscan(""))
        self.assertEqual(weekly.parse_vulnxscan(CSV_HEADER), [])

    def test_vulnxscan_vulnix_only(self):
        [f] = weekly.parse_vulnxscan(CSV_HEADER + '"CVE-5","u","git","2.55.0","7.5","0","","1","1","x"\n')
        self.assertEqual(f.scanners, ("vulnix",))
        self.assertEqual(f.detail, "(cvss 7.5, version 2.55.0, vulnix)")
        self.assertTrue(weekly.is_unconfirmed(f))

    def test_osv_scores(self):
        self.assertEqual(weekly.parse_osv(json.dumps(OSV)), [Finding("osv", "requests", "GHSA-1", "high")])
        self.assertIsNone(weekly.parse_osv("not json"))
        self.assertEqual(weekly.parse_osv("{}"), [])

    def test_cvss_bands(self):
        self.assertIsNone(weekly.severity_from_cvss(6.9))
        self.assertEqual(weekly.severity_from_cvss(7.0), "high")
        self.assertEqual(weekly.severity_from_cvss(9.0), "critical")


class Unconfirmed(unittest.TestCase):
    def test_only_nix_findings_vulnix_alone_matched(self):
        self.assertTrue(weekly.is_unconfirmed(nix("git", "C", scanners=("vulnix",))))
        self.assertFalse(weekly.is_unconfirmed(nix("git", "C", scanners=("grype", "vulnix"))))
        self.assertFalse(weekly.is_unconfirmed(nix("git", "C", scanners=("osv",))))
        self.assertFalse(weekly.is_unconfirmed(nix("git", "C", scanners=())))
        self.assertFalse(weekly.is_unconfirmed(Finding("brew", "git", "C", "high")))


class Ignores(unittest.TestCase):
    def test_matches_by_id_and_package_name(self):
        entry = ignore("shellcheck", "CVE-1")
        self.assertTrue(entry.matches(nix("ShellCheck", "CVE-1")))
        self.assertTrue(entry.matches(Finding("brew", "shellcheck", "CVE-1", "high")))
        self.assertFalse(entry.matches(nix("shellcheck", "CVE-2")))
        self.assertFalse(entry.matches(nix("shellcheck-extras", "CVE-1")))
        self.assertTrue(ignore("openssl", "CVE-3").matches(Finding("brew", "openssl@3", "CVE-3", "high")))

    def test_hidden_findings_are_counted(self):
        kept, hidden, review = weekly.apply_ignores(
            [nix("git", "CVE-1"), nix("git", "CVE-2"), Finding("brew", "git", "CVE-1", "high")],
            [ignore("git", "CVE-1")], TODAY)
        self.assertEqual(kept, [nix("git", "CVE-2")])
        self.assertEqual(hidden, 2)
        self.assertEqual(review, [])

    def test_expired_entries_stop_hiding_and_are_listed(self):
        entries = [ignore("git", "CVE-1", expires=date(2026, 12, 25)), ignore("zlib", "CVE-7", expires=date(2026, 12, 1))]
        kept, hidden, review = weekly.apply_ignores([nix("git", "CVE-1")], entries, TODAY)
        self.assertEqual(kept, [nix("git", "CVE-1")])
        self.assertEqual(hidden, 0)
        self.assertEqual(review, ["git CVE-1: expired 2026-12-25", "zlib CVE-7: expired 2026-12-01"])

    def test_the_expiry_day_still_hides(self):
        _, hidden, review = weekly.apply_ignores([nix("git", "CVE-1")], [ignore("git", "CVE-1", expires=TODAY)], TODAY)
        self.assertEqual((hidden, review), (1, []))

    def test_until_version(self):
        entry = ignore("unbound", "CVE-1", until_version="1.26.1")
        _, hidden, review = weekly.apply_ignores([nix("unbound", "CVE-1", version="1.25.2")], [entry], TODAY)
        self.assertEqual((hidden, review), (1, []))
        kept, hidden, review = weekly.apply_ignores([nix("unbound", "CVE-1", version="1.26.3")], [entry], TODAY)
        self.assertEqual((len(kept), hidden), (1, 0))
        self.assertEqual(review, ["unbound CVE-1: installed 1.26.3 reached until_version 1.26.1"])

    def test_version_key(self):
        self.assertLess(weekly.version_key("10.0"), weekly.version_key("10.5p1"))
        self.assertLess(weekly.version_key("7.1.2-29"), weekly.version_key("7.1.2-38"))

    def test_load(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "cve-ignore.toml"
            errors = []
            self.assertEqual(weekly.load_ignores(path, errors), [])
            self.assertEqual(errors, [])

            path.write_text('[[ignore]]\nid = "CVE-1"\npackage = "git"\nreason = "r"\nevidence_url = "u"\n'
                            'added = 2026-12-26\nexpires = "2027-01-31"\nuntil_version = "2.55.1"\n'
                            '[[ignore]]\nid = "CVE-2"\n')
            entries = weekly.load_ignores(path, errors)
            self.assertEqual(entries, [Ignore("CVE-1", "git", "r", "u", date(2026, 12, 26), date(2027, 1, 31), "2.55.1")])
            self.assertEqual(len(errors), 1)
            self.assertIn("entry 2 skipped", errors[0])

            path.write_text("not = [toml")
            errors = []
            self.assertEqual(weekly.load_ignores(path, errors), [])
            self.assertIn("cve-ignore.toml: unreadable", errors[0])


class SeedFile(unittest.TestCase):
    """The shipped cve-ignore.toml hides the triage's 18 false-positive keys."""

    FALSE_POSITIVES = [
        ("ShellCheck", "CVE-2021-28794"), ("shellcheck", "CVE-2021-28794"),
        ("git", "CVE-2022-30947"), ("git", "CVE-2022-36882"), ("git", "CVE-2022-36883"),
        ("redis", "CVE-2022-0543"), ("redis", "CVE-2022-3734"), ("typescript", "CVE-2020-1416"),
        ("openssh", "CVE-2023-51767"), ("openssh", "CVE-2026-3497"), ("openssh", "CVE-2026-123158"),
        ("zlib", "CVE-2026-27820"),
        ("gnutls", "CVE-2025-32990"), ("gnutls", "CVE-2026-33845"), ("gnutls", "CVE-2026-3833"),
        ("imagemagick", "CVE-2014-9826"), ("imagemagick", "CVE-2017-5506"), ("imagemagick", "CVE-2026-108693"),
    ]

    def test_parses_with_every_field(self):
        errors = []
        entries = weekly.load_ignores(weekly.IGNORE_FILE, errors)
        self.assertEqual(errors, [])
        self.assertEqual(len(entries), 17)
        for e in entries:
            self.assertTrue(e.reason and e.evidence_url.startswith("https://"), e)
            self.assertLess(e.added, e.expires, e)

    def test_hides_the_18_false_positives_and_nothing_real(self):
        entries = weekly.load_ignores(weekly.IGNORE_FILE, [])
        findings = [nix(p, i) for p, i in self.FALSE_POSITIVES]
        real = [nix("git", "CVE-2026-111760"), nix("unbound", "CVE-2026-131913"), nix("openssl", "CVE-2026-84782")]
        kept, hidden, review = weekly.apply_ignores(findings + real, entries, TODAY)
        self.assertEqual(hidden, 18)
        self.assertEqual(kept, real)
        self.assertEqual(review, [])


class Grouping(unittest.TestCase):
    def test_brew_and_nix_copies_are_one_advisory(self):
        brew = Finding("brew", "openssl@3", "CVE-1", "high", "(version 3.6.3)", "3.6.3")
        nix_copy = nix("openssl", "CVE-1", "critical", version="3.6.3")
        [advisory] = weekly.group([nix_copy, brew])
        self.assertEqual(advisory.keys, {"brew openssl@3 CVE-1", "nix openssl CVE-1"})
        self.assertEqual(advisory.line(),
                         "brew+nix openssl@3/openssl CVE-1 critical brew: (version 3.6.3); nix: (v 3.6.3)")

    def test_one_copy_keeps_its_own_line_and_repeats_drop(self):
        f = nix("redis", "CVE-10")
        [advisory] = weekly.group([f, f])
        self.assertEqual(advisory.line(), f.line())
        self.assertEqual(len(weekly.group([nix("redis", "CVE-10"), nix("redis", "CVE-11")])), 2)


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
        ranked = weekly.rank(weekly.group([a, b, a]), {"redis-server"})
        self.assertEqual([weekly.ranked_line(f, hit) for f, hit in ranked],
                         ["LISTENING nix redis CVE-1 critical", "nix curl CVE-2 high"])

    def test_key_ignores_the_score(self):
        self.assertEqual(Finding("nix", "p", "C", "high", "(cvss 7)").key,
                         Finding("nix", "p", "C", "critical", "(cvss 9)").key)


class Row(unittest.TestCase):
    RANKED = [one(Finding("nix", "redis", "CVE-1", "critical"), True), one(Finding("brew", "x", "CVE-2", "high"))]

    def test_baseline(self):
        title, body = weekly.compose_row(None, scan(self.RANKED), "r.md", "h")
        self.assertEqual(title, "Security scan baseline on h")
        self.assertIn("New high or critical findings (2 findings), listening packages first:", body)
        self.assertIn("LISTENING nix redis CVE-1 critical", body)

    def test_nothing_new_is_silent(self):
        self.assertIsNone(weekly.compose_row(["nix redis CVE-1", "brew x CVE-2"], scan(self.RANKED), "r", "h"))

    def test_only_new_findings_are_listed(self):
        title, body = weekly.compose_row(["nix redis CVE-1"], scan(self.RANKED), "r", "h")
        self.assertEqual(title, "Security scan: new high/critical findings on h")
        self.assertIn("brew x CVE-2 high", body)
        self.assertNotIn("redis", body)

    def test_a_grouped_advisory_with_a_known_copy_is_not_new(self):
        grouped = Advisory((Finding("brew", "openssl@3", "CVE-1", "high"), Finding("nix", "openssl", "CVE-1", "high")))
        self.assertIsNone(weekly.compose_row(["nix openssl CVE-1"], scan([(grouped, False)]), "r", "h"))

    def test_scanner_error_alone_sends_a_row(self):
        title, body = weekly.compose_row(["nix redis CVE-1", "brew x CVE-2"],
                                         scan(self.RANKED, errors=["brew vulns: no result (boom)"]), "r", "h")
        self.assertEqual(title, "Security scan: a scanner failed on h")
        self.assertIn("brew vulns: no result (boom)", body)

    def test_says_how_many_and_how_many_are_shown(self):
        ranked = [one(Finding("nix", f"p{i:03}", f"CVE-{i}", "high")) for i in range(122)]
        _, body = weekly.compose_row(None, scan(ranked), "r", "h")
        self.assertIn("(122 findings, first 50 shown)", body)
        self.assertEqual(len([l for l in body.splitlines() if l.startswith("nix p")]), 50)

    def test_hidden_unconfirmed_and_review_are_mentioned_not_listed(self):
        unconfirmed = [one(nix("zstd", "CVE-9", scanners=("vulnix",)))]
        _, body = weekly.compose_row(None, scan(self.RANKED, unconfirmed, 18, ["git CVE-1: expired 2027-06-26"]), "r", "h")
        self.assertIn("Not in this row: 18 hidden by cve-ignore.toml, 1 unconfirmed (vulnix only).", body)
        self.assertNotIn("zstd", body)
        self.assertIn("cve-ignore.toml entries to review:\ngit CVE-1: expired 2027-06-26", body)

    def test_a_failed_scanner_is_in_the_title_even_with_new_findings(self):
        title, body = weekly.compose_row(["nix redis CVE-1"], scan(self.RANKED, errors=["e"], failed=["nix"]), "r", "h")
        self.assertEqual(title, "Security scan: new high/critical findings on h (vulnxscan failed)")
        self.assertIn("High or critical findings: 2 + unknown: vulnxscan failed", body)

    def test_a_failed_scanner_alone_names_it(self):
        title, _ = weekly.compose_row(["nix redis CVE-1", "brew x CVE-2"],
                                      scan(self.RANKED, errors=["e"], failed=["nix"]), "r", "h")
        self.assertEqual(title, "Security scan on h (vulnxscan failed)")

    def test_several_failed_scanners_in_scanner_order(self):
        failed = scan(failed=["osv", "brew", "nix"])
        self.assertEqual(weekly.headline(failed),
                         "High or critical findings: 0 + unknown: brew vulns, vulnxscan and osv-scanner failed")

    def test_report_headline_with_a_failed_scanner(self):
        text = weekly.render_report("2026-12-28", scan(self.RANKED, errors=["e"], failed=["nix"]))
        self.assertIn("High or critical findings: 2 + unknown: vulnxscan failed\n", text)

    def test_keys_of_a_failed_source_are_kept(self):
        old = ["nix redis CVE-1", "nix zlib CVE-3", "brew gone CVE-4", "osv requests GHSA-1"]
        ranked = [one(Finding("brew", "x", "CVE-2", "high"))]
        self.assertEqual(weekly.keys_to_save(old, scan(ranked, failed=["nix"])),
                         ["brew x CVE-2", "nix redis CVE-1", "nix zlib CVE-3"])
        self.assertEqual(weekly.keys_to_save(old, scan(ranked)), ["brew x CVE-2"])
        self.assertEqual(weekly.keys_to_save(None, scan(ranked, failed=["nix"])), ["brew x CVE-2"])

    def test_report(self):
        unconfirmed = [one(nix("zstd", "CVE-9", scanners=("vulnix",)))]
        text = weekly.render_report("2026-12-25", scan(self.RANKED, unconfirmed, 3, ["git CVE-1: expired x"], ["e1"]))
        self.assertIn("High or critical findings: 2\nHidden by cve-ignore.toml: 3\nUnconfirmed (vulnix only): 1", text)
        self.assertIn("## Scanner errors\n\n- e1", text)
        self.assertIn("## cve-ignore.toml entries to review\n\n- git CVE-1: expired x", text)
        self.assertIn("- LISTENING nix redis CVE-1 critical", text)
        self.assertIn("## Unconfirmed: only vulnix matched, no grype or OSV match\n\n- nix zstd CVE-9 high", text)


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
            "CVE_IGNORE": str(fix / "cve-ignore.toml"),
            "BREW": write_stub(bin_dir, "brew", "print((fix / 'brew.json').read_text())\nsys.exit(1)"),
            "VULNXSCAN": write_stub(bin_dir, "vulnxscan", VULNXSCAN_STUB),
            "SCAN_RETRY_SECONDS": "0",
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

    def test_ignored_and_vulnix_only_findings_stay_out_of_the_row(self):
        (self.fix / "cve-ignore.toml").write_text(
            '[[ignore]]\nid = "CVE-1"\npackage = "openssl"\nreason = "r"\nevidence_url = "u"\n'
            'added = 2026-01-01\nexpires = 2999-01-01\n')
        (self.fix / "vulns.csv").write_text(NIX_CSV + '"CVE-30","u","git","2.55.0","7.5","0","0","1","1","x"\n')
        self.run_weekly()
        body = sent_rows(self.root)[0]["body"]
        self.assertNotIn("openssl", body)
        self.assertNotIn("CVE-30", body)
        self.assertIn("Not in this row: 1 hidden by cve-ignore.toml, 1 unconfirmed (vulnix only).", body)
        [report] = (self.root / "state/reports").glob("weekly-*.md")
        self.assertIn("## Unconfirmed: only vulnix matched, no grype or OSV match\n\n- nix git CVE-30 high", report.read_text())
        keys = (self.root / "state/weekly-keys.txt").read_text().splitlines()
        self.assertNotIn("nix git CVE-30", keys)
        self.assertNotIn("brew openssl@3 CVE-1", keys)

        # Once grype agrees, the finding is confirmed and new.
        (self.fix / "vulns.csv").write_text(NIX_CSV + '"CVE-30","u","git","2.55.0","7.5","1","0","1","2","x"\n')
        self.run_weekly()
        rows = sent_rows(self.root)
        self.assertEqual(len(rows), 2)
        self.assertIn("nix git CVE-30 high (cvss 7.5, version 2.55.0, grype+vulnix)", rows[-1]["body"])

    def test_brew_and_nix_copies_send_one_line(self):
        (self.fix / "vulns.csv").write_text(NIX_CSV + '"CVE-1","u","openssl","3.6.3","9.1","1","1","0","2","x"\n')
        self.run_weekly()
        body = sent_rows(self.root)[0]["body"]
        self.assertIn("brew+nix openssl@3/openssl CVE-1 critical", body)
        self.assertEqual(body.count("CVE-1 "), 1)

    def test_a_broken_ignore_file_is_reported(self):
        (self.fix / "cve-ignore.toml").write_text("[[ignore]\n")
        self.run_weekly()
        self.assertIn("cve-ignore.toml: unreadable", sent_rows(self.root)[0]["body"])

    def test_failing_scanner_is_reported(self):
        self.run_weekly()
        (self.fix / "brew.json").write_text("Error: vulns is not a brew command")
        self.run_weekly()
        rows = sent_rows(self.root)
        self.assertEqual(len(rows), 2)
        self.assertIn("brew vulns: no result", rows[-1]["body"])

    def test_a_failed_vulnxscan_is_unknown_and_keeps_its_keys(self):
        """The 12-28 case: vulnxscan times out twice. The row says the count
        is incomplete, and the nix keys survive, so the next good run is
        silent instead of flagging every nix finding as new."""
        self.run_weekly()
        keys = self.root / "state/weekly-keys.txt"
        self.assertIn("nix redis CVE-10", keys.read_text().splitlines())

        (self.fix / "vulnx-fails").write_text("2")
        (self.fix / "vulnx-calls").unlink()
        self.assertEqual(self.run_weekly(), 0)
        self.assertEqual((self.fix / "vulnx-calls").read_text(), "2")
        rows = sent_rows(self.root)
        self.assertEqual(len(rows), 2)
        self.assertTrue(rows[-1]["summary"].endswith("(vulnxscan failed)"))
        self.assertIn("High or critical findings: 2 + unknown: vulnxscan failed", rows[-1]["body"])
        self.assertIn("vulnxscan: no result after a retry (ReadTimeout: api.osv.dev)", rows[-1]["body"])
        [report] = (self.root / "state/reports").glob("weekly-*.md")
        self.assertIn("High or critical findings: 2 + unknown: vulnxscan failed\n", report.read_text())
        saved = keys.read_text().splitlines()
        self.assertIn("nix redis CVE-10", saved)
        self.assertIn("brew openssl@3 CVE-1", saved)

        self.run_weekly()
        self.assertEqual(len(sent_rows(self.root)), 2)

    def test_one_vulnxscan_miss_is_retried_and_not_reported(self):
        self.run_weekly()
        (self.fix / "vulnx-fails").write_text("1")
        self.run_weekly()
        self.assertEqual(len(sent_rows(self.root)), 1)
        [report] = (self.root / "state/reports").glob("weekly-*.md")
        self.assertNotIn("unknown", report.read_text())

    def test_failed_notify_keeps_keys(self):
        (self.fix / "rig-fails").write_text("")
        self.assertEqual(self.run_weekly(), 1)
        self.assertFalse((self.root / "state/weekly-keys.txt").exists())


if __name__ == "__main__":
    unittest.main()
