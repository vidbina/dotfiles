import contextlib
import io
import os
import re
import tempfile
import unittest
from pathlib import Path

import common
import secreport
from testsupport import mode_of, write_stub

DAILY = [
    "tcp sshd all 22",
    "check root-listeners: ok",
    "check firewall: ok",
    "check firewall-stealth: FAIL (off)",
    "check screen-lock: ok",
    "check auto-update: ok",
    "check firewall-skydive /a/Skydive: ok",
    "check computer-use-process: ok",
    "check computer-use-socket: ok",
    "check security-agent-plugins: ok",
    "info chatgpt-version: 1.2",
]


class Fixture(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = self.root = Path(self.tmp.name)
        (root / "bin").mkdir()
        (root / "fix").mkdir()
        (root / "monthly").mkdir()
        self.state = root / "state"
        self.env = {
            "HOME": str(root / "home"),
            "SECURITY_WATCH_STATE": str(self.state),
            "SECURITY_WATCH_MONTHLY": str(root / "monthly"),
            "OPEN": write_stub(root / "bin", "open", "(fix / 'opened').write_text(args[0])"),
        }

    def tearDown(self):
        self.tmp.cleanup()

    def sections(self):
        return {s.key: s for s in secreport.collect(self.env)}


class Collect(Fixture):
    def test_nothing_has_run_yet(self):
        for section in self.sections().values():
            self.assertIsNone(section.ran, section.key)
            self.assertEqual(secreport.status_of(section), ("none", "no run yet"))

    def test_daily_result_splits_into_host_watch_and_ports(self):
        common.record_run(common.state_dir(self.env), "daily", DAILY)
        sections = self.sections()
        self.assertEqual(sections["host"].lines, DAILY[2:6])
        self.assertEqual(sections["watch"].lines, DAILY[6:])
        self.assertEqual(sections["ports"].lines, DAILY[:2])
        self.assertEqual(secreport.status_of(sections["host"]), ("fail", "1 to look at"))
        self.assertEqual(secreport.status_of(sections["watch"]), ("ok", "ok"))
        self.assertFalse(sections["host"].has_previous)

    def test_changes_are_per_section(self):
        state = common.state_dir(self.env)
        common.record_run(state, "daily", DAILY)
        common.record_run(state, "daily", [line.replace("stealth: FAIL (off)", "stealth: ok") for line in DAILY])
        sections = self.sections()
        self.assertEqual(sections["host"].added, ["check firewall-stealth: ok"])
        self.assertEqual(sections["host"].removed, ["check firewall-stealth: FAIL (off)"])
        self.assertEqual((sections["watch"].added, sections["watch"].removed), ([], []))
        self.assertTrue(sections["watch"].has_previous)

    def test_an_unchanged_run_keeps_the_previous_change(self):
        state = common.state_dir(self.env)
        common.record_run(state, "weekly", ["a"])
        common.record_run(state, "weekly", ["a", "b"])
        common.record_run(state, "weekly", ["a", "b"])
        self.assertEqual((common.runs_dir(state) / "weekly-previous.txt").read_text(), "a\n")
        self.assertEqual(mode_of(common.runs_dir(state)), 0o700)
        self.assertEqual(mode_of(common.runs_dir(state) / "weekly-latest.txt"), 0o600)

    def test_weekly_counts_every_finding_and_links_the_reports(self):
        state = common.state_dir(self.env)
        for date in ("2026-12-14", "2026-12-21"):
            common.write_file(state / "reports" / f"weekly-{date}.md", "# r\n", 0o600)
        common.record_run(state, "weekly", ["error osv-scanner: no result (x)", "LISTENING brew openssl CVE-1 high", "nix zlib CVE-2 critical"])
        weekly = self.sections()["weekly"]
        self.assertEqual(secreport.status_of(weekly), ("fail", "3 to look at"))
        self.assertEqual([p.name for p in weekly.raw[:2]], ["weekly-2026-12-21.md", "weekly-2026-12-14.md"])

    def test_mscp_reads_the_root_jobs_folder(self):
        monthly = self.root / "monthly"
        (monthly / "mscp-2026-11.txt").write_text("os_firewall_enable passed\nos_sudo_timeout failed\n")
        (monthly / "mscp-2026-12.txt").write_text("os_firewall_enable passed\nos_sudo_timeout passed\n")
        (monthly / "mscp-latest.summary").write_text("mscp 2026-12-01 exit=0 0 report=r\n")
        mscp = self.sections()["mscp"]
        self.assertEqual(mscp.lines[0], "mscp 2026-12-01 exit=0 0 report=r")
        self.assertEqual(mscp.added, ["os_sudo_timeout passed"])
        self.assertEqual(mscp.removed, ["os_sudo_timeout failed"])
        self.assertEqual([p.name for p in mscp.raw], ["mscp-2026-12.txt", "mscp-2026-11.txt"])

    def test_knockknock_shows_its_summary_first(self):
        state = common.state_dir(self.env)
        common.write_file(state / "knockknock-latest.summary", "knockknock 2026-12-01 FAILED (not installed)\n", 0o600)
        common.record_run(state, "knockknock", ["FAILED (KnockKnock not installed)"])
        knockknock = self.sections()["knockknock"]
        self.assertEqual(knockknock.lines[0], "knockknock 2026-12-01 FAILED (not installed)")
        self.assertEqual(secreport.status_of(knockknock)[0], "fail")


class Render(Fixture):
    def page(self):
        state = common.state_dir(self.env)
        common.record_run(state, "daily", DAILY)
        common.record_run(state, "daily", DAILY + ["tcp <script>alert(1)</script> all 80"])
        return secreport.render(secreport.collect(self.env), "host&co", 0)

    def test_the_page_fetches_nothing_and_runs_nothing(self):
        page = self.page()
        self.assertIn('http-equiv="Content-Security-Policy"', page)
        self.assertIn("default-src 'none'", page)
        self.assertNotIn("<script", page.lower())
        self.assertNotRegex(page, r"(src|href)=\"(https?:)?//")
        self.assertNotIn("http://", page)
        self.assertNotIn("https://", page)
        self.assertNotRegex(page, r"@import|url\(")

    def test_values_are_escaped(self):
        page = self.page()
        self.assertIn("tcp &lt;script&gt;alert(1)&lt;/script&gt; all 80", page)
        self.assertIn("Security checks: host&amp;co", page)

    def test_shows_changes_and_links_raw_output_with_file_urls(self):
        page = self.page()
        self.assertIn("Changed since the previous run", page)
        self.assertIn("+ tcp &lt;script&gt;", page)
        links = re.findall(r'href="([^"#][^"]*)"', page)
        self.assertTrue(links)
        for link in links:
            self.assertTrue(link.startswith("file:///"), link)

    def test_long_results_are_cut_with_a_pointer_to_the_raw_output(self):
        lines = [f"line {i}" for i in range(secreport.SHOW_LINES + 5)]
        self.assertIn("… 5 more lines in the raw output", secreport.pre(lines))


class Main(Fixture):
    def run_main(self, argv):
        out, err = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
            code = secreport.main(argv, self.env)
        return code, out.getvalue(), err.getvalue()

    def test_writes_a_private_page_and_opens_it(self):
        code, out, _ = self.run_main([])
        self.assertEqual(code, 0)
        page = self.state / "report/index.html"
        self.assertEqual(out.strip(), str(page))
        self.assertEqual(mode_of(page), 0o600)
        self.assertEqual(mode_of(page.parent), 0o700)
        self.assertEqual(mode_of(self.state), 0o700)
        self.assertEqual((self.root / "fix/opened").read_text(), str(page))

    def test_no_open(self):
        code, _, _ = self.run_main(["--no-open"])
        self.assertEqual(code, 0)
        self.assertFalse((self.root / "fix/opened").exists())

    def test_bad_arguments(self):
        code, _, err = self.run_main(["--serve"])
        self.assertEqual(code, 2)
        self.assertIn("usage: secreport", err)

    def test_a_failed_write_never_raises_into_the_job(self):
        state = common.state_dir(self.env)
        (state / "report").write_text("a file where the folder should be")
        with contextlib.redirect_stderr(io.StringIO()) as err:
            self.assertIsNone(secreport.regenerate(self.env))
        self.assertIn("could not write the report", err.getvalue())


if __name__ == "__main__":
    unittest.main()
