import contextlib
import io
import json
import os
import plistlib
import tempfile
import time
import unittest
from pathlib import Path

import daily
import listeners
import unlock_path
from test_unlock_path import SCREENSAVER, SECURITY_STUB, FakeTerminal
from testsupport import RIG_STUB, mode_of, sent_rows, write_stub

TCP = """\
COMMAND  PID USER FD TYPE DEVICE SIZE/OFF NODE NAME
ControlCenter 1 me 9u IPv4 0x1 0t0 TCP *:7000 (LISTEN)
postgres 2 me 7u IPv4 0x2 0t0 TCP 127.0.0.1:5432 (LISTEN)
Chrome 3 me 20u IPv4 0x3 0t0 TCP *:51234 (LISTEN)
"""
UDP = "COMMAND PID USER FD TYPE DEVICE SIZE/OFF NODE NAME\n"

FIREWALL_STUB = """
if args[0] == "--getglobalstate":
    print("Firewall is disabled. (State = 0)" if (fix / "firewall-off").exists() else "Firewall is enabled. (State = 1)")
elif args[0] == "--getstealthmode":
    print("Firewall stealth mode is off" if (fix / "stealth-off").exists() else "Firewall stealth mode is on")
elif args[0] == "--listapps":
    # fix/listapps.json lists the entries' paths; fix/unblocked makes them all Allow.
    paths = json.loads((fix / "listapps.json").read_text())
    print(f"Total number of apps = {len(paths)} ")
    for n, path in enumerate(paths, start=1):
        print(f"{n} : {path} ")
        print("             (" + ("Allow" if (fix / "unblocked").exists() else "Block") + " incoming connections)")
else:
    # --getappblocked answers by path; the check must not rely on it (VID-859).
    print(f"The application {args[-1]} is permitted")
"""
# sysadminctl writes its answer to stderr.
SYSADMINCTL_STUB = """
delay = (fix / "lock-delay").read_text() if (fix / "lock-delay").exists() else "immediate"
print(f"2026-12-25 sysadminctl[1:2] screenLock delay is {delay}", file=sys.stderr)
"""
UPDATES_ON = {key: True for key in daily.AUTO_UPDATE_KEYS}


class Checks(unittest.TestCase):
    def test_root_listener_file(self):
        self.assertEqual(daily.root_listeners_check(True, 3600), "ok")
        self.assertIn("older than 26h", daily.root_listeners_check(True, 27 * 3600))
        self.assertIn("missing", daily.root_listeners_check(False, 0))

    def test_firewall(self):
        self.assertTrue(daily.firewall_check("/x", False, None).endswith("n/a (absent)"))
        self.assertTrue(daily.firewall_check("/x", True, "/x").endswith(": ok"))
        self.assertTrue(daily.firewall_check("/y", True, "/x").endswith(": ok (shares the entry of /x)"))
        self.assertIn("FAIL", daily.firewall_check("/x", True, None))

    def test_global_firewall_and_stealth(self):
        self.assertEqual(daily.firewall_global_check("Firewall is enabled. (State = 1)"), "check firewall: ok")
        self.assertEqual(daily.firewall_global_check("Firewall is enabled. (State = 2)"), "check firewall: ok")
        self.assertEqual(daily.firewall_global_check("Firewall is disabled. (State = 0)"), "check firewall: FAIL (off)")
        self.assertIn("unknown", daily.firewall_global_check(""))
        self.assertEqual(daily.stealth_check("Firewall stealth mode is on"), "check firewall-stealth: ok")
        self.assertEqual(daily.stealth_check("Stealth mode enabled"), "check firewall-stealth: ok")
        self.assertEqual(daily.stealth_check("Firewall stealth mode is off"), "check firewall-stealth: FAIL (off)")

    def test_screen_lock(self):
        self.assertEqual(daily.screen_lock_check("sysadminctl[1] screenLock delay is immediate"), "check screen-lock: ok")
        self.assertEqual(daily.screen_lock_check("screenLock delay is 5 seconds"), "check screen-lock: FAIL (delay 5 seconds)")
        self.assertEqual(daily.screen_lock_check("screenLock is off"), "check screen-lock: FAIL (off)")
        self.assertEqual(daily.screen_lock_check("Error: no permission"), "check screen-lock: unknown (Error: no permission)")

    def test_auto_update(self):
        self.assertEqual(daily.auto_update_check(dict(UPDATES_ON)), "check auto-update: ok")
        self.assertEqual(
            daily.auto_update_check({**UPDATES_ON, "AutomaticDownload": False, "ConfigDataInstall": 1}),
            "check auto-update: FAIL (AutomaticDownload ConfigDataInstall not on)",
        )
        self.assertIn("unreadable", daily.auto_update_check(None))

    def test_auto_update_automatic_check_absent_0_and_1(self):
        absent = {k: v for k, v in UPDATES_ON.items() if k != "AutomaticCheckEnabled"}
        self.assertEqual(daily.auto_update_check(absent), "check auto-update: ok")
        self.assertEqual(daily.auto_update_check({**UPDATES_ON, "AutomaticCheckEnabled": 1}), "check auto-update: ok")
        for off in (0, False):
            self.assertEqual(daily.auto_update_check({**UPDATES_ON, "AutomaticCheckEnabled": off}),
                             "check auto-update: FAIL (AutomaticCheckEnabled not on)")
        self.assertIn("AutomaticCheckEnabled not on",
                      daily.auto_update_check({**UPDATES_ON, "AutomaticCheckEnabled": "yes"}))
        # The other keys stay strict: absent is off.
        no_download = {k: v for k, v in UPDATES_ON.items() if k != "AutomaticDownload"}
        self.assertIn("AutomaticDownload not on", daily.auto_update_check(no_download))

    def test_chatgpt_version(self):
        with tempfile.TemporaryDirectory() as tmp:
            plist = Path(tmp) / "Info.plist"
            self.assertEqual(daily.chatgpt_version(plist), "absent")
            plist.write_bytes(plistlib.dumps({"CFBundleShortVersionString": "1.2"}))
            self.assertEqual(daily.chatgpt_version(plist), "1.2")
            plist.write_text("not a plist")
            self.assertEqual(daily.chatgpt_version(plist), "absent")


class Report(unittest.TestCase):
    OLD = ["tcp a loopback 1", "check x: ok"]

    def test_baseline(self):
        summary, body = daily.compose_report(None, ["tcp a all 1", "check x: FAIL (y)"], "host")
        self.assertEqual(summary, "Security watch baseline recorded on host")
        self.assertIn("check x: FAIL (y)", body)

    def test_unchanged_is_silent(self):
        self.assertIsNone(daily.compose_report(self.OLD, list(self.OLD), "host"))

    def test_change_lists_fails_new_listeners_and_diff(self):
        new = ["tcp a loopback 1", "tcp b all 22", "udp c loopback 9", "check x: FAIL (y)"]
        summary, body = daily.compose_report(self.OLD, new, "host")
        self.assertEqual(summary, "Security watch: change on host")
        new_section = body.split("Listeners beyond loopback that are new:\n")[1].split("\n\n")[0]
        self.assertEqual(new_section, "tcp b all 22")
        self.assertIn("< check x: ok", body)
        self.assertIn("> check x: FAIL (y)", body)

    def test_no_fails_and_no_new_listeners_say_none(self):
        _, body = daily.compose_report(self.OLD, ["tcp a loopback 1", "check x: ok", "info v: 2"], "h")
        self.assertIn("Failing checks now:\n(none)", body)
        self.assertIn("Listeners beyond loopback that are new:\n(none)", body)


class DailyRun(unittest.TestCase):
    """main() against stub tools, a temp HOME and a fake rig."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = self.root = Path(self.tmp.name)
        for d in ("bin", "fix/rights", "home", "monthly", "plugins", "app/Contents"):
            (root / d).mkdir(parents=True)
        self.socket_dir = root / "cua"
        self.socket_dir.mkdir()
        self.socket_dir.chmod(0o700)
        self.fix = root / "fix"
        (self.fix / "tcp").write_text(TCP)
        (self.fix / "udp").write_text(UDP)
        self.set_version("1.0")
        self.skydive = root / "home/.codex/Skydive"
        self.skydive.parent.mkdir(parents=True)
        self.skydive.write_text("")
        (self.fix / "listapps.json").write_text(json.dumps(["/usr/libexec/rapportd", str(self.skydive)]))
        bin_dir = root / "bin"
        self.root_file = root / "monthly/listeners.txt"
        self.env = {
            "HOME": str(root / "home"),
            "SECURITY_WATCH_STATE": str(root / "state"),
            "SECURITY_WATCH_MONTHLY": str(root / "monthly"),
            "LSOF": write_stub(bin_dir, "lsof", "print((fix / ('tcp' if '-iTCP' in args else 'udp')).read_text(), end='')"),
            "SOCKETFILTERFW": write_stub(bin_dir, "socketfilterfw", FIREWALL_STUB),
            "SYSADMINCTL": write_stub(bin_dir, "sysadminctl", SYSADMINCTL_STUB),
            "SOFTWAREUPDATE_PLIST": str(root / "SoftwareUpdate.plist"),
            "RIG": write_stub(bin_dir, "rig", RIG_STUB),
            "CHATGPT_APP": str(root / "app"),
            "SKYDIVE_BINS": f"{self.skydive}:{root}/absent/Skydive",
            "SECURITY": write_stub(bin_dir, "security", SECURITY_STUB),
            "UNLOCK_RIGHTS": "system.login.screensaver",
            "PLUGINS_DIR": str(root / "plugins"),
            "CUA_SOCK_DIR": str(self.socket_dir),
        }
        self.state = root / "state"
        self.set_right(SCREENSAVER)
        self.set_updates(UPDATES_ON)

    def set_right(self, definition):
        (self.fix / "rights/system.login.screensaver.plist").write_bytes(plistlib.dumps(definition))

    def owner_accepts(self):
        code = unlock_path.main(["accept"], self.env, FakeTerminal("accept\n"), FakeTerminal())
        self.assertEqual(code, 0)

    def set_updates(self, prefs):
        (self.root / "SoftwareUpdate.plist").write_bytes(plistlib.dumps(prefs))

    def tearDown(self):
        self.tmp.cleanup()

    def set_version(self, version):
        (self.root / "app/Contents/Info.plist").write_bytes(plistlib.dumps({"CFBundleShortVersionString": version}))

    def root_job(self):
        listeners.main([str(self.root_file)], self.env)

    def run_daily(self, root_job=True):
        if root_job:
            self.root_job()
        with contextlib.redirect_stderr(io.StringIO()):
            return daily.main(self.env)

    def assert_new_row(self, before, containing):
        rows = sent_rows(self.root)
        self.assertEqual(len(rows), before + 1, f"expected a row containing {containing!r}")
        self.assertIn(containing, rows[-1]["body"])
        return rows[-1]

    def assert_silent(self, before):
        self.assertEqual(len(sent_rows(self.root)), before)

    def test_baseline_then_silent_then_changes(self):
        self.assertEqual(self.run_daily(), 0)
        row = self.assert_new_row(0, "First run of the daily security watch")
        self.assertIn("--destination", row["args"])
        self.assertEqual(row["args"][row["args"].index("--destination") + 1], "operator-agent@kernel")
        self.assertEqual(row["args"][row["args"].index("--source") + 1], "security-watch@dotfiles")
        self.assertEqual(mode_of(self.state), 0o700)
        state = (self.state / "state.txt").read_text()
        self.assertIn("check root-listeners: ok", state)
        self.assertIn(f"check firewall-skydive {self.root}/absent/Skydive: n/a (absent)", state)
        self.assertIn("info chatgpt-version: 1.0", state)
        for check in ("firewall", "firewall-stealth", "screen-lock", "auto-update"):
            self.assertIn(f"check {check}: ok", state)

        self.run_daily()
        self.assert_silent(1)

        # An ephemeral port moving isn't a change.
        (self.fix / "tcp").write_text(TCP.replace("*:51234", "*:52345"))
        self.run_daily()
        self.assert_silent(1)

        # A new listener on every interface is.
        (self.fix / "tcp").write_text(TCP + "sshd 9 root 3u IPv4 0x9 0t0 TCP *:22 (LISTEN)\n")
        self.run_daily()
        row = self.assert_new_row(1, "Listeners beyond loopback that are new:\ntcp sshd all 22")

    def test_copies_sharing_one_firewall_entry_both_pass(self):
        # 12-27: both copies share the entry keyed to the ~/.codex path; the
        # ChatGPT copy has no entry of its own and --getappblocked calls it
        # "permitted". The check must report it ok, not FAIL it every day.
        chatgpt = self.root / "app/Contents/Resources/Skydive.app/Contents/MacOS/Skydive"
        chatgpt.parent.mkdir(parents=True)
        chatgpt.write_text("")
        self.env["SKYDIVE_BINS"] = f"{self.skydive}:{chatgpt}"
        self.run_daily()
        state = (self.state / "state.txt").read_text()
        self.assertIn(f"check firewall-skydive {self.skydive}: ok\n", state)
        self.assertIn(f"check firewall-skydive {chatgpt}: ok (shares the entry of {self.skydive})", state)
        self.assertNotIn("firewall-skydive", "".join(l for l in state.splitlines(True) if "FAIL" in l))

        (self.fix / "unblocked").write_text("")
        self.run_daily()
        state = (self.state / "state.txt").read_text()
        self.assertIn(f"check firewall-skydive {self.skydive}: FAIL", state)
        self.assertIn(f"check firewall-skydive {chatgpt}: FAIL", state)

    def test_helper_is_its_own_group(self):
        # 01-02 (VID-887): SkydiveHelper is signed com.openai.sky.dive.agent,
        # so Skydive's blocking entry says nothing about it. With no entry of
        # its own it fails; with one that blocks, it passes.
        helper = self.root / "home/.codex/SkydiveHelper"
        helper.write_text("")
        self.env["SKYDIVE_HELPER_BINS"] = f"{helper}:{self.root}/absent/SkydiveHelper"
        self.run_daily()
        state = (self.state / "state.txt").read_text()
        self.assertIn(f"check firewall-skydive {self.skydive}: ok\n", state)
        self.assertIn(f"check firewall-skydive {helper}: FAIL (incoming not blocked)", state)
        self.assertIn(f"check firewall-skydive {self.root}/absent/SkydiveHelper: n/a (absent)", state)

        (self.fix / "listapps.json").write_text(json.dumps([str(self.skydive), str(helper)]))
        self.run_daily()
        state = (self.state / "state.txt").read_text()
        self.assertIn(f"check firewall-skydive {helper}: ok\n", state)

    def test_helper_default_paths_sit_inside_each_skydive_copy(self):
        self.env.pop("SKYDIVE_HELPER_BINS", None)
        self.run_daily()
        state = (self.state / "state.txt").read_text()
        inside = "Skydive.app/Contents/SharedSupport/SkydiveHelper.app/Contents/MacOS/SkydiveHelper"
        self.assertIn(f"check firewall-skydive {self.root}/home/.codex/skydive/{inside}: n/a (absent)", state)
        self.assertIn(f"check firewall-skydive {self.root}/app/Contents/Resources/{inside}: n/a (absent)", state)

    def test_each_check_that_turns_bad_sends_a_row(self):
        self.run_daily()
        cases = [
            ("firewall", lambda: (self.fix / "firewall-off").write_text(""), "check firewall: FAIL (off)"),
            ("stealth", lambda: (self.fix / "stealth-off").write_text(""), "check firewall-stealth: FAIL (off)"),
            ("screen lock", lambda: (self.fix / "lock-delay").write_text("5 seconds"), "check screen-lock: FAIL (delay 5 seconds)"),
            ("auto-update", lambda: self.set_updates({**UPDATES_ON, "CriticalUpdateInstall": False}), "check auto-update: FAIL (CriticalUpdateInstall not on)"),
            ("unblocked", lambda: (self.fix / "unblocked").write_text(""), f"check firewall-skydive {self.skydive}: FAIL"),
            ("version", lambda: self.set_version("2.0"), "> info chatgpt-version: 2.0"),
            ("mscp", lambda: (self.root / "monthly/mscp-latest.summary").write_text("mscp 2026-12-01 exit=0 3 report=r\n"), "> info mscp 2026-12-01"),
            ("knockknock", lambda: (self.state / "knockknock-latest.summary").write_text("knockknock 2026-12-01 items=5 added=1 removed=0\n"), "> info knockknock 2026-12-01"),
        ]
        for count, (name, change, expected) in enumerate(cases, start=1):
            with self.subTest(name):
                change()
                self.run_daily()
                self.assert_new_row(count, expected)

    def test_unlock_path_without_a_baseline_fails_once_and_waits_for_the_owner(self):
        self.run_daily()
        self.assert_new_row(0, "check unlock-path: FAIL (no baseline yet")
        self.run_daily()
        self.assert_silent(1)
        self.assertFalse((self.state / unlock_path.BASELINE_NAME).exists())
        self.owner_accepts()
        self.run_daily()
        self.assert_new_row(1, "> check unlock-path: ok")

    def test_unlock_path_rows_only_for_real_changes(self):
        self.owner_accepts()
        self.run_daily()
        rows = 1
        self.assertIn("check unlock-path: ok", (self.state / "state.txt").read_text())
        baseline = (self.state / unlock_path.BASELINE_NAME).read_bytes()

        # Unchanged, then Computer Use running (its socket inside the folder),
        # then stopped, then the folder gone after a restart: no row at all.
        self.run_daily()
        self.assert_silent(rows)
        sock = self.socket_dir / "LockScreenLoginAuthorization.sock"
        sock.write_text("")
        self.run_daily()
        self.assert_silent(rows)
        sock.unlink()
        self.run_daily()
        self.assert_silent(rows)
        self.socket_dir.rmdir()
        self.run_daily()
        self.assert_silent(rows)
        self.socket_dir.mkdir()
        self.socket_dir.chmod(0o700)

        cases = [
            ("right", lambda: self.set_right({**SCREENSAVER, "rule": ["allow"]}),
             lambda: self.set_right(SCREENSAVER),
             "check unlock-path: FAIL (right system.login.screensaver changed)"),
            ("plugin", lambda: (self.root / "plugins/Evil.bundle").mkdir(),
             lambda: (self.root / "plugins/Evil.bundle").rmdir(),
             "check unlock-path: FAIL (plugin Evil.bundle added)"),
            ("socket folder", lambda: self.socket_dir.chmod(0o777),
             lambda: self.socket_dir.chmod(0o700),
             "check unlock-path: FAIL (socket folder was dir 0700"),
        ]
        for name, change, undo, expected in cases:
            with self.subTest(name):
                change()
                self.run_daily()
                rows += 1
                self.assert_new_row(rows - 1, expected)
                # It stays failing, quietly, and never accepts the change itself.
                self.run_daily()
                self.assert_silent(rows)
                self.assertEqual((self.state / unlock_path.BASELINE_NAME).read_bytes(), baseline)
                undo()
                self.run_daily()
                rows += 1
                self.assert_new_row(rows - 1, "> check unlock-path: ok")

    def test_failed_notify_keeps_state_and_retries(self):
        self.run_daily()
        (self.fix / "tcp").write_text(TCP + "sshd 9 root 3u IPv4 0x9 0t0 TCP *:22 (LISTEN)\n")
        (self.fix / "rig-fails").write_text("")
        self.assertEqual(self.run_daily(), 1)
        self.assertNotIn("sshd", (self.state / "state.txt").read_text())
        (self.fix / "rig-fails").unlink()
        self.assertEqual(self.run_daily(), 0)
        self.assert_new_row(1, "tcp sshd all 22")

    def test_reads_the_root_file_not_its_own_lsof(self):
        self.run_daily()
        with self.root_file.open("a") as f:
            f.write("tcp _github-runner all 8080\n")
        self.run_daily(root_job=False)
        self.assert_new_row(1, "tcp _github-runner all 8080")

    def test_stale_root_file_is_a_fail(self):
        self.run_daily()
        old = time.time() - 27 * 3600
        os.utime(self.root_file, (old, old))
        self.run_daily(root_job=False)
        self.assert_new_row(1, "check root-listeners: FAIL (root listener file older than 26h)")

    def test_missing_root_file_falls_back_to_own_lsof_and_fails(self):
        self.run_daily()
        self.root_file.unlink()
        self.run_daily(root_job=False)
        self.assert_new_row(1, "check root-listeners: FAIL (root listener file missing")
        self.assertIn("tcp ControlCenter all 7000", (self.state / "state.txt").read_text())

    def test_every_run_records_its_result_and_refreshes_the_report(self):
        self.run_daily()
        latest = self.state / "runs/daily-latest.txt"
        self.assertEqual(latest.read_text(), (self.state / "state.txt").read_text())
        self.assertFalse((self.state / "runs/daily-previous.txt").exists())
        report = self.state / "report/index.html"
        self.assertEqual(mode_of(report), 0o600)
        self.assertEqual(mode_of(report.parent), 0o700)

        (self.fix / "stealth-off").write_text("")
        (self.fix / "rig-fails").write_text("")
        self.run_daily()  # the row fails, but the report still shows this run
        self.assertIn("check firewall-stealth: ok", (self.state / "runs/daily-previous.txt").read_text())
        self.assertIn("check firewall-stealth: FAIL (off)", latest.read_text())
        self.assertIn("+ check firewall-stealth: FAIL (off)", report.read_text())

    def test_listener_copy_for_the_weekly_scan_is_private(self):
        self.run_daily()
        copy = self.state / "listeners.txt"
        self.assertIn("tcp ControlCenter all 7000", copy.read_text())
        self.assertEqual(mode_of(copy), 0o600)


if __name__ == "__main__":
    unittest.main()
