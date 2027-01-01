import io
import json
import plistlib
import tempfile
import unittest
from pathlib import Path

import unlock_path
from testsupport import mode_of, write_stub

# `security authorizationdb read <right>`: fix/rights/<right>.plist if present.
SECURITY_STUB = """
right = fix / "rights" / f"{args[2]}.plist"
if args[:2] != ["authorizationdb", "read"] or not right.exists():
    print("NO (-60005)", file=sys.stderr)
    sys.exit(1)
print(right.read_text(), end="")
print("YES (0)", file=sys.stderr)
"""

SCREENSAVER = {
    "class": "rule",
    "rule": ["use-login-window-ui"],
    "created": 795815590.75,
    "modified": 795815590.75,
    "version": 1,
}


class FakeTerminal(io.StringIO):
    def isatty(self):
        return True


class Pipe(io.StringIO):
    def isatty(self):
        return False


class Fixture(unittest.TestCase):
    """A temp state folder, plugin folder, socket folder and fake `security`."""

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = self.root = Path(self.tmp.name)
        for d in ("bin", "fix/rights", "plugins", "state"):
            (root / d).mkdir(parents=True)
        self.socket_dir = root / "cua"
        self.socket_dir.mkdir(mode=0o700)
        self.socket_dir.chmod(0o700)
        self.set_right("system.login.screensaver", SCREENSAVER)
        self.set_right("use-login-window-ui", {"class": "user", "session-owner": True})
        self.env = {
            "HOME": str(root / "home"),
            "SECURITY_WATCH_STATE": str(root / "state"),
            "SECURITY": write_stub(root / "bin", "security", SECURITY_STUB),
            "UNLOCK_RIGHTS": "system.login.screensaver:use-login-window-ui",
            "PLUGINS_DIR": str(root / "plugins"),
            "CUA_SOCK_DIR": str(self.socket_dir),
        }
        self.baseline = root / "state" / unlock_path.BASELINE_NAME

    def tearDown(self):
        self.tmp.cleanup()

    def set_right(self, name, definition):
        (self.root / "fix/rights" / f"{name}.plist").write_bytes(plistlib.dumps(definition))

    def add_plugin(self, name, content=b"binary"):
        exe = self.root / "plugins" / name / "Contents/MacOS/plugin"
        exe.parent.mkdir(parents=True, exist_ok=True)
        exe.write_bytes(content)

    def cli(self, argv, stdin=None, terminal=True):
        out = FakeTerminal() if terminal else Pipe()
        code = unlock_path.main(argv, self.env, stdin or Pipe(), out)
        return code, out.getvalue()

    def accept(self):
        code, out = self.cli(["accept"], stdin=FakeTerminal("accept\n"))
        self.assertEqual(code, 0, out)

    def line(self):
        return unlock_path.check(self.env, self.root / "state")


class Fingerprints(unittest.TestCase):
    def test_right_ignores_timestamps_but_not_the_rule(self):
        base = unlock_path.right_fingerprint(0, plistlib.dumps(SCREENSAVER))
        touched = unlock_path.right_fingerprint(0, plistlib.dumps({**SCREENSAVER, "modified": 1.0, "created": 2.0}))
        self.assertEqual(base, touched)
        other = unlock_path.right_fingerprint(0, plistlib.dumps({**SCREENSAVER, "rule": ["allow"]}))
        self.assertNotEqual(base, other)

    def test_right_absent_and_unreadable(self):
        self.assertEqual(unlock_path.right_fingerprint(1, b""), "absent")
        self.assertEqual(unlock_path.right_fingerprint(0, b"not a plist"), "unreadable")

    def test_socket_folder_absent(self):
        self.assertEqual(unlock_path.socket_folder_state("/no/such/folder"), "absent")


class Changes(unittest.TestCase):
    BASE = {"rights": {"r": "a"}, "plugins": {"P.bundle": "1"}, "socket_folder": "dir 0700 uid=501 gid=0"}

    def test_same_is_no_change(self):
        self.assertEqual(unlock_path.changes(self.BASE, json.loads(json.dumps(self.BASE))), [])

    def test_each_kind_of_change(self):
        now = {"rights": {"r": "b"}, "plugins": {"Q.bundle": "2"}, "socket_folder": "dir 0777 uid=0 gid=0"}
        self.assertEqual(
            unlock_path.changes(self.BASE, now),
            [
                "right r changed",
                "plugin P.bundle removed",
                "plugin Q.bundle added",
                "socket folder was dir 0700 uid=501 gid=0, is dir 0777 uid=0 gid=0",
            ],
        )

    def test_socket_folder_gone_is_no_change(self):
        self.assertEqual(unlock_path.changes(self.BASE, {**self.BASE, "socket_folder": "absent"}), [])

    def test_socket_folder_new_to_the_baseline_is_a_change(self):
        base = {**self.BASE, "socket_folder": "absent"}
        self.assertEqual(
            unlock_path.changes(base, self.BASE),
            ["socket folder is dir 0700 uid=501 gid=0, which the baseline doesn't have"],
        )

    def test_check_line_without_a_baseline(self):
        self.assertIn("FAIL (no baseline yet", unlock_path.check_line("missing", None, self.BASE))
        self.assertIn("FAIL (baseline unreadable", unlock_path.check_line("unreadable", None, self.BASE))


class AgainstTheBaseline(Fixture):
    def test_unchanged(self):
        self.accept()
        self.assertEqual(self.line(), "check unlock-path: ok")
        self.assertEqual(self.line(), "check unlock-path: ok")

    def test_unlock_right_changed(self):
        self.accept()
        self.set_right("system.login.screensaver", {**SCREENSAVER, "rule": ["allow"]})
        self.assertEqual(self.line(), "check unlock-path: FAIL (right system.login.screensaver changed)")

    def test_unlock_right_removed(self):
        self.accept()
        (self.root / "fix/rights/use-login-window-ui.plist").unlink()
        self.assertEqual(self.line(), "check unlock-path: FAIL (right use-login-window-ui is now absent)")

    def test_rewritten_timestamps_are_no_change(self):
        self.accept()
        self.set_right("system.login.screensaver", {**SCREENSAVER, "modified": 900000000.0})
        self.assertEqual(self.line(), "check unlock-path: ok")

    def test_plugin_added_changed_removed(self):
        self.add_plugin("Keep.bundle")
        self.accept()
        self.add_plugin("New.bundle")
        self.assertEqual(self.line(), "check unlock-path: FAIL (plugin New.bundle added)")
        self.accept()
        self.add_plugin("Keep.bundle", b"swapped")
        self.assertEqual(self.line(), "check unlock-path: FAIL (plugin Keep.bundle changed)")
        self.accept()
        (self.root / "plugins/New.bundle/Contents/MacOS/plugin").unlink()
        self.assertEqual(self.line(), "check unlock-path: FAIL (plugin New.bundle changed)")

    def test_socket_folder_mode_and_owner(self):
        self.accept()
        self.socket_dir.chmod(0o755)
        self.assertIn("FAIL (socket folder was dir 0700", self.line())
        self.assertIn("is dir 0755", self.line())

    def test_service_running_is_no_change(self):
        self.accept()
        # The service makes its socket inside the folder; the folder itself is unchanged.
        (self.socket_dir / "LockScreenLoginAuthorization.sock").write_text("")
        self.assertEqual(self.line(), "check unlock-path: ok")
        # And after a restart the folder is gone until the service runs again.
        (self.socket_dir / "LockScreenLoginAuthorization.sock").unlink()
        self.socket_dir.rmdir()
        self.assertEqual(self.line(), "check unlock-path: ok")

    def test_check_never_writes_the_baseline(self):
        self.assertIn("no baseline yet", self.line())
        self.assertFalse(self.baseline.exists())
        self.accept()
        before = self.baseline.read_bytes()
        self.set_right("system.login.screensaver", {**SCREENSAVER, "rule": ["allow"]})
        for _ in range(3):
            self.assertIn("FAIL", self.line())
        self.assertEqual(self.baseline.read_bytes(), before)


class OwnerCommand(Fixture):
    def test_show_is_read_only(self):
        code, out = self.cli(["show"])
        self.assertEqual(code, 0)
        self.assertIn("baseline: missing", out)
        self.assertFalse(self.baseline.exists())

    def test_accept_writes_a_private_baseline(self):
        self.accept()
        self.assertEqual(mode_of(self.baseline), 0o600)
        self.assertIn("system.login.screensaver", json.loads(self.baseline.read_text())["observed"]["rights"])

    def test_accept_refuses_without_a_terminal(self):
        code, out = self.cli(["accept"], stdin=Pipe("accept\n"))
        self.assertEqual(code, 2)
        self.assertIn("refused", out)
        code, out = self.cli(["accept"], stdin=FakeTerminal("accept\n"), terminal=False)
        self.assertEqual(code, 2)
        self.assertFalse(self.baseline.exists())

    def test_accept_needs_the_word(self):
        code, out = self.cli(["accept"], stdin=FakeTerminal("yes\n"))
        self.assertEqual(code, 1)
        self.assertFalse(self.baseline.exists())

    def test_usage(self):
        self.assertEqual(self.cli([])[0], 2)
        self.assertEqual(self.cli(["accept", "--force"])[0], 2)


if __name__ == "__main__":
    unittest.main()
