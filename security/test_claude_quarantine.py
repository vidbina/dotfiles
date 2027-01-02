import contextlib
import io
import tempfile
import unittest
from pathlib import Path

import claude_quarantine
from testsupport import write_stub

# A fake xattr: a path listed in fix/quarantined carries the attribute;
# -d removes it unless fix/stuck exists. Every call is logged in fix/calls.
XATTR_STUB = """
marked = fix / "quarantined"
paths = marked.read_text().splitlines() if marked.exists() else []
with (fix / "calls").open("a") as log:
    log.write("xattr " + " ".join(args) + "\\n")
flag, attr, path = args
if flag == "-p":
    sys.exit(0 if path in paths else 1)
if flag == "-d" and path in paths and not (fix / "stuck").exists():
    marked.write_text("\\n".join(p for p in paths if p != path))
    sys.exit(0)
sys.exit(1)
"""

# A fake codesign: fix/team holds the TeamIdentifier (none: ad hoc), and
# fix/broken makes --verify fail.
CODESIGN_STUB = """
if args[0] == "--verify":
    sys.exit(1 if (fix / "broken").exists() else 0)
team = (fix / "team").read_text() if (fix / "team").exists() else "not set"
print("Identifier=com.anthropic.claude-code", file=sys.stderr)
print(f"TeamIdentifier={team}", file=sys.stderr)
"""

# A fake sudo: logs its arguments, then runs the command after `-u <user> -H`.
SUDO_STUB = """
import os
with (fix / "calls").open("a") as log:
    log.write("sudo " + " ".join(args) + "\\n")
command = args[3:]
os.execv(command[0], command)
"""

# The claude binary itself: answers --version, or hangs when fix/hang exists,
# as a binary held at a Gatekeeper dialog does.
CLAUDE_STUB = """
import time
if (fix / "hang").exists():
    time.sleep(30)
print("2.1.358 (Claude Code)")
"""


class ClaudeQuarantine(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = Path(self.tmp.name)
        (root / "bin").mkdir()
        self.fix = root / "fix"
        self.fix.mkdir()
        self.env = {
            "XATTR": write_stub(root / "bin", "xattr", XATTR_STUB),
            "CODESIGN": write_stub(root / "bin", "codesign", CODESIGN_STUB),
            "SUDO": write_stub(root / "bin", "sudo", SUDO_STUB),
        }
        self.caskroom = root / "Caskroom/claude-code@latest"
        version = self.caskroom / "2.1.358"
        version.mkdir(parents=True)
        self.binary = Path(write_stub(version, "claude", CLAUDE_STUB))
        # write_stub bakes in <bin_dir>/../fix; point the binary at ours.
        text = self.binary.read_text().replace(repr(str(version.parent / "fix")), repr(str(self.fix)))
        self.binary.write_text(text)
        (self.fix / "team").write_text(claude_quarantine.TEAM)
        self.timeout = claude_quarantine.STARTUP_TIMEOUT
        claude_quarantine.STARTUP_TIMEOUT = 2

    def tearDown(self):
        claude_quarantine.STARTUP_TIMEOUT = self.timeout
        self.tmp.cleanup()

    def quarantine(self, *paths):
        (self.fix / "quarantined").write_text("\n".join(str(p) for p in paths))

    def run_main(self):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            code = claude_quarantine.main([str(self.caskroom), "someone"], self.env)
        return code, err.getvalue().splitlines()

    def calls(self):
        path = self.fix / "calls"
        return path.read_text().splitlines() if path.exists() else []

    def test_releases_a_quarantined_binary_signed_by_anthropic(self):
        self.quarantine(self.binary)
        code, lines = self.run_main()
        self.assertEqual(code, 0)
        self.assertEqual(lines, [f"claude-quarantine {self.binary}: released from quarantine (signed by team Q6L2SF6YDW)"])
        self.assertIn(f"xattr -d com.apple.quarantine {self.binary}", self.calls())

    def test_a_binary_without_quarantine_is_left_alone(self):
        code, lines = self.run_main()
        self.assertEqual(code, 0)
        self.assertEqual(lines, [f"claude-quarantine {self.binary}: not quarantined"])
        self.assertFalse(any(" -d " in call for call in self.calls()))

    def test_another_team_keeps_the_quarantine_and_warns(self):
        self.quarantine(self.binary)
        (self.fix / "team").write_text("ABCDE12345")
        code, lines = self.run_main()
        self.assertEqual(code, 1)
        self.assertIn("WARNING: left quarantined (TeamIdentifier is ABCDE12345, not Q6L2SF6YDW)", lines[0])
        self.assertFalse(any(" -d " in call for call in self.calls()))

    def test_a_signature_that_does_not_verify_keeps_the_quarantine(self):
        self.quarantine(self.binary)
        (self.fix / "broken").write_text("")
        code, lines = self.run_main()
        self.assertEqual(code, 1)
        self.assertIn("WARNING: left quarantined (signature does not verify)", lines[0])
        self.assertFalse(any(" -d " in call for call in self.calls()))

    def test_an_ad_hoc_signature_keeps_the_quarantine(self):
        # codesign prints "TeamIdentifier=not set" for an ad hoc signature.
        self.quarantine(self.binary)
        (self.fix / "team").unlink()
        code, lines = self.run_main()
        self.assertEqual(code, 1)
        self.assertIn("(TeamIdentifier is not set, not Q6L2SF6YDW)", lines[0])
        self.assertFalse(any(" -d " in call for call in self.calls()))

    def test_a_removal_that_fails_warns(self):
        self.quarantine(self.binary)
        (self.fix / "stuck").write_text("")
        code, lines = self.run_main()
        self.assertEqual(code, 1)
        self.assertIn("WARNING: removing the quarantine attribute failed", lines[0])

    def test_a_binary_that_does_not_start_warns(self):
        self.quarantine(self.binary)
        (self.fix / "hang").write_text("")
        code, lines = self.run_main()
        self.assertEqual(code, 1)
        self.assertIn("released from quarantine", lines[0])
        self.assertIn("`claude --version` did not answer within 2s", lines[0])

    def test_the_startup_check_runs_as_the_owner_never_as_root(self):
        # 01-01 review: a root `claude --version` with the owner's HOME could
        # leave root-owned files in ~/.claude that every seat then can't write.
        for quarantined in (True, False):
            with self.subTest(quarantined=quarantined):
                (self.fix / "calls").unlink(missing_ok=True)
                if quarantined:
                    self.quarantine(self.binary)
                code, _ = self.run_main()
                self.assertEqual(code, 0)
                self.assertIn(f"sudo -u someone -H {self.binary} --version", self.calls())

    def test_no_startup_check_for_a_binary_left_quarantined(self):
        self.quarantine(self.binary)
        (self.fix / "broken").write_text("")
        self.run_main()
        self.assertFalse(any(call.startswith("sudo") for call in self.calls()))

    def test_only_each_versions_claude_is_touched(self):
        other = self.caskroom / "2.1.358/helper"
        other.write_text("")
        self.quarantine(self.binary, other)
        self.run_main()
        self.assertFalse(any(str(other) in call for call in self.calls()))

    def test_an_empty_caskroom_is_a_quiet_success(self):
        self.binary.unlink()
        code, lines = self.run_main()
        self.assertEqual(code, 0)
        self.assertEqual(lines, [f"claude-quarantine {self.caskroom}: no claude binary, skipped"])
        self.assertEqual(self.calls(), [])


if __name__ == "__main__":
    unittest.main()
