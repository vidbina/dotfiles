"""Tests for the screen lock configuration profile (VID-882).

screen-lock-profile.nix is tangled from README.org. The render test evaluates
it with the flake's own pinned nixpkgs (offline, from the local store) and
checks the plist macOS will be given; it skips where nix is missing, as in
CI's hook-tests job. The checks themselves are pure and run everywhere.
"""

import os
import plistlib
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
PROFILE_NIX = HERE / "screen-lock-profile.nix"
PLUTIL = "/usr/bin/plutil"

PROFILE_UUID = "5B70882B-F53A-4D76-AA72-3BA21D1FB85A"
PAYLOAD_UUID = "3948D3EF-B255-4B88-AF98-25EEBE04E9B7"


def profile_problems(profile: dict) -> list[str]:
    """What stops this from being the screen lock profile; empty when fine."""
    problems = []
    if profile.get("PayloadType") != "Configuration":
        problems.append("outer PayloadType is not Configuration")
    if profile.get("PayloadUUID") != PROFILE_UUID:
        problems.append("profile UUID changed: a reinstall would add a second profile")
    content = profile.get("PayloadContent")
    if not isinstance(content, list) or len(content) != 1:
        return problems + ["expected exactly one payload"]
    payload = content[0]
    if payload.get("PayloadType") != "com.apple.screensaver":
        problems.append("payload is not com.apple.screensaver")
    if payload.get("PayloadUUID") != PAYLOAD_UUID:
        problems.append("payload UUID changed")
    if payload.get("askForPassword") is not True:
        problems.append("askForPassword is not true")
    delay = payload.get("askForPasswordDelay")
    # bool is an int subclass in Python, so check the exact type.
    if type(delay) is not int:
        problems.append(f"askForPasswordDelay is {type(delay).__name__}, not integer")
    elif delay != 0:
        problems.append(f"askForPasswordDelay is {delay}, not 0")
    return problems


def render_profile() -> bytes:
    """The profile as nix-darwin writes it, using the flake's pinned lib."""
    expr = (
        f'import {PROFILE_NIX} {{ lib = (builtins.getFlake "{ROOT}").inputs.nixpkgs.lib; }}'
    )
    result = subprocess.run(
        ["nix", "eval", "--raw", "--impure", "--offline", "--expr", expr],
        capture_output=True,
        check=True,
    )
    return result.stdout


def plist(body: str) -> dict:
    return plistlib.loads(
        f'<?xml version="1.0" encoding="UTF-8"?>\n<plist version="1.0">{body}</plist>'.encode()
    )


GOOD_PAYLOAD = (
    "<key>PayloadType</key><string>com.apple.screensaver</string>"
    f"<key>PayloadUUID</key><string>{PAYLOAD_UUID}</string>"
    "<key>askForPassword</key><true/>"
)


def profile_with(delay_xml: str) -> dict:
    return plist(
        "<dict><key>PayloadType</key><string>Configuration</string>"
        f"<key>PayloadUUID</key><string>{PROFILE_UUID}</string>"
        "<key>PayloadContent</key><array><dict>"
        f"{GOOD_PAYLOAD}<key>askForPasswordDelay</key>{delay_xml}"
        "</dict></array></dict>"
    )


class ProfileChecksTest(unittest.TestCase):
    def test_integer_zero_passes(self):
        self.assertEqual(profile_problems(profile_with("<integer>0</integer>")), [])

    def test_real_zero_fails(self):
        self.assertEqual(
            profile_problems(profile_with("<real>0</real>")),
            ["askForPasswordDelay is float, not integer"],
        )

    def test_boolean_fails(self):
        self.assertEqual(
            profile_problems(profile_with("<false/>")),
            ["askForPasswordDelay is bool, not integer"],
        )

    def test_nonzero_delay_fails(self):
        self.assertEqual(
            profile_problems(profile_with("<integer>5</integer>")),
            ["askForPasswordDelay is 5, not 0"],
        )

    def test_missing_payload_fails(self):
        profile = plist(
            "<dict><key>PayloadType</key><string>Configuration</string>"
            f"<key>PayloadUUID</key><string>{PROFILE_UUID}</string></dict>"
        )
        self.assertEqual(profile_problems(profile), ["expected exactly one payload"])


@unittest.skipUnless(shutil.which("nix"), "nix not on PATH")
class RenderedProfileTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.rendered = render_profile()

    def test_rendered_profile_is_the_screen_lock_profile(self):
        self.assertEqual(profile_problems(plistlib.loads(self.rendered)), [])

    def test_delay_is_written_as_integer_element(self):
        self.assertIn(b"<key>askForPasswordDelay</key>\n\t\t\t<integer>0</integer>", self.rendered)

    @unittest.skipUnless(os.path.exists(PLUTIL), "plutil is macOS only")
    def test_plutil_lint(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "screen-lock.mobileconfig"
            path.write_bytes(self.rendered)
            result = subprocess.run([PLUTIL, "-lint", str(path)], capture_output=True, text=True)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertTrue(result.stdout.strip().endswith(": OK"), result.stdout)


if __name__ == "__main__":
    unittest.main()
