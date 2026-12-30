"""Tests for the screen lock configuration profile (VID-882).

screen-lock-profile.nix is tangled from README.org. The render tests evaluate
it with the flake's own pinned nixpkgs (offline, from the local store) and
check the plist macOS will be given; they skip where nix is missing, as in
CI's hook-tests job. The checks themselves are pure and run everywhere.

The UUIDs are derived from the identifiers in Nix, so no UUID is written
here: the tests check that they are well formed, stable and distinct.
"""

import os
import plistlib
import shutil
import subprocess
import tempfile
import unittest
import uuid
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
PROFILE_NIX = HERE / "screen-lock-profile.nix"
PLUTIL = "/usr/bin/plutil"

# PayloadIdentifier decides whether an install replaces a profile, so a
# change here is a new profile on every Mac that has the old one.
PROFILE_ID = "com.github.vidbina.dotfiles.screen-lock"
PAYLOAD_ID = PROFILE_ID + ".screensaver"


def uuid_problems(value) -> list[str]:
    """Why value is not a version 8, RFC-variant UUID string; empty when fine."""
    if not isinstance(value, str):
        return [f"{value!r} is not a string"]
    try:
        parsed = uuid.UUID(value)
    except ValueError:
        return [f"{value} is not a UUID"]
    problems = []
    if parsed.version != 8:
        problems.append(f"{value} is version {parsed.version}, not 8")
    if parsed.variant != uuid.RFC_4122:
        problems.append(f"{value} does not have the RFC variant")
    return problems


def profile_problems(profile: dict) -> list[str]:
    """What stops this from being the screen lock profile; empty when fine."""
    problems = []
    if profile.get("PayloadType") != "Configuration":
        problems.append("outer PayloadType is not Configuration")
    if profile.get("PayloadIdentifier") != PROFILE_ID:
        problems.append("profile identifier changed: an install would add a second profile")
    problems += uuid_problems(profile.get("PayloadUUID"))
    content = profile.get("PayloadContent")
    if not isinstance(content, list) or len(content) != 1:
        return problems + ["expected exactly one payload"]
    payload = content[0]
    if payload.get("PayloadType") != "com.apple.screensaver":
        problems.append("payload is not com.apple.screensaver")
    if payload.get("PayloadIdentifier") != PAYLOAD_ID:
        problems.append("payload identifier changed")
    problems += uuid_problems(payload.get("PayloadUUID"))
    if payload.get("PayloadUUID") == profile.get("PayloadUUID"):
        problems.append("profile and payload share a UUID")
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


# Well-formed version 8 UUIDs for the fixtures; not the profile's own.
UUID_A = "6BA7B810-9DAD-81D1-80B4-00C04FD430C8"
UUID_B = "6BA7B811-9DAD-81D1-80B4-00C04FD430C8"


def profile_with(delay_xml="<integer>0</integer>", profile_uuid=UUID_A, payload_uuid=UUID_B) -> dict:
    return plistlib.loads(
        (
            '<?xml version="1.0" encoding="UTF-8"?>\n<plist version="1.0"><dict>'
            "<key>PayloadType</key><string>Configuration</string>"
            f"<key>PayloadIdentifier</key><string>{PROFILE_ID}</string>"
            f"<key>PayloadUUID</key><string>{profile_uuid}</string>"
            "<key>PayloadContent</key><array><dict>"
            "<key>PayloadType</key><string>com.apple.screensaver</string>"
            f"<key>PayloadIdentifier</key><string>{PAYLOAD_ID}</string>"
            f"<key>PayloadUUID</key><string>{payload_uuid}</string>"
            "<key>askForPassword</key><true/>"
            f"<key>askForPasswordDelay</key>{delay_xml}"
            "</dict></array></dict></plist>"
        ).encode()
    )


class ProfileChecksTest(unittest.TestCase):
    def test_good_profile_passes(self):
        self.assertEqual(profile_problems(profile_with()), [])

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

    def test_shared_uuid_fails(self):
        self.assertEqual(
            profile_problems(profile_with(payload_uuid=UUID_A)),
            ["profile and payload share a UUID"],
        )

    def test_malformed_uuid_fails(self):
        self.assertEqual(
            profile_problems(profile_with(profile_uuid="not-a-uuid")),
            ["not-a-uuid is not a UUID"],
        )

    def test_random_uuid_is_not_derived(self):
        random_v4 = "5B70882B-F53A-4D76-AA72-3BA21D1FB85A"
        self.assertEqual(
            profile_problems(profile_with(profile_uuid=random_v4)),
            [f"{random_v4} is version 4, not 8"],
        )


@unittest.skipUnless(shutil.which("nix"), "nix not on PATH")
class RenderedProfileTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.rendered = render_profile()
        cls.profile = plistlib.loads(cls.rendered)

    def test_rendered_profile_is_the_screen_lock_profile(self):
        self.assertEqual(profile_problems(self.profile), [])

    def test_uuids_are_the_same_on_every_render(self):
        again = plistlib.loads(render_profile())
        self.assertEqual(again["PayloadUUID"], self.profile["PayloadUUID"])
        self.assertEqual(
            again["PayloadContent"][0]["PayloadUUID"],
            self.profile["PayloadContent"][0]["PayloadUUID"],
        )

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
