"""Tests for brew_app_check.py. Standard library unittest; no brew or nix runs.

Run: python3 -m unittest discover -s scripts -p 'test_*.py' -v
"""

import io
import json
import subprocess
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import brew_app_check  # noqa: E402
from brew_app_check import (  # noqa: E402
    Missing,
    Result,
    app_paths,
    check,
    find_missing,
    flake_attr,
    parse_cask_names,
    tokens_to_reinstall,
)


def cask(token, apps=(), installed="1.0", full_token=None):
    """A cask as brew info --json=v2 shows it; apps are artifact dicts."""
    return {
        "token": token.rsplit("/", 1)[-1],
        "full_token": full_token or token,
        "installed": installed,
        "artifacts": [{"uninstall": [{"quit": "x"}]}, *apps],
    }


def app(name, target=None, resolved=None):
    spec = [name] if target is None else [name, {"target": target}]
    artifact = {"app": spec}
    if resolved is not None:
        artifact["target"] = resolved
    return artifact


CHATGPT = cask("chatgpt", [app("ChatGPT.app", resolved="/Applications/ChatGPT.app")])
ITERM = cask("iterm2", [app("iTerm.app", resolved="/Applications/iTerm.app")])
SBX = cask("docker/tap/sbx", [{"binary": ["Sbx.app/Contents/MacOS/sbx", {"target": "sbx"}]}])


class AppPaths(unittest.TestCase):
    def test_resolved_target_wins(self):
        self.assertEqual(app_paths(CHATGPT), ["/Applications/ChatGPT.app"])

    def test_fallback_to_appdir_and_source_name(self):
        self.assertEqual(app_paths(cask("x", [app("Foo/Bar.app")])), ["/Applications/Bar.app"])

    def test_fallback_uses_an_explicit_target_name(self):
        self.assertEqual(app_paths(cask("x", [app("Foo.app", target="Baz.app")])), ["/Applications/Baz.app"])

    def test_fallback_keeps_an_absolute_target(self):
        self.assertEqual(app_paths(cask("x", [app("Foo.app", target="/Opt/Foo.app")])), ["/Opt/Foo.app"])

    def test_custom_appdir(self):
        self.assertEqual(app_paths(cask("x", [app("Foo.app")]), appdir="/Users/me/Applications"), ["/Users/me/Applications/Foo.app"])

    def test_casks_without_apps_have_no_paths(self):
        # CLI-only and pkg casks (sbx, zoom, google-drive) are not checked.
        self.assertEqual(app_paths(SBX), [])
        self.assertEqual(app_paths({"artifacts": None}), [])

    def test_several_apps(self):
        both = cask("suite", [app("A.app", resolved="/Applications/A.app"), app("B.app", resolved="/Applications/B.app")])
        self.assertEqual(app_paths(both), ["/Applications/A.app", "/Applications/B.app"])


class FindMissing(unittest.TestCase):
    def test_missing_app_of_an_installed_cask(self):
        on_disk = {"/Applications/iTerm.app"}
        self.assertEqual(
            find_missing([CHATGPT, ITERM, SBX], exists=on_disk.__contains__),
            [Missing("chatgpt", "/Applications/ChatGPT.app")],
        )

    def test_everything_present(self):
        on_disk = {"/Applications/iTerm.app", "/Applications/ChatGPT.app"}
        self.assertEqual(find_missing([CHATGPT, ITERM], exists=on_disk.__contains__), [])

    def test_not_installed_casks_are_left_to_brew_bundle(self):
        absent = cask("newapp", [app("New.app", resolved="/Applications/New.app")], installed=None)
        self.assertEqual(find_missing([absent], exists=lambda p: False), [])

    def test_tap_casks_use_their_full_token(self):
        tapped = cask("anthropics/tap/thing", [app("Thing.app", resolved="/Applications/Thing.app")])
        self.assertEqual(find_missing([tapped], exists=lambda p: False)[0].token, "anthropics/tap/thing")

    def test_one_reinstall_per_cask(self):
        missing = [Missing("suite", "/A.app"), Missing("suite", "/B.app"), Missing("other", "/C.app")]
        self.assertEqual(tokens_to_reinstall(missing), ["suite", "other"])


class Inputs(unittest.TestCase):
    def test_cask_names_from_nix_eval(self):
        nix = json.dumps([{"name": "chatgpt", "greedy": None}, {"name": "docker/tap/sbx"}, "plain"])
        self.assertEqual(parse_cask_names(nix), ["chatgpt", "docker/tap/sbx", "plain"])

    def test_flake_attr(self):
        self.assertEqual(flake_attr(".#berlin26-m5pro"), ".#darwinConfigurations.berlin26-m5pro")


class FakeSystem:
    """A stand-in for brew and the disk. Reinstalling puts the cask's apps back."""

    def __init__(self, casks, on_disk, failing=()):
        self.casks = {c["full_token"]: c for c in casks}
        self.on_disk = set(on_disk)
        self.failing = set(failing)
        self.calls = []

    def exists(self, path):
        return path in self.on_disk

    def run(self, argv):
        self.calls.append(list(argv))
        if argv[:2] == ["brew", "info"]:
            names = argv[4:]
            return Result(0, json.dumps({"formulae": [], "casks": [self.casks[n] for n in names]}))
        if argv[:3] == ["brew", "reinstall", "--cask"]:
            token = argv[3]
            if token in self.failing:
                return Result(1, "")
            self.on_disk.update(app_paths(self.casks[token]))
            return Result(0, "")
        if argv[:2] == ["nix", "eval"]:
            return Result(0, json.dumps([{"name": n} for n in self.casks]))
        raise AssertionError(f"unexpected command {argv}")


class Check(unittest.TestCase):
    def run_check(self, system, names):
        out = io.StringIO()
        code = check(names, runner=system.run, exists=system.exists, out=out)
        return code, out.getvalue()

    def test_all_present_reinstalls_nothing(self):
        system = FakeSystem([CHATGPT, ITERM], {"/Applications/ChatGPT.app", "/Applications/iTerm.app"})
        code, text = self.run_check(system, ["chatgpt", "iterm2"])
        self.assertEqual(code, 0)
        self.assertIn("✅", text)
        self.assertFalse([c for c in system.calls if "reinstall" in c])

    def test_missing_app_is_loud_and_reinstalled(self):
        system = FakeSystem([CHATGPT, ITERM], {"/Applications/iTerm.app"})
        code, text = self.run_check(system, ["chatgpt", "iterm2"])
        self.assertEqual(code, 0)
        self.assertIn("MISSING: /Applications/ChatGPT.app (cask chatgpt)", text)
        self.assertIn(["brew", "reinstall", "--cask", "chatgpt"], system.calls)
        self.assertIn("Reinstalled cask chatgpt", text)

    def test_failed_reinstall_fails_the_check(self):
        system = FakeSystem([CHATGPT], set(), failing={"chatgpt"})
        code, text = self.run_check(system, ["chatgpt"])
        self.assertEqual(code, 1)
        self.assertIn("REINSTALL FAILED: cask chatgpt", text)

    def test_reinstall_that_leaves_the_app_missing_fails(self):
        system = FakeSystem([CHATGPT], set())
        system.run = lambda argv, inner=system.run: Result(0, "") if "reinstall" in argv else inner(argv)
        code, _ = self.run_check(system, ["chatgpt"])
        self.assertEqual(code, 1)

    def test_brew_info_failure_is_loud_and_nonzero(self):
        out = io.StringIO()
        code = check(["chatgpt"], runner=lambda argv: Result(1, ""), exists=lambda p: True, out=out)
        self.assertEqual(code, 2)
        self.assertIn("could NOT be checked", out.getvalue())

    def test_report_only_never_reinstalls(self):
        system = FakeSystem([CHATGPT], set())
        out = io.StringIO()
        code = check(["chatgpt"], runner=system.run, exists=system.exists, out=out, repair=False)
        self.assertEqual(code, 1)
        self.assertIn("MISSING: /Applications/ChatGPT.app", out.getvalue())
        self.assertFalse([c for c in system.calls if "reinstall" in c])

    def test_no_casks_is_fine(self):
        self.assertEqual(self.run_check(FakeSystem([], set()), [])[0], 0)

    def test_main_reads_casks_from_the_flake(self):
        system = FakeSystem([CHATGPT, SBX], {"/Applications/ChatGPT.app"})
        code = brew_app_check.main(["--flake", ".#host"], runner=system.run, exists=system.exists)
        self.assertEqual(code, 0)
        self.assertEqual(system.calls[0][:3], ["nix", "eval", "--json"])
        self.assertEqual(system.calls[0][3], ".#darwinConfigurations.host.config.homebrew.casks")


class EntryPoint(unittest.TestCase):
    def test_usage_without_arguments(self):
        result = subprocess.run(
            [sys.executable, str(Path(brew_app_check.__file__).resolve())],
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(result.returncode, 2)
        self.assertIn("--flake", result.stderr)


if __name__ == "__main__":
    unittest.main()
