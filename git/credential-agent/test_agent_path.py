"""Plain gh in a fresh login shell is the agent wrapper (VID-880).

The live check after the switch found two gaps:

- mise's shims folder comes before the nix profile on PATH, and a repo outside
  dotfiles had mise install gh, so plain gh ran mise's copy on the owner's login;
- a shell that inherits __HM_SESS_VARS_SOURCED skips home-manager's session
  file, so it misses both the PATH entries and GIT_CONFIG_COUNT.

These tests start a real login zsh in a throwaway HOME whose session file is
rendered from the tangled home-darwin.nix the way home-manager writes it, with
the marker left out, and check that gh is the wrapper and GIT_CONFIG_COUNT is
set. The red cases drop the gh folder, or pass the marker, and see each gap
come back. LiveTest runs the same check against this Mac once it is switched.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO_ROOT = HERE.parents[1]
HOME_DARWIN = REPO_ROOT / "home-darwin.nix"

AGENT_GH_DIR = ".local/share/agent-gh/bin"
MISE_SHIMS = ".local/share/mise/shims"
MARKER = "__HM_SESS_VARS_SOURCED"

ZSH = shutil.which("zsh")


def session_path() -> list[str]:
    """home.sessionPath entries as tangled, in order."""
    match = re.search(r"home\.sessionPath = \[(.*?)\];", HOME_DARWIN.read_text(), re.S)
    if not match:
        raise AssertionError("home.sessionPath not found in home-darwin.nix")
    return re.findall(r'^\s*"([^"]*)"', match.group(1), re.M)


def session_vars() -> dict[str, str]:
    """home.sessionVariables as tangled."""
    match = re.search(r"home\.sessionVariables = \{(.*?)\};", HOME_DARWIN.read_text(), re.S)
    if not match:
        raise AssertionError("home.sessionVariables not found in home-darwin.nix")
    return dict(re.findall(r'^\s*(\w+) = "([^"]*)";', match.group(1), re.M))


def agent_gh_link() -> str:
    """Where the home file in the agent gh folder points, as tangled."""
    pattern = (
        r'"' + re.escape(AGENT_GH_DIR) + r'/gh"\.source = '
        r'config\.lib\.file\.mkOutOfStoreSymlink "([^"]*)";'
    )
    match = re.search(pattern, HOME_DARWIN.read_text())
    if not match:
        raise AssertionError(f"no home file for {AGENT_GH_DIR}/gh in home-darwin.nix")
    return match.group(1)


def resolve(entry: str, home: Path, profile: Path) -> str:
    return (
        entry.replace("${config.home.homeDirectory}", str(home))
        .replace("${config.home.profileDirectory}", str(profile))
    )


def render_session_vars(path_entries: list[str], variables: dict[str, str]) -> str:
    """hm-session-vars.sh as home-manager writes it: guard, variables, PATH."""
    lines = [
        f'if [ -n "${MARKER}" ]; then return; fi',
        f"export {MARKER}=1",
    ]
    lines += [f'export {name}="{value}"' for name, value in variables.items()]
    if path_entries:
        lines.append(f'export PATH="{":".join(path_entries)}${{PATH:+:}}$PATH"')
    return "\n".join(lines) + "\n"


def stub(path: Path, says: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(f"#!/bin/sh\necho {says}\n")
    path.chmod(0o755)


def login_zsh(env: dict[str, str]) -> tuple[str, str, str]:
    """Run a login zsh; return what gh resolves to, what it prints, and GIT_CONFIG_COUNT."""
    script = 'print -r -- "$(command -v gh)"; gh; print -r -- "${GIT_CONFIG_COUNT-unset}"'
    out = subprocess.run(
        [ZSH, "-l", "-c", script], env=env, capture_output=True, text=True, timeout=30,
    )
    lines = out.stdout.splitlines()
    while len(lines) < 3:
        lines.insert(1, "")
    return lines[0], lines[1], lines[-1]


@unittest.skipUnless(ZSH, "zsh is not installed")
class FreshLoginShellTest(unittest.TestCase):
    def setUp(self) -> None:
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.home = Path(tmp.name) / "home"
        self.profile = Path(tmp.name) / "profile"
        stub(self.profile / "bin" / "gh", "agent-wrapper")
        stub(self.home / MISE_SHIMS / "gh", "mise-shim")
        link = self.home / AGENT_GH_DIR / "gh"
        link.parent.mkdir(parents=True)
        link.symlink_to(resolve(agent_gh_link(), self.home, self.profile))

    def shell(self, path_entries: list[str], inherit_marker: bool = False) -> tuple[str, str, str]:
        entries = [resolve(e, self.home, self.profile) for e in path_entries]
        (self.home / ".zprofile").write_text(". \"$HOME/hm-session-vars.sh\"\n")
        (self.home / "hm-session-vars.sh").write_text(render_session_vars(entries, session_vars()))
        env = {"HOME": str(self.home), "ZDOTDIR": str(self.home), "PATH": "/usr/bin:/bin"}
        if inherit_marker:
            env[MARKER] = "1"
        return login_zsh(env)

    def test_gh_is_the_agent_wrapper(self) -> None:
        where, says, _ = self.shell(session_path())
        self.assertEqual(where, str(self.home / AGENT_GH_DIR / "gh"))
        self.assertEqual(says, "agent-wrapper")

    def test_git_config_count_is_set(self) -> None:
        _, _, count = self.shell(session_path())
        self.assertEqual(count, session_vars()["GIT_CONFIG_COUNT"])

    def test_red_without_the_gh_folder_the_mise_shim_wins(self) -> None:
        entries = [e for e in session_path() if AGENT_GH_DIR not in e]
        where, says, _ = self.shell(entries)
        self.assertEqual(where, str(self.home / MISE_SHIMS / "gh"))
        self.assertEqual(says, "mise-shim")

    def test_red_an_inherited_marker_skips_the_session_file(self) -> None:
        where, _, count = self.shell(session_path(), inherit_marker=True)
        self.assertEqual(count, "unset")
        self.assertNotEqual(where, str(self.home / AGENT_GH_DIR / "gh"))


class SessionPathTest(unittest.TestCase):
    def test_gh_folder_comes_before_the_mise_shims(self) -> None:
        entries = session_path()
        gh = next(i for i, e in enumerate(entries) if e.endswith(AGENT_GH_DIR))
        shims = next(i for i, e in enumerate(entries) if e.endswith(MISE_SHIMS))
        self.assertLess(gh, shims)

    def test_gh_folder_links_to_the_profile_gh(self) -> None:
        self.assertEqual(agent_gh_link(), "${config.home.profileDirectory}/bin/gh")


LIVE_GH = Path.home() / AGENT_GH_DIR / "gh"


@unittest.skipUnless(ZSH and LIVE_GH.exists(), "this Mac is not switched to the agent gh folder yet")
class LiveTest(unittest.TestCase):
    """The same check against this Mac's own login shell, once it is switched."""

    def test_fresh_login_shell_on_this_mac(self) -> None:
        env = {k: v for k, v in os.environ.items() if k != MARKER}
        out = subprocess.run(
            [ZSH, "-l", "-c", 'print -r -- "$(command -v gh)"; print -r -- "${GIT_CONFIG_COUNT-unset}"'],
            env=env, capture_output=True, text=True, timeout=30,
        )
        where, count = out.stdout.splitlines()[:2]
        self.assertEqual(where, str(LIVE_GH))
        self.assertEqual(count, session_vars()["GIT_CONFIG_COUNT"])


if __name__ == "__main__":
    unittest.main()
