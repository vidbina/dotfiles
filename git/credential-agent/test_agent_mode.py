"""Tests for the agent-mode switch (VID-880).

The switch is the env block in claude/settings.json, which includes
agent.gitconfig. These tests run real git with those exact values in a
throwaway HOME, against stub credential helpers, a stub `security` and a stub
`gh`. Nothing here reads the real keychain, the owner's git config or talks
to GitHub.
"""

import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).parent
sys.path.insert(0, str(HERE))
from test_git_credential_agent import GH_STUB, SECURITY_STUB, TOKEN  # noqa: E402

REPO_ROOT = HERE.parents[1]
SETTINGS = REPO_ROOT / "claude" / "settings.json"
AGENT_GITCONFIG = HERE / "agent.gitconfig"
SCRIPT = HERE / "git_credential_agent.py"

# A helper that records the request it got and answers with its own name, so
# a test can tell which helper git asked.
HELPER_STUB = r"""#!/usr/bin/env bash
set -eu
name="$(basename "$0")"
cat >"$GCA_STUB/$name-$1"
if [ "$1" = get ]; then
  printf 'username=%s\npassword=%s-secret\n' "$name" "$name"
fi
"""

GET_INPUT = "protocol=https\nhost=github.com\npath=acme-org/site.git\n\n"


def switch_env() -> dict[str, str]:
    return dict(json.loads(SETTINGS.read_text())["env"])


class SettingsEnvTest(unittest.TestCase):
    def test_the_switch_is_one_include_and_no_prompts(self):
        self.assertEqual(switch_env(), {
            "GIT_CONFIG_COUNT": "1",
            "GIT_CONFIG_KEY_0": "include.path",
            "GIT_CONFIG_VALUE_0": "~/.config/git/agent.gitconfig",
            "GIT_TERMINAL_PROMPT": "0",
        })


class AgentModeTest(unittest.TestCase):
    """Real git, with and without the switch, in a throwaway HOME."""

    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        self.stub = self.tmp / "stub"
        self.stub.mkdir()
        (self.stub / "items").mkdir()
        bin_dir = self.tmp / "bin"
        bin_dir.mkdir()
        for name in ("git-credential-agent", "git-credential-owner",
                     "git-credential-owner-github"):
            self.write_exec(bin_dir / name, HELPER_STUB)
        self.security = self.write_exec(bin_dir / "security", SECURITY_STUB)
        self.gh = self.write_exec(bin_dir / "gh", GH_STUB)

        self.home = self.tmp / "home"
        (self.home / ".config" / "git").mkdir(parents=True)
        self.included = self.home / ".config" / "git" / "agent.gitconfig"
        shutil.copy(AGENT_GITCONFIG, self.included)
        # The owner's own config: helpers that must not be asked in agent
        # mode, signing on, and SSH remotes.
        (self.home / ".gitconfig").write_text(
            "[credential]\n\thelper = owner\n"
            '[credential "https://github.com"]\n\thelper = owner-github\n'
            "[commit]\n\tgpgsign = true\n")

        self.base_env = {
            "PATH": f"{bin_dir}:{os.environ['PATH']}",
            "HOME": str(self.home),
            "USER": "tester",
            "GIT_CONFIG_NOSYSTEM": "1",
            "GCA_STUB": str(self.stub),
            "GIT_CREDENTIAL_AGENT_SECURITY": str(self.security),
            "GIT_CREDENTIAL_AGENT_GH": str(self.gh),
        }
        self.repo = self.tmp / "repo"
        self.repo.mkdir()
        self.git(False, "init", "-q")
        self.git(False, "remote", "add", "origin", "git@github.com:Acme-Org/site.git")

    def tearDown(self):
        shutil.rmtree(self.tmp)

    @staticmethod
    def write_exec(path: Path, text: str) -> Path:
        path.write_text(text)
        path.chmod(0o755)
        return path

    def env(self, switch: bool) -> dict[str, str]:
        return {**self.base_env, **(switch_env() if switch else {})}

    def git(self, switch: bool, *args, stdin=None):
        return subprocess.run(["git", *args], cwd=self.repo, env=self.env(switch),
                              input=stdin, capture_output=True, text=True,
                              timeout=30, start_new_session=True)

    def config(self, switch: bool, *args) -> str:
        return self.git(switch, "config", *args).stdout.strip()

    def asked(self) -> list[str]:
        return sorted(p.name for p in self.stub.iterdir() if p.name.startswith("git-credential-"))

    # -- the switch on ----------------------------------------------------

    def test_switch_on_turns_on_agent_mode(self):
        self.assertEqual(self.config(True, "--bool", "agent.github"), "true")
        self.assertEqual(self.config(True, "--bool", "commit.gpgsign"), "false")
        for url in ("git@github.com:Acme-Org/site.git",
                    "ssh://git@github.com/Acme-Org/site.git"):
            with self.subTest(url=url):
                out = self.git(True, "ls-remote", "--get-url", url).stdout.strip()
                self.assertEqual(out, "https://github.com/Acme-Org/site.git")

    def test_switch_on_asks_only_the_agent_and_sends_the_path(self):
        proc = self.git(True, "credential", "fill", stdin=GET_INPUT)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("password=git-credential-agent-secret\n", proc.stdout)
        self.assertEqual(self.asked(), ["git-credential-agent-get"])
        request = (self.stub / "git-credential-agent-get").read_text()
        self.assertIn("path=acme-org/site.git\n", request)

    def test_switch_on_leaves_other_hosts_their_helpers(self):
        proc = self.git(True, "credential", "fill",
                        stdin="protocol=https\nhost=gitlab.com\npath=x/y\n\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("password=git-credential-owner-secret\n", proc.stdout)
        self.assertNotIn("git-credential-agent-get", self.asked())

    def test_gh_gets_the_owners_token_with_the_switch_on(self):
        (self.stub / "items" / "agent-github-acme-org").write_text(TOKEN + "\n")
        proc = subprocess.run([sys.executable, "-I", str(SCRIPT), "gh-exec", "pr", "list"],
                              cwd=self.repo, env=self.env(True), capture_output=True,
                              text=True, timeout=30, start_new_session=True)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn(TOKEN, proc.stdout + proc.stderr)
        self.assertEqual((self.stub / "gh-token").read_text(), TOKEN)
        self.assertEqual((self.stub / "gh-args").read_text(), "pr\nlist\n")

    # -- the switch off ---------------------------------------------------

    def test_switch_off_leaves_git_as_the_owner_set_it(self):
        self.assertEqual(self.git(False, "config", "--bool", "agent.github").returncode, 1)
        self.assertEqual(self.config(False, "--bool", "commit.gpgsign"), "true")
        out = self.git(False, "ls-remote", "--get-url",
                       "git@github.com:Acme-Org/site.git").stdout.strip()
        self.assertEqual(out, "git@github.com:Acme-Org/site.git")
        proc = self.git(False, "credential", "fill", stdin=GET_INPUT)
        self.assertIn("password=git-credential-owner-secret\n", proc.stdout)
        self.assertNotIn("git-credential-agent-get", self.asked())

    def test_gh_passes_through_with_the_switch_off(self):
        (self.stub / "items" / "agent-github-acme-org").write_text(TOKEN + "\n")
        proc = subprocess.run([sys.executable, "-I", str(SCRIPT), "gh-exec", "auth", "status"],
                              cwd=self.repo, env=self.env(False), capture_output=True,
                              text=True, timeout=30, start_new_session=True)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual((self.stub / "gh-token").read_text(), "<unset>")
        self.assertFalse((self.stub / "calls").exists())

    def test_switch_on_before_the_file_exists_changes_nothing(self):
        # settings.json goes live before the switch installs the file; git
        # ignores an include it can't find.
        self.included.unlink()
        self.assertEqual(self.git(True, "config", "--bool", "agent.github").returncode, 1)
        self.assertEqual(self.config(True, "--bool", "commit.gpgsign"), "true")


if __name__ == "__main__":
    unittest.main()
