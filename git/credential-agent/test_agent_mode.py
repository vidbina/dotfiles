"""Tests for the agent defaults and the owner's opt-outs (VID-880).

agent.gitconfig is installed as ~/.gitconfig, which git reads after
home-manager's ~/.config/git/config. The owner's ocommit/opush/opull aliases
and ogh run with GIT_CONFIG_GLOBAL set to home-manager's file instead.

These tests run real git in a throwaway HOME laid out the same way: an
owner's ~/.config/git/config (helpers, signing, the real aliases read from the
tangled home-darwin.nix) and agent.gitconfig as ~/.gitconfig. Helpers,
`security`, `gh`, the SSH command and the signer are stubs. Nothing here
reads the real keychain or the owner's git config, or talks to GitHub.

Each guard has a red case: the same test with the guarding line removed
must give the owner's behaviour, so a test that passes for the wrong reason
shows up.
"""

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).parent
sys.path.insert(0, str(HERE))
from test_git_credential_agent import GH_STUB, SECURITY_STUB, TOKEN  # noqa: E402
import owner_gh  # noqa: E402

REPO_ROOT = HERE.parents[1]
AGENT_GITCONFIG = HERE / "agent.gitconfig"
HOME_DARWIN = REPO_ROOT / "home-darwin.nix"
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

# Stands in for ssh: records where git tried to go and fails, so nothing
# leaves the machine.
SSH_STUB = r"""#!/usr/bin/env bash
printf '%s\n' "$@" >"$GCA_STUB/ssh-args"
exit 1
"""

# Stands in for the SSH signer (op-ssh-sign): git calls
# `<program> -Y sign -n git -f <key> <file>` and reads <file>.sig.
SIGNER_STUB = r"""#!/usr/bin/env bash
set -eu
for last in "$@"; do :; done
printf '%s\n' "-----BEGIN SSH SIGNATURE-----" "c3R1Yg==" "-----END SSH SIGNATURE-----" >"$last.sig"
touch "$GCA_STUB/signed"
"""

GET_INPUT = "protocol=https\nhost=github.com\npath=acme-org/site.git\n\n"
SSH_URL = "git@github.com:Acme-Org/site.git"
HTTPS_URL = "https://github.com/Acme-Org/site.git"


def nix_alias(name: str, xdg_config_home: Path) -> str:
    """An alias as home-manager writes it, read from the tangled home-darwin.nix."""
    match = re.search(rf'^\s*{name} = "((?:[^"\\]|\\.)*)";$', HOME_DARWIN.read_text(), re.M)
    if not match:
        raise AssertionError(f"alias {name} not found in home-darwin.nix")
    value = match.group(1).replace("${config.xdg.configHome}", str(xdg_config_home))
    return re.sub(r"\\(.)", r"\1", value)


def session_vars() -> dict[str, str]:
    """home.sessionVariables as tangled into home-darwin.nix."""
    match = re.search(r"home\.sessionVariables = \{(.*?)\};", HOME_DARWIN.read_text(), re.S)
    if not match:
        raise AssertionError("home.sessionVariables not found in home-darwin.nix")
    return dict(re.findall(r'^\s*(\w+) = "([^"]*)";', match.group(1), re.M))


SESSION_GIT_KEYS = ("GIT_CONFIG_COUNT", "GIT_CONFIG_KEY_0", "GIT_CONFIG_VALUE_0")


def ogh_script() -> str:
    """The text of the ogh program in the tangled home-darwin.nix."""
    match = re.search(r'name = "ogh";\s*text = \'\'(.*?)\'\';', HOME_DARWIN.read_text(), re.S)
    if not match:
        raise AssertionError("ogh not found in home-darwin.nix")
    return match.group(1)


def git_quote(value: str) -> str:
    return '"' + value.replace("\\", "\\\\").replace('"', '\\"') + '"'


class AgentDefaultsTest(unittest.TestCase):
    """Real git with the agent defaults, the owner's file, and the opt-outs."""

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
        ssh = self.write_exec(bin_dir / "ssh-stub", SSH_STUB)
        signer = self.write_exec(bin_dir / "signer-stub", SIGNER_STUB)
        key = self.tmp / "key.pub"
        key.write_text("ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIStubKey test\n")

        self.home = self.tmp / "home"
        self.xdg = self.home / ".config"
        (self.xdg / "git").mkdir(parents=True)
        self.owner_config = self.xdg / "git" / "config"
        aliases = "".join(
            f"\t{name} = {git_quote(nix_alias(name, self.xdg))}\n"
            for name in ("ocommit", "opush", "opull", "mcommit", "mpush", "mpull"))
        # The owner's home-manager file: helpers that must not be asked by
        # default, signing on (as signByDefault would set it), and the real
        # aliases.
        self.owner_config.write_text(
            "[user]\n\tname = Owner\n\temail = owner@example.com\n"
            f"\tsigningkey = {key}\n"
            "[credential]\n\thelper = owner\n"
            '[credential "https://github.com"]\n\thelper = owner-github\n'
            "[commit]\n\tgpgsign = true\n"
            f"[gpg]\n\tformat = ssh\n[gpg \"ssh\"]\n\tprogram = {signer}\n"
            f"[core]\n\tsshCommand = {ssh}\n"
            f"[alias]\n{aliases}")
        self.agent_config = self.home / ".gitconfig"
        shutil.copy(AGENT_GITCONFIG, self.agent_config)

        self.env = {
            "PATH": f"{bin_dir}:{os.environ['PATH']}",
            "HOME": str(self.home),
            "XDG_CONFIG_HOME": str(self.xdg),
            "USER": "tester",
            "GIT_CONFIG_NOSYSTEM": "1",
            # What a login shell gets from home-manager.
            **session_vars(),
            "GCA_STUB": str(self.stub),
            "GIT_CREDENTIAL_AGENT_SECURITY": str(self.security),
            "GIT_CREDENTIAL_AGENT_GH": str(self.gh),
        }
        self.repo = self.tmp / "repo"
        self.repo.mkdir()
        self.git("init", "-q")
        self.git("remote", "add", "origin", SSH_URL)

    def tearDown(self):
        shutil.rmtree(self.tmp)

    @staticmethod
    def write_exec(path: Path, text: str) -> Path:
        path.write_text(text)
        path.chmod(0o755)
        return path

    def without(self, line: str):
        """Drop one line from the agent defaults: the red case for its guard."""
        text = self.agent_config.read_text()
        self.assertIn(line + "\n", text)
        self.agent_config.write_text(text.replace(line + "\n", "", 1))

    def git(self, *args, stdin=None, env=None):
        return subprocess.run(["git", *args], cwd=self.repo, env={**self.env, **(env or {})},
                              input=stdin, capture_output=True, text=True,
                              timeout=30, start_new_session=True)

    def drop_session_override(self):
        for key in SESSION_GIT_KEYS:
            self.env.pop(key, None)

    def owner_git(self, *args, stdin=None):
        """What the o-commands run: the session override cleared, the owner's file only."""
        env = {k: v for k, v in self.env.items() if k not in SESSION_GIT_KEYS}
        return subprocess.run(["git", *args], cwd=self.repo,
                              env={**env, "GIT_CONFIG_GLOBAL": str(self.owner_config)},
                              input=stdin, capture_output=True, text=True,
                              timeout=30, start_new_session=True)

    def repo_signs(self):
        """The repo's own .git/config turns signing on, as several of the owner's do."""
        self.git("config", "--local", "commit.gpgsign", "true")

    def config(self, *args) -> str:
        return self.git("config", *args).stdout.strip()

    def asked(self) -> list[str]:
        return sorted(p.name for p in self.stub.iterdir() if p.name.startswith("git-credential-"))

    def gh_exec(self, *args, env=None):
        return subprocess.run([sys.executable, "-I", str(SCRIPT), "gh-exec", *args],
                              cwd=self.repo, env={**self.env, **(env or {})},
                              capture_output=True, text=True, timeout=30,
                              start_new_session=True)

    def commit(self, *args) -> bool:
        """Make a commit; True when it is signed."""
        (self.repo / "f").write_text(str(len(list(self.repo.iterdir()))))
        self.git("add", "f")
        proc = self.git(*args, "-q", "-m", "test")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        return "gpgsig" in self.git("cat-file", "commit", "HEAD").stdout

    # -- the defaults -----------------------------------------------------

    def test_defaults_turn_on_the_agent_settings(self):
        self.assertEqual(self.config("--bool", "agent.github"), "true")
        self.assertEqual(self.config("--bool", "commit.gpgsign"), "false")
        self.assertEqual(self.config("--bool", "tag.gpgsign"), "false")

    def test_ssh_remotes_go_over_https(self):
        for url in (SSH_URL, "ssh://git@github.com/Acme-Org/site.git"):
            with self.subTest(url=url):
                self.assertEqual(self.git("ls-remote", "--get-url", url).stdout.strip(), HTTPS_URL)

    def test_red_without_the_rewrite_ssh_stays(self):
        self.without("\tinsteadOf = git@github.com:")
        self.assertEqual(self.git("ls-remote", "--get-url", SSH_URL).stdout.strip(), SSH_URL)

    def test_only_the_agent_is_asked_and_gets_the_path(self):
        proc = self.git("credential", "fill", stdin=GET_INPUT)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("password=git-credential-agent-secret\n", proc.stdout)
        self.assertEqual(self.asked(), ["git-credential-agent-get"])
        self.assertIn("path=acme-org/site.git\n",
                      (self.stub / "git-credential-agent-get").read_text())

    def test_red_without_the_helper_reset_the_owner_answers(self):
        self.without("\thelper =")
        proc = self.git("credential", "fill", stdin=GET_INPUT)
        self.assertIn("password=git-credential-owner-secret\n", proc.stdout)

    def test_other_hosts_keep_their_helpers(self):
        proc = self.git("credential", "fill",
                        stdin="protocol=https\nhost=gitlab.com\npath=x/y\n\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("password=git-credential-owner-secret\n", proc.stdout)
        self.assertNotIn("git-credential-agent-get", self.asked())

    def test_commits_are_unsigned_by_default(self):
        self.assertFalse(self.commit("commit"))
        self.assertFalse((self.stub / "signed").exists())

    def test_red_without_the_default_commits_are_signed(self):
        self.drop_session_override()
        self.without("\tgpgsign = false")
        self.assertTrue(self.commit("commit"))

    def test_session_has_the_override(self):
        self.assertEqual({k: session_vars().get(k) for k in SESSION_GIT_KEYS}, {
            "GIT_CONFIG_COUNT": "1",
            "GIT_CONFIG_KEY_0": "commit.gpgsign",
            "GIT_CONFIG_VALUE_0": "false",
        })
        self.assertEqual(session_vars().get("GIT_TERMINAL_PROMPT"), "0")

    def test_commits_are_unsigned_even_where_the_repo_signs(self):
        self.repo_signs()
        self.assertFalse(self.commit("commit"))
        self.assertFalse((self.stub / "signed").exists())

    def test_red_without_the_session_override_the_repo_signs(self):
        self.repo_signs()
        self.drop_session_override()
        self.assertTrue(self.commit("commit"))

    def test_ocommit_signs_where_the_repo_signs(self):
        self.repo_signs()
        self.assertTrue(self.commit("ocommit"))

    def test_ocommit_clears_the_session_override(self):
        # Without its -c, ocommit still signs from the owner's own
        # commit.gpgsign=true, because it drops the session override.
        text = self.owner_config.read_text()
        self.owner_config.write_text(text.replace(" -c commit.gpgsign=true", ""))
        self.assertTrue(self.commit("ocommit"))

    def test_red_ocommit_without_the_clear_does_not_sign(self):
        text = self.owner_config.read_text()
        text = text.replace(" -c commit.gpgsign=true", "")
        text = text.replace("unset GIT_CONFIG_COUNT GIT_CONFIG_KEY_0 GIT_CONFIG_VALUE_0; ", "")
        self.owner_config.write_text(text)
        self.assertFalse(self.commit("ocommit"))

    def test_every_owner_command_clears_the_session_override(self):
        for name in ("ocommit", "opush", "opull"):
            with self.subTest(alias=name):
                self.assertTrue(nix_alias(name, self.xdg).startswith(
                    "!unset GIT_CONFIG_COUNT GIT_CONFIG_KEY_0 GIT_CONFIG_VALUE_0; "))
        # ogh clears them in owner_gh.py, before it runs gh (VID-885).
        self.assertIn("owner_gh.py", ogh_script())
        self.assertTrue({"GIT_CONFIG_COUNT", "GIT_CONFIG_KEY_0",
                         "GIT_CONFIG_VALUE_0"} <= set(owner_gh.DROPPED))

    def test_mcommit_is_plain_commit(self):
        self.assertFalse(self.commit("mcommit"))

    def test_gh_gets_the_owners_token(self):
        (self.stub / "items" / "agent-github-acme-org").write_text(TOKEN + "\n")
        proc = self.gh_exec("pr", "list")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertNotIn(TOKEN, proc.stdout + proc.stderr)
        self.assertEqual((self.stub / "gh-token").read_text(), TOKEN)
        self.assertEqual((self.stub / "gh-args").read_text(), "pr\nlist\n")

    # -- the owner's opt-outs ---------------------------------------------

    def test_owner_config_has_everything_the_owner_set_and_nothing_of_the_agents(self):
        self.assertEqual(self.owner_git("config", "user.name").stdout.strip(), "Owner")
        self.assertEqual(self.owner_git("config", "gpg.format").stdout.strip(), "ssh")
        self.assertIn("opush", self.owner_git("config", "--get-regexp", "^alias\\.").stdout)
        self.assertEqual(self.owner_git("config", "agent.github").returncode, 1)
        self.assertEqual(self.owner_git("config", "--bool", "commit.gpgsign").stdout.strip(), "true")
        self.assertEqual(
            self.owner_git("ls-remote", "--get-url", SSH_URL).stdout.strip(), SSH_URL)
        # The owner's helpers answer, in the owner's order; the agent is never asked.
        proc = self.owner_git("credential", "fill", stdin=GET_INPUT)
        self.assertIn("password=git-credential-owner-secret\n", proc.stdout)
        self.assertNotIn("git-credential-agent-get", self.asked())

    def test_ocommit_signs(self):
        self.assertTrue(self.commit("ocommit"))
        self.assertTrue((self.stub / "signed").exists())

    def test_ocommit_signs_even_without_sign_by_default(self):
        text = self.owner_config.read_text()
        self.owner_config.write_text(text.replace("[commit]\n\tgpgsign = true\n", ""))
        self.assertTrue(self.commit("ocommit"))

    def test_red_ocommit_without_its_flag_does_not_sign(self):
        text = self.owner_config.read_text()
        text = text.replace("[commit]\n\tgpgsign = true\n", "")
        self.owner_config.write_text(text.replace(" -c commit.gpgsign=true", ""))
        self.assertFalse(self.commit("ocommit"))

    def test_opush_goes_over_ssh(self):
        self.git("commit", "--allow-empty", "-q", "-m", "x")
        proc = self.git("opush", "origin", "HEAD:refs/heads/test")
        self.assertNotEqual(proc.returncode, 0)  # the ssh stub refuses
        self.assertIn("git@github.com", (self.stub / "ssh-args").read_text())
        self.assertNotIn("git-credential-agent-get", self.asked())

    def test_opull_goes_over_ssh(self):
        self.git("opull", "origin", "main")
        self.assertIn("git@github.com", (self.stub / "ssh-args").read_text())

    def test_ogh_runs_the_real_gh_with_the_owners_config(self):
        # ogh is owner_gh.py on nix's gh and op by absolute path (VID-885);
        # test_owner_gh.py covers what it does with them.
        script = ogh_script()
        self.assertIn("export OGH_GH=${gh}/bin/gh", script)
        self.assertIn("export OGH_OP=/opt/homebrew/bin/op", script)
        self.assertIn('export OGH_GIT_CONFIG_GLOBAL="${config.xdg.configHome}/git/config"', script)
        self.assertIn("exec ${python3}/bin/python3 -I ${./git/credential-agent/owner_gh.py}", script)
        self.assertNotIn("gh-exec", script)
        self.assertTrue({"GH_TOKEN", "GITHUB_TOKEN"} <= set(owner_gh.DROPPED))

    def test_ogh_gets_no_agent_token(self):
        # Even if ogh went through the wrapper, the owner's config has no
        # agent.github, so no token would be set.
        (self.stub / "items" / "agent-github-acme-org").write_text(TOKEN + "\n")
        proc = self.gh_exec("auth", "status", env={"GIT_CONFIG_GLOBAL": str(self.owner_config)})
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual((self.stub / "gh-token").read_text(), "<unset>")

    def test_red_plain_gh_does_get_the_token(self):
        (self.stub / "items" / "agent-github-acme-org").write_text(TOKEN + "\n")
        self.gh_exec("auth", "status")
        self.assertEqual((self.stub / "gh-token").read_text(), TOKEN)


class InstallTest(unittest.TestCase):
    def test_the_defaults_are_installed_as_the_home_gitconfig(self):
        text = HOME_DARWIN.read_text()
        self.assertIn('".gitconfig".source = ./git/credential-agent/agent.gitconfig;', text)
        self.assertEqual(session_vars()["GIT_TERMINAL_PROMPT"], "0")

    def test_claude_settings_no_longer_carry_a_switch(self):
        settings = (REPO_ROOT / "claude" / "settings.json").read_text()
        self.assertNotIn("GIT_CONFIG_COUNT", settings)


if __name__ == "__main__":
    unittest.main()
