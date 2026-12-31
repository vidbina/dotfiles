"""Tests for git_credential_agent.py (VID-880).

The pure functions are tested directly. The whole program then runs against
a stub `security` (keychain items are files under the test's folder), a stub
`gh` (it records its arguments and GH_TOKEN in files, never on stdout) and a
throwaway git repo. Nothing here reads the real keychain or talks to GitHub.
"""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).parent))
import git_credential_agent as gca  # noqa: E402

SCRIPT = Path(__file__).with_name("git_credential_agent.py")
TOKEN = "github_pat_TESTSENTINEL0123456789"

SECURITY_STUB = r"""#!/usr/bin/env bash
set -eu
dir="$GCA_STUB"
printf '%s\n' "$*" >>"$dir/calls"
cmd="$1"; shift
service=""
while [ $# -gt 0 ]; do
  case "$1" in
    -s) service="$2"; shift 2 ;;
    *) shift ;;
  esac
done
case "$cmd" in
  find-generic-password)
    if [ -f "$dir/items/$service" ]; then
      cat "$dir/items/$service"
    else
      echo "security: SecKeychainSearchCopyNext: The specified item could not be found in the keychain." >&2
      exit 44
    fi ;;
  add-generic-password) echo "stub: setup must not run here" >&2; exit 99 ;;
  *) echo "stub: unexpected command $cmd" >&2; exit 98 ;;
esac
"""

GH_STUB = r"""#!/usr/bin/env bash
set -eu
printf '%s\n' "$@" >"$GCA_STUB/gh-args"
printf '%s' "${GH_TOKEN-<unset>}" >"$GCA_STUB/gh-token"
echo "stub gh ran"
"""


class OwnerFromTest(unittest.TestCase):
    def test_every_github_url_form(self):
        for url in [
            "https://github.com/vidbina/dotfiles.git",
            "https://github.com/vidbina/dotfiles",
            "https://github.com/vidbina/dotfiles/",
            "https://x-access-token:secret@github.com/vidbina/dotfiles.git",
            "https://github.com:443/vidbina/dotfiles",
            "http://github.com/vidbina/dotfiles",
            "git@github.com:vidbina/dotfiles.git",
            "git@github.com:vidbina/dotfiles",
            "github.com:vidbina/dotfiles",
            "ssh://git@github.com/vidbina/dotfiles",
            "ssh://git@github.com:22/vidbina/dotfiles.git",
            "vidbina/dotfiles.git",
            "vidbina/dotfiles",
            "/vidbina/dotfiles",
        ]:
            with self.subTest(url=url):
                self.assertEqual(gca.owner_from(url), "vidbina")

    def test_owner_is_lowercased(self):
        self.assertEqual(gca.owner_from("git@github.com:Acme-Org/x.git"), "acme-org")
        self.assertEqual(gca.owner_from("https://GitHub.com/VidBina/x"), "vidbina")
        self.assertEqual(gca.owner_from("Acme-Org/x.git"), "acme-org")

    def test_other_hosts_are_rejected(self):
        for url in [
            "https://gitlab.com/vidbina/dotfiles",
            "git@tangled.org:vidbina/dotfiles",
            "https://gist.github.com/vidbina/abc",
            "https://github.com.evil.example/vidbina/x",
            "ssh://git@www.github.com/vidbina/x",
        ]:
            with self.subTest(url=url):
                with self.assertRaises(ValueError):
                    gca.owner_from(url)

    def test_malformed_is_rejected(self):
        for value in ["", "   ", "https://github.com/", "https://github.com",
                      "https:///vidbina/x", "ftp://github.com/vidbina/x",
                      "git@github.com:", "-vidbina/x", "vid_bina/x", "../x",
                      "a" * 40 + "/x", "https://github.com/../x"]:
            with self.subTest(value=value):
                with self.assertRaises(ValueError):
                    gca.owner_from(value)

    def test_errors_never_repeat_the_url(self):
        url = "https://user:supersecret@gitlab.com/o/r"
        with self.assertRaises(ValueError) as caught:
            gca.owner_from(url)
        self.assertNotIn("supersecret", str(caught.exception))


class ParserAndServiceTest(unittest.TestCase):
    def test_parses_up_to_the_blank_line(self):
        text = "protocol=https\nhost=github.com\npath=vidbina/dotfiles.git\n\nignored=1\n"
        self.assertEqual(gca.parse_git_credential_input(text), {
            "protocol": "https", "host": "github.com", "path": "vidbina/dotfiles.git"})

    def test_values_keep_their_equals_signs_and_junk_is_skipped(self):
        attrs = gca.parse_git_credential_input("url=https://a/b?x=1\nnoequals\n=novalue\n")
        self.assertEqual(attrs, {"url": "https://a/b?x=1"})

    def test_empty_input(self):
        self.assertEqual(gca.parse_git_credential_input(""), {})

    def test_keychain_service(self):
        self.assertEqual(gca.keychain_service("vidbina"), "agent-github-vidbina")
        self.assertEqual(gca.keychain_service("Acme-Org"), "agent-github-acme-org")
        for bad in ["", "a/b", "-x", "x y"]:
            with self.subTest(owner=bad):
                with self.assertRaises(ValueError):
                    gca.keychain_service(bad)


class GhResolutionTest(unittest.TestCase):
    URLS = {
        "origin": "git@github.com:origin-owner/r.git",
        "upstream": "https://github.com/Upstream-Owner/r",
        "tangled": "git@tangled.org:someone/r",
    }

    def resolve(self, gh_repo=None, args=(), resolved=(), urls=None):
        urls = self.URLS if urls is None else urls
        return gca.resolve_gh_owner(gh_repo, list(args), list(resolved), urls.get)

    def test_gh_repo_wins(self):
        self.assertEqual(self.resolve("env-owner/r", ["-R", "flag-owner/r"], ["upstream"]),
                         "env-owner")
        self.assertEqual(self.resolve("github.com/Env-Owner/r"), "env-owner")

    def test_repo_flag_next(self):
        for args in (["pr", "list", "-R", "flag-owner/r"], ["--repo", "flag-owner/r"],
                     ["--repo=flag-owner/r"], ["-Rflag-owner/r"],
                     ["-R", "https://github.com/flag-owner/r"]):
            with self.subTest(args=args):
                self.assertEqual(self.resolve(None, args, ["upstream"]), "flag-owner")

    def test_flag_after_double_dash_is_not_gh_s(self):
        self.assertEqual(self.resolve(None, ["api", "--", "-R", "x/y"]), "origin-owner")

    def test_set_default_remote_before_origin(self):
        self.assertEqual(self.resolve(None, ["pr", "list"], ["upstream"]), "upstream-owner")

    def test_origin_last(self):
        self.assertEqual(self.resolve(None, ["pr", "list"]), "origin-owner")

    def test_nothing_on_github_fails(self):
        for urls in ({}, {"origin": self.URLS["tangled"]}):
            with self.subTest(urls=urls), self.assertRaises(gca.NoGitHubRepo) as caught:
                self.resolve(urls=urls)
            for way in ("-R owner/repo", "GH_REPO=", "GH_OWNER="):
                self.assertIn(way, str(caught.exception))
        # An explicit repo on another host is an error, not "no repo here".
        with self.assertRaises(ValueError) as caught:
            self.resolve("gitlab.com/o/r")
        self.assertNotIsInstance(caught.exception, gca.NoGitHubRepo)

    def test_a_remote_on_another_host_is_passed_over(self):
        self.assertEqual(self.resolve(None, ["pr", "list"], ["tangled"]), "origin-owner")

    def token_owner(self, gh_owner, gh_repo=None, args=(), urls=None):
        urls = self.URLS if urls is None else urls
        return gca.gh_token_owner(gh_repo, list(args), [], urls.get, gh_owner)

    def test_gh_owner_is_used_only_outside_a_repo(self):
        self.assertEqual(self.token_owner("Acme-Org", urls={}), "acme-org")
        self.assertEqual(self.token_owner("acme-org"), "origin-owner")
        self.assertEqual(self.token_owner("acme-org", args=["-R", "flag-owner/r"], urls={}),
                         "flag-owner")

    def test_outside_a_repo_without_gh_owner_fails_closed(self):
        for gh_owner in (None, ""):
            with self.subTest(gh_owner=gh_owner), self.assertRaises(gca.NoGitHubRepo):
                self.token_owner(gh_owner, urls={})

    def test_a_bad_gh_owner_or_repo_never_falls_back(self):
        with self.assertRaises(ValueError) as caught:
            self.token_owner("not/an owner", urls={})
        self.assertIn("GH_OWNER", str(caught.exception))
        with self.assertRaises(ValueError):
            self.token_owner("acme-org", gh_repo="gitlab.com/o/r")

    def test_repo_flag(self):
        self.assertIsNone(gca.repo_flag(["pr", "list"]))
        self.assertIsNone(gca.repo_flag(["-R"]))
        self.assertEqual(gca.repo_flag(["-R", "o/r"]), "o/r")


class CredentialForTest(unittest.TestCase):
    """credential_for with fake lookups, so no process runs."""

    def lookup(self, *results):
        calls = list(results)
        return lambda owner, env: calls.pop(0)

    def test_answers_github(self):
        out = gca.credential_for(
            {"protocol": "https", "host": "github.com", "path": "VidBina/dotfiles.git"},
            {}, False, lookup=self.lookup((0, TOKEN)))
        self.assertEqual(out, f"username=x-access-token\npassword={TOKEN}\n")

    def test_declines_other_hosts(self):
        for attrs in ({"protocol": "https", "host": "gitlab.com", "path": "o/r"},
                      {"protocol": "http", "host": "github.com", "path": "o/r"}):
            self.assertEqual(gca.credential_for(attrs, {}, False, lookup=None), "")

    def test_needs_path(self):
        with self.assertRaises(gca.AgentError):
            gca.credential_for({"protocol": "https", "host": "github.com"}, {}, False)

    def test_missing_runs_setup_only_when_interactive(self):
        setups = []
        def do_setup(owner, env):
            setups.append(owner)
            return 0
        attrs = {"protocol": "https", "host": "github.com", "path": "vidbina/x"}
        out = gca.credential_for(attrs, {}, True, lookup=self.lookup((44, ""), (0, TOKEN)),
                                 do_setup=do_setup)
        self.assertIn(f"password={TOKEN}", out)
        self.assertEqual(setups, ["vidbina"])
        setups.clear()
        with self.assertRaises(gca.AgentError):
            gca.credential_for(attrs, {}, False, lookup=self.lookup((44, "")), do_setup=do_setup)
        self.assertEqual(setups, [])

    def test_other_security_failures(self):
        attrs = {"protocol": "https", "host": "github.com", "path": "vidbina/x"}
        with self.assertRaises(gca.AgentError) as caught:
            gca.credential_for(attrs, {}, False, lookup=self.lookup((51, "")))
        self.assertIn("security exit 51", str(caught.exception))


class ProgramTest(unittest.TestCase):
    """The whole program against stubs, never in a terminal."""

    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        self.stub = self.tmp / "stub"
        (self.stub / "items").mkdir(parents=True)
        bin_dir = self.tmp / "bin"
        bin_dir.mkdir()
        self.security = bin_dir / "security"
        self.security.write_text(SECURITY_STUB)
        self.security.chmod(0o755)
        self.gh = bin_dir / "gh"
        self.gh.write_text(GH_STUB)
        self.gh.chmod(0o755)
        self.home = self.tmp / "home"
        self.home.mkdir()
        self.env = {
            "PATH": f"{bin_dir}:{os.environ['PATH']}",
            "HOME": str(self.home),
            "USER": "tester",
            "GCA_STUB": str(self.stub),
            "GIT_CREDENTIAL_AGENT_SECURITY": str(self.security),
            "GIT_CREDENTIAL_AGENT_GH": str(self.gh),
            "GIT_CONFIG_GLOBAL": str(self.home / "gitconfig"),
            "GIT_CONFIG_NOSYSTEM": "1",
        }
        # Under `make coverage`, let the script's own process be measured too.
        self.env.update({k: v for k, v in os.environ.items() if k.startswith("COVERAGE_")})
        self.repo = self.tmp / "repo"
        self.repo.mkdir()
        self.git("init", "-q")
        self.git("remote", "add", "origin", "git@github.com:VidBina/dotfiles.git")

    def tearDown(self):
        shutil.rmtree(self.tmp)

    def git(self, *args):
        subprocess.run(["git", *args], cwd=self.repo, env=self.env, check=True,
                       stdout=subprocess.DEVNULL)

    def store_token(self, owner, token=TOKEN):
        (self.stub / "items" / f"agent-github-{owner}").write_text(token + "\n")

    def run_agent(self, *args, stdin=""):
        # A new session has no controlling terminal, so /dev/tty can't open
        # and nothing can prompt, even when the tests run in a terminal.
        return subprocess.run([sys.executable, "-I", str(SCRIPT), *args], input=stdin,
                              capture_output=True, text=True, env=self.env,
                              cwd=self.repo, timeout=30, start_new_session=True)

    def calls(self):
        path = self.stub / "calls"
        return path.read_text().splitlines() if path.exists() else []

    def assert_no_token(self, proc):
        self.assertNotIn(TOKEN, proc.stdout)
        self.assertNotIn(TOKEN, proc.stderr)

    GET_INPUT = "protocol=https\nhost=github.com\npath=vidbina/dotfiles.git\n\n"

    def test_get_with_the_item_present(self):
        self.store_token("vidbina")
        proc = self.run_agent("get", stdin=self.GET_INPUT)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, f"username=x-access-token\npassword={TOKEN}\n")
        self.assertNotIn(TOKEN, proc.stderr)
        self.assertEqual(self.calls(),
                         ["find-generic-password -a tester -s agent-github-vidbina -w"])

    def test_get_picks_the_owner_from_path(self):
        self.store_token("vidbina", "vidbina-token")
        self.store_token("acme-org", "acme-token")
        proc = self.run_agent("get", stdin="protocol=https\nhost=github.com\n"
                                           "path=Acme-Org/site.git\n\n")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("password=acme-token\n", proc.stdout)
        self.assertNotIn("vidbina-token", proc.stdout)

    def test_get_with_the_item_missing_fails_fast(self):
        proc = self.run_agent("get", stdin=self.GET_INPUT)
        self.assertEqual(proc.returncode, 1)
        self.assertEqual(proc.stdout, "quit=1\n")
        self.assertIn("no agent token for vidbina", proc.stderr)
        self.assertEqual(len(proc.stderr.strip().splitlines()), 1)
        self.assertFalse(any("add-generic-password" in c for c in self.calls()))

    def test_get_declines_other_hosts(self):
        self.store_token("vidbina")
        proc = self.run_agent("get", stdin="protocol=https\nhost=gitlab.com\npath=vidbina/x\n\n")
        self.assertEqual((proc.returncode, proc.stdout), (0, ""))
        self.assertEqual(self.calls(), [])

    def test_store_and_erase_do_nothing(self):
        self.store_token("vidbina")
        for command in ("store", "erase"):
            with self.subTest(command=command):
                proc = self.run_agent(command, stdin=self.GET_INPUT.replace(
                    "\n\n", f"\nusername=x-access-token\npassword={TOKEN}\n\n"))
                self.assertEqual((proc.returncode, proc.stdout, proc.stderr), (0, "", ""))
        self.assertEqual(self.calls(), [])

    def test_setup_without_a_terminal_refuses(self):
        proc = self.run_agent("setup", "vidbina")
        self.assertEqual(proc.returncode, 1)
        self.assertIn("needs a terminal", proc.stderr)
        self.assertEqual(self.calls(), [])

    def test_gh_exec_sets_gh_token_when_the_switch_is_on(self):
        self.store_token("vidbina")
        self.git("config", "agent.github", "true")
        proc = self.run_agent("gh-exec", "pr", "list")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, "stub gh ran\n")
        self.assert_no_token(proc)
        self.assertEqual((self.stub / "gh-token").read_text(), TOKEN)
        self.assertEqual((self.stub / "gh-args").read_text(), "pr\nlist\n")

    def test_gh_exec_follows_the_set_default_remote(self):
        self.store_token("acme-org", "acme-token")
        self.git("config", "agent.github", "true")
        self.git("remote", "add", "upstream", "https://github.com/acme-org/site")
        self.git("config", "remote.upstream.gh-resolved", "base")
        proc = self.run_agent("gh-exec", "pr", "list")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual((self.stub / "gh-token").read_text(), "acme-token")

    def test_gh_exec_passes_through_when_the_switch_is_off(self):
        self.store_token("vidbina")
        proc = self.run_agent("gh-exec", "auth", "status")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual((self.stub / "gh-token").read_text(), "<unset>")
        self.assertEqual(self.calls(), [])

    def test_gh_exec_fails_when_nothing_resolves_and_the_switch_is_on(self):
        self.git("config", "agent.github", "true")
        self.git("remote", "set-url", "origin", "git@tangled.org:someone/r")
        proc = self.run_agent("gh-exec", "pr", "list")
        self.assertEqual(proc.returncode, 1)
        self.assertIn("no github.com repository here", proc.stderr)
        self.assertFalse((self.stub / "gh-args").exists())

    def test_gh_exec_with_a_missing_token_fails_fast(self):
        self.git("config", "agent.github", "true")
        proc = self.run_agent("gh-exec", "pr", "list")
        self.assertEqual(proc.returncode, 1)
        self.assertIn("no agent token for vidbina", proc.stderr)
        self.assertFalse((self.stub / "gh-args").exists())

    def test_no_command_prints_the_token(self):
        self.store_token("vidbina")
        self.git("config", "agent.github", "true")
        runs = [
            ("store", self.GET_INPUT), ("erase", self.GET_INPUT),
            ("gh-exec", ""), ("setup", ""), ("token", ""), ("--help", ""),
            ("", ""), ("get", "protocol=https\nhost=github.com\n\n"),
        ]
        for command, stdin in runs:
            with self.subTest(command=command):
                args = [command] if command else []
                if command == "setup":
                    args.append("vidbina")
                self.assert_no_token(self.run_agent(*args, stdin=stdin))
        # The one place it may appear: get's password= line, alone.
        proc = self.run_agent("get", stdin=self.GET_INPUT)
        lines = [line for line in proc.stdout.splitlines() if TOKEN in line]
        self.assertEqual(lines, [f"password={TOKEN}"])

    def test_there_is_no_token_subcommand(self):
        self.store_token("vidbina")
        proc = self.run_agent("token", "vidbina")
        self.assertEqual(proc.returncode, 2)
        self.assertIn("unknown command", proc.stderr)


class OutsideARepoTest(unittest.TestCase):
    """gh-exec from a plain folder, with the agent defaults on (VID-884).

    Borrows ProgramTest's stubs and helpers without rerunning its tests."""

    REPO_LESS = (["search", "prs", "--author", "@me"], ["api", "rate_limit"])

    tearDown = ProgramTest.tearDown
    git = ProgramTest.git
    store_token = ProgramTest.store_token
    run_agent = ProgramTest.run_agent
    calls = ProgramTest.calls
    assert_no_token = ProgramTest.assert_no_token

    def setUp(self):
        ProgramTest.setUp(self)
        self.plain = self.tmp / "plain"
        self.plain.mkdir()
        # The agent defaults, as ~/.gitconfig sets them for everyone.
        (self.home / "gitconfig").write_text("[agent]\n\tgithub = true\n")
        # git must not find a repo above the test folder.
        self.env["GIT_CEILING_DIRECTORIES"] = str(self.tmp)
        self.store_token("vidbina")
        self.store_token("acme-org", "acme-token")

    def run_plain(self, *args, **env):
        saved = dict(self.env)
        self.env.update(env)
        try:
            return subprocess.run([sys.executable, "-I", str(SCRIPT), "gh-exec", *args],
                                  capture_output=True, text=True, env=self.env,
                                  cwd=self.plain, timeout=30, start_new_session=True)
        finally:
            self.env = saved

    def assert_fails_closed(self, proc):
        """gh never ran, so it can't have used the owner's stored login."""
        self.assertNotEqual(proc.returncode, 0, "gh-exec succeeded outside a repo")
        self.assertFalse((self.stub / "gh-args").exists(), "gh ran outside a repo")

    def test_with_gh_owner_gh_gets_that_owners_token(self):
        for args in self.REPO_LESS:
            with self.subTest(args=args):
                proc = self.run_plain(*args, GH_OWNER="Acme-Org")
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assert_no_token(proc)
                self.assertEqual((self.stub / "gh-token").read_text(), "acme-token")
                self.assertEqual((self.stub / "gh-args").read_text().split(), args)

    def test_without_gh_owner_it_fails_with_the_hint(self):
        for args in self.REPO_LESS:
            with self.subTest(args=args):
                proc = self.run_plain(*args)
                self.assert_fails_closed(proc)
                self.assertEqual(proc.returncode, 1)
                for way in ("-R owner/repo", "GH_REPO=owner/repo", "GH_OWNER=<owner>"):
                    self.assertIn(way, proc.stderr)
        self.assertEqual(self.calls(), [])

    def test_a_callers_own_gh_token_does_not_open_it(self):
        proc = self.run_plain("api", "rate_limit", GH_TOKEN="caller-token")
        self.assert_fails_closed(proc)

    def test_a_gh_owner_with_no_token_fails(self):
        proc = self.run_plain("api", "rate_limit", GH_OWNER="nobody")
        self.assert_fails_closed(proc)
        self.assertIn("no agent token for nobody", proc.stderr)
        self.assertFalse(any("add-generic-password" in c for c in self.calls()))

    def test_a_malformed_gh_owner_fails(self):
        proc = self.run_plain("api", "rate_limit", GH_OWNER="not/an owner")
        self.assert_fails_closed(proc)
        self.assertIn("GH_OWNER is not a GitHub owner name", proc.stderr)

    def test_in_a_repo_gh_owner_changes_nothing(self):
        self.env["GH_OWNER"] = "acme-org"
        proc = self.run_agent("gh-exec", "pr", "list")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual((self.stub / "gh-token").read_text(), TOKEN)

    def test_red_a_fallback_to_the_stored_login_would_be_caught(self):
        # With the switch off, gh runs as it would on the owner's own login:
        # no GH_TOKEN, exit 0. The check above must reject exactly that.
        (self.home / "gitconfig").write_text("")
        proc = self.run_plain("api", "rate_limit")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual((self.stub / "gh-token").read_text(), "<unset>")
        with self.assertRaises(AssertionError):
            self.assert_fails_closed(proc)


# The gh wrapper as home-darwin.nix writes it, pointed at this checkout.
WRAPPER = """#!/bin/sh
export GIT_CREDENTIAL_AGENT_SELF="$0"
exec "{python}" -I "{script}" gh-exec "$@"
"""

# A gh that records that it ran, and the GH_TOKEN it got, in files.
NAMED_GH = r"""#!/usr/bin/env bash
set -eu
echo {name} >>"$GCA_STUB/ran"
printf '%s' "${{GH_TOKEN-<unset>}}" >"$GCA_STUB/{name}-token"
"""

# Stands in for mise. Its shims are links to it; `mise which gh` prints the
# gh named in FAKE_MISE_GH, or fails the way mise does when none is active.
FAKE_MISE = r"""#!/usr/bin/env bash
if [ "${1-}" = which ] && [ "${2-}" = gh ]; then
  if [ -n "${FAKE_MISE_GH-}" ]; then echo "$FAKE_MISE_GH"; exit 0; fi
  echo "mise ERROR gh is a mise bin however it is not currently active" >&2
  exit 1
fi
echo shim >>"$GCA_STUB/ran"
exit 97
"""

# Like a mise shim with no version set: runs the next gh on PATH after its
# own folder. Counts how deep it goes, so a loop fails instead of hanging.
PASS_ON_GH = r"""#!/usr/bin/env bash
set -eu
echo pass-on >>"$GCA_STUB/ran"
depth=$(( ${GCA_DEPTH:-0} + 1 )); export GCA_DEPTH=$depth
if [ "$depth" -gt 5 ]; then echo runaway >>"$GCA_STUB/ran"; exit 9; fi
here="${0%/*}"
IFS=:
for dir in $PATH; do
  if [ "$dir" != "$here" ] && [ -x "$dir/gh" ]; then exec "$dir/gh" "$@"; fi
done
exit 8
"""


class PathHandoffTest(unittest.TestCase):
    """The gh wrapper runs the next gh on PATH, mise's included, without looping."""

    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp())
        self.addCleanup(shutil.rmtree, self.tmp)
        self.stub = self.tmp / "stub"
        (self.stub / "items").mkdir(parents=True)
        (self.stub / "items" / "agent-github-vidbina").write_text(TOKEN + "\n")
        security = self.write(self.tmp / "bin" / "security", SECURITY_STUB)
        self.nix_gh = self.write(self.tmp / "nix" / "gh", NAMED_GH.format(name="nix"))
        wrapper = self.write(self.tmp / "store" / "gh-wrapper",
                             WRAPPER.format(python=sys.executable, script=SCRIPT))
        self.agent_dir = self.tmp / "agent-gh"
        self.link(self.agent_dir / "gh", wrapper)
        self.profile = self.tmp / "profile"
        self.link(self.profile / "gh", wrapper)
        # Only what the stubs and the program need: a real system folder could
        # hold a gh (GitHub's runners have /usr/bin/gh).
        self.tools = self.tmp / "tools"
        for tool in ("git", "bash", "env", "cat"):
            self.link(self.tools / tool, Path(shutil.which(tool)))
        self.home = self.tmp / "home"
        self.home.mkdir()
        self.env = {
            "HOME": str(self.home),
            "USER": "tester",
            "GCA_STUB": str(self.stub),
            "GIT_CREDENTIAL_AGENT_SECURITY": str(security),
            "GIT_CREDENTIAL_AGENT_GH": str(self.nix_gh),
            "GIT_CREDENTIAL_AGENT_GH_DIR": str(self.agent_dir),
            "GIT_CONFIG_GLOBAL": str(self.home / "gitconfig"),
            "GIT_CONFIG_NOSYSTEM": "1",
        }
        self.repo = self.tmp / "repo"
        self.repo.mkdir()
        for args in (["init", "-q"],
                     ["remote", "add", "origin", "git@github.com:vidbina/dotfiles.git"],
                     ["config", "agent.github", "true"]):
            subprocess.run(["git", *args], cwd=self.repo, check=True,
                           env={**self.env, "PATH": str(self.tools)})

    def write(self, path, text):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        path.chmod(0o755)
        return path

    def link(self, path, target):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.symlink_to(target)

    def mise(self, active_gh=None):
        """A mise and a shims folder whose gh links to it."""
        mise = self.write(self.tmp / "mise-bin" / "mise", FAKE_MISE)
        self.link(self.tmp / "shims" / "gh", mise)
        if active_gh:
            self.env["FAKE_MISE_GH"] = str(active_gh)
        return self.tmp / "shims"

    def gh(self, *folders):
        """Run plain gh, the way a shell finds it: the agent-gh folder comes first."""
        path = [self.agent_dir, *folders, self.profile, self.tools]
        env = {**self.env, "PATH": os.pathsep.join(map(str, path))}
        proc = subprocess.run(["gh", "pr", "list"], env=env, cwd=self.repo,
                              capture_output=True, text=True, timeout=30,
                              start_new_session=True,
                              executable=str(self.agent_dir / "gh"))
        self.assertNotIn(TOKEN, proc.stdout + proc.stderr)
        return proc

    def ran(self):
        path = self.stub / "ran"
        return path.read_text().split() if path.exists() else []

    def token_of(self, name):
        return (self.stub / f"{name}-token").read_text()

    def test_the_gh_mise_has_active_runs_with_the_token(self):
        mise_gh = self.write(self.tmp / "mise-installs" / "gh", NAMED_GH.format(name="mise"))
        proc = self.gh(self.mise(active_gh=mise_gh))
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.ran(), ["mise"])
        self.assertEqual(self.token_of("mise"), TOKEN)

    def test_a_gh_later_on_path_runs_with_the_token(self):
        self.write(self.tmp / "other" / "gh", NAMED_GH.format(name="other"))
        proc = self.gh(self.tmp / "other")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.ran(), ["other"])
        self.assertEqual(self.token_of("other"), TOKEN)

    def test_with_no_other_gh_nix_gh_runs(self):
        proc = self.gh()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.ran(), ["nix"])
        self.assertEqual(self.token_of("nix"), TOKEN)

    def test_a_mise_shim_with_no_gh_active_is_passed_over(self):
        proc = self.gh(self.mise())
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(self.ran(), ["nix"])  # never "shim"

    def test_a_gh_that_runs_gh_again_does_not_loop(self):
        self.write(self.tmp / "pass-on" / "gh", PASS_ON_GH)
        proc = self.gh(self.tmp / "pass-on")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        # pass-on reaches the wrapper again through the profile; the guard
        # sends that second call straight to nix's gh.
        self.assertEqual(self.ran(), ["pass-on", "nix"])
        self.assertEqual(self.token_of("nix"), TOKEN)

    def test_red_without_the_guard_it_would_loop(self):
        self.write(self.tmp / "pass-on" / "gh", PASS_ON_GH)
        env = {**self.env, "PATH": os.pathsep.join(
            map(str, [self.tmp / "pass-on", self.profile, self.tools])),
            gca.SELF_ENV: str(self.profile / "gh")}
        # Second time round, a wrapper with no guard picks pass-on again.
        self.assertEqual(gca.choose_gh(env), str(self.tmp / "pass-on" / "gh"))
        self.assertEqual(gca.choose_gh({**env, gca.GUARD_ENV: "1"}), str(self.nix_gh))

    def test_run_as_git_credential_agent_it_uses_nix_gh(self):
        self.write(self.tmp / "other" / "gh", NAMED_GH.format(name="other"))
        env = {**self.env, "PATH": os.pathsep.join(map(str, [self.tmp / "other", self.tools]))}
        self.assertEqual(gca.choose_gh(env), str(self.nix_gh))


if __name__ == "__main__":
    unittest.main()
