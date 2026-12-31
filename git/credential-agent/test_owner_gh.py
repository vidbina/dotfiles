"""Tests for owner_gh.py (ogh behind Touch ID, VID-885).

Only stubs: a stub op stands in for 1Password and a stub gh records what it
was given. Nothing here touches a real 1Password item, keychain or gh login.
Run: python3 -m unittest discover -s git/credential-agent -v
"""

from __future__ import annotations

import os
import pty
import stat
import subprocess
import sys
import tempfile
import time
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)

import owner_gh  # noqa: E402

SCRIPT = os.path.join(HERE, "owner_gh.py")
REF = "op://Private/github-owner-pat/credential"
TOKEN = "fake-owner-pat-for-tests"

STUB_OP = """#!/bin/sh
printf '%s\\n' "$*" > "$STUB_DIR/op-args"
case "$STUB_OP_MODE" in
  ok) printf '%s' "$STUB_OP_TOKEN" ;;
  empty) exit 0 ;;
  deny) echo "[ERROR] authorization prompt dismissed" >&2; exit 1 ;;
  slow) exec sleep 5 ;;  # exec: a kill must reach the process holding stdout
esac
"""

STUB_GH = """#!/bin/sh
{
  printf 'args=%s\\n' "$*"
  printf 'token=%s\\n' "${GH_TOKEN-unset}"
  printf 'github_token=%s\\n' "${GITHUB_TOKEN-unset}"
  printf 'git_config_global=%s\\n' "${GIT_CONFIG_GLOBAL-unset}"
  printf 'git_config_count=%s\\n' "${GIT_CONFIG_COUNT-unset}"
} > "$STUB_DIR/gh-ran"
"""


def write_exe(path: str, body: str) -> None:
    with open(path, "w", encoding="utf-8") as handle:
        handle.write(body)
    os.chmod(path, os.stat(path).st_mode | stat.S_IXUSR)


class PureTest(unittest.TestCase):
    def test_ref_file_follows_xdg_then_home(self):
        self.assertEqual(owner_gh.ref_file({"XDG_CONFIG_HOME": "/x", "HOME": "/h"}),
                         "/x/ogh/token-ref")
        self.assertEqual(owner_gh.ref_file({"HOME": "/h"}), "/h/.config/ogh/token-ref")

    def test_parse_ref_takes_one_reference_and_skips_comments(self):
        self.assertEqual(owner_gh.parse_ref(f"# my PAT\n\n  {REF}  \n"), REF)
        self.assertEqual(owner_gh.parse_ref("op://v/i/section/field"),
                         "op://v/i/section/field")

    def test_parse_ref_refuses_anything_else_without_echoing_it(self):
        for text in ("", "# only a comment\n", f"{REF}\n{REF}\n",
                     "github_pat_looks_like_a_token", "op://vault-only",
                     "op://v/i", "op://v/i/f with space", "https://v/i/f"):
            with self.subTest(text=text):
                with self.assertRaises(ValueError) as caught:
                    owner_gh.parse_ref(text)
                if text.strip():
                    self.assertNotIn(text.strip(), str(caught.exception))

    def test_no_terminal_means_fail_at_once(self):
        self.assertIsNone(owner_gh.touch_id_wait(False))
        self.assertEqual(owner_gh.touch_id_wait(True), 60)

    def test_child_env_carries_only_the_owner_token_and_settings(self):
        env = {"PATH": "/bin", "GH_TOKEN": "agent", "GITHUB_TOKEN": "other",
               "GH_ENTERPRISE_TOKEN": "e", "GITHUB_ENTERPRISE_TOKEN": "e",
               "GIT_CONFIG_COUNT": "1", "GIT_CONFIG_KEY_0": "commit.gpgsign",
               "GIT_CONFIG_VALUE_0": "false", "GIT_CONFIG_GLOBAL": "/agent"}
        child = owner_gh.child_env(env, TOKEN, "/owner/git/config")
        self.assertEqual(child, {"PATH": "/bin", "GH_TOKEN": TOKEN,
                                 "GIT_CONFIG_GLOBAL": "/owner/git/config"})
        self.assertEqual(env["GH_TOKEN"], "agent")  # the caller's env is untouched


class ProgramTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.dir = self.tmp.name
        self.op = os.path.join(self.dir, "op")
        self.gh = os.path.join(self.dir, "gh")
        write_exe(self.op, STUB_OP)
        write_exe(self.gh, STUB_GH)
        self.config = os.path.join(self.dir, "config")
        os.makedirs(os.path.join(self.config, "ogh"))
        self.write_ref(f"{REF}\n")

    def tearDown(self):
        self.tmp.cleanup()

    def write_ref(self, text: str) -> None:
        with open(os.path.join(self.config, "ogh", "token-ref"), "w",
                  encoding="utf-8") as handle:
            handle.write(text)

    def env(self, mode: str, **extra: str) -> dict[str, str]:
        env = {"PATH": "/usr/bin:/bin", "HOME": self.dir,
               "XDG_CONFIG_HOME": self.config, "STUB_DIR": self.dir,
               "STUB_OP_MODE": mode, "STUB_OP_TOKEN": TOKEN,
               "OGH_OP": self.op, "OGH_GH": self.gh,
               "OGH_GIT_CONFIG_GLOBAL": "/owner/git/config"}
        env.update(extra)
        return env

    def run_ogh(self, *args: str, mode: str = "ok", tty: bool = True,
                **extra: str) -> subprocess.CompletedProcess:
        if not tty:
            return subprocess.run([sys.executable, "-I", SCRIPT, *args],
                                  env=self.env(mode, **extra),
                                  stdin=subprocess.DEVNULL, capture_output=True,
                                  text=True, timeout=30)
        controller, terminal = pty.openpty()
        try:
            return subprocess.run([sys.executable, "-I", SCRIPT, *args],
                                  env=self.env(mode, **extra), stdin=terminal,
                                  capture_output=True, text=True, timeout=30)
        finally:
            os.close(terminal)
            os.close(controller)

    def gh_ran(self) -> dict[str, str]:
        with open(os.path.join(self.dir, "gh-ran"), encoding="utf-8") as handle:
            return dict(line.split("=", 1) for line in handle.read().splitlines())

    def assert_gh_never_ran(self, proc: subprocess.CompletedProcess) -> None:
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertFalse(os.path.exists(os.path.join(self.dir, "gh-ran")),
                         "gh ran although ogh had no owner token")
        self.assertNotIn(TOKEN, proc.stdout + proc.stderr)
        self.assertNotIn(REF, proc.stdout + proc.stderr)

    def test_approved_runs_gh_with_the_owner_token(self):
        proc = self.run_ogh("pr", "merge", "224", "--squash",
                            GH_TOKEN="agent-token", GITHUB_TOKEN="other",
                            GIT_CONFIG_COUNT="1")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        ran = self.gh_ran()
        self.assertEqual(ran["args"], "pr merge 224 --squash")
        self.assertEqual(ran["token"], TOKEN)
        self.assertEqual(ran["github_token"], "unset")
        self.assertEqual(ran["git_config_global"], "/owner/git/config")
        self.assertEqual(ran["git_config_count"], "unset")
        with open(os.path.join(self.dir, "op-args"), encoding="utf-8") as handle:
            self.assertEqual(handle.read().strip(), f"read --no-newline {REF}")

    def test_no_terminal_fails_at_once_without_asking_op(self):
        started = time.monotonic()
        proc = self.run_ogh("api", "user", mode="slow", tty=False,
                            GH_TOKEN="agent-token")
        self.assertLess(time.monotonic() - started, 4)
        self.assert_gh_never_ran(proc)
        self.assertIn(owner_gh.NEEDS_OWNER, proc.stderr)
        self.assertFalse(os.path.exists(os.path.join(self.dir, "op-args")))

    def test_denied_touch_id_fails_clearly(self):
        proc = self.run_ogh("api", "user", mode="deny")
        self.assert_gh_never_ran(proc)
        self.assertIn("op exit 1", proc.stderr)
        self.assertIn(owner_gh.NEEDS_OWNER, proc.stderr)

    def test_empty_answer_from_op_fails(self):
        self.assert_gh_never_ran(self.run_ogh("api", "user", mode="empty"))

    def test_missing_ref_file_says_where_it_goes(self):
        os.remove(os.path.join(self.config, "ogh", "token-ref"))
        proc = self.run_ogh("api", "user")
        self.assert_gh_never_ran(proc)
        self.assertIn(os.path.join(self.config, "ogh", "token-ref"), proc.stderr)

    def test_bad_ref_file_fails_without_echoing_it(self):
        self.write_ref("github_pat_pasted_by_mistake\n")
        proc = self.run_ogh("api", "user")
        self.assert_gh_never_ran(proc)
        self.assertNotIn("github_pat_pasted_by_mistake", proc.stderr)

    def test_relative_tool_paths_are_refused(self):
        self.assert_gh_never_ran(self.run_ogh("api", "user", OGH_OP="op"))
        self.assert_gh_never_ran(self.run_ogh("api", "user", OGH_GH="gh"))

    def test_red_a_fallback_to_a_stored_login_would_be_caught(self):
        # If ogh ran gh without a token after op failed, gh would fall back
        # to whatever login it has stored: that is the hole this closes.
        for mode in ("deny", "empty"):
            with self.subTest(mode=mode):
                self.assert_gh_never_ran(self.run_ogh("auth", "status", mode=mode))


class TimeoutTest(unittest.TestCase):
    def test_op_waiting_on_touch_id_times_out(self):
        with tempfile.TemporaryDirectory() as tmp:
            op = os.path.join(tmp, "op")
            write_exe(op, STUB_OP)
            env = {"PATH": "/usr/bin:/bin", "STUB_DIR": tmp,
                   "STUB_OP_MODE": "slow", "STUB_OP_TOKEN": TOKEN}
            started = time.monotonic()
            with self.assertRaises(owner_gh.OwnerGhError) as caught:
                owner_gh.read_token(op, REF, 0.5, env)
            self.assertLess(time.monotonic() - started, 4)
            self.assertIn(owner_gh.NEEDS_OWNER, str(caught.exception))
            self.assertNotIn(TOKEN, str(caught.exception))


if __name__ == "__main__":
    unittest.main()
