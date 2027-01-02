"""Tests for switch_preflight.py.

The checks run against real, throwaway git repositories in a temp folder: a
main checkout, a linked worktree of it, and origin/main set with update-ref
(no network, no remote). Git runs with the global and system config switched
off, so nothing signs, prompts or reads the owner's settings.
"""

import io
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

import switch_preflight

GIT_ENV = {
    **os.environ,
    "GIT_CONFIG_GLOBAL": os.devnull,
    "GIT_CONFIG_NOSYSTEM": "1",
    "GIT_AUTHOR_NAME": "t", "GIT_AUTHOR_EMAIL": "t@example.invalid",
    "GIT_COMMITTER_NAME": "t", "GIT_COMMITTER_EMAIL": "t@example.invalid",
}


def git(folder: Path, *args: str) -> str:
    done = subprocess.run(["git", "-C", str(folder), *args], env=GIT_ENV,
                          capture_output=True, text=True, check=True)
    return done.stdout.strip()


def commit(folder: Path, name: str) -> str:
    (folder / name).write_text(name)
    git(folder, "add", name)
    git(folder, "commit", "-q", "-m", name)
    return git(folder, "rev-parse", "HEAD")


class Preflight(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = Path(os.path.realpath(self.tmp.name))
        self.main = root / "dotfiles"
        self.main.mkdir()
        git(self.main, "init", "-q", "-b", "main")
        self.first = commit(self.main, "a")
        git(self.main, "update-ref", "refs/remotes/origin/main", self.first)
        self.worktree = self.main / ".worktrees" / "applier"
        git(self.main, "worktree", "add", "-q", "--detach", str(self.worktree), self.first)
        self.home = root / "home"
        self.home.mkdir()
        self.env = {"HOME": str(self.home)}

    def tearDown(self):
        self.tmp.cleanup()

    def preflight(self, folder: Path, **env):
        out = io.StringIO()
        code = switch_preflight.main([str(folder)], {**self.env, **env}, out=out)
        return code, out.getvalue()

    def test_main_checkout_at_origin_main_passes(self):
        code, out = self.preflight(self.main)
        self.assertEqual(code, 0, out)
        self.assertIn("✅ switch preflight", out)

    def test_a_linked_worktree_is_refused_even_at_origin_main(self):
        # 01-02: the applier's worktree built fa8344b while the links read
        # the main checkout at an older commit.
        code, out = self.preflight(self.worktree)
        self.assertEqual(code, 1)
        self.assertIn("❌ switch refused", out)
        self.assertIn("linked worktree", out)
        self.assertIn(str(self.main), out)

    def test_a_main_checkout_behind_origin_main_is_refused(self):
        git(self.main, "update-ref", "refs/remotes/origin/main", commit(self.main, "b"))
        git(self.main, "reset", "-q", "--keep", self.first)
        code, out = self.preflight(self.main)
        self.assertEqual(code, 1)
        self.assertIn("fast-forward the main checkout first", out)

    def test_a_pinned_commit_is_accepted_when_head_is_it(self):
        ahead = commit(self.main, "b")
        self.assertEqual(self.preflight(self.main)[0], 1)  # not origin/main
        code, out = self.preflight(self.main, SWITCH_COMMIT=ahead[:10])
        self.assertEqual(code, 0, out)

    def test_a_pinned_commit_that_is_not_head_is_refused(self):
        code, out = self.preflight(self.main, SWITCH_COMMIT=commit(self.main, "b"))
        self.assertEqual(code, 0, out)
        git(self.main, "reset", "-q", "--keep", self.first)
        code, out = self.preflight(self.main, SWITCH_COMMIT=git(self.main, "rev-parse", "main@{1}"))
        self.assertEqual(code, 1)
        self.assertIn("not the pinned SWITCH_COMMIT", out)

    def test_a_pinned_name_that_is_no_commit_is_refused(self):
        code, out = self.preflight(self.main, SWITCH_COMMIT="no-such-ref")
        self.assertEqual(code, 1)
        self.assertIn("names no commit", out)

    def test_no_origin_main_is_refused(self):
        git(self.main, "update-ref", "-d", "refs/remotes/origin/main")
        code, out = self.preflight(self.main)
        self.assertEqual(code, 1)
        self.assertIn("origin/main is unknown", out)

    def test_a_folder_without_git_is_refused(self):
        plain = self.home / "copy"
        plain.mkdir()
        code, out = self.preflight(plain)
        self.assertEqual(code, 1)
        self.assertIn("not a git checkout", out)

    def test_dotfiles_pointing_elsewhere_and_a_dirty_tree_are_reported_not_refused(self):
        (self.home / ".dotfiles").symlink_to(self.worktree)
        (self.main / "a").write_text("edited")
        code, out = self.preflight(self.main)
        self.assertEqual(code, 0, out)
        self.assertIn(f"~/.dotfiles points at {self.worktree}", out)
        self.assertIn("1 tracked file(s) modified", out)

    def test_skip_is_loud(self):
        code, out = self.preflight(self.worktree, SWITCH_PREFLIGHT="skip")
        self.assertEqual(code, 0)
        self.assertIn("SWITCH_PREFLIGHT=skip", out)


class Problems(unittest.TestCase):
    def state(self, **changes):
        base = dict(toplevel=Path("/d"), main_checkout=Path("/d"), dotfiles_link=None,
                    head="a" * 40, origin_main="a" * 40, pinned_name=None, pinned=None, dirty=[])
        return switch_preflight.State(**{**base, **changes})

    def test_clean(self):
        self.assertEqual(switch_preflight.problems(self.state()), [])

    def test_worktree_and_behind_are_both_reported(self):
        found = switch_preflight.problems(self.state(toplevel=Path("/d/.worktrees/x"), origin_main="b" * 40))
        self.assertEqual(len(found), 2)


if __name__ == "__main__":
    unittest.main()
