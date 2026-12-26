"""Tests for job_completed.py (VID-855). A temp dir stands in for the
runner's work directory; the real one is never touched."""

import io
import os
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import job_completed  # noqa: E402


def touch(path):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8") as f:
        f.write("left behind\n")


class Cleanup(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.base = os.path.realpath(tmp.name)
        self.root = os.path.join(self.base, "_work", "dotfiles")
        self.workspace = os.path.join(self.root, "dotfiles")
        self.temp = os.path.join(self.root, "_temp")
        self.outside = os.path.join(self.base, "state")
        for d in (self.workspace, self.temp, self.outside):
            os.makedirs(d)
        touch(os.path.join(self.workspace, "result", "deep", "file"))
        touch(os.path.join(self.workspace, ".git", "config"))
        touch(os.path.join(self.temp, "scratch"))
        touch(os.path.join(self.outside, "registration"))
        self.tmp = os.path.join(self.base, "tmp")
        touch(os.path.join(self.tmp, "nix-build-1", "out"))
        touch(os.path.join(self.tmp, "file"))

    def run_main(self, env):
        err = io.StringIO()
        code = job_completed.main(env, root=self.root, tmp_root=self.tmp,
                                  err=err)
        return code, err.getvalue()

    def test_empties_the_jobs_tmpdir_whatever_the_env_says(self):
        self.run_main({})
        self.assertEqual(os.listdir(self.tmp), [])
        self.assertTrue(os.path.isdir(self.tmp))

    def test_a_symlinked_tmpdir_is_left_alone(self):
        os.rename(self.tmp, self.tmp + "-real")
        os.symlink(self.outside, self.tmp)
        self.run_main({})
        self.assertEqual(os.listdir(self.outside), ["registration"])

    def test_a_missing_tmpdir_is_harmless(self):
        os.rename(self.tmp, self.tmp + "-gone")
        code, _ = self.run_main({})
        self.assertEqual(code, 0)

    def test_empties_workspace_and_temp_but_keeps_the_dirs(self):
        code, err = self.run_main({"GITHUB_WORKSPACE": self.workspace,
                                   "RUNNER_TEMP": self.temp})
        self.assertEqual(code, 0)
        self.assertEqual(err, "")
        self.assertEqual(os.listdir(self.workspace), [])
        self.assertEqual(os.listdir(self.temp), [])
        self.assertTrue(os.path.isdir(self.workspace))

    def test_never_touches_a_path_outside_the_work_root(self):
        code, err = self.run_main({"GITHUB_WORKSPACE": self.outside})
        self.assertEqual(code, 0)
        self.assertIn("skipping", err)
        self.assertEqual(os.listdir(self.outside), ["registration"])

    def test_dot_dot_cannot_escape_the_work_root(self):
        sneaky = os.path.join(self.root, "..", "..", "state")
        _, err = self.run_main({"GITHUB_WORKSPACE": sneaky})
        self.assertIn("skipping", err)
        self.assertEqual(os.listdir(self.outside), ["registration"])

    def test_a_symlink_out_of_the_work_root_is_skipped(self):
        link = os.path.join(self.root, "escape")
        os.symlink(self.outside, link)
        _, err = self.run_main({"GITHUB_WORKSPACE": link})
        self.assertIn("skipping", err)
        self.assertEqual(os.listdir(self.outside), ["registration"])

    def test_symlinks_inside_are_removed_not_followed(self):
        os.symlink(self.outside, os.path.join(self.workspace, "to-state"))
        self.run_main({"GITHUB_WORKSPACE": self.workspace})
        self.assertEqual(os.listdir(self.workspace), [])
        self.assertEqual(os.listdir(self.outside), ["registration"])

    def test_the_work_root_itself_is_not_emptied(self):
        _, err = self.run_main({"GITHUB_WORKSPACE": self.root})
        self.assertIn("skipping", err)
        self.assertTrue(os.path.isdir(self.workspace))

    def test_unset_and_missing_dirs_are_harmless(self):
        code, err = self.run_main(
            {"RUNNER_TEMP": os.path.join(self.root, "gone")})
        self.assertEqual(code, 0)
        self.assertIn("skipping ''", err)


if __name__ == "__main__":
    unittest.main()
