"""Tests for worklog.py. Standard library unittest.

Run: python3 -m unittest discover -s claude/hooks -p 'test_*.py' -v

Nothing here touches the real ~/.claude/worklog.db: database tests use a
temporary folder, and the stdin-to-stdout tests point HOME at one.
"""

import json
import os
import sqlite3
import subprocess
import sys
import tempfile
import unittest
from contextlib import closing
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import worklog  # noqa: E402
from worklog import (  # noqa: E402
    Project,
    guess_project,
    parse_cwd,
    project_file_code,
    record_heartbeat,
    repo_root,
    resolve_project,
    session_message,
)

# A UserPromptSubmit payload as Claude Code sends it: the multi-line prompt
# arrives with \n escapes inside the JSON string.
MULTI_LINE = json.dumps(
    {
        "session_id": "s1",
        "hook_event_name": "UserPromptSubmit",
        "cwd": "/Users/me/Code/org/dotfiles--b",
        "prompt": "From: dev-lead@dotfiles\nTo: dev-builder@dotfiles\n---\nQueue handoff\twith a tab",
    }
)


def fake_git(answers):
    """A git stand-in: maps the first git argument to its output, else fails."""

    def git(args, cwd):
        return answers.get(args[0])

    return git


class ParseCwd(unittest.TestCase):
    def test_multi_line_prompt_keeps_the_folder(self):
        # The bug in VID-798: echo turned \n into raw newlines and jq gave up.
        self.assertEqual(parse_cwd(MULTI_LINE), "/Users/me/Code/org/dotfiles--b")

    def test_single_line_prompt(self):
        self.assertEqual(parse_cwd('{"cwd": "/tmp/x", "prompt": "hi"}'), "/tmp/x")

    def test_missing_or_null_cwd_is_empty(self):
        for text in ['{"prompt": "hi"}', '{"cwd": null}', '{"cwd": false}']:
            with self.subTest(text):
                self.assertEqual(parse_cwd(text), "")

    def test_unreadable_payload_is_empty(self):
        for text in ["", "not json", "[1, 2]", '"just a string"']:
            with self.subTest(text):
                self.assertEqual(parse_cwd(text), "")


class ProjectCodes(unittest.TestCase):
    def test_project_file_strips_all_whitespace(self):
        self.assertEqual(project_file_code("dotfiles\n"), "dotfiles")
        self.assertEqual(project_file_code("  my proj \t\n"), "myproj")

    def test_guess_from_remote_urls(self):
        for remote, want in [
            ("git@github.com:vidbina/dotfiles.git", "dotfiles"),
            ("https://github.com/vidbina/dotfiles", "dotfiles"),
            ("https://github.com/vidbina/dotfiles.git/", "dotfiles"),
            ("git@github.com:asabina-de/flashy-flutter-app.git", "flashy"),
            ("git@github.com:org/MyRepo.git", "myrepo"),
        ]:
            with self.subTest(remote):
                self.assertEqual(guess_project(remote), want)

    def test_guess_from_folder_when_there_is_no_remote(self):
        self.assertEqual(guess_project("/Users/me/Code/vidbina/dotfiles--b"), "dotfiles")
        self.assertEqual(guess_project("/tmp/Scratch"), "scratch")

    def test_guess_keeps_a_bare_dot_git(self):
        self.assertEqual(guess_project("/x/.git"), ".git")


class ResolveProject(unittest.TestCase):
    def test_project_file_at_the_root_wins(self):
        with tempfile.TemporaryDirectory() as root:
            Path(root, ".worklog-project").write_text("dotfiles\n")
            git = fake_git({"remote": "git@github.com:x/other.git"})
            self.assertEqual(resolve_project(root, root, git), Project("dotfiles", True))

    def test_guess_from_remote_without_a_project_file(self):
        with tempfile.TemporaryDirectory() as root:
            git = fake_git({"remote": "git@github.com:x/flashy-flutter-app.git"})
            self.assertEqual(resolve_project(root, root, git), Project("flashy", False))

    def test_guess_from_folder_without_a_remote(self):
        with tempfile.TemporaryDirectory() as parent:
            folder = Path(parent, "Side-Project")
            folder.mkdir()
            self.assertEqual(resolve_project(str(folder), str(folder), fake_git({})), Project("side", False))

    def test_missing_folder_gives_no_project(self):
        self.assertEqual(resolve_project("/no/such/folder", "/no/such/folder", fake_git({})), Project("", False))

    def test_repo_root_falls_back_to_the_folder(self):
        self.assertEqual(repo_root("/a/b", fake_git({"rev-parse": "/a"})), "/a")
        self.assertEqual(repo_root("/a/b", fake_git({})), "/a/b")


class SessionMessage(unittest.TestCase):
    def test_confirmed(self):
        text = session_message(Project("dotfiles", True), "/r/sub", "/r")
        self.assertEqual(
            text,
            "Worklog: project 'dotfiles' (from .worklog-project) in '/r/sub'. Heartbeats are being "
            "collected automatically. To sync to Google Calendar, run /worklog sync in a dedicated session.",
        )

    def test_guessed_asks_the_agent_to_confirm(self):
        text = session_message(Project("flashy", False), "/r/sub", "/r")
        self.assertIn("heuristically derived as 'flashy' for '/r/sub'", text)
        self.assertIn("**flashy**", text)
        self.assertIn("write 'flashy' to '/r/.worklog-project'", text)


class RecordHeartbeat(unittest.TestCase):
    def rows(self, db):
        with closing(sqlite3.connect(str(db))) as conn:
            return conn.execute("SELECT ts, project, cwd, source, flushed FROM heartbeats").fetchall()

    def test_creates_the_table_and_adds_a_row(self):
        with tempfile.TemporaryDirectory() as tmp:
            db = Path(tmp, "worklog.db")
            record_heartbeat(db, "2026-12-16T12:00:00", "dotfiles", "/r")
            record_heartbeat(db, "2026-12-16T12:01:00", "dotfiles", "/r")
            self.assertEqual(
                self.rows(db),
                [
                    ("2026-12-16T12:00:00", "dotfiles", "/r", "claude-code", 0),
                    ("2026-12-16T12:01:00", "dotfiles", "/r", "claude-code", 0),
                ],
            )

    def test_quotes_in_the_folder_are_stored(self):
        # The shell version pasted values into the SQL, so a ' dropped the row.
        with tempfile.TemporaryDirectory() as tmp:
            db = Path(tmp, "worklog.db")
            record_heartbeat(db, "t", "dotfiles", "/Users/me/Bob's stuff")
            self.assertEqual(self.rows(db)[0][2], "/Users/me/Bob's stuff")

    def test_database_errors_are_swallowed(self):
        record_heartbeat(Path("/no/such/folder/worklog.db"), "t", "p", "/r")


class EntryPoint(unittest.TestCase):
    """The plumbing: the payload on stdin, the hook's output on stdout."""

    script = Path(worklog.__file__).resolve()

    def run_hook(self, mode, stdin, home):
        env = dict(os.environ, HOME=home)
        return subprocess.run(
            [sys.executable, str(self.script), mode],
            input=stdin,
            capture_output=True,
            text=True,
            env=env,
            check=False,
        )

    def test_multi_line_prompt_records_the_folder(self):
        with tempfile.TemporaryDirectory() as home, tempfile.TemporaryDirectory() as project:
            Path(home, ".claude").mkdir()
            Path(project, ".worklog-project").write_text("dotfiles\n")
            payload = json.loads(MULTI_LINE)
            payload["cwd"] = project
            stdin = json.dumps(payload)

            start = self.run_hook("session-start", stdin, home)
            self.assertEqual(start.returncode, 0)
            self.assertTrue(start.stdout.startswith(f"Worklog: project 'dotfiles' (from .worklog-project) in '{project}'."))

            beat = self.run_hook("heartbeat", stdin, home)
            self.assertEqual((beat.returncode, beat.stdout), (0, "OK\n"))
            with closing(sqlite3.connect(str(Path(home, ".claude", "worklog.db")))) as conn:
                self.assertEqual(conn.execute("SELECT project, cwd FROM heartbeats").fetchall(), [("dotfiles", project)])

    def test_bad_usage(self):
        result = self.run_hook("nonsense", "{}", tempfile.gettempdir())
        self.assertEqual(result.returncode, 2)


if __name__ == "__main__":
    unittest.main()
