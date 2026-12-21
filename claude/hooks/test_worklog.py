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
from datetime import datetime, timezone
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import worklog  # noqa: E402
from worklog import (  # noqa: E402
    Beat,
    Project,
    backfill,
    backfill_change,
    block_span,
    cluster,
    current_branch,
    guess_project,
    humanize_branch,
    humanize_subject,
    is_injected_prompt,
    is_scheduled_prompt,
    mark_synced,
    match_origin,
    nearest_slot,
    parse_cwd,
    parse_prompt,
    plan,
    project_file_code,
    prompt_index,
    prompt_origin,
    prompt_text,
    read_pending,
    record_heartbeat,
    repo_root,
    resolve_project,
    session_message,
    transcript_prompts,
)

# A UserPromptSubmit payload as Claude Code sends it: the multi-line prompt
# arrives with \n escapes inside the JSON string. This one is an OpenRig
# delivery, so the heartbeat hook records it as an agent's (VID-724).
MULTI_LINE = json.dumps(
    {
        "session_id": "s1",
        "hook_event_name": "UserPromptSubmit",
        "cwd": "/Users/me/Code/org/dotfiles--b",
        "prompt": "From: dev-lead@dotfiles\nTo: dev-builder@dotfiles\n---\nQueue handoff\twith a tab",
    }
)

# A multi-line prompt a person typed.
HUMAN_MULTI_LINE = json.dumps(
    {
        "session_id": "s1",
        "hook_event_name": "UserPromptSubmit",
        "cwd": "/Users/me/Code/org/dotfiles--b",
        "prompt": "Two things:\n1. fix the hook\n\t2. then open the PR",
    }
)

T0 = "2026-12-21T14:"


def beat(ts, project="dotfiles", cwd="/r", source="claude-code", branch="", origin="human"):
    return Beat(ts, project, cwd, source, branch, origin)


def agent(ts, **kw):
    return beat(ts, origin="agent", **kw)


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
            payload = json.loads(HUMAN_MULTI_LINE)
            payload["cwd"] = project
            stdin = json.dumps(payload)

            start = self.run_hook("session-start", stdin, home)
            self.assertEqual(start.returncode, 0)
            self.assertTrue(start.stdout.startswith(f"Worklog: project 'dotfiles' (from .worklog-project) in '{project}'."))

            beat = self.run_hook("heartbeat", stdin, home)
            self.assertEqual((beat.returncode, beat.stdout), (0, "OK\n"))
            with closing(sqlite3.connect(str(Path(home, ".claude", "worklog.db")))) as conn:
                self.assertEqual(
                    conn.execute("SELECT project, cwd, branch, origin FROM heartbeats").fetchall(),
                    [("dotfiles", project, "", "human")],  # not a repository: no branch
                )

    def test_injected_prompts_are_recorded_as_agent(self):
        with tempfile.TemporaryDirectory() as home, tempfile.TemporaryDirectory() as project:
            Path(home, ".claude").mkdir()
            Path(project, ".worklog-project").write_text("dotfiles\n")
            for prompt in [
                json.loads(MULTI_LINE)["prompt"],
                "<task-notification>\n<task-id>b1</task-id>\n</task-notification>",
                '\n\n<pasted_content id="2dfa">\nFrom: a@rig\nTo: b@rig\nSent: 12-21 18:00Z\n---\nhi',
                "go on",
            ]:
                with self.subTest(prompt[:20]):
                    stdin = json.dumps({"cwd": project, "prompt": prompt})
                    result = self.run_hook("heartbeat", stdin, home)
                    self.assertEqual((result.returncode, result.stdout), (0, "OK\n"))
            with closing(sqlite3.connect(str(Path(home, ".claude", "worklog.db")))) as conn:
                rows = conn.execute("SELECT cwd, origin FROM heartbeats ORDER BY rowid").fetchall()
            self.assertEqual(
                rows, [(project, "agent"), (project, "agent"), (project, "agent"), (project, "human")]
            )

    def test_session_start_still_answers_for_an_injected_prompt(self):
        with tempfile.TemporaryDirectory() as home, tempfile.TemporaryDirectory() as project:
            Path(project, ".worklog-project").write_text("dotfiles\n")
            stdin = json.dumps({"cwd": project, "prompt": json.loads(MULTI_LINE)["prompt"]})
            self.assertIn("project 'dotfiles'", self.run_hook("session-start", stdin, home).stdout)

    def test_bad_usage(self):
        for mode in (["nonsense"], ["plan", "--db"], ["plan", "--nope", "x"]):
            with self.subTest(mode):
                env = dict(os.environ, HOME=tempfile.gettempdir())
                result = subprocess.run(
                    [sys.executable, str(self.script), *mode],
                    input="{}",
                    capture_output=True,
                    text=True,
                    env=env,
                    check=False,
                )
                self.assertEqual(result.returncode, 2)

    def test_plan_without_a_database(self):
        result = subprocess.run(
            [sys.executable, str(self.script), "plan", "--db", "/no/such/worklog.db"],
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(result.returncode, 1)


class InjectedPrompts(unittest.TestCase):
    def test_prompts_nobody_typed(self):
        for prompt in [
            "<task-notification>\n<task-id>abc</task-id>",
            "  <task-notification>x",
            "From: dev-lead@dotfiles\nTo: dev-builder2@dotfiles\nSent: 12-21 01:36Z\n---\nQueue handoff",
            "From: operator-agent@kernel · gen 1\nTo: x@y\n---\nhi",
            "[OpenRig watchdog scheduler · policy: parked-owner-consumer]\nYou are parked",
            # VID-828: deliveries arrive as pastes. Shape captured from a real
            # UserPromptSubmit payload (body redacted).
            '\n\n<pasted_content id="2dfa">\nFrom: probe-lead@probe\nTo: probe-builder@probe\n'
            "Sent: 12-21 18:00Z · gen 00000000\n---\nQueue handoff",
            '<pasted_content id="dc70">\nFrom: dev-lead@dotfiles\nTo: dev-builder@dotfiles\n'
            "Sent: 12-21 17:07Z\n---\ndev-lead correction",
            '<pasted_content id="dc70">\nRecovered queue notification: a wake that failed '
            "before input is retried once when the current binding is reachable again.\n"
            "From: dev-lead@dotfiles\nTo: dev-builder@dotfiles\nSent: 12-21 17:15Z · gen 1\n---\nQueue handoff",
        ]:
            with self.subTest(prompt[:30]):
                self.assertTrue(is_injected_prompt(prompt))

    def test_prompts_a_person_typed(self):
        for prompt in [
            "",
            "hi",
            "fix the From: header parsing",
            "From: me\nTo: you\nplease look at this",  # no seat addresses
            "Two lines\nFrom: a@b\nTo: c@d",  # envelope not at the start
            "what does [OpenRig watchdog] mean?",
            "/worklog sync",
            # A pasted email keeps its human origin: its Sent: line isn't OpenRig's.
            '<pasted_content id="ab12">\nFrom: alice@example.com\nTo: bob@example.com\n'
            "Sent: Monday, December 21, 2026 9:12 AM\nSubject: invoice",
            '<pasted_content id="ab12">\nFrom: Alice <alice@example.com>\nTo: bob@example.com\nhello',
            # Typed text before a pasted delivery: a person wrote this prompt.
            'look at this:\n<pasted_content id="ab12">\nFrom: dev-lead@dotfiles\n'
            "To: dev-builder@dotfiles\nSent: 12-21 17:07Z\n---\nhi",
        ]:
            with self.subTest(prompt[:30]):
                self.assertFalse(is_injected_prompt(prompt))

    def test_prompt_origin(self):
        self.assertEqual(prompt_origin("<task-notification>x"), "agent")
        self.assertEqual(prompt_origin("fix it"), "human")
        self.assertEqual(prompt_origin(""), "human")

    def test_parse_prompt(self):
        self.assertEqual(parse_prompt('{"prompt": "a\\nb"}'), "a\nb")
        for text in ["", "nope", "[1]", '{"prompt": 3}', "{}"]:
            with self.subTest(text):
                self.assertEqual(parse_prompt(text), "")


class Labels(unittest.TestCase):
    def test_branch_descriptions(self):
        for branch, want in [
            ("vidbina/vid-676-auto-log-work-sessions", "auto log work sessions"),
            ("vidbina/vid-724-fix-worklog-heartbeats-losing-branch-and", "fix worklog heartbeats losing branch and"),
            ("builder2/vid-813-permission-gaps", "permission gaps"),
            ("feat/dark_mode", "dark mode"),
            ("kb-135", None),
            ("one-two-three-four-five-six-seven", "one two three four five six"),
        ]:
            with self.subTest(branch):
                self.assertEqual(humanize_branch(branch), want)

    def test_branches_that_say_nothing(self):
        for branch in [None, "", "main", "master", "HEAD"]:
            with self.subTest(branch):
                self.assertIsNone(humanize_branch(branch))

    def test_commit_subjects(self):
        for subject, want in [
            ("feat(nix): add Bun so plugins start [VID-774] (#132)", "add Bun so plugins start"),
            ("fix: drop the stale cache", "drop the stale cache"),
            ("refactor(api)!: rename the endpoint [noticket]", "rename the endpoint"),
            ("Merge branch 'main'", "Merge branch 'main'"),
            ("feat: [VID-1]", None),
        ]:
            with self.subTest(subject):
                self.assertEqual(humanize_subject(subject), want)


class Blocks(unittest.TestCase):
    def test_worked_example_from_the_skill(self):
        # SKILL.md's "mixed seated/road session": six blocks.
        times = (
            "14:34 14:38 14:45 14:50 14:58 15:06 15:14 15:43 15:55 16:07 "
            "16:36 16:43 18:10 18:15 18:22 18:30 18:42 18:52"
        ).split()
        beats = [beat(f"2026-12-21T{t}:00") for t in times]
        spans = [tuple(m.strftime("%H:%M") for m in block_span(b)) for b in cluster(beats)]
        self.assertEqual(
            spans,
            [
                ("14:30", "15:20"),
                ("15:40", "15:50"),
                ("15:50", "16:10"),
                ("16:00", "16:20"),
                ("16:30", "16:50"),
                ("18:10", "19:00"),
            ],
        )

    def test_gap_equal_to_the_threshold_merges(self):
        # One beat: threshold 9 min.
        self.assertEqual(len(cluster([beat(T0 + "00:00"), beat(T0 + "09:00")])), 1)
        self.assertEqual(len(cluster([beat(T0 + "00:00"), beat(T0 + "09:01")])), 2)

    def test_rounding(self):
        from datetime import datetime as dt

        self.assertEqual(nearest_slot(dt(2026, 1, 1, 14, 4, 59)).minute, 0)
        self.assertEqual(nearest_slot(dt(2026, 1, 1, 14, 5)).minute, 10)


class Plan(unittest.TestCase):
    def no_git(self, args, cwd):
        return None

    def test_branch_label_beats_commits(self):
        beats = [beat(T0 + "00:00", branch="main"), beat(T0 + "05:00", branch="vidbina/vid-9-ship-it")]
        block = plan(beats, self.no_git)["blocks"][0]
        self.assertEqual((block["summary"], block["label_from"]), ("dotfiles: ship it", "branch"))

    def test_most_common_branch_wins(self):
        beats = [
            beat(T0 + "00:00", branch="x/vid-1-alpha"),
            beat(T0 + "01:00", branch="x/vid-2-beta"),
            beat(T0 + "02:00", branch="x/vid-2-beta"),
            beat(T0 + "03:00", branch="x/vid-1-alpha"),
            beat(T0 + "04:00", branch="x/vid-1-alpha"),
        ]
        self.assertEqual(plan(beats, self.no_git)["blocks"][0]["summary"], "dotfiles: alpha")

    def test_falls_back_to_commits_in_the_window(self):
        calls = []

        def git(args, cwd):
            calls.append((args[0], cwd))
            return "feat(x): add the thing [VID-3]\nfix: older" if args[0] == "log" else None

        beats = [beat(T0 + "03:00", cwd="/wt", branch="main")]
        block = plan(beats, git)["blocks"][0]
        self.assertEqual((block["summary"], block["label_from"]), ("dotfiles: add the thing", "commit"))
        self.assertEqual(calls, [("log", "/wt")])

    def test_falls_back_to_misc(self):
        block = plan([beat(T0 + "03:00", branch="")], self.no_git)["blocks"][0]
        self.assertEqual((block["summary"], block["label_from"]), ("dotfiles: misc", "misc"))

    def test_rows_without_a_folder_are_skipped_not_timed(self):
        beats = [
            beat(T0 + "00:00", cwd=""),
            beat(T0 + "01:00", cwd=""),
            beat(T0 + "02:00", cwd="/r", branch="x/vid-1-real-work"),
            beat("2026-12-21T23:00:00", cwd="", project="pb"),
        ]
        result = plan(beats, self.no_git)
        self.assertEqual([b["summary"] for b in result["blocks"]], ["dotfiles: real work"])
        self.assertEqual(result["blocks"][0]["heartbeats"], 1)
        self.assertEqual(result["skipped"], {"dotfiles": {"no_folder": 2}, "pb": {"no_folder": 1}})
        # Skipped rows still count for marking them synced.
        self.assertEqual(result["latest_ts"], {"dotfiles": T0 + "02:00", "pb": "2026-12-21T23:00:00"})
        self.assertEqual(
            result["totals"],
            {
                "blocks": 1,
                "human": 1,
                "agent": 0,
                "needs_review": 0,
                "label_from": {"branch": 1},
                "heartbeats_in_blocks": 1,
                "heartbeats_absorbed": 0,
                "heartbeats_skipped": 3,
            },
        )

    def test_blocks_of_old_unfiltered_rows_need_review(self):
        old = [beat(T0 + "00:00", branch=None, origin=None), beat(T0 + "01:00", branch=None, origin=None)]
        mixed = [beat("2026-12-21T16:00:00", branch=None, origin=None), beat("2026-12-21T16:01:00")]
        other_tool = [beat("2026-12-21T18:00:00", source="opencode", branch=None, origin=None)]
        blocks = plan(old + mixed + other_tool, self.no_git)["blocks"]
        self.assertEqual([b["needs_review"] for b in blocks], [True, False, False])
        self.assertEqual({b["scope"] for b in blocks}, {"human"})

    def test_sources_and_counts(self):
        beats = [beat(T0 + "00:00"), beat(T0 + "01:00", source="opencode")]
        block = plan(beats, self.no_git)["blocks"][0]
        self.assertEqual(block["sources"], {"claude-code": 1, "opencode": 1})
        self.assertEqual((block["first_ts"], block["last_ts"], block["heartbeats"]), (T0 + "00:00", T0 + "01:00", 2))


class AgentBlocks(unittest.TestCase):
    """Agents' prompts go to their own calendar and never stretch human time."""

    def no_git(self, args, cwd):
        return None

    def shape(self, result):
        return [
            (b["scope"], b["start"][11:], b["end"][11:], b["heartbeats"], b["agent_absorbed"])
            for b in result["blocks"]
        ]

    def test_agent_only_block(self):
        result = plan([agent(T0 + "00:00", branch="x/vid-5-nightly-run"), agent(T0 + "05:00")], self.no_git)
        self.assertEqual(self.shape(result), [("agent", "14:00", "14:20", 2, 0)])
        block = result["blocks"][0]
        self.assertEqual((block["summary"], block["needs_review"]), ("dotfiles: nightly run", False))
        self.assertEqual((result["totals"]["human"], result["totals"]["agent"]), (0, 1))

    def test_agent_beats_inside_a_human_block_are_absorbed(self):
        beats = [beat(T0 + "00:00"), agent(T0 + "03:00"), beat(T0 + "08:00"), agent(T0 + "10:00")]
        result = plan(beats, self.no_git)
        self.assertEqual(self.shape(result), [("human", "14:00", "14:20", 2, 2)])
        self.assertEqual(result["totals"]["heartbeats_absorbed"], 2)

    def test_agent_beats_do_not_bridge_human_blocks(self):
        beats = [
            beat(T0 + "00:00"),
            agent(T0 + "05:00"),  # inside the first human block
            agent(T0 + "12:00"),
            agent(T0 + "20:00"),
            agent(T0 + "28:00"),
            beat(T0 + "30:00"),
        ]
        self.assertEqual(
            self.shape(plan(beats, self.no_git)),
            [
                ("human", "14:00", "14:10", 1, 1),
                ("agent", "14:10", "14:40", 3, 0),
                ("human", "14:30", "14:40", 1, 0),
            ],
        )

    def test_rows_from_before_origin_are_unchanged(self):
        legacy = [beat(T0 + "00:00", branch=None, origin=None), beat(T0 + "05:00", branch=None, origin=None)]
        result = plan(legacy, self.no_git)
        self.assertEqual(self.shape(result), [("human", "14:00", "14:20", 2, 0)])
        self.assertTrue(result["blocks"][0]["needs_review"])
        # The same rows read from a database without the origin column.
        self.assertEqual(plan([Beat(*b[:5]) for b in legacy], self.no_git), result)


# The live database's schema before VID-724, column order included.
OLD_SCHEMA = (
    "CREATE TABLE heartbeats (ts TEXT NOT NULL, project TEXT NOT NULL, cwd TEXT NOT NULL, "
    "flushed INTEGER DEFAULT 0, source TEXT DEFAULT 'claude-code'); "
    "CREATE INDEX idx_hb ON heartbeats(project, flushed);"
)


class Migration(unittest.TestCase):
    def old_db(self, tmp):
        db = Path(tmp, "worklog.db")
        with closing(sqlite3.connect(str(db))) as conn:
            conn.executescript(OLD_SCHEMA)
            conn.execute("INSERT INTO heartbeats(ts, project, cwd) VALUES('2026-12-20T10:00:00', 'pb', '')")
            conn.execute(
                "INSERT INTO heartbeats(ts, project, cwd, flushed) VALUES('2026-12-01T10:00:00', 'pb', '/p', 1)"
            )
            conn.commit()
        return db

    def columns(self, db):
        with closing(sqlite3.connect(str(db))) as conn:
            return [row[1] for row in conn.execute("PRAGMA table_info(heartbeats)")]

    def test_first_heartbeat_adds_nullable_branch_and_origin_columns(self):
        with tempfile.TemporaryDirectory() as tmp:
            db = self.old_db(tmp)
            record_heartbeat(db, "2026-12-21T10:00:00", "pb", "/p", "x/vid-1-a")
            record_heartbeat(db, "2026-12-21T10:01:00", "pb", "/p", "", "agent")
            self.assertEqual(
                self.columns(db),
                ["ts", "project", "cwd", "flushed", "source", "branch", "origin",
                 "session_id", "transcript_path", "prompt_id", "origin_set", "seat"],
            )
            with closing(sqlite3.connect(str(db))) as conn:
                rows = conn.execute(
                    "SELECT ts, cwd, flushed, source, branch, origin FROM heartbeats ORDER BY ts"
                ).fetchall()
            self.assertEqual(
                rows,
                [
                    ("2026-12-01T10:00:00", "/p", 1, "claude-code", None, None),
                    ("2026-12-20T10:00:00", "", 0, "claude-code", None, None),
                    ("2026-12-21T10:00:00", "/p", 0, "claude-code", "x/vid-1-a", "human"),
                    ("2026-12-21T10:01:00", "/p", 0, "claude-code", "", "agent"),
                ],
            )

    def test_a_database_with_branch_but_no_origin_gets_origin(self):
        with tempfile.TemporaryDirectory() as tmp:
            db = self.old_db(tmp)
            with closing(sqlite3.connect(str(db))) as conn:
                conn.execute("ALTER TABLE heartbeats ADD COLUMN branch TEXT")
                conn.commit()
            record_heartbeat(db, "2026-12-21T10:00:00", "pb", "/p")
            self.assertEqual(self.columns(db)[-7:-5], ["branch", "origin"])

    def test_a_vid_830_database_gets_the_vid_832_columns(self):
        with tempfile.TemporaryDirectory() as tmp:
            db = self.old_db(tmp)
            with closing(sqlite3.connect(str(db))) as conn:
                conn.execute("ALTER TABLE heartbeats ADD COLUMN branch TEXT")
                conn.execute("ALTER TABLE heartbeats ADD COLUMN origin TEXT")
                conn.commit()
            record_heartbeat(db, "2026-12-21T10:00:00", "pb", "/p", "b", "agent", "s1", "/t/s1.jsonl", "p1", "lead@rig")
            self.assertEqual(self.columns(db)[-5:], ["session_id", "transcript_path", "prompt_id", "origin_set", "seat"])
            with closing(sqlite3.connect(str(db))) as conn:
                rows = conn.execute(
                    "SELECT ts, origin, session_id, transcript_path, prompt_id, origin_set, seat FROM heartbeats ORDER BY ts"
                ).fetchall()
            self.assertEqual(
                rows,
                [
                    ("2026-12-01T10:00:00", None, None, None, None, None, None),  # older rows stay NULL
                    ("2026-12-20T10:00:00", None, None, None, None, None, None),
                    ("2026-12-21T10:00:00", "agent", "s1", "/t/s1.jsonl", "p1", "hook", "lead@rig"),
                ],
            )

    def test_missing_payload_ids_are_null_and_no_seat_is_empty(self):
        with tempfile.TemporaryDirectory() as tmp:
            db = Path(tmp, "worklog.db")
            record_heartbeat(db, "2026-12-21T10:00:00", "pb", "/p")
            with closing(sqlite3.connect(str(db))) as conn:
                row = conn.execute("SELECT session_id, transcript_path, prompt_id, origin_set, seat FROM heartbeats").fetchone()
            self.assertEqual(row, (None, None, None, "hook", ""))

    def test_reading_an_old_database_changes_nothing(self):
        with tempfile.TemporaryDirectory() as tmp:
            db = self.old_db(tmp)
            before = db.read_bytes()
            self.assertEqual(read_pending(db), [Beat("2026-12-20T10:00:00", "pb", "", "claude-code", None, None)])
            self.assertEqual(db.read_bytes(), before)
            self.assertNotIn("branch", self.columns(db))
            self.assertNotIn("origin", self.columns(db))

    def test_reading_is_read_only(self):
        with tempfile.TemporaryDirectory() as tmp:
            db = self.old_db(tmp)
            os.chmod(db, 0o444)
            try:
                self.assertEqual(len(read_pending(db)), 1)
            finally:
                os.chmod(db, 0o644)


class WorktreeSession(unittest.TestCase):
    """Done when: a sync over a worktree session yields a branch-derived label."""

    def git(self, env, *args):
        subprocess.run(["git", *args], env=env, check=True, capture_output=True)

    def test_heartbeat_in_a_worktree_then_plan(self):
        script = Path(worklog.__file__).resolve()
        with tempfile.TemporaryDirectory() as home:
            env = dict(os.environ, HOME=home, GIT_CONFIG_NOSYSTEM="1")
            env.pop("GIT_CONFIG_GLOBAL", None)
            repo, worktree = Path(home, "repo"), Path(home, "repo--b")
            Path(home, ".claude").mkdir()
            self.git(env, "init", "-q", "-b", "main", str(repo))
            Path(repo, ".worklog-project").write_text("dotfiles\n")
            self.git(env, "-C", str(repo), "add", ".worklog-project")
            self.git(env, "-C", str(repo), "-c", "user.name=t", "-c", "user.email=t@example.com",
                     "-c", "commit.gpgsign=false", "commit", "-q", "-m", "init")
            self.git(env, "-C", str(repo), "worktree", "add", "-q", "-b", "vidbina/vid-9-ship-the-fix", str(worktree))
            # The main checkout stays on main, as in the bug.
            self.assertEqual(current_branch(str(repo)), "main")

            stdin = json.dumps({"cwd": str(worktree), "prompt": "go"})
            beat_run = subprocess.run([sys.executable, str(script), "heartbeat"], input=stdin,
                                      capture_output=True, text=True, env=env, check=False)
            self.assertEqual(beat_run.stdout, "OK\n")

            db = Path(home, ".claude", "worklog.db")
            planned = subprocess.run([sys.executable, str(script), "plan", "--db", str(db)],
                                     capture_output=True, text=True, env=env, check=False)
            self.assertEqual(planned.returncode, 0, planned.stderr)
            block = json.loads(planned.stdout)["blocks"][0]
            self.assertEqual((block["summary"], block["label_from"]), ("dotfiles: ship the fix", "branch"))


def utc(local_ts):
    """A heartbeat's naive local time as the UTC stamp a transcript records."""
    moment = datetime.fromisoformat(local_ts).astimezone().astimezone(timezone.utc)
    return moment.isoformat(timespec="milliseconds").replace("+00:00", "Z")


def user_record(local_ts, cwd, content, **extra):
    return json.dumps({"type": "user", "cwd": cwd, "timestamp": utc(local_ts), "message": {"role": "user", "content": content}, **extra})


def queued_record(local_ts, cwd, prompt):
    return json.dumps(
        {"type": "attachment", "cwd": cwd, "timestamp": utc(local_ts), "attachment": {"type": "queued_command", "prompt": prompt}}
    )


def scheduled_record(local_ts, cwd):
    return json.dumps({"type": "system", "cwd": cwd, "timestamp": utc(local_ts), "content": "Running scheduled task (Dec 15 1:25pm)"})


DELIVERY = '\n\n<pasted_content id="2dfa">\nFrom: a@rig\nTo: b@rig\nSent: 12-21 18:00Z\n---\nQueue handoff'


class TranscriptPrompts(unittest.TestCase):
    def test_prompt_text(self):
        self.assertEqual(prompt_text("hi"), "hi")
        self.assertEqual(prompt_text([{"type": "text", "text": "a"}, {"type": "image"}, {"type": "text", "text": "b"}]), "a\nb")
        self.assertIsNone(prompt_text([{"type": "tool_result", "tool_use_id": "t"}]))
        self.assertIsNone(prompt_text(None))

    def test_prompts_and_their_origin(self):
        lines = [
            user_record("2026-12-20T10:00:00", "/r", "fix it"),
            user_record("2026-12-20T10:01:00", "/r", DELIVERY),
            user_record("2026-12-20T10:02:00", "/r", [{"type": "text", "text": "look"}]),
            queued_record("2026-12-20T10:03:00", "/r", DELIVERY),
            queued_record("2026-12-20T10:04:00", "/r", "and also this"),
            scheduled_record("2026-12-20T10:05:00", "/r"),
        ]
        found = [(cwd, origin) for _, cwd, origin, _ in transcript_prompts(lines)]
        self.assertEqual(
            found,
            [("/r", "human"), ("/r", "agent"), ("/r", "human"), ("/r", "agent"), ("/r", "human"), ("/r", "scheduled")],
        )

    def test_records_that_are_not_prompts(self):
        lines = [
            user_record("2026-12-20T10:00:00", "/r", [{"type": "tool_result", "tool_use_id": "t", "content": "x"}]),
            user_record("2026-12-20T10:00:00", "/r", "Builder watch, hourly", isMeta=True),
            user_record("2026-12-20T10:00:00", "/r", "summary", isCompactSummary=True),
            json.dumps({"type": "assistant", "cwd": "/r", "timestamp": utc("2026-12-20T10:00:00")}),
            json.dumps({"type": "user", "timestamp": utc("2026-12-20T10:00:00"), "message": {"content": "no folder"}}),
            json.dumps({"type": "user", "cwd": "/r", "timestamp": "nonsense", "message": {"content": "x"}}),
            "not json {",
        ]
        self.assertEqual(list(transcript_prompts(lines)), [])

    def test_the_timestamp_is_utc(self):
        (moment, _, _, _), = transcript_prompts([user_record("2026-12-20T10:00:00", "/r", "hi")])
        self.assertEqual(moment, datetime.fromisoformat("2026-12-20T10:00:00").astimezone())


class MatchOrigin(unittest.TestCase):
    def index(self, *lines):
        return prompt_index(transcript_prompts(lines))

    def test_match_within_the_window_in_the_same_folder(self):
        index = self.index(user_record("2026-12-20T10:00:01", "/r", DELIVERY), user_record("2026-12-20T10:00:00", "/other", "hi"))
        self.assertEqual(match_origin("2026-12-20T10:00:00", "/r", index), "agent")
        self.assertEqual(match_origin("2026-12-20T10:00:00", "/other", index), "human")

    def test_unmatched(self):
        index = self.index(user_record("2026-12-20T10:00:03", "/r", "hi"))
        self.assertEqual(match_origin("2026-12-20T10:00:00", "/r", index), "unmatched")  # 3 s off
        self.assertEqual(match_origin("2026-12-20T10:00:03", "/elsewhere", index), "unmatched")

    def test_disagreeing_prompts_are_ambiguous(self):
        index = self.index(user_record("2026-12-20T10:00:00", "/r", "y"), queued_record("2026-12-20T10:00:01", "/r", DELIVERY))
        self.assertEqual(match_origin("2026-12-20T10:00:00", "/r", index), "ambiguous")

    def test_a_scheduled_task_outranks_its_own_prompt_record(self):
        # A scheduled slash command logs its prompt as a plain user message.
        index = self.index(scheduled_record("2026-12-20T10:00:00", "/r"), user_record("2026-12-20T10:00:00", "/r", "<command-message>worklog"))
        self.assertEqual(match_origin("2026-12-20T10:00:00", "/r", index), "agent")

    def test_what_a_backfill_may_change(self):
        for old, found, new in [
            (None, "human", "human"),
            (None, "agent", "agent"),
            (None, "unmatched", None),
            (None, "ambiguous", None),
            ("human", "agent", "agent"),
            ("human", "human", None),
            ("human", "ambiguous", None),
            ("human", "unmatched", None),
            ("agent", "human", None),  # never agent to human
            ("agent", "agent", None),
        ]:
            with self.subTest(old=old, found=found):
                self.assertEqual(backfill_change(old, found), new)


class Backfill(unittest.TestCase):
    """End to end on a temporary database and transcript folder."""

    ROWS = [
        # (ts, project, cwd, origin, flushed)
        ("2026-12-20T09:00:00", "dotfiles", "/r", None, 0),  # typed prompt -> human
        ("2026-12-20T09:30:00", "dotfiles", "/r", None, 0),  # delivery -> agent
        ("2026-12-20T11:00:00", "dotfiles", "/r", None, 0),  # no transcript record -> stays NULL
        ("2026-12-21T18:10:00", "dotfiles", "/r", "human", 0),  # missed delivery -> agent
        ("2026-12-21T18:20:00", "dotfiles", "/r", "human", 0),  # really typed -> stays human
        ("2026-12-21T18:30:00", "dotfiles", "/r", "agent", 0),  # agent never becomes human
        ("2026-12-20T09:45:00", "dotfiles", "/r", None, 1),  # already synced: not touched
        ("2026-12-20T09:50:00", "dotfiles", "", None, 0),  # no folder: not touched
    ]
    TRANSCRIPT = [
        user_record("2026-12-20T09:00:00", "/r", "fix the build"),
        user_record("2026-12-20T09:30:01", "/r", DELIVERY),
        user_record("2026-12-20T09:45:00", "/r", "fix the build"),
        queued_record("2026-12-21T18:10:00", "/r", DELIVERY),
        user_record("2026-12-21T18:20:00", "/r", "looks good"),
        user_record("2026-12-21T18:30:00", "/r", "typed"),
    ]

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        tmp = Path(self.tmp.name)
        self.db = tmp / "worklog.db"
        with closing(sqlite3.connect(str(self.db))) as conn, conn:
            worklog.migrate(conn)
            conn.executemany(
                "INSERT INTO heartbeats(ts, project, cwd, source, flushed, origin) VALUES(?, ?, ?, 'claude-code', ?, ?)",
                [(ts, p, cwd, flushed, origin) for ts, p, cwd, origin, flushed in self.ROWS],
            )
        self.root = tmp / "projects"
        session = self.root / "-r"
        (session / "s1" / "subagents").mkdir(parents=True)
        (session / "s1.jsonl").write_text("\n".join(self.TRANSCRIPT) + "\n")
        # A subagent's transcript is not where prompts are typed.
        (session / "s1" / "subagents" / "a.jsonl").write_text(user_record("2026-12-20T11:00:00", "/r", "sub") + "\n")

    def rows(self):
        with closing(sqlite3.connect(str(self.db))) as conn:
            return conn.execute("SELECT ts, cwd, origin, flushed FROM heartbeats ORDER BY ts, cwd").fetchall()

    def test_dry_run_reports_and_writes_nothing(self):
        before = self.rows()
        report = backfill(self.db, [self.root])
        self.assertEqual(self.rows(), before)
        self.assertFalse(report["write"])
        self.assertEqual(report["changes"], 3)
        days = report["per_project_day"]["dotfiles"]
        self.assertEqual((days["2026-12-20"]["human"], days["2026-12-20"]["agent"], days["2026-12-20"]["unmatched"]), (1, 1, 1))
        self.assertEqual((days["2026-12-21"]["human_to_agent"], days["2026-12-21"]["human_kept"]), (1, 1))
        # Three NULL blocks on 12-20; only the unmatched 11:00 one stays held.
        self.assertEqual(report["needs_review"], {"before": 3, "after": 1})
        self.assertEqual((days["2026-12-20"]["needs_review_before"], days["2026-12-20"]["needs_review_after"]), (3, 1))

    def test_write_sets_only_the_allowed_origins(self):
        report = backfill(self.db, [self.root], write=True)
        self.assertTrue(report["write"])
        self.assertEqual(
            self.rows(),
            [
                ("2026-12-20T09:00:00", "/r", "human", 0),
                ("2026-12-20T09:30:00", "/r", "agent", 0),
                ("2026-12-20T09:45:00", "/r", None, 1),
                ("2026-12-20T09:50:00", "", None, 0),
                ("2026-12-20T11:00:00", "/r", None, 0),
                ("2026-12-21T18:10:00", "/r", "agent", 0),
                ("2026-12-21T18:20:00", "/r", "human", 0),
                ("2026-12-21T18:30:00", "/r", "agent", 0),
            ],
        )
        self.assertEqual(backfill(self.db, [self.root], write=True)["changes"], 0)  # idempotent

    def test_old_transcripts_are_not_read(self):
        transcript = self.root / "-r" / "s1.jsonl"
        os.utime(transcript, (0, 0))
        self.assertEqual(backfill(self.db, [self.root])["changes"], 0)

    def test_the_cli_takes_transcript_folders_and_is_a_dry_run_by_default(self):
        script = str(Path(worklog.__file__).resolve())
        base = [sys.executable, script, "backfill", "--db", str(self.db)]
        before = self.rows()
        dry = subprocess.run(base + ["--transcripts", str(self.root), "--transcripts", str(self.root / "missing")], capture_output=True, text=True, check=False)
        self.assertEqual(dry.returncode, 0, dry.stderr)
        self.assertEqual(json.loads(dry.stdout)["changes"], 3)
        self.assertEqual(self.rows(), before)
        wet = subprocess.run(base + ["--transcripts", str(self.root), "--write"], capture_output=True, text=True, check=False)
        self.assertEqual(json.loads(wet.stdout)["changes"], 3)
        self.assertNotEqual(self.rows(), before)
        bad = subprocess.run(base + ["--transcripts"], capture_output=True, text=True, check=False)
        self.assertEqual(bad.returncode, 2)


def scheduled_prompt_record(local_ts, cwd, text, prompt_id):
    """A scheduled task's prompt record, as Claude Code writes it (VID-832)."""
    return user_record(
        local_ts, cwd, text, isMeta=True, promptId=prompt_id, promptSource="system",
        turnOrigin="scheduled", scheduledTaskId="t1", wakeupSource="schedule_wakeup",
    )


def typed_record(local_ts, cwd, text, prompt_id):
    return user_record(local_ts, cwd, text, promptId=prompt_id, promptSource="typed", turnOrigin="human")


def fire_record(local_ts, cwd):
    return json.dumps(
        {"type": "system", "subtype": "scheduled_task_fire", "cwd": cwd, "timestamp": utc(local_ts),
         "content": "Running scheduled task (Dec 21 9:00pm)"}
    )


class ScheduledPrompts(unittest.TestCase):
    """VID-832: the hook tags a scheduled task's prompt agent, a typed one human."""

    NOW = "2026-12-21T21:00:00"

    def now(self):
        return datetime.fromisoformat(self.NOW).astimezone()

    def transcript(self, tmp, *lines):
        path = Path(tmp, "s1.jsonl")
        path.write_text("\n".join(lines) + "\n")
        return str(path)

    def test_the_prompts_own_record_decides(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = self.transcript(
                tmp,
                fire_record("2026-12-21T20:59:59", "/r"),
                scheduled_prompt_record("2026-12-21T20:59:59", "/r", "/worklog sync", "p-sched"),
                typed_record("2026-12-21T21:00:00", "/r", "/worklog sync", "p-typed"),
            )
            self.assertTrue(is_scheduled_prompt(path, "p-sched", self.now()))
            # A slash command typed by hand, even right after a scheduled run.
            self.assertFalse(is_scheduled_prompt(path, "p-typed", self.now()))

    def test_a_recent_fire_counts_when_the_prompt_record_is_missing(self):
        with tempfile.TemporaryDirectory() as tmp:
            recent = self.transcript(tmp, fire_record("2026-12-21T20:59:58", "/r"))
            self.assertTrue(is_scheduled_prompt(recent, "p-unknown", self.now()))
            self.assertTrue(is_scheduled_prompt(recent, "", self.now()))
        with tempfile.TemporaryDirectory() as tmp:
            old = self.transcript(tmp, fire_record("2026-12-21T20:50:00", "/r"))
            self.assertFalse(is_scheduled_prompt(old, "p-unknown", self.now()))

    def test_tool_results_with_the_same_prompt_id_do_not_decide(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = self.transcript(
                tmp,
                scheduled_prompt_record("2026-12-21T20:59:59", "/r", "watch", "p1"),
                user_record("2026-12-21T21:00:00", "/r", [{"type": "tool_result", "tool_use_id": "t"}], promptId="p1"),
            )
            self.assertTrue(is_scheduled_prompt(path, "p1", self.now()))

    def test_no_transcript_means_the_text_decides(self):
        self.assertFalse(is_scheduled_prompt("", "p1", self.now()))
        self.assertFalse(is_scheduled_prompt("/no/such/transcript.jsonl", "p1", self.now()))
        with tempfile.TemporaryDirectory() as tmp:
            self.assertFalse(is_scheduled_prompt(self.transcript(tmp, "not json {", ""), "p1", self.now()))

    def test_the_hook_records_ids_seat_and_scheduled_origin(self):
        script = str(Path(worklog.__file__).resolve())
        with tempfile.TemporaryDirectory() as home, tempfile.TemporaryDirectory() as project:
            Path(home, ".claude").mkdir()
            Path(project, ".worklog-project").write_text("dotfiles\n")
            now = datetime.now().strftime("%Y-%m-%dT%H:%M:%S")
            transcript = self.transcript(
                home,
                scheduled_prompt_record(now, project, "/loop watch", "p-sched"),
                typed_record(now, project, "/worklog sync", "p-typed"),
            )
            env = {k: v for k, v in os.environ.items() if k != "OPENRIG_SESSION_NAME"}
            env["HOME"] = home
            runs = [
                ("p-sched", "/loop watch", dict(env, OPENRIG_SESSION_NAME="lead@rig")),
                ("p-typed", "/worklog sync", env),  # outside a rig
            ]
            for prompt_id, prompt, run_env in runs:
                stdin = json.dumps({"cwd": project, "prompt": prompt, "session_id": "s1",
                                    "transcript_path": transcript, "prompt_id": prompt_id})
                out = subprocess.run([sys.executable, script, "heartbeat"], input=stdin,
                                     capture_output=True, text=True, env=run_env, check=False)
                self.assertEqual(out.stdout, "OK\n", out.stderr)
            with closing(sqlite3.connect(str(Path(home, ".claude", "worklog.db")))) as conn:
                rows = conn.execute(
                    "SELECT origin, session_id, transcript_path, prompt_id, origin_set, seat FROM heartbeats ORDER BY rowid"
                ).fetchall()
            self.assertEqual(
                rows,
                [
                    ("agent", "s1", transcript, "p-sched", "hook", "lead@rig"),
                    ("human", "s1", transcript, "p-typed", "hook", ""),
                ],
            )


class BackfillByPromptId(unittest.TestCase):
    """VID-832: a row with a prompt_id is matched by it, and the write marks origin_set."""

    def test_prompt_id_beats_folder_and_time(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            db = tmp / "worklog.db"
            with closing(sqlite3.connect(str(db))) as conn, conn:
                worklog.migrate(conn)
                conn.executemany(
                    "INSERT INTO heartbeats(ts, project, cwd, origin, prompt_id) VALUES(?, 'dotfiles', '/r', ?, ?)",
                    [
                        # A typed reply and a delivery in the same second: by time it's ambiguous.
                        ("2026-12-21T18:00:00", None, "p-delivery"),
                        ("2026-12-21T18:00:00", None, "p-typed"),
                        ("2026-12-21T18:30:00", "human", "p-sched"),  # scheduled, tagged human by the old hook
                        ("2026-12-21T19:00:00", None, None),  # no id: folder and time
                    ],
                )
            session = tmp / "projects" / "-r"
            session.mkdir(parents=True)
            (session / "s1.jsonl").write_text("\n".join([
                user_record("2026-12-21T18:00:00", "/r", DELIVERY, promptId="p-delivery"),
                typed_record("2026-12-21T18:00:00", "/r", "y", "p-typed"),
                scheduled_prompt_record("2026-12-21T18:30:00", "/r", "<command-message>worklog", "p-sched"),
                typed_record("2026-12-21T18:30:00", "/r", "<command-message>worklog", "p-sched"),
                typed_record("2026-12-21T19:00:01", "/r", "go on", "p-other"),
            ]) + "\n")
            dry = backfill(db, [tmp / "projects"])
            self.assertEqual(dry["matched_by"], {"prompt_id": 3, "folder_and_time": 1})
            self.assertEqual(dry["changes"], 4)
            backfill(db, [tmp / "projects"], write=True)
            with closing(sqlite3.connect(str(db))) as conn:
                rows = conn.execute("SELECT prompt_id, origin, origin_set FROM heartbeats ORDER BY ts, rowid").fetchall()
            self.assertEqual(
                rows,
                [
                    ("p-delivery", "agent", "backfill"),
                    ("p-typed", "human", "backfill"),
                    ("p-sched", "agent", "backfill"),
                    (None, "human", "backfill"),
                ],
            )

    def test_a_write_migrates_a_vid_830_database(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp = Path(tmp)
            db = tmp / "worklog.db"
            with closing(sqlite3.connect(str(db))) as conn, conn:
                conn.executescript(
                    "CREATE TABLE heartbeats (ts TEXT NOT NULL, project TEXT NOT NULL, cwd TEXT NOT NULL, "
                    "source TEXT DEFAULT 'claude-code', flushed INTEGER DEFAULT 0, branch TEXT, origin TEXT);"
                )
                conn.execute("INSERT INTO heartbeats(ts, project, cwd) VALUES('2026-12-21T19:00:00', 'dotfiles', '/r')")
            session = tmp / "projects" / "-r"
            session.mkdir(parents=True)
            (session / "s1.jsonl").write_text(user_record("2026-12-21T19:00:00", "/r", "hi") + "\n")
            before = db.read_bytes()
            self.assertEqual(backfill(db, [tmp / "projects"])["changes"], 1)
            self.assertEqual(db.read_bytes(), before)  # the dry run neither migrates nor writes
            backfill(db, [tmp / "projects"], write=True)
            with closing(sqlite3.connect(str(db))) as conn:
                self.assertEqual(conn.execute("SELECT origin, origin_set FROM heartbeats").fetchall(), [("human", "backfill")])


class FolderlessBackfill(unittest.TestCase):
    """VID-830 follow-on: rows without a folder get it back from the transcript."""

    PROJECTS = {"/w/dotfiles": "dotfiles", "/w/dotfiles--b": "dotfiles", "/w/pb": "pb", "/w/other": "other"}

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        tmp = Path(self.tmp.name)
        self.db = tmp / "worklog.db"
        with closing(sqlite3.connect(str(self.db))) as conn, conn:
            worklog.migrate(conn)
            conn.executemany(
                "INSERT INTO heartbeats(ts, project, cwd, origin, flushed) VALUES(?, ?, '', ?, ?)",
                [
                    ("2026-12-21T07:00:00", "dotfiles", None, 0),  # typed -> human, folder back
                    ("2026-12-21T07:10:00", "dotfiles", None, 0),  # delivery -> agent
                    ("2026-12-21T07:20:00", "dotfiles", "agent", 0),  # agent stays agent, folder back
                    ("2026-12-21T07:30:00", "dotfiles", None, 0),  # two folders of the project: ambiguous
                    ("2026-12-21T07:40:00", "dotfiles", None, 0),  # only another project's prompt: unmatched
                    ("2026-12-21T07:50:00", "pb", None, 0),  # typed reply and delivery together: ambiguous
                    ("2026-12-21T08:00:00", "pb", None, 1),  # synced: not touched
                ],
            )
        session = tmp / "projects" / "-w"
        session.mkdir(parents=True)
        (session / "s1.jsonl").write_text("\n".join([
            user_record("2026-12-21T07:00:01", "/w/dotfiles--b", "fix the build"),
            user_record("2026-12-21T07:10:00", "/w/dotfiles", DELIVERY),
            user_record("2026-12-21T07:20:00", "/w/dotfiles--b", "y"),
            user_record("2026-12-21T07:30:00", "/w/dotfiles", "a"),
            user_record("2026-12-21T07:30:01", "/w/dotfiles--b", "b"),
            user_record("2026-12-21T07:40:00", "/w/other", "hi"),
            user_record("2026-12-21T07:50:00", "/w/pb", "y"),
            queued_record("2026-12-21T07:50:01", "/w/pb", DELIVERY),
            user_record("2026-12-21T08:00:00", "/w/pb", "x"),
        ]) + "\n")
        self.roots = [tmp / "projects"]

    def project_of(self, cwd):
        return self.PROJECTS.get(cwd, "")

    def rows(self):
        with closing(sqlite3.connect(str(self.db))) as conn:
            return conn.execute("SELECT ts, cwd, origin, origin_set, flushed FROM heartbeats ORDER BY ts").fetchall()

    def test_dry_run_counts_and_writes_nothing(self):
        before = self.rows()
        report = backfill(self.db, self.roots, project_of=self.project_of)
        self.assertEqual(self.rows(), before)
        self.assertEqual((report["changes"], report["folders_recovered"]), (3, 3))
        self.assertEqual(report["matched_by"], {"project_and_time": 3})
        self.assertEqual(
            {k: v for k, v in report["per_project_day"]["dotfiles"]["2026-12-21"].items() if k.startswith("folderless")},
            {"folderless_human": 2, "folderless_agent": 1, "folderless_ambiguous": 1, "folderless_unmatched": 1},
        )
        self.assertEqual(report["per_project_day"]["pb"]["2026-12-21"]["folderless_ambiguous"], 1)

    def test_write_fills_folder_and_origin_only_where_matched(self):
        backfill(self.db, self.roots, write=True, project_of=self.project_of)
        self.assertEqual(
            self.rows(),
            [
                ("2026-12-21T07:00:00", "/w/dotfiles--b", "human", "backfill", 0),
                ("2026-12-21T07:10:00", "/w/dotfiles", "agent", "backfill", 0),
                ("2026-12-21T07:20:00", "/w/dotfiles--b", "agent", "backfill", 0),
                ("2026-12-21T07:30:00", "", None, None, 0),
                ("2026-12-21T07:40:00", "", None, None, 0),
                ("2026-12-21T07:50:00", "", None, None, 0),
                ("2026-12-21T08:00:00", "", None, None, 1),
            ],
        )
        again = backfill(self.db, self.roots, write=True, project_of=self.project_of)
        self.assertEqual(again["folders_recovered"], 0)  # recovered rows now have a folder

    def test_match_folder(self):
        index = worklog.project_index(
            transcript_prompts([
                user_record("2026-12-21T07:00:00", "/w/pb", "y"),
                user_record("2026-12-21T07:00:06", "/w/pb", DELIVERY),
            ]),
            self.project_of,
        )
        self.assertEqual(worklog.match_folder("2026-12-21T07:00:01", "pb", index), ("/w/pb", "human"))
        self.assertEqual(worklog.match_folder("2026-12-21T07:00:05", "pb", index), ("/w/pb", "agent"))
        self.assertEqual(worklog.match_folder("2026-12-21T07:00:03", "pb", index), (None, "unmatched"))
        self.assertEqual(worklog.match_folder("2026-12-21T07:00:00", "dotfiles", index), (None, "unmatched"))


class MarkSynced(unittest.TestCase):
    def test_rows_without_a_folder_stay_pending(self):
        with tempfile.TemporaryDirectory() as tmp:
            db = Path(tmp, "worklog.db")
            with closing(sqlite3.connect(str(db))) as conn, conn:
                worklog.migrate(conn)
                conn.executemany(
                    "INSERT INTO heartbeats(ts, project, cwd) VALUES(?, ?, ?)",
                    [
                        ("2026-12-20T09:00:00", "dotfiles", "/r"),
                        ("2026-12-20T09:05:00", "dotfiles", ""),  # skipped by the plan
                        ("2026-12-20T09:10:00", "dotfiles", "/r"),  # after latest_ts
                        ("2026-12-20T09:00:00", "pb", "/w"),  # another project
                    ],
                )
            self.assertEqual(mark_synced(db, "dotfiles", "2026-12-20T09:05:00"), 1)
            with closing(sqlite3.connect(str(db))) as conn:
                rows = conn.execute("SELECT ts, project, cwd, flushed FROM heartbeats ORDER BY project, ts").fetchall()
            self.assertEqual(
                rows,
                [
                    ("2026-12-20T09:00:00", "dotfiles", "/r", 1),
                    ("2026-12-20T09:05:00", "dotfiles", "", 0),
                    ("2026-12-20T09:10:00", "dotfiles", "/r", 0),
                    ("2026-12-20T09:00:00", "pb", "/w", 0),
                ],
            )
            script = str(Path(worklog.__file__).resolve())
            out = subprocess.run(
                [sys.executable, script, "mark", "dotfiles", "2026-12-20T09:10:00", "--db", str(db)],
                capture_output=True, text=True, check=False,
            )
            self.assertEqual((out.returncode, json.loads(out.stdout)), (0, {"marked": 1}))
            bad = subprocess.run([sys.executable, script, "mark", "dotfiles", "--db", str(db)], capture_output=True, text=True, check=False)
            self.assertEqual(bad.returncode, 2)


if __name__ == "__main__":
    unittest.main()
