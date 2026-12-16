#!/usr/bin/env python3
"""Claude Code worklog hooks: say which project a session tracks, and record
a heartbeat on every prompt (VID-798).

Wired in claude/settings.json; tests in claude/hooks/test_worklog.py.

  worklog.py session-start   SessionStart: print which project this folder
                             logs to, or ask the agent to confirm a guess.
  worklog.py heartbeat       UserPromptSubmit: add a row to
                             ~/.claude/worklog.db and print "OK".

Both read the hook's JSON payload from stdin and use its "cwd". Parsing the
payload in Python keeps multi-line prompts intact: the shell versions lost
the folder when `echo` turned the prompt's \\n escapes into raw newlines.

Standard library only, so it runs on any python3 without installs.
"""

import json
import os
import sqlite3
import string
import subprocess
import sys
from datetime import datetime
from pathlib import Path
from typing import Callable, NamedTuple, Optional

PROJECT_FILE = ".worklog-project"
SOURCE = "claude-code"

SCHEMA = (
    "CREATE TABLE IF NOT EXISTS heartbeats (ts TEXT NOT NULL, project TEXT NOT NULL, "
    "cwd TEXT NOT NULL, source TEXT DEFAULT 'claude-code', flushed INTEGER DEFAULT 0); "
    "CREATE INDEX IF NOT EXISTS idx_hb ON heartbeats(project, flushed);"
)

_LOWER = str.maketrans(string.ascii_uppercase, string.ascii_lowercase)


class Project(NamedTuple):
    """The project code for a folder, and whether .worklog-project named it."""

    code: str
    confirmed: bool


# --- Pure functions ---------------------------------------------------------


def parse_cwd(payload_text: str) -> str:
    """The payload's "cwd", or "" when it is missing or the JSON is unreadable.

    Same result as `jq -r '.cwd // empty'`. Multi-line prompts are plain JSON
    escapes here, so they never cost the folder.
    """
    try:
        payload = json.loads(payload_text)
    except ValueError:
        return ""
    if not isinstance(payload, dict):
        return ""
    cwd = payload.get("cwd")
    if cwd is None or cwd is False:
        return ""
    return cwd if isinstance(cwd, str) else json.dumps(cwd)


def project_file_code(contents: str) -> str:
    """A .worklog-project file's code: its text with all whitespace removed."""
    return "".join(contents.split())


def guess_project(remote_or_dir: str) -> str:
    """Guess a project code from the origin URL, or the folder when there is none.

    Same as `basename "$x" .git | cut -d- -f1 | tr '[:upper:]' '[:lower:]'`:
    git@github.com:org/flashy-flutter-app.git becomes "flashy".
    """
    name = remote_or_dir.rstrip("/")
    name = name.rsplit("/", 1)[-1] if name else remote_or_dir[:1]
    if name.endswith(".git") and name != ".git":
        name = name[: -len(".git")]
    return name.split("-", 1)[0].translate(_LOWER)


def session_message(project: Project, cwd: str, root: str) -> str:
    """The SessionStart text that tells the agent which project it logs to."""
    if project.confirmed:
        return (
            f"Worklog: project '{project.code}' (from {PROJECT_FILE}) in '{cwd}'. "
            "Heartbeats are being collected automatically. "
            "To sync to Google Calendar, run /worklog sync in a dedicated session."
        )
    return (
        f"Worklog: project code heuristically derived as '{project.code}' for '{cwd}', "
        f"but no {PROJECT_FILE} file found. Before bootstrapping the cron, confirm with "
        f"the user: 'Worklog will track this project as **{project.code}** — is that the "
        f"right code? (I will save it to {PROJECT_FILE} so you are not asked again.)' "
        f"If the user confirms, write '{project.code}' to '{root}/{PROJECT_FILE}'. "
        "If the user provides a different code, use that instead. "
        "Heartbeats are collected automatically — no cron needed here."
    )


# --- Effects, kept small and injectable --------------------------------------


def _git(args, cwd: str) -> Optional[str]:
    """Run git in cwd ("" means this process's folder); None on any failure."""
    if cwd and not os.path.isdir(cwd):
        return None
    try:
        result = subprocess.run(
            ["git", *args],
            cwd=cwd or None,
            capture_output=True,
            text=True,
            check=False,
        )
    except OSError:
        return None
    if result.returncode != 0:
        return None
    return result.stdout.rstrip("\n")


def repo_root(cwd: str, git: Callable = _git) -> str:
    """The repository's top folder, or cwd itself outside a repository."""
    top = git(["rev-parse", "--show-toplevel"], cwd)
    return top if top is not None else cwd


def resolve_project(cwd: str, root: str, git: Callable = _git) -> Project:
    """The project for a folder: .worklog-project at the root wins, else a guess."""
    try:
        contents = Path(f"{root}/{PROJECT_FILE}").read_text()
    except OSError:
        contents = None
    if contents is not None:
        return Project(project_file_code(contents), confirmed=True)
    if cwd and not os.path.isdir(cwd):
        return Project("", confirmed=False)
    remote = git(["remote", "get-url", "origin"], cwd)
    return Project(guess_project(remote if remote is not None else cwd), confirmed=False)


def record_heartbeat(db_path: Path, ts: str, project: str, cwd: str) -> None:
    """Add one heartbeat row; any database error is swallowed, as before."""
    try:
        db = sqlite3.connect(str(db_path))
    except sqlite3.Error:
        return
    try:
        with db:  # commits on success
            db.executescript(SCHEMA)
            db.execute(
                "INSERT INTO heartbeats(ts, project, cwd, source) VALUES(?, ?, ?, ?)",
                (ts, project, cwd, SOURCE),
            )
    except sqlite3.Error:
        pass
    finally:
        db.close()


# --- Entry point -------------------------------------------------------------


def main(argv=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    if argv not in (["session-start"], ["heartbeat"]):
        print("usage: worklog.py session-start|heartbeat < hook-payload.json", file=sys.stderr)
        return 2
    cwd = parse_cwd(sys.stdin.read())
    root = repo_root(cwd)
    project = resolve_project(cwd, root)
    if argv == ["session-start"]:
        print(session_message(project, cwd, root))
        return 0
    if project.code:
        ts = datetime.now().strftime("%Y-%m-%dT%H:%M:%S")
        record_heartbeat(Path.home() / ".claude" / "worklog.db", ts, project.code, cwd)
    print("OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
