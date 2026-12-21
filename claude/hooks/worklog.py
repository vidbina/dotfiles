#!/usr/bin/env python3
"""Claude Code worklog: say which project a session tracks, record a
heartbeat on every prompt (VID-798, VID-724), and plan the calendar
entries /worklog sync writes.

Wired in claude/settings.json; tests in claude/hooks/test_worklog.py.

  worklog.py session-start   SessionStart: print which project this folder
                             logs to, or ask the agent to confirm a guess.
  worklog.py heartbeat       UserPromptSubmit: add a row (with the folder's
                             branch and the prompt's origin) to
                             ~/.claude/worklog.db and print "OK". origin is
                             "agent" for prompts nobody typed (task
                             notifications, OpenRig deliveries), else "human".
  worklog.py plan [--db P]   For /worklog sync: read the pending heartbeats
                             (read-only), group them into human and agent
                             work blocks and label each one; print JSON.

The hooks read the hook's JSON payload from stdin. Parsing it in Python
keeps multi-line prompts intact: the shell versions lost the folder when
`echo` turned the prompt's \\n escapes into raw newlines.

Standard library only, so it runs on any python3 without installs.
"""

import json
import os
import re
import sqlite3
import string
import subprocess
import sys
from collections import Counter
from datetime import datetime, timedelta
from pathlib import Path
from typing import Callable, Iterable, List, NamedTuple, Optional

PROJECT_FILE = ".worklog-project"
SOURCE = "claude-code"

SCHEMA = (
    "CREATE TABLE IF NOT EXISTS heartbeats (ts TEXT NOT NULL, project TEXT NOT NULL, "
    "cwd TEXT NOT NULL, source TEXT DEFAULT 'claude-code', flushed INTEGER DEFAULT 0, "
    "branch TEXT, origin TEXT); "
    "CREATE INDEX IF NOT EXISTS idx_hb ON heartbeats(project, flushed);"
)

# Columns added after the table shipped (VID-724): databases made before it
# get them from these migrations, on the hook's first write. In both, NULL
# marks a row written before VID-724 (or by another tool).
#   branch  the folder's branch when the prompt arrived; "" when it has none
#           (not a repository, or a detached HEAD).
#   origin  "human" for a prompt a person typed, "agent" for one nobody did.
MIGRATIONS = {
    "branch": "ALTER TABLE heartbeats ADD COLUMN branch TEXT",
    "origin": "ALTER TABLE heartbeats ADD COLUMN origin TEXT",
}
HUMAN, AGENT = "human", "agent"

# Prompts nobody typed: Claude Code's background-task notifications, and
# OpenRig deliveries (peer messages and queue wakes carry a From:/To:
# envelope; watchdog nudges and other scheduler text a bracketed tag).
#
# OpenRig types a delivery into the pane as a paste, so the hook usually sees
# it wrapped: '\n\n<pasted_content id="2dfa">\nFrom: …' (VID-828), sometimes
# with a "Recovered queue notification: …" line before From:. A person can
# paste an email too, so a wrapped envelope counts only with OpenRig's own
# "Sent: 12-21 17:07Z" line; an email's Sent: line has a different format.
_INJECTED = re.compile(
    r"\A\s*(?:"
    r"<task-notification>"
    r"|From: \S+@\S+[^\n]*\nTo: \S+@\S+"
    r"|\[OpenRig "
    r"|<pasted_content id=\"[^\"]*\">\s*"
    r"(?:Recovered queue notification:[^\n]*\n)?"
    r"From: \S+@\S+[^\n]*\nTo: \S+@\S+[^\n]*\nSent: \d\d-\d\d \d\d:\d\dZ"
    r")"
)

# Branches that say nothing about the work.
_PLAIN_BRANCHES = {"main", "master", "trunk", "develop", "HEAD"}
LABEL_WORDS = 6
SLOT = timedelta(minutes=10)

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


def parse_prompt(payload_text: str) -> str:
    """The payload's "prompt", or "" when it is missing or unreadable."""
    try:
        payload = json.loads(payload_text)
    except ValueError:
        return ""
    prompt = payload.get("prompt") if isinstance(payload, dict) else None
    return prompt if isinstance(prompt, str) else ""


def is_injected_prompt(prompt: str) -> bool:
    """True for a prompt nobody typed: a task notification or an OpenRig delivery."""
    return bool(_INJECTED.match(prompt))


def prompt_origin(prompt: str) -> str:
    """"agent" for a prompt nobody typed, "human" for one a person did."""
    return AGENT if is_injected_prompt(prompt) else HUMAN


def _words(text: str) -> Optional[str]:
    words = text.split()
    return " ".join(words[:LABEL_WORDS]) if words else None


def humanize_branch(branch: Optional[str]) -> Optional[str]:
    """A short description from a branch name, or None if it says nothing.

    vidbina/vid-676-auto-log-work-sessions becomes "auto log work sessions":
    the owner prefix and ticket ID go, dashes become spaces, at most six words.
    """
    if not branch or branch in _PLAIN_BRANCHES:
        return None
    slug = branch.rsplit("/", 1)[-1]
    slug = re.sub(r"\A[A-Za-z]+-\d+(?:[-_]|\Z)", "", slug)
    return _words(re.sub(r"[-_]+", " ", slug))


def humanize_subject(subject: str) -> Optional[str]:
    """A short description from a commit subject, without type, scope or tags.

    "feat(nix): add Bun so plugins start [VID-774] (#132)" becomes
    "add Bun so plugins start".
    """
    text = re.sub(r"\A\w+(?:\([^)]*\))?!?:\s*", "", subject.strip())
    text = re.sub(r"\s*\(#\d+\)\s*\Z", "", text)
    text = re.sub(r"\s*\[(?:[A-Za-z]+-\d+|noticket|noissue|ai:[^\]]*)\]", "", text)
    return _words(text)


def floor_slot(moment: datetime) -> datetime:
    """Round down to a 10-minute boundary."""
    return moment.replace(minute=moment.minute - moment.minute % 10, second=0, microsecond=0)


def nearest_slot(moment: datetime) -> datetime:
    """Round to the nearest 10-minute boundary; exactly halfway rounds up."""
    down = floor_slot(moment)
    return down + SLOT if moment - down >= SLOT / 2 else down


def merge_threshold(beats_in_block: int) -> timedelta:
    """How long a gap may be and still continue a block of N heartbeats."""
    return timedelta(minutes=min(20, 8 + beats_in_block))


class Beat(NamedTuple):
    """One pending heartbeat row, as sync reads it."""

    ts: str
    project: str
    cwd: str
    source: str
    branch: Optional[str]
    origin: Optional[str] = None

    @property
    def moment(self) -> datetime:
        return datetime.fromisoformat(self.ts)

    @property
    def unfiltered(self) -> bool:
        """Written by the hook before VID-724, so it may be an agent's prompt."""
        return self.source == SOURCE and self.origin is None


def cluster(beats: Iterable[Beat]) -> List[List[Beat]]:
    """Group one project's heartbeats into work blocks (adaptive merging).

    A gap continues the block while it is at most min(20, 8 + N) minutes,
    where N is the number of heartbeats already in the block.
    """
    blocks: List[List[Beat]] = []
    for beat in sorted(beats, key=lambda b: b.ts):
        if blocks and beat.moment - blocks[-1][-1].moment <= merge_threshold(len(blocks[-1])):
            blocks[-1].append(beat)
        else:
            blocks.append([beat])
    return blocks


def block_span(block: List[Beat]):
    """The calendar times of a block: first beat rounded down, last + 10 min rounded."""
    start = floor_slot(block[0].moment)
    end = nearest_slot(block[-1].moment + SLOT)
    return start, max(end, start + SLOT)


def branch_label(block: List[Beat]) -> Optional[str]:
    """The most common branch description in a block, latest winning a tie."""
    labels = [humanize_branch(b.branch) for b in block]
    counts = Counter(label for label in labels if label)
    if not counts:
        return None
    top = max(counts.values())
    return next(label for label in reversed(labels) if label and counts[label] == top)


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


def current_branch(cwd: str, git: Callable = _git) -> str:
    """The folder's checked-out branch; "" outside a repository or on a detached HEAD."""
    return git(["branch", "--show-current"], cwd) or ""


def commit_subjects(cwd: str, since: datetime, until: datetime, git: Callable = _git) -> List[str]:
    """Subjects of the commits made in a folder's repository in a window, newest first."""
    if not cwd:
        return []
    out = git(
        ["log", "--all", f"--since={since.isoformat()}", f"--until={until.isoformat()}", "--format=%s"],
        cwd,
    )
    return [line for line in (out or "").splitlines() if line.strip()]


def _columns(db: sqlite3.Connection) -> set:
    return {row[1] for row in db.execute("PRAGMA table_info(heartbeats)")}


def migrate(db: sqlite3.Connection) -> None:
    """Create the table, or add the columns a table made before VID-724 lacks."""
    db.executescript(SCHEMA)
    present = _columns(db)
    for column, statement in MIGRATIONS.items():
        if column not in present:
            try:
                db.execute(statement)
            except sqlite3.OperationalError:
                pass  # another hook added it at the same moment


def record_heartbeat(
    db_path: Path, ts: str, project: str, cwd: str, branch: str = "", origin: str = HUMAN
) -> None:
    """Add one heartbeat row; any database error is swallowed, as before."""
    try:
        db = sqlite3.connect(str(db_path))
    except sqlite3.Error:
        return
    try:
        with db:  # commits on success
            migrate(db)
            db.execute(
                "INSERT INTO heartbeats(ts, project, cwd, source, branch, origin) VALUES(?, ?, ?, ?, ?, ?)",
                (ts, project, cwd, SOURCE, branch, origin),
            )
    except sqlite3.Error:
        pass
    finally:
        db.close()


def read_pending(db_path: Path) -> List[Beat]:
    """The pending (flushed = 0) heartbeats, read-only; works before the migration too."""
    db = sqlite3.connect(f"{db_path.resolve().as_uri()}?mode=ro", uri=True)
    try:
        present = _columns(db)
        branch, origin = (c if c in present else "NULL" for c in ("branch", "origin"))
        rows = db.execute(
            f"SELECT ts, project, cwd, COALESCE(source, ?), {branch}, {origin} FROM heartbeats "
            "WHERE flushed = 0 ORDER BY project, ts",
            (SOURCE,),
        ).fetchall()
    finally:
        db.close()
    return [Beat(*row) for row in rows]


def label_block(block: List[Beat], git: Callable = _git):
    """A block's description and where it came from: branch, commit or misc."""
    label = branch_label(block)
    if label:
        return label, "branch"
    start, end = block_span(block)
    for cwd in dict.fromkeys(b.cwd for b in reversed(block) if b.cwd):
        for subject in commit_subjects(cwd, start, end, git):
            label = humanize_subject(subject)
            if label:
                return label, "commit"
    return "misc", "misc"


def _block(project: str, scope: str, block: List[Beat], absorbed: int, git: Callable) -> dict:
    start, end = block_span(block)
    label, label_from = label_block(block, git)
    return {
        "project": project,
        "scope": scope,
        "summary": f"{project}: {label}",
        "start": start.isoformat(timespec="minutes"),
        "end": end.isoformat(timespec="minutes"),
        "label_from": label_from,
        "needs_review": all(b.unfiltered for b in block),
        "heartbeats": len(block),
        "agent_absorbed": absorbed,
        "sources": dict(Counter(b.source for b in block)),
        "first_ts": block[0].ts,
        "last_ts": block[-1].ts,
    }


def plan(beats: Iterable[Beat], git: Callable = _git) -> dict:
    """What /worklog sync should write: labelled work blocks per project.

    Human beats (origin "human", or NULL: rows from before VID-724 and from
    other tools) cluster into human blocks. Agent beats cluster separately:
    one inside a human block's span is absorbed (it adds no time), the rest
    form agent blocks. An agent beat never joins or bridges human blocks.
    Each block's scope says which calendar it goes to.

    Heartbeats without a folder are skipped: nothing can label them, and
    almost all came from multi-line OpenRig messages (VID-798). Blocks made
    only of rows the hook wrote before VID-724 are flagged needs_review,
    since they may be agents' prompts. latest_ts is the newest row read per
    project, skipped ones included, for marking them synced.
    """
    by_project = {}
    for beat in beats:
        by_project.setdefault(beat.project, []).append(beat)

    blocks, skipped, latest = [], {}, {}
    for project, rows in sorted(by_project.items()):
        latest[project] = max(b.ts for b in rows)
        with_folder = [b for b in rows if b.cwd]
        if len(with_folder) < len(rows):
            skipped[project] = {"no_folder": len(rows) - len(with_folder)}
        human = cluster(b for b in with_folder if b.origin != AGENT)
        spans = [block_span(block) for block in human]
        absorbed = [0] * len(human)
        loose = []
        for beat in (b for b in with_folder if b.origin == AGENT):
            inside = next((i for i, (s, e) in enumerate(spans) if s <= beat.moment < e), None)
            if inside is None:
                loose.append(beat)
            else:
                absorbed[inside] += 1
        found = [_block(project, HUMAN, block, n, git) for block, n in zip(human, absorbed)]
        found += [_block(project, AGENT, block, 0, git) for block in cluster(loose)]
        blocks += sorted(found, key=lambda b: (b["start"], b["scope"]))
    totals = {
        "blocks": len(blocks),
        "human": sum(b["scope"] == HUMAN for b in blocks),
        "agent": sum(b["scope"] == AGENT for b in blocks),
        "needs_review": sum(b["needs_review"] for b in blocks),
        "label_from": dict(Counter(b["label_from"] for b in blocks)),
        "heartbeats_in_blocks": sum(b["heartbeats"] for b in blocks),
        "heartbeats_absorbed": sum(b["agent_absorbed"] for b in blocks),
        "heartbeats_skipped": sum(s["no_folder"] for s in skipped.values()),
    }
    return {"totals": totals, "blocks": blocks, "skipped": skipped, "latest_ts": latest}


# --- Entry point -------------------------------------------------------------


USAGE = "usage: worklog.py session-start|heartbeat < hook-payload.json\n       worklog.py plan [--db PATH]"


def main(argv=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    default_db = Path.home() / ".claude" / "worklog.db"
    if argv == ["plan"] or (len(argv) == 3 and argv[:2] == ["plan", "--db"]):
        db_path = Path(argv[2]) if len(argv) == 3 else default_db
        if not db_path.exists():
            print(f"no worklog database at {db_path}", file=sys.stderr)
            return 1
        print(json.dumps(plan(read_pending(db_path)), indent=2))
        return 0
    if argv not in (["session-start"], ["heartbeat"]):
        print(USAGE, file=sys.stderr)
        return 2
    payload = sys.stdin.read()
    cwd = parse_cwd(payload)
    root = repo_root(cwd)
    project = resolve_project(cwd, root)
    if argv == ["session-start"]:
        print(session_message(project, cwd, root))
        return 0
    if project.code:
        ts = datetime.now().strftime("%Y-%m-%dT%H:%M:%S")
        origin = prompt_origin(parse_prompt(payload))
        record_heartbeat(default_db, ts, project.code, cwd, current_branch(cwd), origin)
    print("OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
