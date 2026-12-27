#!/usr/bin/env python3
"""Claude Code worklog: say which project a session tracks, record a
heartbeat on every prompt (VID-798, VID-724), and plan the calendar
entries /worklog sync writes.

Wired in claude/settings.json; tests in claude/hooks/test_worklog.py.

  worklog.py session-start   SessionStart: print which project this folder
                             logs to, or ask the agent to confirm a guess.
  worklog.py heartbeat       UserPromptSubmit: add a row (with the folder's
                             branch, the prompt's origin, the payload's
                             session, transcript and prompt ids, and the
                             OpenRig seat) to ~/.claude/worklog.db and print
                             "OK". origin is "agent" for prompts nobody typed
                             (task notifications, OpenRig deliveries,
                             scheduled-task fires seen in the transcript),
                             else "human".
  worklog.py plan [--db P]   For /worklog sync: read the pending heartbeats
                             (read-only), group them into human and agent
                             work blocks and label each one; print JSON.
  worklog.py mark P TS       For /worklog sync: mark project P's pending rows
                             up to TS synced, except rows without a folder.
  worklog.py backfill        Recover the origin of pending rows from the Claude
     [--write]               transcripts (VID-830). A dry run unless --write.

The hooks read the hook's JSON payload from stdin. Parsing it in Python
keeps multi-line prompts intact: the shell versions lost the folder when
`echo` turned the prompt's \\n escapes into raw newlines.

Standard library only, so it runs on any python3 without installs.
"""

import bisect
import json
import os
import re
import sqlite3
import string
import subprocess
import sys
from collections import Counter
from datetime import datetime, timedelta, timezone
from pathlib import Path
from typing import Callable, Iterable, List, NamedTuple, Optional

PROJECT_FILE = ".worklog-project"
SOURCE = "claude-code"

SCHEMA = (
    "CREATE TABLE IF NOT EXISTS heartbeats (ts TEXT NOT NULL, project TEXT NOT NULL, "
    "cwd TEXT NOT NULL, source TEXT DEFAULT 'claude-code', flushed INTEGER DEFAULT 0, "
    "branch TEXT, origin TEXT, session_id TEXT, transcript_path TEXT, prompt_id TEXT, "
    "origin_set TEXT, seat TEXT); "
    "CREATE INDEX IF NOT EXISTS idx_hb ON heartbeats(project, flushed);"
)

# Columns added after the table shipped: databases made before them get them
# from these migrations, on the hook's first write. NULL marks a row written
# before the column existed (or by another tool).
#   branch       the folder's branch when the prompt arrived; "" when it has
#                none (not a repository, or a detached HEAD). VID-724.
#   origin       "human" for a prompt a person typed, "agent" for one nobody
#                did. VID-724.
#   session_id, transcript_path, prompt_id
#                the UserPromptSubmit payload's own fields, so a later check
#                can find the exact prompt in its transcript. VID-832.
#   origin_set   who set origin: "hook" when the prompt arrived, "backfill"
#                when `worklog.py backfill` recovered it later. VID-832.
#   seat         the OpenRig seat (OPENRIG_SESSION_NAME) the prompt reached;
#                "" outside a rig. VID-832.
MIGRATIONS = {
    "branch": "ALTER TABLE heartbeats ADD COLUMN branch TEXT",
    "origin": "ALTER TABLE heartbeats ADD COLUMN origin TEXT",
    "session_id": "ALTER TABLE heartbeats ADD COLUMN session_id TEXT",
    "transcript_path": "ALTER TABLE heartbeats ADD COLUMN transcript_path TEXT",
    "prompt_id": "ALTER TABLE heartbeats ADD COLUMN prompt_id TEXT",
    "origin_set": "ALTER TABLE heartbeats ADD COLUMN origin_set TEXT",
    "seat": "ALTER TABLE heartbeats ADD COLUMN seat TEXT",
}
HUMAN, AGENT = "human", "agent"
SET_BY_HOOK, SET_BY_BACKFILL = "hook", "backfill"
SEAT_VARIABLE = "OPENRIG_SESSION_NAME"

# The one OpenRig seat that syncs the worklog to the calendar (VID-850).
# Every seat records heartbeats; only this one (or a plain session, with no
# OPENRIG_SESSION_NAME) may mark them synced. seat_guard.py's CALENDAR_SEAT
# names the same seat and refuses calendar writes from every other one.
SYNC_SEAT = "time-tracker@admin"


def may_mark_synced(seat: str) -> bool:
    """Whether a session may mark heartbeats synced: the sync seat or a plain session."""
    return not seat or seat == SYNC_SEAT

# Prompts nobody typed: Claude Code's background-task notifications, and
# OpenRig deliveries (peer messages and queue wakes carry a From:/To:
# envelope; watchdog nudges and other scheduler text a bracketed tag).
#
# OpenRig types a delivery into the pane as a paste, so the hook usually sees
# it wrapped: '\n\n<pasted_content id="2dfa">\nFrom: …' (VID-828), sometimes
# with a "Recovered queue notification: …" line before From:. A person can
# paste an email too, so a wrapped envelope counts only with OpenRig's own
# "Sent: 12-21 17:07Z" line; an email's Sent: line has a different format.
#
# Also agent (VID-828; shapes the earlier pattern tagged human in transcripts
# from 12-08..12-22): pasted watchdog nudges and digests, the daemon's own notices
# (From: daemon@kernel, no Sent: line), "Urgent (marked by …):" before From:,
# pasted identity context, and "N held messages were kept…" after a restore.
# An envelope without Sent: counts only when both addresses are seat
# addresses (seat@rig, no dot after the @), which an email's never are.
#
# Also agent: a prompt that is only "/rc" or "/rc <name>" on one line.
# operator-agent@kernel types it into a seat it has just relaunched, to
# re-attach Remote Control. If the owner types it, it is seconds of time.
_SEAT = r"[\w.-]+@[\w-]+"
_PASTE_PREFIX = r"(?:(?:Recovered queue notification:|Urgent \(marked by [^)\n]*\):)[^\n]*\n)*"
_INJECTED = re.compile(
    r"\A\s*(?:"
    r"<task-notification>"
    r"|From: \S+@\S+[^\n]*\nTo: \S+@\S+"
    r"|\[OpenRig "
    r"|OpenRig-generated identity context \(not a project task\):"
    r"|Queue handoff: qitem-"
    r"|/rc(?:[ \t]+\S[^\n]*)?\s*\Z"
    r"|(?:Automatic input is no longer held\. )?"
    r"\d+ held messages? (?:was|were) kept for this seat and not delivered"
    r"|<pasted_content id=\"[^\"]*\">\s*(?:"
    r"\[OpenRig "
    r"|OpenRig-generated identity context \(not a project task\):"
    r"|Queue handoff: qitem-"
    r"|" + _PASTE_PREFIX + r"(?:"
    r"From: \S+@\S+[^\n]*\nTo: \S+@\S+[^\n]*\nSent: \d\d-\d\d \d\d:\d\dZ"
    r"|From: " + _SEAT + r"[ \t]*\nTo: " + _SEAT + r"[ \t]*\n"
    r")))"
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


def parse_field(payload_text: str, key: str) -> str:
    """A string field of the payload, or "" when it is missing or unreadable."""
    try:
        payload = json.loads(payload_text)
    except ValueError:
        return ""
    value = payload.get(key) if isinstance(payload, dict) else None
    return value if isinstance(value, str) else ""


def parse_prompt(payload_text: str) -> str:
    """The payload's "prompt", or "" when it is missing or unreadable."""
    return parse_field(payload_text, "prompt")


def parse_transcript_path(payload_text: str) -> str:
    """The payload's "transcript_path", or "" when it is missing or unreadable."""
    return parse_field(payload_text, "transcript_path")


# A scheduled task's fire (/loop, CronCreate, ScheduleWakeup; VID-828). The
# hook's payload can't tell a fired "/worklog sync" from one the owner types,
# but the transcript can: Claude Code logs a system record with this subtype,
# the fired prompt and the cron, then runs the hook, then logs the prompt
# (with turnOrigin "scheduled"). So when the hook runs for a fire, the newest
# user or fire record in the transcript is that fire.
FIRE_SUBTYPE = "scheduled_task_fire"
# A fire for the same prompt counts while this recent (a busy session queues
# it); one for another prompt only within FIRE_FRESH, in case the hook sees
# the prompt spelled differently from the fire record.
FIRE_WINDOW = timedelta(minutes=30)
FIRE_FRESH = timedelta(seconds=5)
TAIL_BYTES = 1 << 20


def _transcript_tail(path: str) -> List[str]:
    with open(path, "rb") as f:
        f.seek(0, os.SEEK_END)
        size = f.tell()
        f.seek(max(0, size - TAIL_BYTES))
        data = f.read()
    lines = data.decode("utf-8", errors="replace").splitlines()
    return lines[1:] if size > TAIL_BYTES else lines  # the first may be cut


def fired_by_schedule(transcript_path: Optional[str], prompt: str, now: datetime) -> bool:
    """True when the prompt the hook runs for is a scheduled task's fire.

    That is: the transcript's newest user or fire record is a fire not yet
    followed by its prompt, for this prompt and within FIRE_WINDOW of now (or
    for any prompt within FIRE_FRESH). Claude Code sometimes logs the fire's
    prompt (turnOrigin "scheduled") before the hook reads the transcript; that
    record counts as the fire too while it is within FIRE_FRESH of now and
    nothing has answered it yet. Any doubt (no transcript, unreadable, no
    fire) answers False, so the prompt's own text decides.
    """
    if not transcript_path:
        return False
    try:
        lines = _transcript_tail(transcript_path)
    except OSError:
        return False
    answered = False
    for line in reversed(lines):
        if '"user"' not in line and '"assistant"' not in line and FIRE_SUBTYPE not in line:
            continue
        try:
            record = json.loads(line)
        except ValueError:
            continue
        if not isinstance(record, dict):
            continue
        if record.get("type") == "assistant":
            answered = True
            continue
        if record.get("type") == "user":
            # The fire's own prompt, logged before the hook ran: still the fire.
            if record.get("turnOrigin") == "scheduled" and not answered:
                try:
                    logged = datetime.fromisoformat(str(record.get("timestamp")).replace("Z", "+00:00"))
                    return abs(now - logged) <= FIRE_FRESH
                except (TypeError, ValueError):
                    return False
            return False  # the last fire already has its prompt, or there is none
        if record.get("type") != "system" or record.get("subtype") != FIRE_SUBTYPE:
            continue
        try:
            fired = datetime.fromisoformat(str(record.get("timestamp")).replace("Z", "+00:00"))
            age = abs(now - fired)
        except (TypeError, ValueError):
            return False
        same = " ".join(str(record.get("prompt", "")).split()) == " ".join(prompt.split())
        return age <= (FIRE_WINDOW if same else FIRE_FRESH)
    return False


def is_injected_prompt(prompt: str) -> bool:
    """True for a prompt nobody typed: a task notification or an OpenRig delivery."""
    return bool(_INJECTED.match(prompt))


def prompt_origin(prompt: str) -> str:
    """"agent" for a prompt nobody typed, "human" for one a person did."""
    return AGENT if is_injected_prompt(prompt) else HUMAN


# How backfill recognises a scheduled task's records in a transcript: a
# "scheduled_task_fire" system record ("Running scheduled task (…)"), and a
# prompt record with turnOrigin "scheduled" and a scheduledTaskId. A slash
# command typed by hand has turnOrigin "human". VID-832. The hook itself
# decides with fired_by_schedule (VID-828) above.
SCHEDULED_TASK = "Running scheduled task"
SCHEDULED_FIRE = FIRE_SUBTYPE


def is_scheduled_record(record: dict) -> bool:
    """True for a transcript record that marks a scheduled task's prompt."""
    kind = record.get("type")
    if kind == "system":
        return record.get("subtype") == SCHEDULED_FIRE or str(record.get("content", "")).startswith(SCHEDULED_TASK)
    if kind == "user":
        return (
            record.get("turnOrigin") == "scheduled"
            or bool(record.get("scheduledTaskId"))
            or record.get("wakeupSource") == "schedule_wakeup"
        )
    return False


def utc_moment(stamp) -> Optional[datetime]:
    """A transcript timestamp ("…Z") as an aware datetime, or None."""
    try:
        moment = datetime.fromisoformat(str(stamp).replace("Z", "+00:00"))
    except ValueError:
        return None
    return moment if moment.tzinfo is not None else None


def prompt_text(content) -> Optional[str]:
    """A transcript message's prompt text; None for tool results and the like."""
    if isinstance(content, str):
        return content
    if not isinstance(content, list):
        return None
    texts = []
    for part in content:
        if not isinstance(part, dict) or part.get("type") == "tool_result":
            return None
        if part.get("type") == "text" and isinstance(part.get("text"), str):
            texts.append(part["text"])
    return "\n".join(texts)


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
    db_path: Path,
    ts: str,
    project: str,
    cwd: str,
    branch: str = "",
    origin: str = HUMAN,
    session_id: str = "",
    transcript_path: str = "",
    prompt_id: str = "",
    seat: str = "",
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
                "INSERT INTO heartbeats(ts, project, cwd, source, branch, origin, session_id, "
                "transcript_path, prompt_id, origin_set, seat) VALUES(?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
                (ts, project, cwd, SOURCE, branch, origin, session_id or None, transcript_path or None,
                 prompt_id or None, SET_BY_HOOK, seat),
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
    project, for `mark`; skipped rows stay pending even so (VID-830).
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


# --- Backfill: recover origin from Claude transcripts (VID-830) --------------

# A heartbeat and its prompt's transcript record are written within a second
# of each other (measured on 2026-12-21: 73 of 90 rows within +-1 s).
MATCH_WINDOW = timedelta(seconds=2)
AMBIGUOUS, UNMATCHED = "ambiguous", "unmatched"


# A scheduled task's marker: "agent", and it outranks the task's own prompt
# record, which a scheduled slash command logs as a plain user message.
SCHEDULED = "scheduled"


def transcript_prompts(lines: Iterable[str]):
    """(UTC time, folder, origin, prompt id) for each prompt in a transcript's lines.

    Prompts are the user's messages and the messages queued while a turn ran
    (attachment "queued_command"), both classified by is_injected_prompt.
    A scheduled task gives "scheduled", from its "Running scheduled task"
    system record or its prompt record (is_scheduled_record). Other meta and
    compaction records are not prompts. The prompt id is the record's
    promptId, or None.
    """
    for line in lines:
        if '"user"' not in line and "queued_command" not in line and SCHEDULED_TASK not in line:
            continue
        try:
            record = json.loads(line)
        except ValueError:
            continue
        if not isinstance(record, dict) or not isinstance(record.get("cwd"), str):
            continue
        attachment = record.get("attachment")
        kind = record.get("type")
        if kind == "user" and is_scheduled_record(record):
            text = prompt_text((record.get("message") or {}).get("content"))
            origin = None if text is None else SCHEDULED
        elif kind == "user" and not record.get("isMeta") and not record.get("isCompactSummary"):
            text = prompt_text((record.get("message") or {}).get("content"))
            origin = None if text is None else prompt_origin(text)
        elif kind == "attachment" and isinstance(attachment, dict) and attachment.get("type") == "queued_command":
            text = prompt_text(attachment.get("prompt"))
            origin = None if text is None else prompt_origin(text)
        elif kind == "system" and is_scheduled_record(record):
            origin = SCHEDULED
        else:
            continue
        moment = utc_moment(record.get("timestamp"))
        if origin is not None and moment is not None:
            prompt_id = record.get("promptId") if kind != "system" else None
            yield moment, record["cwd"], origin, prompt_id if isinstance(prompt_id, str) else None


def prompt_index(prompts) -> dict:
    """Prompts by folder, sorted by time, each as (UTC time, origin)."""
    index = {}
    for moment, cwd, origin, *_ in prompts:
        index.setdefault(cwd, []).append((moment, origin))
    for entries in index.values():
        entries.sort(key=lambda entry: entry[0])
    return index


def prompt_id_index(prompts) -> dict:
    """Prompt origins by prompt id, decided as match_origin decides a window."""
    seen = {}
    for _, _, origin, prompt_id in prompts:
        if prompt_id:
            seen.setdefault(prompt_id, set()).add(origin)
    return {prompt_id: _decide(origins) for prompt_id, origins in seen.items()}


def _decide(origins: set) -> str:
    """One origin from a prompt's records: a scheduled task wins, else they must agree."""
    if SCHEDULED in origins:
        return AGENT
    if not origins:
        return UNMATCHED
    return next(iter(origins)) if len(origins) == 1 else AMBIGUOUS


def match_origin(ts: str, cwd: str, index: dict, window: timedelta = MATCH_WINDOW) -> str:
    """The origin of the prompt behind a heartbeat, from the transcripts.

    ts is the heartbeat's local time, as the hook writes it. "unmatched" when
    no prompt from that folder lies within the window, "ambiguous" when the
    prompts there disagree. A scheduled task in the window makes it "agent".
    """
    moment = datetime.fromisoformat(ts).astimezone()  # naive local time
    return _decide({o for t, o in index.get(cwd, ()) if abs(t - moment) <= window})


def project_index(prompts, project_of: Callable[[str], str]) -> dict:
    """Prompts by project code, sorted by time, each as (UTC time, folder, origin).

    For rows the hook wrote without a folder (before VID-798): their project
    code is known, so the transcript's prompt at the same moment in a folder
    of that project gives the folder back. project_of maps a folder to its
    code and is called once per folder.
    """
    codes, index = {}, {}
    for moment, cwd, origin, *_ in prompts:
        if cwd not in codes:
            codes[cwd] = project_of(cwd)
        if codes[cwd]:
            index.setdefault(codes[cwd], []).append((moment, cwd, origin))
    for entries in index.values():
        entries.sort(key=lambda entry: entry[0])
    return index


def match_folder(ts: str, project: str, index: dict, window: timedelta = MATCH_WINDOW):
    """(folder, origin) of the prompt behind a folderless heartbeat.

    The folder is None unless every prompt of that project within the window
    came from one folder: "unmatched" when there are none, "ambiguous" when
    they span folders. The origin is decided as match_origin decides it.
    """
    moment = datetime.fromisoformat(ts).astimezone()  # naive local time
    entries = index.get(project, ())
    lo = bisect.bisect_left(entries, (moment - window,))
    hits = []
    for t, cwd, origin in entries[lo:]:
        if t > moment + window:
            break
        hits.append((cwd, origin))
    if not hits:
        return None, UNMATCHED
    folders = {cwd for cwd, _ in hits}
    if len(folders) > 1:
        return None, AMBIGUOUS
    return folders.pop(), _decide({origin for _, origin in hits})


def _project_of(cwd: str) -> str:
    """A folder's project code, as the hook would have resolved it."""
    return resolve_project(cwd, repo_root(cwd)).code


def backfill_change(old: Optional[str], found: str) -> Optional[str]:
    """The origin to write for a row, or None to leave it.

    NULL rows take whatever the transcript shows. A "human" row only becomes
    "agent", for deliveries the hook missed before VID-828. Never the reverse.
    """
    if found not in (HUMAN, AGENT):
        return None
    if old is None:
        return found
    if old == HUMAN and found == AGENT:
        return AGENT
    return None


def transcript_files(roots: Iterable[Path], since: datetime) -> List[Path]:
    """Session transcripts (not subagents') changed since a moment."""
    cutoff = since.timestamp()
    files = []
    for root in roots:
        for path in sorted(root.glob("*/*.jsonl")):
            try:
                if path.stat().st_mtime >= cutoff:
                    files.append(path)
            except OSError:
                pass
    return files


def _read_lines(path: Path):
    try:
        with path.open(encoding="utf-8", errors="replace") as f:
            yield from f
    except OSError:
        return


def _needs_review(beats: List[Beat]) -> Counter:
    """needs_review blocks per (project, day); labels don't matter, so no git."""
    found = Counter()
    for block in plan(beats, lambda *args, **kwargs: None)["blocks"]:
        if block["needs_review"]:
            found[(block["project"], block["start"][:10])] += 1
    return found


def backfill(
    db_path: Path, roots: Iterable[Path], write: bool = False, project_of: Callable[[str], str] = _project_of
) -> dict:
    """Recover pending heartbeats' origin and folder from transcripts; write only if asked.

    Looks at the pending (flushed = 0) claude-code rows with a folder whose
    origin is NULL or "human", finds each one's prompt in the transcripts,
    and reports per project and day what it found, with the needs_review
    blocks before and after. A row with a prompt_id (VID-832) is matched by
    that id; others by folder and time.

    Rows without a folder are matched by project code and time instead
    (match_folder), and reported as folderless_* counts. A match gives the
    row its folder and an origin by the same rules; unmatched and ambiguous
    rows are left alone.

    With write, it sets origin (and the folder, for folderless rows) on the
    rows it may change, and origin_set to "backfill". It never deletes a row
    or changes flushed.
    """
    db = sqlite3.connect(f"{db_path.resolve().as_uri()}?mode={'rw' if write else 'ro'}", uri=True)
    try:
        if "origin" not in _columns(db):
            raise SystemExit("this database has no origin column yet; run a heartbeat first")
        if write:
            migrate(db)  # adds origin_set to a database made before VID-832
        prompt_col = "prompt_id" if "prompt_id" in _columns(db) else "NULL"
        rows = db.execute(
            f"SELECT rowid, {prompt_col}, ts, project, cwd, COALESCE(source, ?), branch, origin FROM heartbeats "
            "WHERE flushed = 0 ORDER BY project, ts",
            (SOURCE,),
        ).fetchall()
        beats = {rowid: Beat(*rest) for rowid, _, *rest in rows}
        prompt_ids = {rowid: pid for rowid, pid, *_ in rows if pid}
        candidates = {
            rowid: b for rowid, b in beats.items() if b.source == SOURCE and b.cwd and b.origin in (None, HUMAN)
        }
        folderless = {rowid: b for rowid, b in beats.items() if b.source == SOURCE and not b.cwd}
        index, by_id, by_project = {}, {}, {}
        wanted = list(candidates.values()) + list(folderless.values())
        if wanted:
            since = min(b.moment for b in wanted) - timedelta(days=1)
            files = transcript_files(roots, since)
            prompts = [p for f in files for p in transcript_prompts(_read_lines(f))]
            index, by_id = prompt_index(prompts), prompt_id_index(prompts)
            if folderless:
                by_project = project_index(prompts, project_of)
        report, changes, folders = {}, {}, {}
        matched_by = Counter()
        for rowid, beat in folderless.items():
            cwd, found = match_folder(beat.ts, beat.project, by_project)
            day = report.setdefault(beat.project, {}).setdefault(beat.ts[:10], Counter())
            day[f"folderless_{found}"] += 1
            if cwd is not None and found in (HUMAN, AGENT):
                folders[rowid] = (cwd, backfill_change(beat.origin, found) or beat.origin)
                matched_by["project_and_time"] += 1
        for rowid, beat in candidates.items():
            pid = prompt_ids.get(rowid)
            if pid in by_id:
                found = by_id[pid]
                matched_by["prompt_id"] += 1
            else:
                found = match_origin(beat.ts, beat.cwd, index)
                matched_by["folder_and_time"] += 1
            new = backfill_change(beat.origin, found)
            day = report.setdefault(beat.project, {}).setdefault(beat.ts[:10], Counter())
            if beat.origin is None:
                day[found] += 1
            else:
                day["human_to_agent" if new else "human_kept"] += 1
            if new:
                changes[rowid] = new
        if write and (changes or folders):
            with db:
                db.executemany(
                    "UPDATE heartbeats SET origin = ?, origin_set = ? WHERE rowid = ? AND flushed = 0 "
                    "AND (origin IS NULL OR origin = 'human')",
                    [(new, SET_BY_BACKFILL, rowid) for rowid, new in changes.items()],
                )
                db.executemany(
                    "UPDATE heartbeats SET cwd = ?, origin = ?, origin_set = ? WHERE rowid = ? AND flushed = 0 "
                    "AND cwd = ''",
                    [(cwd, origin, SET_BY_BACKFILL, rowid) for rowid, (cwd, origin) in folders.items()],
                )
    finally:
        db.close()
    after = [
        b._replace(origin=changes[r]) if r in changes
        else b._replace(cwd=folders[r][0], origin=folders[r][1]) if r in folders
        else b
        for r, b in beats.items()
    ]
    before_review, after_review = _needs_review(list(beats.values())), _needs_review(after)
    for project, day in set(before_review) | set(after_review):
        counts = report.setdefault(project, {}).setdefault(day, Counter())
        counts["needs_review_before"] = before_review[(project, day)]
        counts["needs_review_after"] = after_review[(project, day)]
    return {
        "write": write,
        "changes": len(changes) + len(folders),
        "folders_recovered": len(folders),
        "matched_by": dict(matched_by),
        "needs_review": {"before": sum(before_review.values()), "after": sum(after_review.values())},
        "per_project_day": {
            p: {d: dict(c) for d, c in sorted(days.items())} for p, days in sorted(report.items())
        },
    }


MARK_SYNCED = (
    "UPDATE heartbeats SET flushed = 1 "
    "WHERE project = ? AND flushed = 0 AND ts <= ? AND cwd != ''"
)


def mark_synced(db_path: Path, project: str, until: str) -> int:
    """Mark a project's pending rows up to `until` synced; returns how many.

    Rows without a folder stay pending: the plan skips them, so they never
    reached the calendar and must not look as if they had (VID-830).
    """
    db = sqlite3.connect(str(db_path))
    try:
        with db:
            return db.execute(MARK_SYNCED, (project, until)).rowcount
    finally:
        db.close()


# --- Entry point -------------------------------------------------------------


USAGE = (
    "usage: worklog.py session-start|heartbeat < hook-payload.json\n"
    "       worklog.py plan [--db PATH]\n"
    "       worklog.py backfill [--db PATH] [--transcripts DIR]... [--write]\n"
    "       worklog.py mark PROJECT UNTIL_TS [--db PATH]"
)

# Where Claude Code keeps session transcripts by default. Other profiles'
# folders are passed with --transcripts, never named here (VID-830).
DEFAULT_TRANSCRIPTS = ".claude/projects"


def _take_transcripts(args: List[str], default: Path) -> Optional[List[Path]]:
    """Remove every `--transcripts DIR` from args; the default when none."""
    roots = []
    while "--transcripts" in args:
        at = args.index("--transcripts")
        if at + 1 >= len(args):
            return None
        roots.append(Path(args[at + 1]).expanduser())
        del args[at : at + 2]
    return roots or [default]


def _take_db(args: List[str], default: Path) -> Optional[Path]:
    """Remove `--db PATH` from args and return the path; None if malformed."""
    if "--db" not in args:
        return default
    at = args.index("--db")
    if at + 1 >= len(args):
        return None
    path = Path(args[at + 1])
    del args[at : at + 2]
    return path


def main(argv=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    default_db = Path.home() / ".claude" / "worklog.db"
    if argv[:1] in (["plan"], ["backfill"], ["mark"]):
        args = list(argv[1:])
        db_path = _take_db(args, default_db)
        roots = [Path.home() / DEFAULT_TRANSCRIPTS]
        write = False
        if argv[0] == "backfill":
            roots = _take_transcripts(args, roots[0])
            write = "--write" in args
            if write:
                args.remove("--write")
        expected = 2 if argv[0] == "mark" else 0
        if db_path is None or roots is None or len(args) != expected:
            print(USAGE, file=sys.stderr)
            return 2
        if argv[0] == "mark" and not may_mark_synced(os.environ.get("OPENRIG_SESSION_NAME", "")):
            print(f"only {SYNC_SEAT} syncs the worklog (VID-850); nothing marked", file=sys.stderr)
            return 3
        if not db_path.exists():
            print(f"no worklog database at {db_path}", file=sys.stderr)
            return 1
        if argv[0] == "plan":
            result = plan(read_pending(db_path))
        elif argv[0] == "backfill":
            result = backfill(db_path, roots, write)
        else:
            result = {"marked": mark_synced(db_path, args[0], args[1])}
        print(json.dumps(result, indent=2))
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
        prompt = parse_prompt(payload)
        transcript_path = parse_transcript_path(payload)
        origin = prompt_origin(prompt)
        if origin == HUMAN and fired_by_schedule(transcript_path, prompt, datetime.now(timezone.utc)):
            origin = AGENT
        record_heartbeat(
            default_db,
            ts,
            project.code,
            cwd,
            current_branch(cwd),
            origin,
            session_id=parse_field(payload, "session_id"),
            transcript_path=transcript_path,
            prompt_id=parse_field(payload, "prompt_id"),
            seat=os.environ.get(SEAT_VARIABLE, ""),
        )
    print("OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
