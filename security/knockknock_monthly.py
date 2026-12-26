#!/usr/bin/env python3
"""Monthly KnockKnock export (VID-859), run by a launchd user agent as the owner.

Lists everything set to start on its own (launch agents and daemons, login
items, extensions), saves it, and writes a one-line summary of what was added
or removed since last month. The daily watch picks that line up and reports
it. VirusTotal lookups are off.

KnockKnock needs Full Disk Access, and macOS charges that to the launchd job's
own executable. A nix python changes identity on every rebuild (its code
requirement is a bare cdhash), so this script doesn't run KnockKnock. A
separate agent, security-watch-knockknock-export, runs KnockKnock directly and
writes its JSON to knockknock-export.json in the state folder; the owner
grants Full Disk Access to /Applications/KnockKnock.app once. This script
waits for that file, reads it and empties it.
"""

import json
import os
import sys
import time
from pathlib import Path

import common
import secreport

EXPORT_MAX_AGE = 6 * 3600  # seconds; older output belongs to an earlier run
EXPORT_WAIT = 600  # seconds; after sleep both jobs start together on wake
EXPORT_POLL = 15


def parse_items(text: str) -> list[str] | None:
    """One "plugin<TAB>path" line per item, sorted; None if it isn't KnockKnock's JSON."""
    try:
        data = json.loads(text)
        items = {
            f"{plugin}\t{item.get('path') or item.get('name') or '?'}"
            for plugin, entries in data.items()
            for item in entries
        }
    except (ValueError, AttributeError, TypeError):
        return None
    return sorted(items)


def last_json_object(text: str) -> str:
    """The last JSON object in the text, as text ("" if none). launchd may
    append to the output file, and KnockKnock may print other lines."""
    decoder = json.JSONDecoder()
    last, i = "", text.find("{")
    while i != -1:
        try:
            value, end = decoder.raw_decode(text, i)
        except ValueError:
            i = text.find("{", i + 1)
            continue
        if isinstance(value, dict):
            last = text[i:end]
        i = text.find("{", end)
    return last


def diff_items(old: list[str], new: list[str]) -> tuple[list[str], list[str]]:
    """(added, removed)."""
    before, after = set(old), set(new)
    return [i for i in new if i not in before], [i for i in old if i not in after]


def summary_line(date: str, items: list[str], added: int, removed: int, report: Path) -> str:
    return f"knockknock {date} items={len(items)} added={added} removed={removed} report={report}"


def log_failure(date: str, why: str) -> None:
    """The launchd job's stderr is ~/Library/Logs/security-watch.log, so a
    failed run leaves a line there, not just an exit status."""
    print(f"security-watch-knockknock {date}: FAILED: {why}", file=sys.stderr)


def wait_for_export(path: Path, env, now=time.time, sleep=time.sleep) -> str | None:
    """The export's text once the file is fresh and not empty, or None after
    the wait runs out."""
    deadline = now() + float(env.get("KNOCKKNOCK_WAIT", EXPORT_WAIT))
    while True:
        try:
            if path.stat().st_size > 0 and now() - path.stat().st_mtime <= EXPORT_MAX_AGE:
                return path.read_text(errors="replace")
        except FileNotFoundError:
            pass
        if now() >= deadline:
            return None
        sleep(EXPORT_POLL)


def main(env) -> int:
    state = common.state_dir(env)
    status, lines = export(env, state)
    common.record_run(state, "knockknock", lines)
    secreport.regenerate(env)
    return status


def export(env, state: Path) -> tuple[int, list[str]]:
    """Read the export; (exit status, this run's result for the report)."""
    knockknock = env.get("KNOCKKNOCK", "/Applications/KnockKnock.app/Contents/MacOS/KnockKnock")
    export_file = Path(env.get("KNOCKKNOCK_EXPORT") or state / "knockknock-export.json")
    summary = state / "knockknock-latest.summary"
    date = common.today()

    if not os.access(knockknock, os.X_OK):
        common.write_file(summary, f"knockknock {date} FAILED (not installed)\n", 0o600)
        log_failure(date, f"{knockknock} not found or not executable")
        return 1, ["FAILED (KnockKnock not installed)"]
    text = wait_for_export(export_file, env)
    if text is None:
        common.write_file(summary, f"knockknock {date} FAILED (no fresh export)\n", 0o600)
        log_failure(date, f"no fresh output in {export_file} from security-watch-knockknock-export; "
                          "did the export job run?")
        return 1, ["FAILED (no fresh export from security-watch-knockknock-export)"]
    export_file.write_text("")  # consumed; the next month starts from empty
    items = parse_items(last_json_object(text))
    if items is None:
        common.write_file(summary, f"knockknock {date} FAILED (no JSON; Full Disk Access granted?)\n", 0o600)
        log_failure(date, f"no JSON in {export_file} (starts: {text.strip()[:120]!r}); "
                          "Full Disk Access for /Applications/KnockKnock.app?")
        return 1, ["FAILED (no JSON; Full Disk Access granted?)"]

    reports = state / "reports"
    report = reports / f"knockknock-{date}.txt"
    common.write_file(report, common.lines_text(items), 0o600)
    added, removed = [], []
    previous = common.read_lines(state / "knockknock-items.txt")
    if previous is not None:
        added, removed = diff_items(previous, items)
        diff = [f"+ {i}" for i in added] + [f"- {i}" for i in removed]
        common.write_file(reports / f"knockknock-{date}.diff", common.lines_text(diff), 0o600)
    common.write_file(state / "knockknock-items.txt", common.lines_text(items), 0o600)
    common.write_file(summary, summary_line(date, items, len(added), len(removed), report) + "\n", 0o600)
    return 0, [item.replace("\t", " ") for item in items]


if __name__ == "__main__":
    sys.exit(main(os.environ))
