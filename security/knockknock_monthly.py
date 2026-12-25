#!/usr/bin/env python3
"""Monthly KnockKnock export (VID-859), run by a launchd user agent as the owner.

Lists everything set to start on its own (launch agents and daemons, login
items, extensions), saves it, and writes a one-line summary of what was added
or removed since last month. The daily watch picks that line up and reports
it. VirusTotal lookups are off.
"""

import json
import os
import sys
from pathlib import Path

import common
import secreport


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


def diff_items(old: list[str], new: list[str]) -> tuple[list[str], list[str]]:
    """(added, removed)."""
    before, after = set(old), set(new)
    return [i for i in new if i not in before], [i for i in old if i not in after]


def summary_line(date: str, items: list[str], added: int, removed: int, report: Path) -> str:
    return f"knockknock {date} items={len(items)} added={added} removed={removed} report={report}"


def main(env) -> int:
    state = common.state_dir(env)
    status, lines = export(env, state)
    common.record_run(state, "knockknock", lines)
    secreport.regenerate(env)
    return status


def export(env, state: Path) -> tuple[int, list[str]]:
    """Run the export; (exit status, this run's result for the report)."""
    knockknock = env.get("KNOCKKNOCK", "/Applications/KnockKnock.app/Contents/MacOS/KnockKnock")
    summary = state / "knockknock-latest.summary"
    date = common.today()

    if not os.access(knockknock, os.X_OK):
        common.write_file(summary, f"knockknock {date} FAILED (not installed)\n", 0o600)
        return 1, ["FAILED (KnockKnock not installed)"]
    items = parse_items(common.run([knockknock, "-whosthere", "-skipVT"]).stdout)
    if items is None:
        common.write_file(summary, f"knockknock {date} FAILED (no JSON; Full Disk Access granted?)\n", 0o600)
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
