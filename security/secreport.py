#!/usr/bin/env python3
"""Local HTML report of this Mac's security checks (VID-864).

Every check job (daily, weekly, KnockKnock) calls regenerate() when it
finishes, and `secreport` regenerates the page and opens it. The page is one
static file in the owner's private state folder (folder 700, file 600),
opened with file://. It runs no server, opens no port and sends nothing
anywhere. Its content policy blocks every remote load and every script.

It only reads what the jobs already wrote:
  - <state>/runs/<job>-latest.txt and -previous.txt (common.record_run)
  - <state>/reports/ (weekly reports, KnockKnock exports and diffs)
  - the root jobs' folder (mSCP results), readable by the owner
"""

import html
import os
import sys
import time
from pathlib import Path
from typing import NamedTuple

import common

SHOW_LINES = 200

CONTENT_POLICY = "default-src 'none'; style-src 'unsafe-inline'; base-uri 'none'; form-action 'none'"

HOST_CHECKS = ("check firewall:", "check firewall-stealth:", "check screen-lock:", "check auto-update:")
WATCH_CHECKS = (
    "check firewall-skydive",
    "check computer-use-",
    "check security-agent-plugins:",
    "info chatgpt-version:",
)

STYLE = """
body { font: 14px/1.45 -apple-system, system-ui, sans-serif; margin: 2rem auto; max-width: 70rem; padding: 0 1rem; }
h1 { font-size: 1.5rem; } h2 { font-size: 1.15rem; margin-top: 2rem; }
.meta { color: #666; } .status { font-weight: 600; }
.fail { color: #b00020; } .ok { color: #1b7f3b; } .none { color: #666; }
pre { background: #f5f5f5; padding: .75rem; overflow-x: auto; white-space: pre-wrap; }
ul.summary li { margin: .2rem 0; }
@media (prefers-color-scheme: dark) {
  body { background: #161616; color: #ddd; } pre { background: #222; }
  .meta, .none { color: #999; } .fail { color: #ff6b81; } .ok { color: #6bd68b; }
}
"""


class Section(NamedTuple):
    key: str
    title: str
    ran: float | None  # modification time of the latest result, None if never run
    lines: list[str]
    added: list[str]
    removed: list[str]
    has_previous: bool
    raw: list[Path]


# --- reading what the jobs wrote ----------------------------------------------


def mtime(path: Path) -> float | None:
    try:
        return path.stat().st_mtime
    except OSError:
        return None


def changes(old: list[str] | None, new: list[str]) -> tuple[list[str], list[str]]:
    """(added, removed) between two results; nothing when there's no old one."""
    if old is None:
        return [], []
    before, after = set(old), set(new)
    return [line for line in new if line not in before], [line for line in old if line not in after]


def latest_files(folder: Path, pattern: str, count: int) -> list[Path]:
    """The newest files matching pattern, newest first (names carry the date)."""
    try:
        return sorted(folder.glob(pattern), reverse=True)[:count]
    except OSError:
        return []


def job_run(state: Path, job: str):
    runs = common.runs_dir(state)
    latest, previous = runs / f"{job}-latest.txt", runs / f"{job}-previous.txt"
    return latest, common.read_lines(latest), previous, common.read_lines(previous)


def pick(lines: list[str], prefixes: tuple[str, ...]) -> list[str]:
    return [line for line in lines if line.startswith(prefixes)]


def daily_sections(state: Path) -> list[Section]:
    latest, new, previous, old = job_run(state, "daily")
    new, ran = new or [], mtime(latest)
    raw = [p for p in (latest, previous, state / "listeners.txt") if p.exists()]

    def section(key, title, select):
        mine_new, mine_old = select(new), (select(old) if old is not None else None)
        added, removed = changes(mine_old, mine_new)
        return Section(key, title, ran if new else None, mine_new, added, removed, old is not None, raw)

    ports = lambda lines: [l for l in lines if not l.startswith(("check ", "info ")) or l.startswith("check root-listeners:")]
    return [
        section("host", "Host settings: firewall, stealth mode, screen lock, automatic updates", lambda l: pick(l, HOST_CHECKS)),
        section("watch", "ChatGPT / Skydive / Computer Use watch", lambda l: pick(l, WATCH_CHECKS)),
        section("ports", "Listening ports (daily)", ports),
    ]


def weekly_section(state: Path) -> Section:
    latest, new, previous, old = job_run(state, "weekly")
    added, removed = changes(old, new or [])
    raw = latest_files(state / "reports", "weekly-*.md", 2) + [p for p in (latest, previous) if p.exists()]
    return Section("weekly", "Vulnerabilities, high and critical (weekly)", mtime(latest) if new is not None else None,
                   new or [], added, removed, old is not None, raw)


def knockknock_section(state: Path) -> Section:
    latest, new, previous, old = job_run(state, "knockknock")
    added, removed = changes(old, new or [])
    summary = common.read_lines(state / "knockknock-latest.summary") or []
    raw = latest_files(state / "reports", "knockknock-*", 3) + [p for p in (latest, previous) if p.exists()]
    return Section("knockknock", "Things that start on their own: KnockKnock (monthly)",
                   mtime(latest) if new is not None else None, summary + (new or []), added, removed, old is not None, raw)


def mscp_section(monthly: Path) -> Section:
    """Written by the root mSCP job, one report per month."""
    reports = latest_files(monthly, "mscp-[0-9]*.txt", 2)
    summary = common.read_lines(monthly / "mscp-latest.summary") or []
    if not reports:
        return Section("mscp", "macOS security baseline: mSCP cis_lvl1 (monthly)", None, summary, [], [], False, [])
    new = common.read_lines(reports[0]) or []
    old = common.read_lines(reports[1]) if len(reports) > 1 else None
    added, removed = changes(old, new)
    return Section("mscp", "macOS security baseline: mSCP cis_lvl1 (monthly)", mtime(reports[0]),
                   summary + new, added, removed, old is not None, reports)


def collect(env) -> list[Section]:
    state = common.state_dir(env)
    monthly = common.monthly_dir(env)
    return [*daily_sections(state), weekly_section(state), mscp_section(monthly), knockknock_section(state)]


# --- rendering ------------------------------------------------------------------


def esc(text: str) -> str:
    return html.escape(text, quote=True)


def fails(section: Section) -> list[str]:
    """Lines worth the owner's attention: failing checks, scanner errors, and
    every weekly finding (each one is high or critical)."""
    if section.key == "weekly":
        return section.lines
    return [line for line in section.lines if "FAIL" in line]


def status_of(section: Section) -> tuple[str, str]:
    """(css class, text) for the section's headline."""
    if section.ran is None:
        return "none", "no run yet"
    bad = fails(section)
    if bad:
        return "fail", f"{len(bad)} to look at"
    return "ok", "ok"


def when(timestamp: float | None) -> str:
    if timestamp is None:
        return "never"
    return time.strftime("%Y-%m-%d %H:%M", time.localtime(timestamp))


def pre(lines: list[str]) -> str:
    shown = lines[:SHOW_LINES]
    more = len(lines) - len(shown)
    text = "\n".join(esc(line) for line in shown)
    if more > 0:
        text += f"\n… {more} more lines in the raw output"
    return f"<pre>{text}</pre>"


def render_section(section: Section) -> str:
    css, status = status_of(section)
    parts = [
        f'<section id="{esc(section.key)}">',
        f"<h2>{esc(section.title)}</h2>",
        f'<p><span class="status {css}">{esc(status)}</span> · '
        f'<span class="meta">last run {esc(when(section.ran))}</span></p>',
    ]
    if section.ran is not None:
        if not section.has_previous:
            parts.append('<p class="meta">No earlier run to compare with.</p>')
        elif section.added or section.removed:
            diff = [f"+ {line}" for line in section.added] + [f"- {line}" for line in section.removed]
            parts += ["<h3>Changed since the previous run</h3>", pre(diff)]
        else:
            parts.append('<p class="meta">No change since the previous run.</p>')
        parts += ["<h3>Latest result</h3>", pre(section.lines) if section.lines else '<p class="meta">(empty)</p>']
    elif section.lines:
        parts.append(pre(section.lines))
    if section.raw:
        links = "".join(f'<li><a href="{esc(path.as_uri())}">{esc(path.name)}</a></li>' for path in section.raw)
        parts += ["<h3>Raw output</h3>", f"<ul>{links}</ul>"]
    parts.append("</section>")
    return "\n".join(parts)


def render(sections: list[Section], host: str, generated: float) -> str:
    rows = []
    for section in sections:
        css, status = status_of(section)
        rows.append(f'<li><a href="#{esc(section.key)}">{esc(section.title)}</a>: '
                    f'<span class="status {css}">{esc(status)}</span></li>')
    return "\n".join([
        "<!DOCTYPE html>",
        '<html lang="en">',
        "<head>",
        '<meta charset="utf-8">',
        f'<meta http-equiv="Content-Security-Policy" content="{CONTENT_POLICY}">',
        '<meta name="referrer" content="no-referrer">',
        f"<title>Security checks: {esc(host)}</title>",
        f"<style>{STYLE}</style>",
        "</head>",
        "<body>",
        f"<h1>Security checks: {esc(host)}</h1>",
        f'<p class="meta">Generated {esc(when(generated))} from the latest run of each check. '
        "Local file; nothing here is fetched or sent anywhere.</p>",
        f'<ul class="summary">{"".join(rows)}</ul>',
        *(render_section(section) for section in sections),
        "</body>",
        "</html>",
        "",
    ])


# --- writing and opening ----------------------------------------------------------


def report_path(env) -> Path:
    return common.state_dir(env) / "report" / "index.html"


def write_report(env) -> Path:
    path = report_path(env)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.parent.chmod(0o700)
    common.write_file(path, render(collect(env), common.short_hostname(), time.time()), 0o600)
    return path


def regenerate(env) -> Path | None:
    """Called by each job when it finishes. A failure here never fails the check."""
    try:
        return write_report(env)
    except OSError as err:
        print(f"secreport: could not write the report: {err}", file=sys.stderr)
        return None


USAGE = "usage: secreport [--no-open]\nRegenerate the local security report and open it in the browser."


def main(argv: list[str], env) -> int:
    if argv and argv[0] in ("-h", "--help"):
        print(USAGE)
        return 0
    if argv not in ([], ["--no-open"]):
        print(USAGE, file=sys.stderr)
        return 2
    path = regenerate(env)
    if path is None:
        return 1
    print(path)
    if not argv:
        opener = env.get("OPEN", "/usr/bin/open")
        if common.run([opener, str(path)]).returncode != 0:
            print(f"secreport: could not open it; open {path.as_uri()} in a browser", file=sys.stderr)
            return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ))
