#!/usr/bin/env python3
"""Weekly vulnerability scan (VID-859), run by a launchd user agent as the owner.

Read-only. Three scanners:
  - brew vulns: Homebrew formulae (casks aren't covered)
  - vulnxscan (sbomnix): the nix system closure, via vulnix, grype and OSV
  - osv-scanner: npm globals and pip globals

Every high or critical finding goes into a report file. A queue row goes out
only when a high or critical finding is new since the last scan (or on the
first run), or when a scanner failed. Findings in packages that also listen
are listed first.
"""

import csv
import io
import json
import os
import sys
import tempfile
from pathlib import Path
from typing import NamedTuple

import common
import secreport

HIGH_CVSS = 7.0
CRITICAL_CVSS = 9.0
ROW_FINDING_LIMIT = 50


class Finding(NamedTuple):
    source: str
    package: str
    id: str
    severity: str
    detail: str = ""

    @property
    def key(self) -> str:
        """What makes a finding "the same": the CVSS detail is left out, so a
        rescored finding isn't new."""
        return f"{self.source} {self.package} {self.id}"

    def line(self) -> str:
        text = f"{self.source} {self.package} {self.id} {self.severity}"
        return f"{text} {self.detail}" if self.detail else text


def severity_from_cvss(score: float) -> str | None:
    if score >= CRITICAL_CVSS:
        return "critical"
    if score >= HIGH_CVSS:
        return "high"
    return None


def parse_float(value) -> float | None:
    try:
        return float(value)
    except (TypeError, ValueError):
        return None


# --- one parser per scanner; None means "no usable result" ---------------------


def parse_brew(text: str) -> list[Finding] | None:
    """`brew vulns --json`. It exits 1 when it finds something, so the JSON
    decides whether it ran."""
    try:
        data = json.loads(text)
        findings = data["findings"]
    except (ValueError, KeyError, TypeError):
        return None
    out = []
    for item in findings:
        for vuln in item.get("vulnerabilities", []):
            severity = str(vuln.get("severity", "")).lower()
            if severity in ("high", "critical"):
                out.append(Finding("brew", item.get("formula", "?"), vuln.get("id", "?"), severity))
    return out


def parse_vulnxscan(text: str) -> list[Finding] | None:
    """vulnxscan's CSV. The severity column is a CVSS score; `sum` counts the
    scanners that agree."""
    if not text.strip():
        return None
    out = []
    for row in csv.DictReader(io.StringIO(text)):
        score = parse_float(row.get("severity"))
        severity = severity_from_cvss(score) if score is not None else None
        if severity:
            detail = f"(cvss {row['severity']}, {row.get('sum', '?')} scanners)"
            out.append(Finding("nix", row.get("package", "?"), row.get("vuln_id", "?"), severity, detail))
    return out


def parse_osv(text: str) -> list[Finding] | None:
    try:
        data = json.loads(text)
    except ValueError:
        return None
    out = []
    for result in data.get("results") or []:
        for pkg in result.get("packages") or []:
            name = (pkg.get("package") or {}).get("name", "?")
            for group in pkg.get("groups") or []:
                score = parse_float(group.get("max_severity"))
                severity = severity_from_cvss(score) if score is not None else None
                ids = group.get("ids") or ["?"]
                if severity:
                    out.append(Finding("osv", name, ids[0], severity))
    return out


# --- ranking, report and row ------------------------------------------------------


def listening_commands(listener_lines: list[str]) -> set[str]:
    return {line.split()[1].lower() for line in listener_lines if len(line.split()) >= 2}


def is_listening(package: str, commands: set[str]) -> bool:
    """A name match, so a hint, not proof: the same name, or a command that
    starts with the package name (three letters or more)."""
    name = package.lower()
    return any(c == name or (len(name) >= 3 and c.startswith(name)) for c in commands)


def rank(findings: list[Finding], commands: set[str]) -> list[tuple[Finding, bool]]:
    """Unique findings, listening packages first, then alphabetical."""
    unique = {f.line(): f for f in findings}.values()
    marked = [(f, is_listening(f.package, commands)) for f in unique]
    return sorted(marked, key=lambda pair: (not pair[1], pair[0].line()))


def ranked_line(finding: Finding, listening: bool) -> str:
    return f"LISTENING {finding.line()}" if listening else finding.line()


def render_report(date: str, ranked: list[tuple[Finding, bool]], errors: list[str]) -> str:
    keys = {f.key for f, _ in ranked}
    lines = [f"# Weekly vulnerability scan, {date}", "", f"High or critical findings: {len(keys)}", ""]
    if errors:
        lines += ["## Scanner errors", "", *(f"- {e}" for e in errors), ""]
    lines += ["## Findings (listening packages first)", ""]
    lines += [f"- {ranked_line(f, hit)}" for f, hit in ranked]
    return common.lines_text(lines)


def compose_row(old_keys, ranked, errors, report_path, host):
    """(title, body) for the row to send, or None when there's nothing new."""
    keys = {f.key for f, _ in ranked}
    new = keys if old_keys is None else keys - set(old_keys)
    if not new and not errors:
        return None
    if not new:
        title = f"Security scan: a scanner failed on {host}"
    elif old_keys is None:
        title = f"Security scan baseline on {host}"
    else:
        title = f"Security scan: new high/critical findings on {host}"
    body = [f"Weekly vulnerability scan (VID-859). Full report: {report_path}", ""]
    if errors:
        body += ["Scanner errors:", *errors, ""]
    if new:
        body.append("New high or critical findings (listening packages first):")
        new_lines = [ranked_line(f, hit) for f, hit in ranked if f.key in new]
        body += new_lines[:ROW_FINDING_LIMIT]
    return title, common.lines_text(body)


# --- running the scanners ---------------------------------------------------------


def scan_brew(env, errors: list[str]) -> list[Finding]:
    brew = env.get("BREW", "/opt/homebrew/bin/brew")
    result = common.run([brew, "vulns", "--json", "--severity", "high"])
    findings = parse_brew(result.stdout)
    if findings is None:
        errors.append(f"brew vulns: no result ({common.last_line(result.stderr)})")
        return []
    return findings


def scan_nix(env, errors: list[str], tmp: Path) -> list[Finding]:
    vulnxscan = env.get("VULNXSCAN", "vulnxscan")
    system_path = env.get("SYSTEM_PATH", "/run/current-system")
    out = tmp / "vulns.csv"
    result = common.run([vulnxscan, system_path, "--out", str(out)])
    text = out.read_text() if out.is_file() else ""
    findings = parse_vulnxscan(text)
    if findings is None:
        errors.append(f"vulnxscan: no result ({common.last_line(result.stdout + result.stderr)})")
        return []
    return findings


def scan_globals(env, errors: list[str], tmp: Path) -> list[Finding]:
    """npm and pip globals. pip has no lockfile, so freeze each pip's packages
    into a requirements.txt and scan that."""
    home = env.get("HOME", str(Path.home()))
    npm_dirs = env.get("NPM_GLOBAL_DIRS") or (
        f"/opt/homebrew/lib/node_modules:{home}/.local/share/mise/installs/node/latest/lib/node_modules"
    )
    pip_bins = env.get("PIP_BINS") or f"/opt/homebrew/bin/pip3:{home}/.local/share/mise/shims/pip3"
    args = [d for d in common.split_paths(npm_dirs) if os.path.isdir(d)]
    for i, pip in enumerate(p for p in common.split_paths(pip_bins) if os.access(p, os.X_OK)):
        frozen = common.run([pip, "freeze", "--all"])
        if frozen.returncode == 0:
            requirements = tmp / f"pip{i}" / "requirements.txt"
            requirements.parent.mkdir()
            requirements.write_text(frozen.stdout)
            args += ["-L", str(requirements)]
    if not args:
        return []
    osv = env.get("OSV_SCANNER", "osv-scanner")
    result = common.run([osv, "scan", "source", "-r", "--allow-no-lockfiles", "--format", "json", *args])
    findings = parse_osv(result.stdout)
    if findings is None:
        errors.append(f"osv-scanner: no result ({common.last_line(result.stderr)})")
        return []
    return findings


def main(env) -> int:
    state = common.state_dir(env)
    errors: list[str] = []
    with tempfile.TemporaryDirectory(prefix="security-scan-") as tmp:
        findings = scan_brew(env, errors) + scan_nix(env, errors, Path(tmp)) + scan_globals(env, errors, Path(tmp))

    commands = listening_commands(common.read_lines(state / "listeners.txt") or [])
    ranked = rank(findings, commands)
    date = common.today()
    report = state / "reports" / f"weekly-{date}.md"
    common.write_file(report, render_report(date, ranked, errors), 0o600)

    common.record_run(state, "weekly", run_lines(ranked, errors))
    status = deliver(env, state, ranked, errors, report)
    secreport.regenerate(env)
    return status


def run_lines(ranked: list[tuple[Finding, bool]], errors: list[str]) -> list[str]:
    """This scan's result for the report: scanner errors, then findings."""
    return [f"error {e}" for e in errors] + [ranked_line(f, hit) for f, hit in ranked]


def deliver(env, state: Path, ranked, errors, report: Path) -> int:
    keys = sorted({f.key for f, _ in ranked})
    row = compose_row(common.read_lines(state / "weekly-keys.txt"), ranked, errors, report, common.short_hostname())
    if row is None:
        common.write_file(state / "weekly-keys.txt", common.lines_text(keys), 0o600)
        return 0
    if not common.notify(*row, env):
        print("security-scan: notify failed; keys not saved, will retry next run", file=sys.stderr)
        return 1
    common.write_file(state / "weekly-keys.txt", common.lines_text(keys), 0o600)
    return 0


if __name__ == "__main__":
    sys.exit(main(os.environ))
