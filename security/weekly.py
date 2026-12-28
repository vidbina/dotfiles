#!/usr/bin/env python3
"""Weekly vulnerability scan (VID-859), run by a launchd user agent as the owner.

Read-only. Three scanners:
  - brew vulns: Homebrew formulae (casks aren't covered)
  - vulnxscan (sbomnix): the nix system closure, via vulnix, grype and OSV
  - osv-scanner: npm globals and pip globals

Every high or critical finding goes into a report file. Findings listed in
cve-ignore.toml are hidden and counted. A nix finding that only vulnix
matched goes into an Unconfirmed section, not the findings or the row. The
Homebrew and nix copies of one advisory show as one finding.

A queue row goes out only when a high or critical finding is new since the
last scan (or on the first run), or when a scanner failed. Findings in
packages that also listen are listed first.
"""

import csv
import io
import json
import os
import re
import sys
import tempfile
import time
import tomllib
from datetime import date
from pathlib import Path
from typing import NamedTuple

import common
import secreport

HIGH_CVSS = 7.0
CRITICAL_CVSS = 9.0
ROW_FINDING_LIMIT = 50
IGNORE_FILE = Path(__file__).with_name("cve-ignore.toml")
NIX_SCANNERS = ("grype", "osv", "vulnix")
# Each finding source and the scanner behind it, in report order (VID-877).
SCANNER_NAMES = {"brew": "brew vulns", "nix": "vulnxscan", "osv": "osv-scanner"}
RETRY_SECONDS = 60


class Finding(NamedTuple):
    source: str
    package: str
    id: str
    severity: str
    detail: str = ""
    version: str = ""
    scanners: tuple[str, ...] = ()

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


def normalize(package: str) -> str:
    """The name two copies of a package share: case and a Homebrew @version
    suffix left out, so openssl@3 and openssl match."""
    return package.lower().split("@", 1)[0]


def version_key(version: str) -> tuple[int, ...]:
    return tuple(int(n) for n in re.findall(r"\d+", version))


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
        version = str(item.get("version") or "")
        for vuln in item.get("vulnerabilities", []):
            severity = str(vuln.get("severity", "")).lower()
            if severity in ("high", "critical"):
                detail = f"(version {version})" if version else ""
                out.append(Finding("brew", item.get("formula", "?"), vuln.get("id", "?"), severity, detail, version))
    return out


def parse_vulnxscan(text: str) -> list[Finding] | None:
    """vulnxscan's CSV. The severity column is a CVSS score; the grype, osv and
    vulnix columns say which scanners matched."""
    if not text.strip():
        return None
    out = []
    for row in csv.DictReader(io.StringIO(text)):
        score = parse_float(row.get("severity"))
        severity = severity_from_cvss(score) if score is not None else None
        if not severity:
            continue
        version = (row.get("version_local") or "").strip()
        scanners = tuple(s for s in NIX_SCANNERS if (row.get(s) or "").strip() not in ("", "0"))
        parts = [f"cvss {row['severity']}"]
        if version:
            parts.append(f"version {version}")
        parts.append("+".join(scanners) or "no scanner named")
        out.append(Finding("nix", row.get("package", "?"), row.get("vuln_id", "?"), severity,
                           f"({', '.join(parts)})", version, scanners))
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


# --- the ignore file ----------------------------------------------------------------


class Ignore(NamedTuple):
    id: str
    package: str
    reason: str
    evidence_url: str
    added: date
    expires: date
    until_version: str = ""

    def matches(self, finding: Finding) -> bool:
        return self.id == finding.id and normalize(self.package) == normalize(finding.package)

    def label(self) -> str:
        return f"{self.package} {self.id}"


def as_date(value) -> date:
    return value if isinstance(value, date) else date.fromisoformat(str(value))


def load_ignores(path: Path, errors: list[str]) -> list[Ignore]:
    """The entries of cve-ignore.toml. A missing file means none; a broken one
    is reported like a scanner error, so the row says so."""
    try:
        data = tomllib.loads(path.read_text())
    except FileNotFoundError:
        return []
    except (OSError, tomllib.TOMLDecodeError) as e:
        errors.append(f"cve-ignore.toml: unreadable ({e})")
        return []
    out = []
    for i, entry in enumerate(data.get("ignore", []), 1):
        try:
            out.append(Ignore(
                str(entry["id"]), str(entry["package"]), str(entry["reason"]), str(entry["evidence_url"]),
                as_date(entry["added"]), as_date(entry["expires"]), str(entry.get("until_version", "")),
            ))
        except (KeyError, TypeError, ValueError) as e:
            errors.append(f"cve-ignore.toml: entry {i} skipped ({type(e).__name__}: {e})")
    return out


def apply_ignores(findings: list[Finding], ignores: list[Ignore], today: date) -> tuple[list[Finding], int, list[str]]:
    """(findings kept, how many were hidden, entries to review). An entry
    stops hiding once it has expired, or once the installed version reaches
    its until_version."""
    review = [f"{e.label()}: expired {e.expires}" for e in ignores if today > e.expires]
    active = [e for e in ignores if today <= e.expires]
    kept, hidden = [], 0
    for finding in findings:
        entry = next((e for e in active if e.matches(finding)), None)
        if entry is None:
            kept.append(finding)
        elif entry.until_version and finding.version and version_key(finding.version) >= version_key(entry.until_version):
            kept.append(finding)
            note = f"{entry.label()}: installed {finding.version} reached until_version {entry.until_version}"
            if note not in review:
                review.append(note)
        else:
            hidden += 1
    return kept, hidden, review


def is_unconfirmed(finding: Finding) -> bool:
    """A nix finding only vulnix matched: vulnix matches NVD product names,
    which is where the wrong-product hits come from."""
    return finding.source == "nix" and finding.scanners == ("vulnix",)


# --- grouping, ranking, report and row --------------------------------------------


class Advisory(NamedTuple):
    """One advisory and every installed copy it was found in."""

    findings: tuple[Finding, ...]

    @property
    def id(self) -> str:
        return self.findings[0].id

    @property
    def package(self) -> str:
        return self.findings[0].package

    @property
    def keys(self) -> set[str]:
        return {f.key for f in self.findings}

    def line(self) -> str:
        if len(self.findings) == 1:
            return self.findings[0].line()
        sources = "+".join(dict.fromkeys(f.source for f in self.findings))
        packages = "/".join(dict.fromkeys(f.package for f in self.findings))
        severity = "critical" if any(f.severity == "critical" for f in self.findings) else "high"
        details = "; ".join(f"{f.source}: {f.detail}" for f in self.findings if f.detail)
        text = f"{sources} {packages} {self.id} {severity}"
        return f"{text} {details}" if details else text


def group(findings: list[Finding]) -> list[Advisory]:
    """One Advisory per (package name, id), so a brew and a nix copy of the
    same advisory count once. Exact repeats are dropped."""
    groups: dict[tuple[str, str], dict[str, Finding]] = {}
    for f in findings:
        groups.setdefault((normalize(f.package), f.id), {}).setdefault(f.key, f)
    return [Advisory(tuple(sorted(g.values()))) for g in groups.values()]


def listening_commands(listener_lines: list[str]) -> set[str]:
    return {line.split()[1].lower() for line in listener_lines if len(line.split()) >= 2}


def is_listening(package: str, commands: set[str]) -> bool:
    """A name match, so a hint, not proof: the same name, or a command that
    starts with the package name (three letters or more)."""
    name = package.lower()
    return any(c == name or (len(name) >= 3 and c.startswith(name)) for c in commands)


def rank(advisories: list[Advisory], commands: set[str]) -> list[tuple[Advisory, bool]]:
    """Listening packages first, then alphabetical."""
    marked = [(a, any(is_listening(f.package, commands) for f in a.findings)) for a in advisories]
    return sorted(marked, key=lambda pair: (not pair[1], pair[0].line()))


def ranked_line(advisory: Advisory, listening: bool) -> str:
    return f"LISTENING {advisory.line()}" if listening else advisory.line()


class Scan(NamedTuple):
    ranked: list[tuple[Advisory, bool]]
    unconfirmed: list[tuple[Advisory, bool]]
    suppressed: int
    review: list[str]
    errors: list[str]
    # Sources ("brew", "nix", "osv") whose scanner gave no result even after a
    # retry. Their findings are unknown for this run, not absent (VID-877).
    failed: tuple[str, ...] = ()


def evaluate(findings: list[Finding], ignores: list[Ignore], today: date, commands: set[str], errors: list[str],
             failed: tuple[str, ...] = ()) -> Scan:
    kept, suppressed, review = apply_ignores(findings, ignores, today)
    confirmed = [f for f in kept if not is_unconfirmed(f)]
    unconfirmed = [f for f in kept if is_unconfirmed(f)]
    return Scan(rank(group(confirmed), commands), rank(group(unconfirmed), commands), suppressed, review, errors,
                tuple(failed))


def failed_scanners(scan: Scan) -> str:
    """'vulnxscan failed', or 'brew vulns and vulnxscan failed'; empty when
    every scanner gave a result."""
    names = [name for source, name in SCANNER_NAMES.items() if source in scan.failed]
    if not names:
        return ""
    joined = names[0] if len(names) == 1 else ", ".join(names[:-1]) + " and " + names[-1]
    return f"{joined} failed"


def headline(scan: Scan) -> str:
    """The count, and what it can't include: a failed scanner's findings are
    unknown, so the count is a floor, not a total."""
    text = f"High or critical findings: {len(scan.ranked)}"
    return f"{text} + unknown: {failed_scanners(scan)}" if scan.failed else text


def render_report(date_text: str, scan: Scan) -> str:
    lines = [
        f"# Weekly vulnerability scan, {date_text}", "",
        headline(scan),
        f"Hidden by cve-ignore.toml: {scan.suppressed}",
        f"Unconfirmed (vulnix only): {len(scan.unconfirmed)}", "",
    ]
    if scan.errors:
        lines += ["## Scanner errors", "", *(f"- {e}" for e in scan.errors), ""]
    if scan.review:
        lines += ["## cve-ignore.toml entries to review", "", *(f"- {r}" for r in scan.review), ""]
    lines += ["## Findings (listening packages first)", ""]
    lines += [f"- {ranked_line(a, hit)}" for a, hit in scan.ranked]
    if scan.unconfirmed:
        lines += ["", "## Unconfirmed: only vulnix matched, no grype or OSV match", ""]
        lines += [f"- {ranked_line(a, hit)}" for a, hit in scan.unconfirmed]
    return common.lines_text(lines)


def compose_row(old_keys, scan: Scan, report_path, host):
    """(title, body) for the row to send, or None when there's nothing new.
    An advisory is new when none of its copies was in the last scan."""
    old = None if old_keys is None else set(old_keys)
    new = [(a, hit) for a, hit in scan.ranked if old is None or not (a.keys & old)]
    if not new and not scan.errors:
        return None
    if not new:
        title = f"Security scan on {host}" if scan.failed else f"Security scan: a scanner failed on {host}"
    elif old is None:
        title = f"Security scan baseline on {host}"
    else:
        title = f"Security scan: new high/critical findings on {host}"
    if scan.failed:
        title += f" ({failed_scanners(scan)})"
    body = [f"Weekly vulnerability scan (VID-859). Full report: {report_path}", "", headline(scan), ""]
    if scan.errors:
        body += ["Scanner errors:", *scan.errors, ""]
    if new:
        shown = f", first {ROW_FINDING_LIMIT} shown" if len(new) > ROW_FINDING_LIMIT else ""
        body.append(f"New high or critical findings ({len(new)} findings{shown}), listening packages first:")
        body += [ranked_line(a, hit) for a, hit in new[:ROW_FINDING_LIMIT]]
        body.append("")
    body.append(f"Not in this row: {scan.suppressed} hidden by cve-ignore.toml, "
                f"{len(scan.unconfirmed)} unconfirmed (vulnix only). Both are in the report.")
    if scan.review:
        body += ["", "cve-ignore.toml entries to review:", *scan.review]
    return title, common.lines_text(body)


# --- running the scanners ---------------------------------------------------------


def with_retry(env, source: str, attempt, errors: list[str], failed: list[str]) -> list[Finding]:
    """Run one scanner; if it gives no result, wait and try once more (a
    network timeout is the usual cause). A second miss records the source as
    failed, so its findings count as unknown rather than gone (VID-877)."""
    findings, why = attempt()
    if findings is None:
        time.sleep(float(env.get("SCAN_RETRY_SECONDS", RETRY_SECONDS)))
        findings, why = attempt()
    if findings is None:
        errors.append(f"{SCANNER_NAMES[source]}: no result after a retry ({why})")
        failed.append(source)
        return []
    return findings


def scan_brew(env, errors: list[str], failed: list[str]) -> list[Finding]:
    brew = env.get("BREW", "/opt/homebrew/bin/brew")

    def attempt():
        result = common.run([brew, "vulns", "--json", "--severity", "high"])
        return parse_brew(result.stdout), common.last_line(result.stderr)

    return with_retry(env, "brew", attempt, errors, failed)


def scan_nix(env, errors: list[str], failed: list[str], tmp: Path) -> list[Finding]:
    vulnxscan = env.get("VULNXSCAN", "vulnxscan")
    system_path = env.get("SYSTEM_PATH", "/run/current-system")
    out = tmp / "vulns.csv"

    def attempt():
        out.unlink(missing_ok=True)
        result = common.run([vulnxscan, system_path, "--out", str(out)])
        text = out.read_text() if out.is_file() else ""
        return parse_vulnxscan(text), common.last_line(result.stdout + result.stderr)

    return with_retry(env, "nix", attempt, errors, failed)


def scan_globals(env, errors: list[str], failed: list[str], tmp: Path) -> list[Finding]:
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

    def attempt():
        result = common.run([osv, "scan", "source", "-r", "--allow-no-lockfiles", "--format", "json", *args])
        return parse_osv(result.stdout), common.last_line(result.stderr)

    return with_retry(env, "osv", attempt, errors, failed)


def main(env) -> int:
    state = common.state_dir(env)
    errors: list[str] = []
    failed: list[str] = []
    with tempfile.TemporaryDirectory(prefix="security-scan-") as tmp:
        findings = (scan_brew(env, errors, failed) + scan_nix(env, errors, failed, Path(tmp))
                    + scan_globals(env, errors, failed, Path(tmp)))

    ignores = load_ignores(Path(env.get("CVE_IGNORE", IGNORE_FILE)), errors)
    commands = listening_commands(common.read_lines(state / "listeners.txt") or [])
    date_text = common.today()
    scan = evaluate(findings, ignores, date.fromisoformat(date_text), commands, errors, tuple(failed))
    report = state / "reports" / f"weekly-{date_text}.md"
    common.write_file(report, render_report(date_text, scan), 0o600)

    common.record_run(state, "weekly", run_lines(scan))
    status = deliver(env, state, scan, report)
    secreport.regenerate(env)
    return status


def run_lines(scan: Scan) -> list[str]:
    """This scan's result for the report page: scanner errors, then the
    confirmed findings. Hidden and unconfirmed ones are only in the report file."""
    return [f"error {e}" for e in scan.errors] + [ranked_line(a, hit) for a, hit in scan.ranked]


def keys_to_save(old_keys, scan: Scan) -> list[str]:
    """This run's confirmed keys, plus the last run's keys for every source
    that failed: a failed scan must neither forget findings nor flag them as
    new next week (VID-877)."""
    keys = set().union(*(a.keys for a, _ in scan.ranked))
    keys |= {k for k in old_keys or [] if k.split(" ", 1)[0] in scan.failed}
    return sorted(keys)


def deliver(env, state: Path, scan: Scan, report: Path) -> int:
    """Only confirmed findings are remembered, so one that a lapsed ignore
    entry or a second scanner brings back counts as new."""
    old_keys = common.read_lines(state / "weekly-keys.txt")
    keys = keys_to_save(old_keys, scan)
    row = compose_row(old_keys, scan, report, common.short_hostname())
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
