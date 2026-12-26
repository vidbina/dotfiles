"""Helpers shared by the security watch scripts (VID-859).

Everything here is read-only towards the system. The one outward action is
notify(), which hands a report to the owner as a queue row.
"""

import os
import socket
import subprocess
import tempfile
from datetime import datetime, timezone
from pathlib import Path

ROW_SOURCE = "security-watch@dotfiles"
ROW_DESTINATION = "operator-agent@kernel"
ROW_TAGS = "security,vid-859"

DEFAULT_MONTHLY_DIR = "/Library/Logs/security-watch"


def short_hostname() -> str:
    return socket.gethostname().split(".")[0]


def today() -> str:
    return datetime.now().strftime("%Y-%m-%d")


def utc_now() -> str:
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def split_paths(value: str) -> list[str]:
    """Split a colon-separated list of paths, dropping empty entries."""
    return [p for p in value.split(":") if p]


def lines_text(lines: list[str]) -> str:
    """Lines as file text: one per line, a trailing newline, empty for none."""
    return "".join(f"{line}\n" for line in lines)


def read_lines(path: Path) -> list[str] | None:
    """A file's lines, or None if it doesn't exist."""
    try:
        return path.read_text().splitlines()
    except FileNotFoundError:
        return None


def state_dir(env) -> Path:
    """The owner's private state folder (mode 700), created if needed."""
    default = Path(env.get("HOME", str(Path.home()))) / ".local/state/security-watch"
    path = Path(env.get("SECURITY_WATCH_STATE") or default)
    path.mkdir(parents=True, exist_ok=True)
    path.chmod(0o700)
    return path


def monthly_dir(env) -> Path:
    """Where the root jobs write (listener list, mSCP results)."""
    return Path(env.get("SECURITY_WATCH_MONTHLY") or DEFAULT_MONTHLY_DIR)


def write_file(path: Path, text: str, mode: int) -> None:
    """Write through a temp file and rename, so a reader never sees half a file."""
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=path.parent, prefix=f".{path.name}.")
    try:
        with os.fdopen(fd, "w") as handle:
            handle.write(text)
        os.chmod(tmp, mode)
        os.replace(tmp, path)
    except BaseException:
        Path(tmp).unlink(missing_ok=True)
        raise


def runs_dir(state: Path) -> Path:
    """Where each job keeps its latest and previous result, for the report."""
    return state / "runs"


def record_run(state: Path, job: str, lines: list[str]) -> None:
    """Keep this run's result as <job>-latest.txt (mode 600).

    When the result differs from the last one, the last one becomes
    <job>-previous.txt first, so the report can show what changed. The latest
    file is rewritten on every run, so its modification time is the last run.
    """
    runs = runs_dir(state)
    runs.mkdir(parents=True, exist_ok=True)
    runs.chmod(0o700)
    latest = runs / f"{job}-latest.txt"
    old = read_lines(latest)
    if old is not None and old != lines:
        write_file(runs / f"{job}-previous.txt", lines_text(old), 0o600)
    write_file(latest, lines_text(lines), 0o600)


def is_blocked(firewall_output: str) -> bool:
    """socketfilterfw --getappblocked says the app's incoming connections are blocked."""
    return "is blocked" in firewall_output and "not blocked" not in firewall_output


def run(cmd: list[str], **kwargs) -> subprocess.CompletedProcess:
    """Run a command and capture its text output. A missing tool is exit 127."""
    try:
        return subprocess.run(cmd, capture_output=True, text=True, **kwargs)
    except OSError as err:
        return subprocess.CompletedProcess(cmd, 127, "", str(err))


def last_line(text: str) -> str:
    lines = [line for line in text.splitlines() if line.strip()]
    return lines[-1] if lines else ""


def notify_command(rig: str, summary: str, body_file: str) -> list[str]:
    return [
        rig, "queue", "create",
        "--source", ROW_SOURCE,
        "--destination", ROW_DESTINATION,
        "--summary", summary,
        "--body-file", body_file,
        "--tags", ROW_TAGS,
    ]


def notify(summary: str, body: str, env) -> bool:
    """Hand one report to the owner as a queue row to operator-agent@kernel.

    Returns True only if the row was created, so the caller keeps its old
    state on failure and tries again on the next run.
    """
    fd, body_file = tempfile.mkstemp(prefix="security-watch-", suffix=".md")
    try:
        with os.fdopen(fd, "w") as handle:
            handle.write(body)
        result = run(notify_command(env.get("RIG", "rig"), summary, body_file))
        return result.returncode == 0
    finally:
        os.unlink(body_file)
