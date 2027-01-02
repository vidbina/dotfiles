#!/usr/bin/env python3
"""The unlock path, compared with a baseline only the owner accepts (VID-887).

The owner has accepted that Codex Computer Use (SkyComputerUseService, with
its LockScreenLoginAuthorization socket) may run on this Mac. What must not
change unnoticed is the path that unlocks the screen:

  1. the authorization rights the lock screen uses (system.login.screensaver
     and the rules and rights it leads to), read with
     `security authorizationdb read`;
  2. what is in /Library/Security/SecurityAgentPlugins, file by file;
  3. the mode and owner of the socket folder
     /private/tmp/com.openai.sky.CUAService.

The daily check (daily.py) calls check(): it observes those three and
compares them with <state>/unlock-baseline.json. It fails when they differ,
and it never writes the baseline, so it can't accept a change by itself.
Whether the service or Skydive is running plays no part.

Only the owner writes the baseline, at a terminal, with the command that
unlock-path.nix puts on PATH (it runs this file from the switched system):

    security-unlock-path show     # read-only
    security-unlock-path accept   # asks to type "accept"

`accept` refuses unless stdin and stdout are a terminal, so a scheduled job
or an agent's shell can't run it.

Everything here reads: no sudo, no prompt, no connection to the socket, and
nothing that needs a privacy (TCC) grant. A socket folder that isn't there
(the service hasn't run since the last restart) is not a change.
"""

import hashlib
import json
import os
import plistlib
import stat
import sys
from pathlib import Path

import common

SECURITY = "/usr/bin/security"
DEFAULT_RIGHTS = (
    "system.login.screensaver",
    "use-login-window-ui",
    "system.login.console",
    "authenticate-session-owner-or-admin",
    "authenticate-session-owner",
)
PLUGINS_DIR = "/Library/Security/SecurityAgentPlugins"
SOCKET_DIR = "/private/tmp/com.openai.sky.CUAService"
BASELINE_NAME = "unlock-baseline.json"

# Timestamps macOS rewrites without changing what the right does.
VOLATILE_RIGHT_KEYS = ("created", "modified")


# --- fingerprints, each a pure function of what was read ----------------------


def digest(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()[:16]


def right_fingerprint(returncode: int, stdout: bytes) -> str:
    """One right's definition as a short hash; 'absent' if the database has none."""
    if returncode != 0:
        return "absent"
    try:
        definition = plistlib.loads(stdout)
    except (plistlib.InvalidFileException, ValueError):
        return "unreadable"
    if not isinstance(definition, dict):
        return "unreadable"
    kept = {k: v for k, v in definition.items() if k not in VOLATILE_RIGHT_KEYS}
    return digest(plistlib.dumps(kept, sort_keys=True))


def file_fingerprint(path: Path) -> str:
    try:
        mode = os.lstat(path).st_mode
    except OSError:
        return "unreadable"
    if stat.S_ISLNK(mode):
        return "link " + os.readlink(path)
    try:
        return digest(path.read_bytes())
    except OSError:
        return "unreadable"


def plugin_fingerprint(entry: Path) -> str:
    """A plugin (usually a bundle folder) as one hash over its files."""
    if entry.is_symlink() or not entry.is_dir():
        return file_fingerprint(entry)
    files = []
    for folder, dirs, names in os.walk(entry):
        dirs.sort()
        for name in sorted(names):
            path = Path(folder) / name
            files.append([str(path.relative_to(entry)), file_fingerprint(path)])
    return digest(json.dumps(files).encode())


def socket_folder_state(path: str) -> str:
    """'absent', or the folder's type, mode and numeric owner."""
    try:
        info = os.lstat(path)
    except FileNotFoundError:
        return "absent"
    kind = "dir" if stat.S_ISDIR(info.st_mode) else "link" if stat.S_ISLNK(info.st_mode) else "other"
    return f"{kind} {stat.S_IMODE(info.st_mode):04o} uid={info.st_uid} gid={info.st_gid}"


# --- comparing with the baseline ----------------------------------------------


def changes(baseline: dict, observed: dict) -> list[str]:
    """What differs from the baseline, one short phrase each; [] when nothing."""
    found = []
    old_rights, new_rights = baseline.get("rights", {}), observed.get("rights", {})
    for name in sorted(set(old_rights) | set(new_rights)):
        old, new = old_rights.get(name, "absent"), new_rights.get(name, "absent")
        if old != new:
            found.append(f"right {name} {'is now absent' if new == 'absent' else 'changed'}")
    old_plugins, new_plugins = baseline.get("plugins", {}), observed.get("plugins", {})
    for name in sorted(set(old_plugins) | set(new_plugins)):
        if name not in new_plugins:
            found.append(f"plugin {name} removed")
        elif name not in old_plugins:
            found.append(f"plugin {name} added")
        elif old_plugins[name] != new_plugins[name]:
            found.append(f"plugin {name} changed")
    old_dir, new_dir = baseline.get("socket_folder", "absent"), observed.get("socket_folder", "absent")
    # The folder comes and goes with the service; only its mode and owner count.
    if new_dir != "absent" and new_dir != old_dir:
        if old_dir == "absent":
            found.append(f"socket folder is {new_dir}, which the baseline doesn't have")
        else:
            found.append(f"socket folder was {old_dir}, is {new_dir}")
    return found


def check_line(baseline_status: str, baseline: dict | None, observed: dict) -> str:
    if baseline_status == "missing":
        return "check unlock-path: FAIL (no baseline yet; the owner runs security-unlock-path accept)"
    if baseline_status != "ok" or baseline is None:
        return "check unlock-path: FAIL (baseline unreadable; the owner runs security-unlock-path accept)"
    found = changes(baseline, observed)
    if found:
        return f"check unlock-path: FAIL ({'; '.join(found)})"
    return "check unlock-path: ok"


# --- reading the system and the baseline --------------------------------------


def observe(env) -> dict:
    security = env.get("SECURITY", SECURITY)
    rights = common.split_paths(env.get("UNLOCK_RIGHTS") or ":".join(DEFAULT_RIGHTS))
    plugins_dir = Path(env.get("PLUGINS_DIR") or PLUGINS_DIR)
    socket_dir = env.get("CUA_SOCK_DIR") or SOCKET_DIR

    found_rights = {}
    for right in rights:
        # The definition is a plist on stdout; "YES (0)" goes to stderr.
        result = common.run([security, "authorizationdb", "read", right])
        found_rights[right] = right_fingerprint(result.returncode, result.stdout.encode())
    try:
        entries = sorted(os.listdir(plugins_dir))
    except FileNotFoundError:
        entries = []
    plugins = {name: plugin_fingerprint(plugins_dir / name) for name in entries}
    return {"rights": found_rights, "plugins": plugins, "socket_folder": socket_folder_state(socket_dir)}


def baseline_path(state: Path) -> Path:
    return state / BASELINE_NAME


def load_baseline(path: Path) -> tuple[str, dict | None]:
    """('ok', observed), ('missing', None) or ('unreadable', None)."""
    try:
        data = json.loads(path.read_text())
    except FileNotFoundError:
        return "missing", None
    except (OSError, ValueError):
        return "unreadable", None
    observed = data.get("observed") if isinstance(data, dict) else None
    if not isinstance(observed, dict):
        return "unreadable", None
    return "ok", observed


def check(env, state: Path) -> str:
    """The daily check's line. Reads only; never writes the baseline."""
    status, baseline = load_baseline(baseline_path(state))
    return check_line(status, baseline, observe(env))


# --- the owner's command --------------------------------------------------------


def describe(status: str, baseline: dict | None, observed: dict) -> list[str]:
    lines = [f"baseline: {status}", "", "now:", json.dumps(observed, indent=2, sort_keys=True), ""]
    if status == "ok":
        lines += ["changes since the baseline:", *(changes(baseline, observed) or ["(none)"])]
    return lines


def main(argv: list[str], env, stdin=sys.stdin, out=sys.stdout) -> int:
    if argv not in (["show"], ["accept"]):
        print("usage: security-unlock-path show | accept", file=out)
        return 2
    state = common.state_dir(env)
    path = baseline_path(state)
    status, baseline = load_baseline(path)
    observed = observe(env)
    print("\n".join(describe(status, baseline, observed)), file=out)
    if argv == ["show"]:
        return 0
    if not (stdin.isatty() and out.isatty()):
        print("refused: accept records a new baseline and is the owner's, at a terminal", file=out)
        return 2
    print(f"\nType accept to record this as the baseline in {path}: ", end="", file=out, flush=True)
    if stdin.readline().strip() != "accept":
        print("not recorded", file=out)
        return 1
    record = {"accepted_at": common.utc_now(), "observed": observed}
    common.write_file(path, json.dumps(record, indent=2, sort_keys=True) + "\n", 0o600)
    print(f"recorded {path}", file=out)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ))
