#!/usr/bin/env python3
"""Daily security watch (VID-859), run by a launchd user agent as the owner.

Read-only. It takes the listener list from the root job, checks that the
owner's ChatGPT/Skydive choices still hold, and compares the result with the
last run. It sends a queue row only when something changed (or on the first
run, as a baseline). It never connects to a socket or changes a setting.
"""

import os
import plistlib
import re
import sys
import time
from pathlib import Path

import common
import listeners
import secreport

# The root job runs daily; a list older than this means it has stopped.
ROOT_LIST_MAX_AGE_SECONDS = 26 * 3600

PLUGIN_PATTERN = re.compile(r"openai|sky|cua", re.IGNORECASE)


# --- the checks, each a pure function of what was observed --------------------


def root_listeners_check(exists: bool, age_seconds: float) -> str:
    if not exists:
        return "FAIL (root listener file missing; only the owner's listeners seen)"
    if age_seconds > ROOT_LIST_MAX_AGE_SECONDS:
        return "FAIL (root listener file older than 26h)"
    return "ok"


def firewall_check(binary: str, exists: bool, blocked_by: str | None) -> str:
    """The app firewall still blocks incoming connections for one Skydive copy.

    blocked_by is the path of the firewall entry that blocks this copy (from
    common.blocking_entries): its own, or the entry of another copy with the
    same signature, which the firewall keeps as one entry (VID-859, 12-27).
    """
    if not exists:
        return f"check firewall-skydive {binary}: n/a (absent)"
    if blocked_by == binary:
        return f"check firewall-skydive {binary}: ok"
    if blocked_by:
        return f"check firewall-skydive {binary}: ok (shares the entry of {blocked_by})"
    return f"check firewall-skydive {binary}: FAIL (incoming not blocked)"


def computer_use_process_check(running: bool) -> str:
    if running:
        return "check computer-use-process: FAIL (SkyComputerUseService running)"
    return "check computer-use-process: ok"


def computer_use_socket_check(socket_path: str, present: bool) -> str:
    if present:
        return f"check computer-use-socket: FAIL ({socket_path} present)"
    return "check computer-use-socket: ok"


def plugins_check(names: list[str]) -> str:
    """No OpenAI or CUA authorization plugin in the login window."""
    found = sorted(n for n in names if PLUGIN_PATTERN.search(n))
    if found:
        return f"check security-agent-plugins: FAIL ({' '.join(found)})"
    return "check security-agent-plugins: ok"


def on_off(output: str) -> bool | None:
    """True for an 'enabled'/'on' answer, False for 'disabled'/'off', else None."""
    text = output.lower()
    if "disabled" in text or re.search(r"\boff\b", text) or "state = 0" in text:
        return False
    if "enabled" in text or re.search(r"\bon\b", text):
        return True
    return None


def firewall_global_check(output: str) -> str:
    state = on_off(output)
    if state is None:
        return f"check firewall: unknown ({output.strip() or 'no output'})"
    return "check firewall: ok" if state else "check firewall: FAIL (off)"


def stealth_check(output: str) -> str:
    state = on_off(output)
    if state is None:
        return f"check firewall-stealth: unknown ({output.strip() or 'no output'})"
    return "check firewall-stealth: ok" if state else "check firewall-stealth: FAIL (off)"


def screen_lock_check(output: str) -> str:
    """sysadminctl -screenLock status: the owner wants a password immediately."""
    text = output.strip()
    if "immediate" in text:
        return "check screen-lock: ok"
    if re.search(r"screenLock is off", text):
        return "check screen-lock: FAIL (off)"
    delay = re.search(r"screenLock delay is (.+)", text)
    if delay:
        return f"check screen-lock: FAIL (delay {delay.group(1).strip()})"
    return f"check screen-lock: unknown ({text or 'no output'})"


AUTO_UPDATE_KEYS = ("AutomaticCheckEnabled", "AutomaticDownload", "CriticalUpdateInstall", "ConfigDataInstall")


def is_on(key: str, value) -> bool:
    """softwareupdated's background scan rewrites the plist and can drop
    AutomaticCheckEnabled while checking stays on (`softwareupdate --schedule`
    says so), because on is the macOS default. So for that key only, absent
    counts as on; an explicit 0 or false is still off."""
    if key == "AutomaticCheckEnabled":
        return value is None or (type(value) in (bool, int) and value == 1)
    return value is True


def auto_update_check(prefs: dict | None) -> str:
    """The SoftwareUpdate keys nix-darwin sets (VID-859) are all still on."""
    if prefs is None:
        return "check auto-update: FAIL (SoftwareUpdate preferences unreadable)"
    off = [key for key in AUTO_UPDATE_KEYS if not is_on(key, prefs.get(key))]
    if off:
        return f"check auto-update: FAIL ({' '.join(off)} not on)"
    return "check auto-update: ok"


def read_plist(path: Path) -> dict | None:
    try:
        with path.open("rb") as handle:
            data = plistlib.load(handle)
    except (OSError, plistlib.InvalidFileException, ValueError):
        return None
    return data if isinstance(data, dict) else None


def chatgpt_version(info_plist: Path) -> str:
    try:
        with info_plist.open("rb") as handle:
            return str(plistlib.load(handle).get("CFBundleShortVersionString", "absent"))
    except (OSError, plistlib.InvalidFileException, ValueError):
        return "absent"


# --- comparing runs and writing the row -----------------------------------------


def new_listeners_beyond_loopback(old: list[str], new: list[str]) -> list[str]:
    before = set(old)
    added = []
    for line in new:
        fields = line.split()
        if line in before or len(fields) != 4 or fields[0] not in ("tcp", "udp"):
            continue
        if fields[2] != "loopback":
            added.append(line)
    return added


def diff_lines(old: list[str], new: list[str]) -> list[str]:
    before, after = set(old), set(new)
    return [f"< {line}" for line in old if line not in after] + [
        f"> {line}" for line in new if line not in before
    ]


def compose_report(old: list[str] | None, new: list[str], host: str):
    """(summary, body) for the row to send, or None when nothing changed."""
    fails = [line for line in new if ": FAIL" in line]
    if old is None:
        body = [
            "First run of the daily security watch (VID-859). From now on a row "
            "comes only when this changes.",
            "",
            *fails,
            "",
            *new,
        ]
        return f"Security watch baseline recorded on {host}", common.lines_text(body)
    if old == new:
        return None
    body = [
        "The daily security watch (VID-859) saw a change since the last run.",
        "",
        "Failing checks now:",
        *(fails or ["(none)"]),
        "",
        "Listeners beyond loopback that are new:",
        *(new_listeners_beyond_loopback(old, new) or ["(none)"]),
        "",
        "Full diff (< before, > now):",
        *diff_lines(old, new),
    ]
    return f"Security watch: change on {host}", common.lines_text(body)


# --- gathering, with the system tools taken from the environment -----------------


def gather_listeners(env, monthly: Path) -> tuple[list[str], str]:
    root_file = Path(env.get("ROOT_LISTENERS") or monthly / "listeners.txt")
    if root_file.is_file():
        age = time.time() - root_file.stat().st_mtime
        return root_file.read_text().splitlines(), root_listeners_check(True, age)
    lsof = env.get("LSOF", "/usr/sbin/lsof")
    return listeners.list_listeners(lsof), root_listeners_check(False, 0)


def gather_checks(env, state: Path, monthly: Path) -> list[str]:
    home = env.get("HOME", str(Path.home()))
    app = env.get("CHATGPT_APP") or "/Applications/ChatGPT.app"
    bins = env.get("SKYDIVE_BINS") or (
        f"{home}/.codex/skydive/Skydive.app/Contents/MacOS/Skydive:"
        f"{app}/Contents/Resources/Skydive.app/Contents/MacOS/Skydive"
    )
    firewall = env.get("SOCKETFILTERFW", "/usr/libexec/ApplicationFirewall/socketfilterfw")
    pgrep = env.get("PGREP", "/usr/bin/pgrep")
    cua_sock = env.get(
        "CUA_SOCK", "/private/tmp/com.openai.sky.CUAService/LockScreenLoginAuthorization.sock"
    )
    plugins_dir = Path(env.get("PLUGINS_DIR", "/Library/Security/SecurityAgentPlugins"))
    sysadminctl = env.get("SYSADMINCTL", "/usr/sbin/sysadminctl")
    update_prefs = Path(env.get("SOFTWAREUPDATE_PLIST", "/Library/Preferences/com.apple.SoftwareUpdate.plist"))

    def output_of(cmd):
        result = common.run(cmd)
        return result.stdout + result.stderr

    # 0. The host settings from VID-859 still hold: firewall on, stealth mode
    #    on, a password right after the screen locks, automatic security updates.
    checks = [
        firewall_global_check(output_of([firewall, "--getglobalstate"])),
        stealth_check(output_of([firewall, "--getstealthmode"])),
        screen_lock_check(output_of([sysadminctl, "-screenLock", "status"])),
        auto_update_check(read_plist(update_prefs)),
    ]
    # 1. The app firewall still blocks incoming connections for every Skydive
    #    copy. Read from --listapps, not --getappblocked: copies that share a
    #    signature share one entry, and --getappblocked answers "permitted"
    #    for every copy but the one that entry is keyed to (VID-859, 12-27).
    copies = common.split_paths(bins)
    present = [b for b in copies if os.path.exists(b)]
    entries = common.listapps_entries(output_of([firewall, "--listapps"])) if present else {}
    blocked_by = common.blocking_entries(present, entries)
    for binary in copies:
        checks.append(firewall_check(binary, binary in blocked_by, blocked_by.get(binary)))
    # 2. Codex Computer Use stays off: no process, and no socket (checked by
    #    name only; nothing connects to it).
    running = common.run([pgrep, "-x", "SkyComputerUseService"]).returncode == 0
    checks.append(computer_use_process_check(running))
    checks.append(computer_use_socket_check(cua_sock, os.path.lexists(cua_sock)))
    # 3. No OpenAI or CUA authorization plugin in the login window.
    try:
        names = os.listdir(plugins_dir)
    except OSError:
        names = []
    checks.append(plugins_check(names))
    # 4. The ChatGPT version, so a self-update explains a new finding.
    checks.append(f"info chatgpt-version: {chatgpt_version(Path(app) / 'Contents/Info.plist')}")
    # Monthly results, written by the mSCP daemon and the KnockKnock agent.
    for summary in (monthly / "mscp-latest.summary", state / "knockknock-latest.summary"):
        lines = common.read_lines(summary)
        if lines:
            checks.append(f"info {lines[0]}")
    return checks


def main(env) -> int:
    state = common.state_dir(env)
    monthly = common.monthly_dir(env)

    listener_lines, root_check = gather_listeners(env, monthly)
    # The weekly scan reads this to rank findings that also listen.
    common.write_file(state / "listeners.txt", common.lines_text(listener_lines), 0o600)

    new_state = [
        *listener_lines,
        f"check root-listeners: {root_check}",
        *gather_checks(env, state, monthly),
    ]
    common.record_run(state, "daily", new_state)
    old_state = common.read_lines(state / "state.txt")
    report = compose_report(old_state, new_state, common.short_hostname())

    if report is None:
        common.write_file(state / "last-run", common.utc_now() + "\n", 0o600)
        secreport.regenerate(env)
        return 0
    # Save the new state only once the row went out, so a failed delivery is
    # retried on the next run.
    if not common.notify(*report, env):
        print("security-watch: notify failed; state not saved, will retry next run", file=sys.stderr)
        secreport.regenerate(env)
        return 1
    common.write_file(state / "state.txt", common.lines_text(new_state), 0o600)
    common.write_file(state / "last-run", common.utc_now() + "\n", 0o600)
    secreport.regenerate(env)
    return 0


if __name__ == "__main__":
    sys.exit(main(os.environ))
