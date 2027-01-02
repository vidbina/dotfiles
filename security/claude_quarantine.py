#!/usr/bin/env python3
"""Release Claude Code's cask binary from quarantine, after checking it (VID-888).

Run as root by nix-darwin's activation on every switch, after the Homebrew
step, with the claude-code@latest Caskroom folder and the owner's user name
as its arguments.

Homebrew quarantines every cask download and no longer has a way to skip that
(it removed --no-quarantine). For a cask that installs an app it carries the
owner's earlier approval over to the upgrade, but claude-code@latest installs
a bare binary, so every upgrade brings a new Gatekeeper first-launch dialog.
A seat that starts claude then waits on that dialog before running a single
instruction (VID-888, 01-01).

For each <version>/claude in the folder, and nothing else in it:
- not quarantined: left alone;
- quarantined, `codesign --verify` passes and the TeamIdentifier is
  Anthropic's: the quarantine attribute is removed;
- quarantined and the check fails: left quarantined, with a WARNING line.
Then `claude --version`, run as the owner with the owner's HOME (never as
root), must answer within a few seconds, or a WARNING says that seats will
hang. Any WARNING makes it exit 1. Activation runs it with
`|| true`, so the switch still succeeds and the line is in its output.
"""

import os
import re
import subprocess
import sys
from pathlib import Path

import common

TEAM = "Q6L2SF6YDW"  # Anthropic PBC, the signer of com.anthropic.claude-code
ATTRIBUTE = "com.apple.quarantine"
STARTUP_TIMEOUT = 10


def team_of(codesign: str, binary: Path) -> str | None:
    """The TeamIdentifier ("not set" when ad hoc), if the signature verifies; otherwise None."""
    if common.run([codesign, "--verify", "--strict", str(binary)]).returncode != 0:
        return None
    result = common.run([codesign, "-dv", str(binary)])
    found = re.search(r"^TeamIdentifier=(.+)$", result.stdout + result.stderr, re.M)
    return found.group(1).strip() if found else "not set"


def starts(binary: Path, owner: str, sudo: str) -> bool:
    # As the owner with the owner's HOME, never as root: a root claude could
    # leave root-owned files in ~/.claude or ~/.claude.json that every seat
    # then fails to write.
    try:
        result = common.run([sudo, "-u", owner, "-H", str(binary), "--version"], timeout=STARTUP_TIMEOUT)
    except subprocess.TimeoutExpired:
        return False
    return result.returncode == 0


def release(caskroom: Path, owner: str, xattr: str, codesign: str, sudo: str) -> tuple[list[str], bool]:
    """(one line per binary, whether every binary is released and starts)."""
    binaries = sorted(caskroom.glob("*/claude"))
    if not binaries:
        return [f"claude-quarantine {caskroom}: no claude binary, skipped"], True
    lines, ok = [], True
    for binary in binaries:
        if common.run([xattr, "-p", ATTRIBUTE, str(binary)]).returncode != 0:
            status = "not quarantined"
        elif (team := team_of(codesign, binary)) != TEAM:
            ok = False
            why = "signature does not verify" if team is None else f"TeamIdentifier is {team}, not {TEAM}"
            status = f"WARNING: left quarantined ({why}); seats will wait on a Gatekeeper dialog"
        elif common.run([xattr, "-d", ATTRIBUTE, str(binary)]).returncode != 0:
            ok = False
            status = "WARNING: removing the quarantine attribute failed"
        else:
            status = f"released from quarantine (signed by team {TEAM})"
        if not status.startswith("WARNING") and not starts(binary, owner, sudo):
            ok = False
            status += f"; WARNING: `claude --version` did not answer within {STARTUP_TIMEOUT}s"
        lines.append(f"claude-quarantine {binary}: {status}")
    return lines, ok


def main(argv: list[str], env) -> int:
    caskroom, owner = argv
    lines, ok = release(
        Path(caskroom),
        owner,
        env.get("XATTR", "/usr/bin/xattr"),
        env.get("CODESIGN", "/usr/bin/codesign"),
        env.get("SUDO", "/usr/bin/sudo"),
    )
    for line in lines:
        print(line, file=sys.stderr)
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ))
