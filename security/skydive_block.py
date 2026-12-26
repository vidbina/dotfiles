#!/usr/bin/env python3
"""Block incoming connections for each Skydive copy (VID-858, VID-859).

Run as root by nix-darwin's activation on every switch, with the binaries to
block as arguments (the same list the daily check reads). For each one that
exists and isn't blocked yet, it adds the binary to the app firewall and
blocks it. A copy that's missing or already blocked is left alone, so a switch
changes nothing when the firewall already says no. It never fails the switch:
a copy it couldn't block is printed, and the daily check reports it.
"""

import os
import sys

import common

FIREWALL = "/usr/libexec/ApplicationFirewall/socketfilterfw"


def block(binary: str, firewall: str) -> str:
    """Block one copy; a one-line account of what happened."""
    if not os.path.exists(binary):
        return f"skydive-block {binary}: absent, skipped"

    def blocked() -> bool:
        result = common.run([firewall, "--getappblocked", binary])
        return common.is_blocked(result.stdout + result.stderr)

    if blocked():
        return f"skydive-block {binary}: already blocked"
    common.run([firewall, "--add", binary])
    common.run([firewall, "--blockapp", binary])
    if blocked():
        return f"skydive-block {binary}: blocked"
    return f"skydive-block {binary}: FAILED (still not blocked; the daily check will report it)"


def main(argv: list[str], env) -> int:
    firewall = env.get("SOCKETFILTERFW", FIREWALL)
    for binary in argv:
        print(block(binary, firewall), file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ))
