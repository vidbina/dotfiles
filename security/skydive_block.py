#!/usr/bin/env python3
"""Block incoming connections for each Skydive copy (VID-858, VID-859).

Run as root by nix-darwin's activation on every switch, with the binaries to
block as arguments (the same list the daily check reads).

The app firewall keeps copies that share a code signature as ONE entry, and
both Skydive copies are signed com.openai.sky.dive. Adding a copy resets that
shared entry to Allow, so a block followed by the next copy's --add undoes
itself (VID-859, 12-26). So the order is: add every present copy, then block
every one, then read each back with --getappblocked.

When every present copy already reads blocked, nothing is changed, so a
switch is a no-op when the firewall already says no. Missing copies are
skipped. If any copy is still allowed at the end, it prints FAILED for that
copy and exits 1. Activation runs it with `|| true`, so the switch still
succeeds; the FAILED line is in the switch output and the daily check
reports the copy too.
"""

import os
import sys

import common

FIREWALL = "/usr/libexec/ApplicationFirewall/socketfilterfw"


def is_blocked(binary: str, firewall: str) -> bool:
    result = common.run([firewall, "--getappblocked", binary])
    return common.is_blocked(result.stdout + result.stderr)


def block_all(binaries: list[str], firewall: str) -> tuple[list[str], bool]:
    """Block every present copy; (one line per copy, whether all are blocked)."""
    present = [b for b in binaries if os.path.exists(b)]
    status = {b: "absent, skipped" for b in binaries if b not in present}
    ok = True
    if present and all(is_blocked(b, firewall) for b in present):
        status.update({b: "already blocked" for b in present})
    elif present:
        # Add every copy before blocking any: each --add resets the shared entry.
        for binary in present:
            common.run([firewall, "--add", binary])
        for binary in present:
            common.run([firewall, "--blockapp", binary])
        for binary in present:
            if is_blocked(binary, firewall):
                status[binary] = "blocked"
            else:
                ok = False
                status[binary] = "FAILED (still allowed; the daily check will report it)"
    return [f"skydive-block {b}: {status[b]}" for b in binaries], ok


def main(argv: list[str], env) -> int:
    firewall = env.get("SOCKETFILTERFW", FIREWALL)
    lines, ok = block_all(argv, firewall)
    for line in lines:
        print(line, file=sys.stderr)
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ))
