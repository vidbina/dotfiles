#!/usr/bin/env python3
"""Block incoming connections for each Skydive copy (VID-858, VID-859).

Run as root by nix-darwin's activation on every switch, with the binaries to
block as arguments (the same list the daily check reads).

The app firewall keeps copies that share a code signature as ONE entry, and
both Skydive copies are signed com.openai.sky.dive. Adding a copy resets that
shared entry to Allow, so a block followed by the next copy's --add undoes
itself (VID-859, 12-26). So the order is: add every present copy, then block
every one, then read the result back.

The shared entry keeps the path of the copy added first. --blockapp and
--getappblocked look entries up by path, so for the other copy they find
nothing: the block is a no-op and the read answers "permitted" although the
shared entry is blocked (12-27). So the result is read from --listapps: a
copy is blocked when its own entry says "Block incoming", or when it has no
entry and another present copy's entry does (common.blocking_entries).

When every present copy has its own entry and all of them block, nothing is
changed. A copy that shares another's entry is re-added and re-blocked on
every switch, which ends in the same state. Missing copies are skipped. If
any copy is still allowed at the end, it prints FAILED for that copy and
exits 1. Activation runs it with `|| true`, so the switch still succeeds;
the FAILED line is in the switch output and the daily check reports the
copy too.
"""

import os
import sys

import common

FIREWALL = "/usr/libexec/ApplicationFirewall/socketfilterfw"


def entries(firewall: str) -> dict[str, bool]:
    result = common.run([firewall, "--listapps"])
    return common.listapps_entries(result.stdout + result.stderr)


def block_all(binaries: list[str], firewall: str) -> tuple[list[str], bool]:
    """Block every present copy; (one line per copy, whether all are blocked)."""
    present = [b for b in binaries if os.path.exists(b)]
    status = {b: "absent, skipped" for b in binaries if b not in present}
    ok = True
    if present and all(entries(firewall).get(b) is True for b in present):
        status.update({b: "already blocked" for b in present})
    elif present:
        # Add every copy before blocking any: each --add resets the shared entry.
        for binary in present:
            common.run([firewall, "--add", binary])
        for binary in present:
            common.run([firewall, "--blockapp", binary])
        for binary, via in common.blocking_entries(present, entries(firewall)).items():
            if via == binary:
                status[binary] = "blocked"
            elif via:
                status[binary] = f"blocked (shares the firewall entry of {via})"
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
