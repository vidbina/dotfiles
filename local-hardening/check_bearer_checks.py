"""Exits 0 only when the OpenRig daemon checks both bearer tokens (VID-857).

`rig up`, `rig start` and `rig context` can start a downed daemon without
rigwake, and then it runs without tokens. This reads `rig status --json`
and prints one line about the two checks. It never prints a token: each
check is shown only as a short lowercase word, anything else as "unknown".
Nothing schedules it yet; that belongs with VID-859's listener check.

Exit codes: 0 both configured, 1 not both configured, 2 status unreadable.
"""

import argparse
import json
import re
import subprocess
import sys

WORD = re.compile(r"[a-z][a-z_-]{0,19}")


def word(value):
    """A check's state as a short lowercase word, else 'unknown'."""
    if isinstance(value, str) and WORD.fullmatch(value):
        return value
    return "unknown"


def checks(status):
    daemon = status.get("daemon") if isinstance(status, dict) else None
    bearer = daemon.get("bearerChecks") if isinstance(daemon, dict) else None
    bearer = bearer if isinstance(bearer, dict) else {}
    return word(bearer.get("operator")), word(bearer.get("terminal"))


def verdict(text):
    """(exit code, line) for the text of `rig status --json`."""
    try:
        status = json.loads(text)
    except ValueError:
        return 2, "bearer checks: unreadable rig status"
    operator, terminal = checks(status)
    if (operator, terminal) == ("configured", "configured"):
        return 0, "bearer checks: operator configured, terminal configured"
    return 1, (f"bearer checks: operator {operator}, terminal {terminal} "
               "(expected both configured)")


def read_status(rig, run=subprocess.run):
    try:
        done = run([rig, "status", "--json"], capture_output=True,
                   text=True, timeout=30)
    except (OSError, subprocess.TimeoutExpired):
        return None
    return done.stdout if done.returncode == 0 else None


def main(argv=None, out=None, run=subprocess.run):
    argv = sys.argv[1:] if argv is None else argv
    out = sys.stdout if out is None else out
    parser = argparse.ArgumentParser()
    parser.add_argument("--rig", default="rig")
    args = parser.parse_args(argv)
    text = read_status(args.rig, run)
    if text is None:
        print("bearer checks: rig status failed", file=out)
        return 2
    code, line = verdict(text)
    print(line, file=out)
    return code


if __name__ == "__main__":
    sys.exit(main())
