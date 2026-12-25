#!/usr/bin/env python3
"""Monthly mSCP CIS Level 1 check (VID-859), run by a root launchd daemon.

--check ONLY: it records what passes and fails, and it never runs --fix or
--cfc. The two invocations are fixed below, and the script takes no
arguments, so nothing can add one.
"""

import os
import sys
from datetime import datetime
from pathlib import Path

import common

# --quiet=1 prints only failed and exempted rules.
CHECK_ARGS = ("--check", "--quiet=1")
COUNT_ARGS = ("--non_compliant",)


def summary_line(date: str, status: int, count: str, report: Path) -> str:
    count = " ".join(count.split()) or "no count"
    return f"mscp {date} exit={status} {count} report={report}"


def main(argv: list[str], env) -> int:
    if argv:
        print("mscp-monthly: takes no arguments", file=sys.stderr)
        return 2
    mscp = env.get("MSCP_COMPLIANCE")
    if not mscp:
        print("mscp-monthly: MSCP_COMPLIANCE must name cis_lvl1_compliance.sh", file=sys.stderr)
        return 2
    out_dir = common.monthly_dir(env)
    out_dir.mkdir(parents=True, exist_ok=True)
    out_dir.chmod(0o755)

    report = out_dir / f"mscp-{datetime.now():%Y-%m}.txt"
    check = common.run([mscp, *CHECK_ARGS])
    common.write_file(report, check.stdout + check.stderr, 0o644)
    count = common.run([mscp, *COUNT_ARGS])

    line = summary_line(common.today(), check.returncode, count.stdout + count.stderr, report)
    common.write_file(out_dir / "mscp-latest.summary", line + "\n", 0o644)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ))
