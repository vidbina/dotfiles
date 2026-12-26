#!/usr/bin/env python3
"""List listening sockets, one normalized line each (VID-859).

The root daemon security-watch-listeners runs this with an output path, so it
sees every account's sockets (root daemons, _github-runner) and writes them to
a world-readable file for the owner's daily watch. Without a path it prints
the list; daily.py also calls list_listeners() as a fallback. Read-only.

Usage: listeners.py [output-file]
"""

import os
import sys
from pathlib import Path

import common

# Ports from here up are ephemeral and collapse to "eph", so a WebRTC client
# picking new ports every session isn't a change.
EPHEMERAL_PORT = 49152


def scope_of(addr: str) -> str:
    """loopback, all (wildcard) or addr (one interface address).

    The address itself isn't recorded: DHCP and IPv6 privacy addresses change.
    """
    if addr.startswith(("127.", "[::1]", "localhost")):
        return "loopback"
    if addr == "*":
        return "all"
    return "addr"


def normalize(lsof_output: str, proto: str) -> list[str]:
    """Turn `lsof -nP` output into "proto command scope port" lines.

    Connected sockets (NAME with "->") are skipped, and so are sockets
    without a port. lsof escapes spaces in COMMAND, so fields split cleanly.
    """
    lines = []
    for row in lsof_output.splitlines()[1:]:
        fields = row.split()
        if len(fields) < 9:
            continue
        command, name = fields[0], fields[8]
        if "->" in name:
            continue
        addr, sep, port = name.rpartition(":")
        if not sep or port == "*":
            continue
        if port.isdigit() and int(port) >= EPHEMERAL_PORT:
            port = "eph"
        lines.append(f"{proto} {command} {scope_of(addr)} {port}")
    return lines


def list_listeners(lsof: str) -> list[str]:
    tcp = common.run([lsof, "+c", "0", "-nP", "-iTCP", "-sTCP:LISTEN"]).stdout
    udp = common.run([lsof, "+c", "0", "-nP", "-iUDP"]).stdout
    return sorted(set(normalize(tcp, "tcp") + normalize(udp, "udp")))


def main(argv: list[str], env) -> int:
    lsof = env.get("LSOF", "/usr/sbin/lsof")
    lines = list_listeners(lsof)
    if not argv:
        sys.stdout.write(common.lines_text(lines))
        return 0
    out = Path(argv[0])
    out.parent.mkdir(parents=True, exist_ok=True)
    out.parent.chmod(0o755)
    common.write_file(out, common.lines_text(lines), 0o644)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ))
