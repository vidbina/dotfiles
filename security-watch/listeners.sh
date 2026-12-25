#!/bin/bash
# Tangled from README.org (VID-859): list listening sockets, one normalized
# line each. Run by the root daemon security-watch-listeners with an output
# path, so it sees every account's sockets; daily.sh runs it without one, as
# the owner, only as a fallback. Read-only.
# Usage: listeners.sh [output-file]
set -u
lsof=${LSOF:-/usr/sbin/lsof}

# One line per listener: proto, command, bind scope, port. Scope is loopback,
# all (wildcard) or addr (one interface address, not recorded because DHCP and
# IPv6 privacy addresses change). Ports at or above 49152 are ephemeral and
# collapse to "eph", so a WebRTC client picking new ports isn't a change.
normalize() {
  awk -v proto="$1" 'NR > 1 {
    name = $9
    if (name ~ /->/) next
    sub(/ \(LISTEN\)$/, "", name)
    n = split(name, parts, ":")
    port = parts[n]
    addr = substr(name, 1, length(name) - length(port) - 1)
    if (addr ~ /^(127\.|\[::1\]|localhost)/) scope = "loopback"
    else if (addr == "*") scope = "all"
    else scope = "addr"
    if (port == "*") next
    if (port + 0 >= 49152) port = "eph"
    print proto, $1, scope, port
  }'
}

list() {
  { "$lsof" +c 0 -nP -iTCP -sTCP:LISTEN 2>/dev/null | normalize tcp
    "$lsof" +c 0 -nP -iUDP 2>/dev/null | normalize udp; } | sort -u
}

if [ "$#" -eq 0 ]; then
  list
  exit 0
fi
# Write next to the file and rename, so a reader never sees half a list.
out=$1
mkdir -p "$(dirname "$out")"
chmod 755 "$(dirname "$out")"
list > "$out.tmp" && chmod 644 "$out.tmp" && mv "$out.tmp" "$out"
