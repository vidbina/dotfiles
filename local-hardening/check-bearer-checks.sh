#!/bin/sh
# Tangled from README.org
# Exits 0 only when the OpenRig daemon checks both bearer tokens (VID-857):
# a daemon started outside rigwake runs without them. Prints one line, never
# a token. Scheduling it belongs with VID-859's listener check.
rig="${RIG:-rig}"
status="$("$rig" status --json 2>/dev/null)" || { echo "bearer checks: rig status failed"; exit 2; }
checks="$(printf '%s' "$status" | jq -r '[.daemon.bearerChecks.operator, .daemon.bearerChecks.terminal] | map(. // "unknown") | join(" ")' 2>/dev/null)" ||
  { echo "bearer checks: unreadable rig status"; exit 2; }
if [ "$checks" = "configured configured" ]; then
  echo "bearer checks: operator configured, terminal configured"
  exit 0
fi
set -- $checks
echo "bearer checks: operator ${1:-unknown}, terminal ${2:-unknown} (expected both configured)"
exit 1
