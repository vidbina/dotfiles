#!/bin/bash
# Tangled from README.org (VID-859): hand one security-watch report to the
# owner as a queue row to operator-agent@kernel, which relays to the owner.
# Usage: notify.sh <summary> <body-file>. Exits non-zero if the row wasn't
# created, so the caller keeps its old state and tries again next run.
set -u
summary=$1
body=$2
rig=${RIG:-rig}
"$rig" queue create \
  --source security-watch@dotfiles \
  --destination operator-agent@kernel \
  --summary "$summary" \
  --body-file "$body" \
  --tags security,vid-859 > /dev/null
