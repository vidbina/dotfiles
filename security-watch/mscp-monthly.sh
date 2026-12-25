#!/bin/bash
# Tangled from README.org (VID-859): monthly mSCP CIS Level 1 check, run by a
# root launchd daemon. --check ONLY: it records what passes and fails, and it
# never runs --fix or --cfc. It takes no arguments, so nothing can add one.
set -u
[ "$#" -eq 0 ] || { echo "mscp-monthly: takes no arguments" >&2; exit 2; }

mscp=${MSCP_COMPLIANCE:?MSCP_COMPLIANCE must name cis_lvl1_compliance.sh}
out_dir=${SECURITY_WATCH_MONTHLY:-/Library/Logs/security-watch}
mkdir -p "$out_dir"
chmod 755 "$out_dir"

report="$out_dir/mscp-$(date +%Y-%m).txt"
# --quiet=1 prints only failed and exempted rules.
"$mscp" --check --quiet=1 > "$report" 2>&1
status=$?
count=$("$mscp" --non_compliant 2>&1 | tr -s '\n' ' ')
chmod 644 "$report"

summary="mscp $(date +%F) exit=$status ${count:-no count} report=$report"
printf '%s\n' "$summary" > "$out_dir/mscp-latest.summary"
chmod 644 "$out_dir/mscp-latest.summary"
