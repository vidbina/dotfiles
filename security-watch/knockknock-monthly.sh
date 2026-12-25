#!/bin/bash
# Tangled from README.org (VID-859): monthly KnockKnock export, run by a
# launchd user agent as the owner. Lists everything set to start on its own
# (launch agents and daemons, login items, extensions), saves it, and writes a
# one-line summary of what was added or removed since last month. The daily
# watch picks that line up and reports it. VirusTotal lookups are off.
set -u -o pipefail

state_dir=${SECURITY_WATCH_STATE:-$HOME/.local/state/security-watch}
knockknock=${KNOCKKNOCK:-/Applications/KnockKnock.app/Contents/MacOS/KnockKnock}
jq=${JQ:-jq}
mkdir -p "$state_dir/reports"
chmod 700 "$state_dir"
tmp=$(mktemp -d "${TMPDIR:-/tmp}/knockknock.XXXXXX") || exit 1
trap 'rm -rf "$tmp"' EXIT

today=$(date +%F)
if [ ! -x "$knockknock" ]; then
  echo "knockknock $today FAILED (not installed)" > "$state_dir/knockknock-latest.summary"
  exit 1
fi
"$knockknock" -whosthere -skipVT > "$tmp/scan.json" 2> "$tmp/err"
# One line per item: the plugin (category) and the item's path or name.
if ! "$jq" -r 'to_entries[] | .key as $p | .value[] | "\($p)\t\(.path // .name // "?")"' \
    "$tmp/scan.json" 2>/dev/null | sort -u > "$tmp/items"; then
  echo "knockknock $today FAILED (no JSON; Full Disk Access granted?)" > "$state_dir/knockknock-latest.summary"
  exit 1
fi

report="$state_dir/reports/knockknock-$today.txt"
cp "$tmp/items" "$report"
chmod 600 "$report"
added=0
removed=0
if [ -f "$state_dir/knockknock-items.txt" ]; then
  added=$(comm -13 "$state_dir/knockknock-items.txt" "$tmp/items" | wc -l | tr -d ' ')
  removed=$(comm -23 "$state_dir/knockknock-items.txt" "$tmp/items" | wc -l | tr -d ' ')
  comm -3 "$state_dir/knockknock-items.txt" "$tmp/items" > "$state_dir/reports/knockknock-$today.diff"
fi
cp "$tmp/items" "$state_dir/knockknock-items.txt"
echo "knockknock $today items=$(wc -l < "$tmp/items" | tr -d ' ') added=$added removed=$removed report=$report" \
  > "$state_dir/knockknock-latest.summary"
