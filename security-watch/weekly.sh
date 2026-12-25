#!/bin/bash
# Tangled from README.org (VID-859): weekly vulnerability scan, run by a
# launchd user agent as the owner. Read-only. Three scanners:
#   - brew vulns: Homebrew formulae (casks aren't covered)
#   - vulnxscan (sbomnix): the nix system closure, via vulnix, grype and OSV
#   - osv-scanner: npm globals and pip globals
# Every high or critical finding goes into a report file. A queue row goes out
# only when a high or critical finding is new since the last scan (or on the
# first run), and findings in packages that also listen are listed first.
set -u

state_dir=${SECURITY_WATCH_STATE:-$HOME/.local/state/security-watch}
brew=${BREW:-/opt/homebrew/bin/brew}
vulnxscan=${VULNXSCAN:-vulnxscan}
osv_scanner=${OSV_SCANNER:-osv-scanner}
jq=${JQ:-jq}
system_path=${SYSTEM_PATH:-/run/current-system}
npm_dirs=${NPM_GLOBAL_DIRS:-/opt/homebrew/lib/node_modules:$HOME/.local/share/mise/installs/node/latest/lib/node_modules}
pip_bins=${PIP_BINS:-/opt/homebrew/bin/pip3:$HOME/.local/share/mise/shims/pip3}
notify=${SECURITY_WATCH_NOTIFY:?SECURITY_WATCH_NOTIFY must name the notify script}

mkdir -p "$state_dir/reports"
chmod 700 "$state_dir"
tmp=$(mktemp -d "${TMPDIR:-/tmp}/security-scan.XXXXXX") || exit 1
trap 'rm -rf "$tmp"' EXIT
errors="$tmp/errors"
: > "$errors"
: > "$tmp/high"

# Each scanner appends "<source> <package> <id> <severity>" lines for high and
# critical findings. A scanner that produced no parsable output is an error,
# reported, not a clean result.

# Homebrew: exits 1 when it finds something, so judge by the JSON.
"$brew" vulns --json --severity high > "$tmp/brew.json" 2>> "$tmp/brew.err"
if "$jq" -e .findings "$tmp/brew.json" > /dev/null 2>&1; then
  "$jq" -r '.findings[] | .formula as $f | .vulnerabilities[]
    | select(.severity == "HIGH" or .severity == "CRITICAL")
    | "brew \($f) \(.id) \(.severity | ascii_downcase)"' "$tmp/brew.json" >> "$tmp/high"
else
  echo "brew vulns: no result ($(tail -n 1 "$tmp/brew.err"))" >> "$errors"
fi

# Nix system closure: CVSS 7.0 and up counts as high.
"$vulnxscan" "$system_path" --out "$tmp/vulns.csv" > "$tmp/vulnxscan.log" 2>&1
if [ -s "$tmp/vulns.csv" ]; then
  awk -F'","' 'NR > 1 && $5 != "" && $5 + 0 >= 7 {
      sub(/^"/, "", $1)
      sev = ($5 + 0 >= 9) ? "critical" : "high"
      print "nix", $3, $1, sev, "(cvss " $5 ", " $9 " scanners)"
    }' "$tmp/vulns.csv" >> "$tmp/high"
else
  echo "vulnxscan: no result ($(tail -n 1 "$tmp/vulnxscan.log"))" >> "$errors"
fi

# npm and pip globals. pip has no lockfile, so freeze each pip's packages
# into a requirements.txt and scan that.
set --
IFS=: read -r -a dirs <<< "$npm_dirs"
for d in "${dirs[@]}"; do [ -d "$d" ] && set -- "$@" "$d"; done
IFS=: read -r -a pips <<< "$pip_bins"
i=0
for p in "${pips[@]}"; do
  [ -x "$p" ] || continue
  i=$((i + 1))
  mkdir -p "$tmp/pip$i"
  "$p" freeze --all > "$tmp/pip$i/requirements.txt" 2>/dev/null && set -- "$@" -L "$tmp/pip$i/requirements.txt"
done
if [ "$#" -gt 0 ]; then
  "$osv_scanner" scan source -r --allow-no-lockfiles --format json "$@" > "$tmp/osv.json" 2> "$tmp/osv.err"
  if "$jq" -e . "$tmp/osv.json" > /dev/null 2>&1; then
    "$jq" -r '.results[]?.packages[]? | .package.name as $n | .groups[]?
      | select((.max_severity // "0" | tonumber? // 0) >= 7)
      | "osv \($n) \(.ids[0]) \(if (.max_severity | tonumber) >= 9 then "critical" else "high" end)"' \
      "$tmp/osv.json" >> "$tmp/high"
  else
    echo "osv-scanner: no result ($(tail -n 1 "$tmp/osv.err"))" >> "$errors"
  fi
fi

# Rank: a finding whose package names a listening command (from the daily
# watch) goes first. A name match is a heuristic, not proof.
listening="$tmp/listening"
awk '{print tolower($2)}' "$state_dir/listeners.txt" 2>/dev/null | sort -u > "$listening"
awk -v lf="$listening" 'BEGIN { while ((getline l < lf) > 0) cmd[l] = 1 }
  { p = tolower($2); hit = 0
    for (c in cmd) if (c == p || (length(p) >= 3 && index(c, p) == 1)) hit = 1
    print (hit ? "0 LISTENING " : "1 ") $0 }' "$tmp/high" | sort -u | cut -d' ' -f2- > "$tmp/ranked"

# The key for "new" leaves out the CVSS detail, so a rescored finding isn't new.
awk '{ sub(/^LISTENING /, ""); print $1, $2, $3 }' "$tmp/ranked" | sort -u > "$tmp/keys"
report="$state_dir/reports/weekly-$(date +%F).md"
{
  echo "# Weekly vulnerability scan, $(date +%F)"
  echo
  echo "High or critical findings: $(wc -l < "$tmp/keys" | tr -d ' ')"
  echo
  if [ -s "$errors" ]; then echo "## Scanner errors"; echo; sed 's/^/- /' "$errors"; echo; fi
  echo "## Findings (listening packages first)"
  echo
  sed 's/^/- /' "$tmp/ranked"
} > "$report"
chmod 600 "$report"

if [ -f "$state_dir/weekly-keys.txt" ]; then
  comm -13 "$state_dir/weekly-keys.txt" "$tmp/keys" > "$tmp/new"
  title="Security scan: new high/critical findings on $(hostname -s)"
else
  cp "$tmp/keys" "$tmp/new"
  title="Security scan baseline on $(hostname -s)"
fi

if [ ! -s "$tmp/new" ] && [ ! -s "$errors" ]; then
  cp "$tmp/keys" "$state_dir/weekly-keys.txt"
  exit 0
fi

body="$tmp/body"
{
  echo "Weekly vulnerability scan (VID-859). Full report: $report"
  echo
  if [ -s "$errors" ]; then echo "Scanner errors:"; cat "$errors"; echo; fi
  if [ -s "$tmp/new" ]; then
    echo "New high or critical findings (listening packages first):"
    grep -F -f "$tmp/new" "$tmp/ranked" | head -n 50
  fi
} > "$body"
[ -s "$tmp/new" ] || title="Security scan: a scanner failed on $(hostname -s)"

if "$notify" "$title" "$body"; then
  cp "$tmp/keys" "$state_dir/weekly-keys.txt"
else
  echo "security-scan: notify failed; keys not saved, will retry next run" >&2
  exit 1
fi
