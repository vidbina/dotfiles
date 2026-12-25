#!/bin/bash
# Tangled from README.org (VID-859): stub tests for the security watch. Every
# system tool is a stub in a scratch dir; nothing real is read or contacted,
# and no queue row is created (notify is a stub that records its calls).
# Needs jq.
set -u
here=$(cd "$(dirname "$0")" && pwd)
t=$(mktemp -d "${TMPDIR:-/tmp}/swt.XXXXXX")
trap 'rm -rf "$t"' EXIT
fails=0
ok() { echo "OK   $1"; }
bad() { echo "FAIL $1"; fails=$((fails + 1)); }

mkdir -p "$t/bin" "$t/state" "$t/monthly" "$t/plugins" "$t/app/Contents" "$t/fixtures"

# --- stubs -------------------------------------------------------------------
cat > "$t/bin/lsof" <<'EOF'
#!/bin/bash
case "$*" in
  *iTCP*) cat "$FIX/tcp" ;;
  *iUDP*) cat "$FIX/udp" ;;
esac
EOF
cat > "$t/bin/socketfilterfw" <<'EOF'
#!/bin/bash
if [ -e "$FIX/fw-blocked" ]; then echo "Incoming connection to $2 is blocked."; else echo "Incoming connection to $2 is permitted."; fi
EOF
cat > "$t/bin/pgrep" <<'EOF'
#!/bin/bash
[ -e "$FIX/cua-running" ]
EOF
cat > "$t/bin/plistbuddy" <<'EOF'
#!/bin/bash
cat "$FIX/version"
EOF
cat > "$t/bin/notify" <<'EOF'
#!/bin/bash
[ -e "$FIX/notify-fails" ] && exit 1
n=$(ls "$FIX"/sent.* 2>/dev/null | wc -l | tr -d ' ')
{ echo "SUMMARY: $1"; cat "$2"; } > "$FIX/sent.$((n + 1))"
EOF
chmod +x "$t/bin/"*

fix=$t/fixtures
header="COMMAND PID USER FD TYPE DEVICE SIZE/OFF NODE NAME"
printf '%s\n%s\n' "$header" "rig 10 v 3u IPv4 0x1 0t0 TCP 127.0.0.1:7433 (LISTEN)" > "$fix/tcp"
printf '%s\n%s\n%s\n' "$header" "Skydive 11 v 4u IPv4 0x2 0t0 UDP 192.168.1.5:54852" "mDNS 12 v 5u IPv4 0x3 0t0 UDP *:5353" > "$fix/udp"
echo "26.1218.1" > "$fix/version"
touch "$fix/fw-blocked"
skydive="$t/Skydive"
touch "$skydive"

export FIX=$fix
root_file=$t/monthly/listeners.txt
run_daily() {
  # The root job's part: write the listener file, unless a test holds it back.
  [ -e "$fix/no-root-run" ] || LSOF=$t/bin/lsof bash "$here/listeners.sh" "$root_file"
  SECURITY_WATCH_STATE=$t/state SECURITY_WATCH_MONTHLY=$t/monthly ROOT_LISTENERS=$root_file \
  LSOF=$t/bin/lsof SOCKETFILTERFW=$t/bin/socketfilterfw PGREP=$t/bin/pgrep \
  PLISTBUDDY=$t/bin/plistbuddy CHATGPT_APP=$t/app SKYDIVE_BINS="$skydive:$t/absent" \
  CUA_SOCK=$t/cua.sock PLUGINS_DIR=$t/plugins SECURITY_WATCH_NOTIFY=$t/bin/notify \
  bash "$here/daily.sh"
}
sent() { ls "$fix"/sent.* 2>/dev/null | wc -l | tr -d ' '; }
last() { cat "$fix/sent.$(sent)"; }
expect_row() { # name, pattern
  before=$1; shift
  name=$1; pattern=$2
  if [ "$(sent)" -gt "$before" ] && last | grep -qF -- "$pattern"; then ok "$name"; else bad "$name"; fi
}
expect_silent() {
  before=$1; name=$2
  if [ "$(sent)" -eq "$before" ]; then ok "$name"; else bad "$name"; fi
}

# --- daily ----------------------------------------------------------------------
n=$(sent); run_daily; expect_row "$n" "first run sends a baseline row" "baseline recorded"
n=$(sent); run_daily; expect_silent "$n" "an unchanged second run is silent"

n=$(sent)
printf '%s\n' "Skydive 11 v 4u IPv4 0x2 0t0 UDP 192.168.1.5:61001" "mDNS 12 v 5u IPv4 0x3 0t0 UDP *:5353" | cat <(echo "$header") - > "$fix/udp"
run_daily; expect_silent "$n" "an ephemeral port change is not a change"

n=$(sent)
echo "ControlCenter 13 v 6u IPv6 0x4 0t0 TCP *:7000 (LISTEN)" >> "$fix/tcp"
run_daily; expect_row "$n" "a new all-interfaces listener sends a row" "tcp ControlCenter all 7000"
if last | sed -n '/Listeners beyond loopback/,/Full diff/p' | grep -qF "tcp ControlCenter all 7000"; then ok "it is listed under new listeners beyond loopback"; else bad "it is listed under new listeners beyond loopback"; fi

n=$(sent); rm "$fix/fw-blocked"; run_daily
expect_row "$n" "Skydive no longer blocked by the firewall is a FAIL" "firewall-skydive $skydive: FAIL"
if grep -qF "$t/absent: n/a" "$t/state/state.txt"; then ok "an absent Skydive copy is n/a, not a FAIL"; else bad "an absent Skydive copy is n/a, not a FAIL"; fi
touch "$fix/fw-blocked"; run_daily

n=$(sent); touch "$t/cua.sock"; run_daily
expect_row "$n" "the Computer Use socket appearing is a FAIL" "computer-use-socket: FAIL"
rm "$t/cua.sock"; run_daily

n=$(sent); touch "$fix/cua-running"; run_daily
expect_row "$n" "SkyComputerUseService running is a FAIL" "computer-use-process: FAIL"
rm "$fix/cua-running"; run_daily

n=$(sent); mkdir "$t/plugins/OpenAILockScreen.bundle"; run_daily
expect_row "$n" "an OpenAI SecurityAgent plugin is a FAIL" "security-agent-plugins: FAIL (OpenAILockScreen.bundle"
rmdir "$t/plugins/OpenAILockScreen.bundle"; run_daily

n=$(sent); echo "26.1230.2" > "$fix/version"; run_daily
expect_row "$n" "a ChatGPT version change is reported" "chatgpt-version: 26.1230.2"

n=$(sent); echo "mscp 2027-01-01 exit=0 non_compliant=12" > "$t/monthly/mscp-latest.summary"; run_daily
expect_row "$n" "a new mSCP summary is reported" "mscp 2027-01-01"

n=$(sent); echo "knockknock 2027-01-01 items=40 added=2 removed=0" > "$t/state/knockknock-latest.summary"; run_daily
expect_row "$n" "a new KnockKnock summary is reported" "added=2"

touch "$fix/notify-fails"; echo "x 14 v 7u IPv4 0x5 0t0 TCP *:8080 (LISTEN)" >> "$fix/tcp"
n=$(sent); run_daily; rc=$?
rm "$fix/notify-fails"
if [ "$rc" -ne 0 ] && [ "$(sent)" -eq "$n" ]; then ok "a failed notify exits non-zero"; else bad "a failed notify exits non-zero"; fi
run_daily; expect_row "$n" "the change is sent again on the next run" "tcp x all 8080"

if [ "$(ls -ld "$t/state" | cut -c1-10)" = drwx------ ]; then ok "the state dir is private (700)"; else bad "the state dir is private (700)"; fi

# --- root listener file -------------------------------------------------------------
if grep -qx "check root-listeners: ok" "$t/state/state.txt"; then ok "a fresh root listener file is ok"; else bad "a fresh root listener file is ok"; fi
if [ "$(ls -l "$root_file" | cut -c1-10)" = -rw-r--r-- ]; then ok "the root listener file is world-readable (644)"; else bad "the root listener file is world-readable (644)"; fi
if ls "$t/monthly"/*.tmp > /dev/null 2>&1; then bad "no half-written listener file is left"; else ok "no half-written listener file is left"; fi

touch "$fix/no-root-run"
n=$(sent); echo "tcp sshd all 22" >> "$root_file"; run_daily
expect_row "$n" "the daily job reads the root file, not its own lsof" "tcp sshd all 22"

n=$(sent); touch -t 202001010000 "$root_file"; run_daily
expect_row "$n" "a root listener file older than 26h is a FAIL" "root-listeners: FAIL (root listener file older than 26h)"

n=$(sent); rm "$root_file"; run_daily
expect_row "$n" "a missing root listener file is a FAIL" "root-listeners: FAIL (root listener file missing"
if grep -qF "tcp ControlCenter all 7000" "$t/state/state.txt"; then ok "without the root file, the owner's lsof is the fallback"; else bad "without the root file, the owner's lsof is the fallback"; fi
rm "$fix/no-root-run"; run_daily

# --- weekly ---------------------------------------------------------------------
cat > "$t/bin/brew" <<'EOF'
#!/bin/bash
cat "$FIX/brew.json"; exit 1
EOF
cat > "$t/bin/vulnxscan" <<'EOF'
#!/bin/bash
[ -e "$FIX/vulnx-fails" ] && { echo "boom" >&2; exit 1; }
cp "$FIX/vulns.csv" "$3"
EOF
cat > "$t/bin/osv" <<'EOF'
#!/bin/bash
cat "$FIX/osv.json"; exit 1
EOF
cat > "$t/bin/pip3" <<'EOF'
#!/bin/bash
echo "requests==2.0.0"
EOF
chmod +x "$t/bin/"*
mkdir -p "$t/npm"
cat > "$fix/brew.json" <<'EOF'
{"findings":[{"formula":"openssl@3","vulnerabilities":[{"id":"CVE-1","severity":"CRITICAL"},{"id":"CVE-2","severity":"MEDIUM"}]}]}
EOF
cat > "$fix/vulns.csv" <<'EOF'
"vuln_id","url","package","version_local","severity","grype","osv","vulnix","sum","sortcol"
"CVE-10","u","redis","8.8.1","9.8","1","0","0","1","x"
"CVE-11","u","zlib","1.3","5.0","1","0","0","1","x"
"CVE-12","u","rig","0.8","7.5","1","1","0","2","x"
EOF
cat > "$fix/osv.json" <<'EOF'
{"results":[{"packages":[{"package":{"name":"requests"},"groups":[{"ids":["GHSA-1"],"max_severity":"7.5"},{"ids":["GHSA-2"],"max_severity":"4.0"}]}]}]}
EOF
jq_bin=$(command -v jq) || { echo "FAIL jq is required"; exit 1; }
run_weekly() {
  SECURITY_WATCH_STATE=$t/state BREW=$t/bin/brew VULNXSCAN=$t/bin/vulnxscan OSV_SCANNER=$t/bin/osv \
  JQ=$jq_bin SYSTEM_PATH=/nonexistent NPM_GLOBAL_DIRS=$t/npm PIP_BINS=$t/bin/pip3 \
  SECURITY_WATCH_NOTIFY=$t/bin/notify bash "$here/weekly.sh"
}
n=$(sent); run_weekly
expect_row "$n" "the first weekly scan sends a baseline row" "Security scan baseline"
for want in "brew openssl@3 CVE-1 critical" "nix redis CVE-10 critical" "osv requests GHSA-1 high"; do
  if last | grep -qF "$want"; then ok "weekly finds: $want"; else bad "weekly finds: $want"; fi
done
for unwanted in CVE-2 CVE-11 GHSA-2; do
  if last | grep -qF "$unwanted"; then bad "weekly drops medium: $unwanted"; else ok "weekly drops medium: $unwanted"; fi
done
first=$(last | grep -E '^(LISTENING )?(brew|nix|osv) ' | head -n 1)
case "$first" in "LISTENING nix rig CVE-12"*) ok "a package that listens is ranked first";; *) bad "a package that listens is ranked first ($first)";; esac
if ls "$t/state/reports"/weekly-*.md > /dev/null 2>&1; then ok "a weekly report file is written"; else bad "a weekly report file is written"; fi

n=$(sent); run_weekly; expect_silent "$n" "an unchanged weekly scan is silent"

n=$(sent); echo '"CVE-13","u","zlib","1.3","5.5","1","0","0","1","x"' >> "$fix/vulns.csv"; run_weekly
expect_silent "$n" "a new medium finding is silent"

n=$(sent); echo '"CVE-14","u","curl","8","8.1","1","0","0","1","x"' >> "$fix/vulns.csv"; run_weekly
expect_row "$n" "a new high finding sends a row" "nix curl CVE-14 high"
if last | grep -qF "CVE-10"; then bad "the row lists only new findings"; else ok "the row lists only new findings"; fi

n=$(sent); touch "$fix/vulnx-fails"; run_weekly
expect_row "$n" "a failing scanner is reported" "vulnxscan: no result"
rm "$fix/vulnx-fails"

# --- mSCP wrapper: --check only ---------------------------------------------------
cat > "$t/bin/mscp" <<'EOF'
#!/bin/bash
echo "$*" >> "$FIX/mscp-args"
case "$*" in --non_compliant) echo "12";; esac
EOF
chmod +x "$t/bin/mscp"
MSCP_COMPLIANCE=$t/bin/mscp SECURITY_WATCH_MONTHLY=$t/monthly bash "$here/mscp-monthly.sh"
if grep -qE -- '--fix|--cfc' "$fix/mscp-args"; then bad "mSCP never runs --fix or --cfc"; else ok "mSCP never runs --fix or --cfc"; fi
if grep -qx -- '--check --quiet=1' "$fix/mscp-args"; then ok "mSCP runs --check"; else bad "mSCP runs --check"; fi
if MSCP_COMPLIANCE=$t/bin/mscp SECURITY_WATCH_MONTHLY=$t/monthly bash "$here/mscp-monthly.sh" --fix 2>/dev/null; then bad "mSCP wrapper refuses arguments"; else ok "mSCP wrapper refuses arguments"; fi
if grep -q "non_compliant\|12" "$t/monthly/mscp-latest.summary"; then ok "mSCP writes a summary"; else bad "mSCP writes a summary"; fi

# --- KnockKnock -------------------------------------------------------------------
cat > "$t/bin/knockknock" <<'EOF'
#!/bin/bash
cat "$FIX/kk.json"
EOF
chmod +x "$t/bin/knockknock"
echo '{"LaunchItems":[{"path":"/Library/LaunchDaemons/a.plist"}],"LoginItems":[]}' > "$fix/kk.json"
run_kk() { SECURITY_WATCH_STATE=$t/state KNOCKKNOCK=$t/bin/knockknock JQ=$jq_bin bash "$here/knockknock-monthly.sh"; }
run_kk
echo '{"LaunchItems":[{"path":"/Library/LaunchDaemons/a.plist"},{"path":"/Library/LaunchDaemons/b.plist"}],"LoginItems":[]}' > "$fix/kk.json"
run_kk
if grep -q "items=2 added=1 removed=0" "$t/state/knockknock-latest.summary"; then ok "KnockKnock reports what was added"; else bad "KnockKnock reports what was added"; fi
echo "not json" > "$fix/kk.json"
run_kk
if grep -q "FAILED" "$t/state/knockknock-latest.summary"; then ok "KnockKnock without JSON is a FAILED summary"; else bad "KnockKnock without JSON is a FAILED summary"; fi

echo
if [ "$fails" -eq 0 ]; then echo "All security-watch checks passed"; else echo "$fails check(s) failed"; exit 1; fi
