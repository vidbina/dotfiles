#!/bin/bash
# Tangled from README.org (VID-859): daily security watch, run by a launchd
# user agent as the owner. Read-only: it lists listeners and checks that the
# owner's ChatGPT/Skydive choices still hold, then compares the result with
# the last run. It sends a queue row only when something changed (or on the
# first run, as a baseline). It never connects to a socket or changes a setting.
set -u

state_dir=${SECURITY_WATCH_STATE:-$HOME/.local/state/security-watch}
monthly_dir=${SECURITY_WATCH_MONTHLY:-/Library/Logs/security-watch}
lsof=${LSOF:-/usr/sbin/lsof}
socketfilterfw=${SOCKETFILTERFW:-/usr/libexec/ApplicationFirewall/socketfilterfw}
pgrep=${PGREP:-/usr/bin/pgrep}
plistbuddy=${PLISTBUDDY:-/usr/libexec/PlistBuddy}
chatgpt_app=${CHATGPT_APP:-/Applications/ChatGPT.app}
skydive_bins=${SKYDIVE_BINS:-$HOME/.codex/skydive/Skydive.app/Contents/MacOS/Skydive:$chatgpt_app/Contents/Resources/Skydive.app/Contents/MacOS/Skydive}
cua_sock=${CUA_SOCK:-/private/tmp/com.openai.sky.CUAService/LockScreenLoginAuthorization.sock}
plugins_dir=${PLUGINS_DIR:-/Library/Security/SecurityAgentPlugins}
notify=${SECURITY_WATCH_NOTIFY:?SECURITY_WATCH_NOTIFY must name the notify script}

mkdir -p "$state_dir"
chmod 700 "$state_dir"
tmp=$(mktemp -d "${TMPDIR:-/tmp}/security-watch.XXXXXX") || exit 1
trap 'rm -rf "$tmp"' EXIT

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

"$lsof" +c 0 -nP -iTCP -sTCP:LISTEN 2>/dev/null | normalize tcp > "$tmp/tcp"
"$lsof" +c 0 -nP -iUDP 2>/dev/null | normalize udp > "$tmp/udp"
sort -u "$tmp/tcp" "$tmp/udp" > "$tmp/listeners"
# The weekly scan reads this to rank findings that also listen.
cp "$tmp/listeners" "$state_dir/listeners.txt"

{
  # 1. The app firewall still blocks incoming connections for every Skydive copy.
  IFS=: read -r -a bins <<< "$skydive_bins"
  for bin in "${bins[@]}"; do
    if [ ! -e "$bin" ]; then
      echo "check firewall-skydive $bin: n/a (absent)"
    elif "$socketfilterfw" --getappblocked "$bin" 2>&1 | grep -q "is blocked"; then
      echo "check firewall-skydive $bin: ok"
    else
      echo "check firewall-skydive $bin: FAIL (incoming not blocked)"
    fi
  done
  # 2. Codex Computer Use stays off: no process, no socket (checked by name only).
  if "$pgrep" -x SkyComputerUseService > /dev/null 2>&1; then
    echo "check computer-use-process: FAIL (SkyComputerUseService running)"
  else
    echo "check computer-use-process: ok"
  fi
  if [ -e "$cua_sock" ]; then
    echo "check computer-use-socket: FAIL ($cua_sock present)"
  else
    echo "check computer-use-socket: ok"
  fi
  # 3. No OpenAI or CUA authorization plugin in the login window.
  found=$(ls -1 "$plugins_dir" 2>/dev/null | grep -iE 'openai|sky|cua' | tr '\n' ' ')
  if [ -n "$found" ]; then
    echo "check security-agent-plugins: FAIL ($found)"
  else
    echo "check security-agent-plugins: ok"
  fi
  # 4. The ChatGPT version, so a self-update explains a new finding.
  version=$("$plistbuddy" -c "Print :CFBundleShortVersionString" "$chatgpt_app/Contents/Info.plist" 2>/dev/null || echo absent)
  echo "info chatgpt-version: $version"
  # Monthly results, written by the mSCP daemon and the KnockKnock agent.
  for summary in "$monthly_dir/mscp-latest.summary" "$state_dir/knockknock-latest.summary"; do
    [ -r "$summary" ] && echo "info $(head -n 1 "$summary")"
  done
} > "$tmp/checks"

cat "$tmp/listeners" "$tmp/checks" > "$tmp/state"

body="$tmp/body"
if [ ! -f "$state_dir/state.txt" ]; then
  summary="Security watch baseline recorded on $(hostname -s)"
  { echo "First run of the daily security watch (VID-859). From now on a row comes only when this changes."; echo; grep ' FAIL ' "$tmp/checks"; echo; cat "$tmp/state"; } > "$body"
elif ! cmp -s "$state_dir/state.txt" "$tmp/state"; then
  summary="Security watch: change on $(hostname -s)"
  {
    echo "The daily security watch (VID-859) saw a change since the last run."
    echo
    echo "Failing checks now:"
    grep ' FAIL ' "$tmp/checks" || echo "(none)"
    echo
    echo "Listeners beyond loopback that are new:"
    diff "$state_dir/state.txt" "$tmp/state" | awk '/^> (tcp|udp) / && $4 != "loopback" {print substr($0, 3)}' | grep . || echo "(none)"
    echo
    echo "Full diff (< before, > now):"
    diff "$state_dir/state.txt" "$tmp/state"
  } > "$body"
else
  date -u +%FT%TZ > "$state_dir/last-run"
  exit 0
fi

# Save the new state only once the row went out, so a failed delivery is
# retried on the next run.
if "$notify" "$summary" "$body"; then
  cp "$tmp/state" "$state_dir/state.txt"
  date -u +%FT%TZ > "$state_dir/last-run"
else
  echo "security-watch: notify failed; state not saved, will retry next run" >&2
  exit 1
fi
