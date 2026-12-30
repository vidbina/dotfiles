#!/usr/bin/env bash
# rigawake: keep the Mac awake through Amphetamine while rig work is pending
# (VID-842). Tangled from README.org; edit it there.
set -euo pipefail

state_file="$HOME/.openrig/rigawake-state.json"
# How far Amphetamine's remaining time may drift from what our state file
# predicts before the session no longer counts as ours.
tolerance=90
# How long caffeinate keeps holding after an extend's new session starts
# (VID-883).
bridge_seconds="${RIGAWAKE_BRIDGE_SECONDS:-30}"
[[ "$bridge_seconds" =~ ^[0-9]+$ ]] || bridge_seconds=30
bridge_pid=""

usage() {
  cat <<'EOF'
usage: rigawake status
       rigawake hold <minutes> [--reason <text>]
       rigawake release
       rigawake auto

Keep the Mac awake through Amphetamine while rig work is pending.

  status   Say whether a session is active, how long it has left and
           whether rigawake started it.
  hold     Make sure a session runs at least <minutes> from now. A shorter
           session of ours is replaced with a longer one; nothing is ever
           shortened. A session someone else started is never ended: if it
           already covers the hold nothing changes, and if it doesn't the
           gap is reported and rigawake exits 0.
  release  End the session if rigawake started it; leave any other alone.
  auto     Hold or release once, from what rig work is pending (VID-871).
           A launchd agent runs it every five minutes.

What rigawake starts is recorded in ~/.openrig/rigawake-state.json.
Unlike rignap, rigawake may run inside an OpenRig seat: the kernel runs it.
It never touches pmset or sudo.

Exit codes: 0 done (including "not covered"), 2 usage, 3 Amphetamine not
running, 4 Automation permission denied, 5 other Amphetamine error.
EOF
}

die() { echo "rigawake: $2" >&2; exit "$1"; }

# Run one AppleScript line and print its result; map the known failures.
amph() {
  local out err rc=0
  err=$(mktemp)
  out=$(osascript -e "$1" 2>"$err") || rc=$?
  if [ "$rc" -ne 0 ]; then
    local msg
    msg=$(cat "$err")
    rm -f "$err"
    if [[ "$msg" == *"-1743"* || "$msg" == *"Not authorized"* ]]; then
      die 4 "macOS denied Automation access to Amphetamine. Allow it in System Settings > Privacy & Security > Automation for the app running rigawake."
    fi
    die 5 "Amphetamine returned an error: $msg"
  fi
  rm -f "$err"
  printf '%s\n' "$out"
}

require_running() {
  # "is running" never launches the app; "tell application" would.
  local running
  running=$(amph 'application "Amphetamine" is running')
  if [ "$running" != "true" ]; then
    die 3 "Amphetamine isn't running. Open it (it's in the App Store apps) and try again."
  fi
}

remaining() { amph 'tell application "Amphetamine" to session time remaining'; }

now() { date +%s; }

# Ours when the state file predicts the remaining time within the tolerance.
is_ours() {
  local left="$1" started duration expected
  [ -f "$state_file" ] || return 1
  started=$(jq -r '.started_epoch // empty' "$state_file" 2>/dev/null || true)
  duration=$(jq -r '.duration // empty' "$state_file" 2>/dev/null || true)
  [[ "$started" =~ ^[0-9]+$ && "$duration" =~ ^[0-9]+$ ]] || return 1
  [ "$left" -gt 0 ] || return 1
  expected=$((started + duration * 60 - $(now)))
  local diff=$((left - expected))
  [ "${diff#-}" -le "$tolerance" ]
}

# A state file that no longer matches the session is stale: drop it.
forget_if_stale() {
  local left="$1"
  if [ -f "$state_file" ] && ! is_ours "$left"; then
    rm -f "$state_file"
  fi
}

start_ours() {
  local minutes="$1" reason="$2" ts
  amph "tell application \"Amphetamine\" to start new session with options {duration:$minutes, interval:minutes, displaySleepAllowed:true}" >/dev/null
  mkdir -p "$(dirname "$state_file")"
  ts=$(now)
  jq -n --arg at "$(date -u +%Y-%m-%dT%H:%M:%SZ)" \
    --argjson epoch "$ts" --argjson duration "$minutes" --arg reason "$reason" \
    '{started_at: $at, started_epoch: $epoch, duration: $duration, reason: $reason}' >"$state_file.tmp"
  mv "$state_file.tmp" "$state_file"
}

# Hold an idle-sleep assertion of our own while Amphetamine swaps sessions.
bridge_start() {
  caffeinate -i -t $((bridge_seconds + 60)) &
  bridge_pid=$!
  trap bridge_end EXIT
  # caffeinate takes its assertion as it starts; give it that moment.
  sleep 1
}

bridge_end() {
  if [ -n "$bridge_pid" ]; then
    kill "$bridge_pid" 2>/dev/null || true
    wait "$bridge_pid" 2>/dev/null || true
    bridge_pid=""
  fi
}

describe() {
  local left="$1"
  case "$left" in
    -3) echo "no session" ;;
    -2) echo "a session tied to an app or a clock time" ;;
    -1) echo "a Trigger session" ;;
    0) echo "a session with no end" ;;
    *) echo "a session with ${left}s left" ;;
  esac
}

cmd_status() {
  require_running
  local left
  left=$(remaining)
  if [ "$left" = "-3" ]; then
    forget_if_stale "$left"
    echo "active: no"
    return 0
  fi
  echo "active: yes"
  if [ "$left" -gt 0 ]; then echo "seconds left: $left"; else echo "kind: $(describe "$left")"; fi
  if is_ours "$left"; then
    echo "owner: rigawake ($(jq -r '.reason' "$state_file"))"
  else
    forget_if_stale "$left"
    echo "owner: not rigawake (left alone)"
  fi
}

cmd_hold() {
  local minutes="" reason=""
  while [ $# -gt 0 ]; do
    case "$1" in
      --reason) [ $# -ge 2 ] || die 2 "--reason needs a value"; reason="$2"; shift 2 ;;
      --reason=*) reason="${1#--reason=}"; shift ;;
      -*) die 2 "unknown option: $1" ;;
      *) [ -z "$minutes" ] || die 2 "one duration only"; minutes="$1"; shift ;;
    esac
  done
  [[ "$minutes" =~ ^[1-9][0-9]*$ ]] || die 2 "hold needs a whole number of minutes, e.g. rigawake hold 30 --reason ci"
  [ -n "$reason" ] || reason="unspecified"
  local want=$((minutes * 60))

  require_running
  local left
  left=$(remaining)

  if [ "$left" = "-3" ]; then
    start_ours "$minutes" "$reason"
    echo "Started a ${minutes}m session ($reason)."
    return 0
  fi
  if [ "$left" = "0" ]; then
    forget_if_stale "$left"
    echo "Covered: $(describe "$left") is active; nothing changed."
    return 0
  fi
  if [ "$left" -lt 0 ]; then
    forget_if_stale "$left"
    echo "Not covered: $(describe "$left") is active and its end is unknown. It isn't rigawake's, so it stays."
    return 0
  fi
  if is_ours "$left"; then
    if [ "$left" -ge "$want" ]; then
      echo "Covered: our session has ${left}s left; nothing changed."
      return 0
    fi
    # "start new session" releases the old assertion before the new one
    # holds: bridge that gap with caffeinate (VID-883).
    bridge_start
    start_ours "$minutes" "$reason"
    sleep "$bridge_seconds"
    bridge_end
    echo "Extended: replaced our session (${left}s left) with a ${minutes}m one ($reason)."
    return 0
  fi
  forget_if_stale "$left"
  if [ "$left" -ge "$want" ]; then
    echo "Covered: a session rigawake didn't start has ${left}s left; nothing changed."
  else
    echo "Not covered: a session rigawake didn't start ends in ${left}s, short of ${want}s. It stays (owner_session = leave)."
  fi
}

cmd_release() {
  require_running
  local left
  left=$(remaining)
  if [ "$left" != "-3" ] && is_ours "$left"; then
    amph 'tell application "Amphetamine" to end session' >/dev/null
    rm -f "$state_file"
    echo "Released: ended rigawake's session."
    return 0
  fi
  forget_if_stale "$left"
  if [ "$left" = "-3" ]; then
    echo "Nothing to release: no session is active."
  else
    echo "Nothing to release: the active session isn't rigawake's, so it stays."
  fi
}

case "${1:-}" in
  status) shift; [ $# -eq 0 ] || die 2 "status takes no arguments"; cmd_status ;;
  hold) shift; cmd_hold "$@" ;;
  release) shift; [ $# -eq 0 ] || die 2 "release takes no arguments"; cmd_release ;;
  # rigawake-auto is on PATH through this package's runtimeInputs.
  auto) shift; exec rigawake-auto "$@" ;;
  -h|--help|help) usage ;;
  "") usage >&2; exit 2 ;;
  *) echo "rigawake: unknown command: $1" >&2; usage >&2; exit 2 ;;
esac
