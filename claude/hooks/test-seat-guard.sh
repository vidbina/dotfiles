#!/bin/bash
# Fixture tests for seat-guard.sh. Runs the guard with a seat name and a
# PreToolUse payload and checks the decision: ask, deny or none (no output).
# Nothing is executed: the guard only reads the JSON.
# Usage: claude/hooks/test-seat-guard.sh
set -u
here=$(cd "$(dirname "$0")" && pwd)
guard="$here/seat-guard.sh"
pass=0
fail=0

# check <seat or "-" for none> <expected> <payload JSON> <label>
check() {
  seat=$1 want=$2 payload=$3 label=$4
  if [ "$seat" = "-" ]; then
    out=$(printf '%s' "$payload" | env -u OPENRIG_SESSION_NAME "$guard")
  else
    out=$(printf '%s' "$payload" | OPENRIG_SESSION_NAME="$seat" "$guard")
  fi
  got=$(printf '%s' "$out" | jq -r '.hookSpecificOutput.permissionDecision // "none"' 2>/dev/null)
  [ -z "$got" ] && got=none
  if [ "$got" = "$want" ]; then
    pass=$((pass + 1))
    printf 'ok    %-5s %-24s %s\n' "$got" "$seat" "$label"
  else
    fail=$((fail + 1))
    printf 'FAIL  want %s got %s  %-24s %s\n' "$want" "$got" "$seat" "$label"
  fi
}

bash_payload() { jq -cn --arg c "$1" '{tool_name: "Bash", tool_input: {command: $c}}'; }
tool_payload() { jq -cn --arg t "$1" --arg a "$2" '{tool_name: $t, tool_input: {action: $a}}'; }

ADV=advisor-lead@kernel
OP=operator-agent@kernel
DEV=dev-builder@dotfiles

echo "# Screenshots (VID-799)"
check "$ADV" ask  "$(bash_payload 'screencapture -x /tmp/advisor-screen/shot.png')" "advisor: screencapture"
check "$ADV" ask  "$(bash_payload '/usr/sbin/screencapture -x -D1 /tmp/s.png')"     "advisor: /usr/sbin path"
check "$DEV" deny "$(bash_payload 'screencapture -x /tmp/s.png')"                   "other seat: screencapture"
check "$DEV" deny "$(bash_payload '/usr/sbin/screencapture /tmp/s.png')"            "other seat: /usr/sbin path"
check "$OP"  deny "$(bash_payload 'screencapture -x /tmp/s.png')"                   "operator: screencapture"
check -      deny "$(bash_payload 'screencapture -x /tmp/s.png')"                   "plain session: screencapture"
check "$DEV" deny "$(bash_payload "osascript -e 'do shell script \"screencapture -x /tmp/s.png\"'")" "other seat: osascript shell-out"
check "$DEV" deny "$(bash_payload "python3 -c 'import Quartz; Quartz.CGWindowListCreateImage(0,1,0,0)'")" "other seat: python Quartz API"
check "$DEV" deny "$(bash_payload 'swift shot.swift # uses SCScreenshotManager')"   "other seat: ScreenCaptureKit"
check "$DEV" deny "$(bash_payload 'osascript -l JavaScript -e "ObjC.import(\"CoreGraphics\"); $.CGDisplayCreateImage(1)"')" "other seat: JXA CoreGraphics"
check "$DEV" deny "$(bash_payload 'ffmpeg -f avfoundation -i "1" out.mp4')"         "other seat: ffmpeg avfoundation"
check "$DEV" deny "$(bash_payload 'peekaboo image --mode screen')"                  "other seat: peekaboo CLI"
check "$DEV" deny "$(tool_payload mcp__computer-use__screenshot '')"                "other seat: computer-use screenshot"
check "$DEV" deny "$(tool_payload mcp__claude-in-chrome__computer screenshot)"      "other seat: chrome computer screenshot"
check "$DEV" deny "$(tool_payload mcp__peekaboo__see '')"                           "other seat: peekaboo MCP"
check "$ADV" ask  "$(tool_payload mcp__computer-use__screenshot '')"                "advisor: computer-use screenshot"
check "$DEV" none "$(tool_payload mcp__claude-in-chrome__computer left_click)"      "other seat: chrome click (not a capture)"
check "$DEV" none "$(tool_payload mcp__plugin_figma_figma__get_screenshot '')"      "other seat: Figma node render"
check "$DEV" none "$(bash_payload 'git status --short')"                            "other seat: ordinary command"
check "$ADV" none "$(bash_payload 'herdr space list')"                              "advisor: ordinary command"
check "$DEV" none "$(bash_payload 'grep -rn screencapturekit-notes docs/')"         "other seat: word inside a longer name"

echo
echo "# Chimes (VID-767)"
check "$OP"  none "$(bash_payload 'afplay /System/Library/Sounds/Hero.aiff')"        "operator: afplay Hero"
check "$OP"  none "$(jq -cn '{tool_name: "PushNotification", tool_input: {}}')"     "operator: PushNotification"
check "$DEV" deny "$(bash_payload 'afplay /System/Library/Sounds/Hero.aiff')"        "other seat: afplay"
check "$DEV" deny "$(bash_payload 'make test && /usr/bin/afplay /System/Library/Sounds/Glass.aiff')" "other seat: afplay after &&"
check "$DEV" deny "$(bash_payload 'say "build done"')"                              "other seat: say"
check "$DEV" deny "$(bash_payload "osascript -e 'beep 2'")"                         "other seat: osascript beep"
check "$DEV" deny "$(jq -cn '{tool_name: "PushNotification", tool_input: {}}')"     "other seat: PushNotification"
check "$ADV" deny "$(bash_payload 'afplay /System/Library/Sounds/Hero.aiff')"        "advisor: afplay"
check -      none "$(bash_payload 'afplay /System/Library/Sounds/Hero.aiff')"        "plain session: afplay"
check -      none "$(jq -cn '{tool_name: "PushNotification", tool_input: {}}')"     "plain session: PushNotification"
check "$DEV" none "$(bash_payload 'echo "they say it works"')"                      "other seat: say inside an argument"
check "$DEV" none "$(bash_payload 'grep -rn afplay README.org')"                    "other seat: afplay as a search term"

echo
echo "$pass passed, $fail failed"
[ "$fail" -eq 0 ]
