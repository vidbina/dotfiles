#!/bin/bash
# Claude Code PreToolUse guard: who may take screenshots and who may chime.
# Wired in claude/settings.json; documented in README.org ("Seat guard").
#
#   Screenshots (VID-799): advisor-lead@kernel gets a prompt on every capture;
#     every other session, including plain sessions without an OpenRig seat,
#     is refused without a prompt.
#   Chimes (VID-767): operator-agent@kernel may chime; every other OpenRig seat
#     is refused. Plain sessions (no OPENRIG_SESSION_NAME) may chime.
#
# The seat comes from OPENRIG_SESSION_NAME in the Claude process's environment,
# which OpenRig sets when it launches a seat. A tool call can't change it.
# This matches command text; it is not a sandbox. See README.org for its limits.
set -u

SCREENSHOT_SEAT="advisor-lead@kernel"
CHIME_SEAT="operator-agent@kernel"

# Bash commands that capture the screen. SCREEN_CMD_RE is matched without case
# (macOS runs ScreenCapture as screencapture): screencapture by any path,
# ffmpeg's avfoundation input (screen or camera) and the peekaboo CLI.
# SCREEN_API_RE is matched with case: the capture APIs as called from
# python, swift, osascript or JXA.
SCREEN_CMD_RE='(^|[^[:alnum:]_-])screencapture([^[:alnum:]_-]|$)|-f[[:space:]]+avfoundation|(^|[^[:alnum:]_-])peekaboo([[:space:]]|$)'
SCREEN_API_RE='CGWindowListCreateImage|CGDisplayCreateImage|CGDisplayStream|SCScreenshotManager|SCStream|ScreenCaptureKit'

# Bash commands that chime: afplay or say in command position (start, after
# ; & | ( or a backtick, optionally behind sudo/exec/command/nohup/env),
# and osascript beep or say.
CHIME_RE='(^|[;&|(`])[[:space:]]*((sudo|exec|command|nohup|env)[[:space:]]+)*(/usr/bin/)?(afplay|say)([[:space:]]|$)|osascript.*(beep|[^[:alnum:]]say[[:space:]])'

# MCP tools (or a tool's "action") that capture the screen or a browser tab.
SCREEN_MCP_RE='screenshot|screen_?capture|capture_?screen|gif_creator|(^| )zoom$'

input=$(cat)
tool=$(printf '%s' "$input" | jq -r '.tool_name // ""' 2>/dev/null) || exit 0
seat=${OPENRIG_SESSION_NAME:-}

decide() {
  jq -cn --arg d "$1" --arg r "$2" \
    '{hookSpecificOutput: {hookEventName: "PreToolUse", permissionDecision: $d, permissionDecisionReason: $r}}'
  exit 0
}

screenshot=no
chime=no
case "$tool" in
  Bash)
    cmd=$(printf '%s' "$input" | jq -r '.tool_input.command // ""')
    printf '%s' "$cmd" | grep -qiE "$SCREEN_CMD_RE" && screenshot=yes
    printf '%s' "$cmd" | grep -qE "$SCREEN_API_RE" && screenshot=yes
    printf '%s' "$cmd" | grep -qE "$CHIME_RE" && chime=yes
    ;;
  PushNotification)
    chime=yes
    ;;
  mcp__plugin_figma_* | mcp__figma*)
    # Figma's screenshot tools render design nodes on Figma's side, not this screen.
    ;;
  mcp__peekaboo__*)
    screenshot=yes
    ;;
  mcp__*)
    action=$(printf '%s' "$input" | jq -r '.tool_input.action // ""')
    printf '%s %s' "$tool" "$action" | grep -qiE "$SCREEN_MCP_RE" && screenshot=yes
    ;;
esac

if [ "$screenshot" = yes ]; then
  if [ "$seat" = "$SCREENSHOT_SEAT" ]; then
    decide ask "Screenshot: the owner approves each one (VID-799)."
  fi
  decide deny "Only $SCREENSHOT_SEAT may take screenshots, and only with the owner's approval each time (VID-799)."
fi

if [ "$chime" = yes ] && [ -n "$seat" ] && [ "$seat" != "$CHIME_SEAT" ]; then
  decide deny "Only $CHIME_SEAT chimes. Flag owner blocks with a queue row to $CHIME_SEAT or in your own pane."
fi

exit 0
