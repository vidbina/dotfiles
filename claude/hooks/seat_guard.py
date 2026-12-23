#!/usr/bin/env python3
"""Claude Code PreToolUse guard: who may take screenshots and who may chime.

Wired in claude/settings.json; documented in README.org ("Seat guard").
Tests: claude/hooks/test_seat_guard.py.

  Screenshots (VID-799): advisor-lead@kernel gets a prompt on every capture,
    except one exact command (VID-846, below); every other session, including
    plain sessions without an OpenRig seat, is refused without a prompt.
  One prompt-free capture (VID-846): advisor-lead@kernel's exact
    ADVISOR_CAPTURE_COMMAND gets no decision from this guard, so its seat's
    exact allow rule can run it without a prompt. The owner chose this on
    2026-12-23, for captures the owner asks for in chat.
  Chimes (VID-767): operator-agent@kernel may chime; every other OpenRig seat
    is refused. Plain sessions (no OPENRIG_SESSION_NAME) may chime.
  Calendar writes (VID-850): only time-tracker@admin syncs the worklog, so
    every other OpenRig seat is refused Google Calendar event writes
    (create, update, delete). Reads stay open. Plain sessions may write.

The seat comes from OPENRIG_SESSION_NAME in the Claude process's environment,
which OpenRig sets when it launches a seat. A tool call can't change it.
This matches command text; it is not a sandbox. See README.org for its limits.

Standard library only, so it runs on any python3 without installs.
"""

import json
import os
import re
import sys
from typing import Any, Dict, NamedTuple, Optional

SCREENSHOT_SEAT = "advisor-lead@kernel"
CHIME_SEAT = "operator-agent@kernel"
# The one seat that turns worklog heartbeats into calendar events (VID-850).
# worklog.py's `mark` checks the same name.
CALENDAR_SEAT = "time-tracker@admin"

# Google Calendar tools that write events, by any connector's prefix
# (mcp__claude_ai_Google_Calendar__create_event and the like). Without case.
CALENDAR_WRITE_RE = re.compile(r"google_?calendar.*__(create|update|delete)_events?$", re.IGNORECASE)

# The one capture SCREENSHOT_SEAT may run without a prompt (VID-846). It must
# match exactly, character for character: no other flag, path, prefix or
# chained command. advisor-lead's rules carry the same string as an exact
# Bash(...) allow, with no trailing *; without that rule it still prompts.
ADVISOR_CAPTURE_PATH = "/Users/vidbina/.openrig/workspace/kernel/screen-capture/latest.png"
ADVISOR_CAPTURE_COMMAND = f"screencapture -x {ADVISOR_CAPTURE_PATH}"

# Bash commands that capture the screen. SCREEN_CMD_RE is matched without case
# (macOS runs ScreenCapture as screencapture): screencapture by any path,
# ffmpeg's avfoundation input (screen or camera) and the peekaboo CLI.
# A "name character" is a letter, digit, underscore or hyphen, so
# screencapturekit-notes is not screencapture.
SCREEN_CMD_RE = re.compile(
    r"(^|[^\w-])screencapture([^\w-]|$)"
    r"|-f\s+avfoundation"
    r"|(^|[^\w-])peekaboo(\s|$)",
    re.IGNORECASE,
)

# The capture APIs as called from python, swift, osascript or JXA. With case.
SCREEN_API_RE = re.compile(
    r"CGWindowListCreateImage|CGDisplayCreateImage|CGDisplayStream"
    r"|SCScreenshotManager|SCStream|ScreenCaptureKit"
)

# Bash commands that chime: afplay or say in command position (start, after
# ; & | ( or a backtick, optionally behind sudo/exec/command/nohup/env),
# and osascript beep or say.
CHIME_RE = re.compile(
    r"(^|[;&|(`])\s*((sudo|exec|command|nohup|env)\s+)*(/usr/bin/)?(afplay|say)(\s|$)"
    r"|osascript.*(beep|[\W_]say\s)"
)

# MCP tools (or a tool's "action") that capture the screen or a browser tab.
# Matched without case against the tool name and the action, each on its own:
# a tool named ..._zoom (computer-use) or an action "zoom" (claude-in-chrome).
SCREEN_MCP_RE = re.compile(
    r"screenshot|screen_?capture|capture_?screen|gif_creator|(^| |__)zoom$",
    re.IGNORECASE,
)

SCREENSHOT_ASK_REASON = "Screenshot: the owner approves each one (VID-799)."
SCREENSHOT_DENY_REASON = (
    f"Only {SCREENSHOT_SEAT} may take screenshots, "
    "and only with the owner's approval each time (VID-799)."
)
CHIME_DENY_REASON = (
    f"Only {CHIME_SEAT} chimes. "
    f"Flag owner blocks with a queue row to {CHIME_SEAT} or in your own pane."
)
CALENDAR_DENY_REASON = (
    f"Only {CALENDAR_SEAT} writes calendar events: it syncs the worklog for "
    "every rig (VID-850). Heartbeats still record locally; leave the sync to admin."
)


class Kind(NamedTuple):
    """What a tool call does, as far as the guard can tell."""

    screenshot: bool
    chime: bool


class Decision(NamedTuple):
    """A permission decision: "ask" or "deny", and the reason shown."""

    permission: str
    reason: str


def _text(value: Any) -> str:
    """A JSON field as text, the way `jq -r '.x // ""'` prints it."""
    if value is None or value is False:
        return ""
    if isinstance(value, str):
        return value
    return json.dumps(value)


def _any_line(pattern: "re.Pattern[str]", text: str) -> bool:
    """Search each line on its own, as grep does, so ^ and $ mean line ends."""
    return any(pattern.search(line) for line in text.split("\n"))


def is_screenshot_command(command: str) -> bool:
    return _any_line(SCREEN_CMD_RE, command) or _any_line(SCREEN_API_RE, command)


def is_chime_command(command: str) -> bool:
    return _any_line(CHIME_RE, command)


def is_screenshot_mcp(tool_name: str, action: str) -> bool:
    # The bash hook matched "<tool name> <action>" as one string, so with no
    # action the trailing space hid mcp__computer-use__zoom. Matching each
    # part on its own fixes that.
    return _any_line(SCREEN_MCP_RE, tool_name) or _any_line(SCREEN_MCP_RE, action)


def classify(tool_name: str, tool_input: Dict[str, Any]) -> Kind:
    """Say whether a tool call takes a screenshot, chimes, both or neither."""
    if tool_name == "Bash":
        command = _text(tool_input.get("command"))
        return Kind(is_screenshot_command(command), is_chime_command(command))
    if tool_name == "PushNotification":
        return Kind(screenshot=False, chime=True)
    if tool_name.startswith(("mcp__plugin_figma_", "mcp__figma")):
        # Figma's screenshot tools render design nodes on Figma's side, not this screen.
        return Kind(screenshot=False, chime=False)
    if tool_name.startswith("mcp__peekaboo__"):
        return Kind(screenshot=True, chime=False)
    if tool_name.startswith("mcp__"):
        action = _text(tool_input.get("action"))
        return Kind(is_screenshot_mcp(tool_name, action), chime=False)
    return Kind(screenshot=False, chime=False)


def is_advisor_capture(tool_name: str, tool_input: Dict[str, Any]) -> bool:
    """Whether a call is exactly the one prompt-free capture (VID-846)."""
    return tool_name == "Bash" and tool_input.get("command") == ADVISOR_CAPTURE_COMMAND


def is_calendar_write(tool_name: str) -> bool:
    """Whether a tool call writes a Google Calendar event (VID-850)."""
    return bool(CALENDAR_WRITE_RE.search(tool_name))


def decide(seat: str, tool_name: str, tool_input: Dict[str, Any]) -> Optional[Decision]:
    """The guard's decision for one call, or None to leave it to Claude Code.

    seat is OPENRIG_SESSION_NAME, or "" in a plain session.
    """
    if is_calendar_write(tool_name) and seat and seat != CALENDAR_SEAT:
        return Decision("deny", CALENDAR_DENY_REASON)
    kind = classify(tool_name, tool_input)
    if kind.screenshot:
        if seat == SCREENSHOT_SEAT and is_advisor_capture(tool_name, tool_input):
            return None
        if seat == SCREENSHOT_SEAT:
            return Decision("ask", SCREENSHOT_ASK_REASON)
        return Decision("deny", SCREENSHOT_DENY_REASON)
    if kind.chime and seat and seat != CHIME_SEAT:
        return Decision("deny", CHIME_DENY_REASON)
    return None


def hook_response(decision: Decision) -> str:
    """The PreToolUse hook output for a decision, as one line of JSON."""
    return json.dumps(
        {
            "hookSpecificOutput": {
                "hookEventName": "PreToolUse",
                "permissionDecision": decision.permission,
                "permissionDecisionReason": decision.reason,
            }
        },
        separators=(",", ":"),
        ensure_ascii=False,
    )


def main() -> int:
    """Read the hook payload from stdin and print a decision, if any.

    Unreadable input prints nothing and exits 0, so Claude Code carries on.
    """
    try:
        payload = json.load(sys.stdin)
    except ValueError:
        return 0
    if not isinstance(payload, dict):
        return 0
    tool_name = _text(payload.get("tool_name"))
    tool_input = payload.get("tool_input")
    if not isinstance(tool_input, dict):
        tool_input = {}
    decision = decide(os.environ.get("OPENRIG_SESSION_NAME", ""), tool_name, tool_input)
    if decision is not None:
        print(hook_response(decision))
    return 0


if __name__ == "__main__":
    sys.exit(main())
