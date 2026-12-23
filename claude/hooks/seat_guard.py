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
  Chimes (VID-767, VID-843): operator-agent@kernel may chime. A lead seat
    (session name ending in -lead@<rig>, so its member id is "lead") may run
    exactly one command, afplay on Glass.aiff, outside 22:00-08:00 Berlin.
    Every other OpenRig seat is refused. Plain sessions (no
    OPENRIG_SESSION_NAME) may chime.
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
from datetime import datetime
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

# Leads get one sound of their own, distinct from the operator's Hero.aiff, so
# the owner can tell a lead waiting on them from the operator (VID-843).
# OpenRig names a seat <pod>-<member>@<rig>, so a session whose part before
# the @ ends in "-lead" is the member "lead". "dev-leader@x" or "lead-x@y" are not.
LEAD_SEAT_RE = re.compile(r"^[a-z0-9][a-z0-9-]*-lead@[a-z0-9][a-z0-9-]*$")
LEAD_SOUND = "/System/Library/Sounds/Glass.aiff"
LEAD_CHIME_COMMANDS = {f"afplay {LEAD_SOUND}", f"/usr/bin/afplay {LEAD_SOUND}"}
# No chimes at night: 22:00 up to 08:00, Berlin time.
NIGHT_TZ = "Europe/Berlin"
NIGHT_START_HOUR = 22
NIGHT_END_HOUR = 8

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
# ; & | ( or a backtick, optionally behind sudo/exec/command/nohup/env or the
# shell keywords do/then/else, so a loop body counts), and osascript beep or say.
CHIME_RE = re.compile(
    r"(^|[;&|(`])\s*((sudo|exec|command|nohup|env|do|then|else)\s+)*(/usr/bin/)?(afplay|say)(\s|$)"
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
    f"Only {CHIME_SEAT} and leads chime. "
    "Flag owner blocks with a queue row to your lead or in your own pane."
)
LEAD_CHIME_DENY_REASON = (
    f"A lead may only run `afplay {LEAD_SOUND}`, once per new owner block "
    "(VID-843). Other sounds, say and notifications are refused."
)
NIGHT_DENY_REASON = (
    "No chimes 22:00-08:00 Berlin. Leave the owner a queue row; "
    "they'll see it in the morning (VID-843)."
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


def is_lead_seat(seat: str) -> bool:
    return bool(LEAD_SEAT_RE.match(seat))


def is_night(now: Optional[datetime] = None) -> bool:
    """Whether it is 22:00-08:00 in Berlin. Unknown time zone counts as night."""
    if now is None:
        try:
            from zoneinfo import ZoneInfo

            now = datetime.now(ZoneInfo(NIGHT_TZ))
        except Exception:
            return True
    return now.hour >= NIGHT_START_HOUR or now.hour < NIGHT_END_HOUR


def decide(
    seat: str,
    tool_name: str,
    tool_input: Dict[str, Any],
    now: Optional[datetime] = None,
) -> Optional[Decision]:
    """The guard's decision for one call, or None to leave it to Claude Code.

    seat is OPENRIG_SESSION_NAME, or "" in a plain session. now is Berlin
    time, for tests; by default the guard reads the clock.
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
    if not kind.chime or not seat or seat == CHIME_SEAT:
        return None
    if is_lead_seat(seat):
        command = _text(tool_input.get("command")).strip() if tool_name == "Bash" else ""
        if command not in LEAD_CHIME_COMMANDS:
            return Decision("deny", LEAD_CHIME_DENY_REASON)
        if is_night(now):
            return Decision("deny", NIGHT_DENY_REASON)
        return None
    return Decision("deny", CHIME_DENY_REASON)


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
