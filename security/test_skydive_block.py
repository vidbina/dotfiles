import contextlib
import io
import json
import tempfile
import unittest
from pathlib import Path

import skydive_block
from testsupport import write_stub

# A fake socketfilterfw: fix/blocked.json lists the blocked entries, fix/calls
# logs every call, and fix/stuck makes --blockapp do nothing. With fix/shared,
# every path is one entry, as copies with the same code signature are on the
# real firewall; --add resets an entry to Allow, as the real one does (VID-859).
FIREWALL_STUB = """
state = fix / "blocked.json"
blocked = set(json.loads(state.read_text())) if state.exists() else set()
with (fix / "calls").open("a") as log:
    log.write(" ".join(args) + "\\n")
entry = "com.openai.sky.dive" if (fix / "shared").exists() else args[-1]
if args[0] == "--getappblocked":
    print(f"The application {args[1]} is " + ("blocked" if entry in blocked else "permitted"))
elif args[0] == "--add":
    blocked.discard(entry)
elif args[0] == "--blockapp" and not (fix / "stuck").exists():
    blocked.add(entry)
state.write_text(json.dumps(sorted(blocked)))
"""


class SkydiveBlock(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = self.root = Path(self.tmp.name)
        (root / "bin").mkdir()
        self.fix = root / "fix"
        self.fix.mkdir()
        self.env = {"SOCKETFILTERFW": write_stub(root / "bin", "socketfilterfw", FIREWALL_STUB)}
        self.present = root / "Skydive.app/Contents/MacOS/Skydive"
        self.present.parent.mkdir(parents=True)
        self.present.write_text("")
        self.absent = str(root / "ChatGPT.app/Contents/Resources/Skydive.app/Contents/MacOS/Skydive")

    def tearDown(self):
        self.tmp.cleanup()

    def run_main(self, *paths):
        err = io.StringIO()
        with contextlib.redirect_stderr(err):
            code = skydive_block.main(list(paths), self.env)
        return code, err.getvalue().splitlines()

    def calls(self):
        path = self.fix / "calls"
        return path.read_text().splitlines() if path.exists() else []

    def test_blocks_a_present_copy_and_skips_a_missing_one(self):
        code, lines = self.run_main(str(self.present), self.absent)
        self.assertEqual(code, 0)
        self.assertEqual(lines, [
            f"skydive-block {self.present}: blocked",
            f"skydive-block {self.absent}: absent, skipped",
        ])
        self.assertIn(f"--add {self.present}", self.calls())
        self.assertIn(f"--blockapp {self.present}", self.calls())
        self.assertFalse(any(self.absent in call for call in self.calls()))

    def test_second_switch_changes_nothing(self):
        self.run_main(str(self.present))
        (self.fix / "calls").unlink()
        _, lines = self.run_main(str(self.present))
        self.assertEqual(lines, [f"skydive-block {self.present}: already blocked"])
        self.assertEqual(self.calls(), [f"--getappblocked {self.present}"])

    def second_copy(self):
        other = self.root / "ChatGPT.app/Contents/Resources/Skydive.app/Contents/MacOS/Skydive"
        other.parent.mkdir(parents=True)
        other.write_text("")
        return str(other)

    def test_copies_sharing_one_entry_are_all_added_before_any_block(self):
        # 12-26: blocking the first copy, then adding the second, left both allowed.
        (self.fix / "shared").write_text("")
        other = self.second_copy()
        code, lines = self.run_main(str(self.present), other)
        self.assertEqual(code, 0)
        self.assertEqual(lines, [
            f"skydive-block {self.present}: blocked",
            f"skydive-block {other}: blocked",
        ])
        calls = self.calls()
        last_add = max(i for i, c in enumerate(calls) if c.startswith("--add"))
        first_block = min(i for i, c in enumerate(calls) if c.startswith("--blockapp"))
        self.assertLess(last_add, first_block)
        self.assertEqual(calls[-2:], [f"--getappblocked {self.present}", f"--getappblocked {other}"])

    def test_one_blocked_copy_of_a_shared_entry_is_not_enough(self):
        # A first copy blocked alone reads blocked; the second, once added,
        # would reset it. Only all copies blocked counts as nothing to do.
        self.run_main(str(self.present))
        (self.fix / "calls").unlink()
        other = self.second_copy()
        code, lines = self.run_main(str(self.present), other)
        self.assertEqual(code, 0)
        self.assertEqual(lines[1], f"skydive-block {other}: blocked")
        self.assertIn(f"--add {other}", self.calls())

    def test_a_block_that_does_not_take_prints_failed_and_exits_nonzero(self):
        (self.fix / "stuck").write_text("")
        code, lines = self.run_main(str(self.present))
        self.assertEqual(code, 1)
        self.assertIn("FAILED (still allowed", lines[0])

    def test_one_failed_copy_fails_the_run_but_every_copy_is_reported(self):
        (self.fix / "stuck").write_text("")
        other = self.second_copy()
        missing = str(self.root / "elsewhere/Skydive.app/Contents/MacOS/Skydive")
        code, lines = self.run_main(str(self.present), other, missing)
        self.assertEqual(code, 1)
        self.assertEqual(len(lines), 3)
        self.assertTrue(all("FAILED" in line for line in lines[:2]))
        self.assertEqual(lines[2], f"skydive-block {missing}: absent, skipped")

    def test_a_missing_firewall_tool_prints_failed_and_exits_nonzero(self):
        self.env["SOCKETFILTERFW"] = str(self.root / "no-such-tool")
        code, lines = self.run_main(str(self.present))
        self.assertEqual(code, 1)
        self.assertIn("FAILED", lines[0])

    def test_nothing_present_is_a_quiet_success(self):
        code, lines = self.run_main(self.absent)
        self.assertEqual(code, 0)
        self.assertEqual(lines, [f"skydive-block {self.absent}: absent, skipped"])
        self.assertEqual(self.calls(), [])


if __name__ == "__main__":
    unittest.main()
