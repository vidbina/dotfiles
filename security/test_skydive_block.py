import contextlib
import io
import json
import tempfile
import unittest
from pathlib import Path

import skydive_block
from testsupport import write_stub

# A fake socketfilterfw: fix/blocked.json lists the blocked paths, fix/calls
# logs every call, and fix/stuck makes --blockapp do nothing.
FIREWALL_STUB = """
state = fix / "blocked.json"
blocked = set(json.loads(state.read_text())) if state.exists() else set()
with (fix / "calls").open("a") as log:
    log.write(" ".join(args) + "\\n")
if args[0] == "--getappblocked":
    print(f"The application {args[1]} is " + ("blocked" if args[1] in blocked else "permitted"))
elif args[0] == "--blockapp" and not (fix / "stuck").exists():
    blocked.add(args[1])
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

    def test_a_block_that_does_not_take_never_fails_the_switch(self):
        (self.fix / "stuck").write_text("")
        code, lines = self.run_main(str(self.present))
        self.assertEqual(code, 0)
        self.assertIn("FAILED (still not blocked", lines[0])

    def test_a_missing_firewall_tool_never_fails_the_switch(self):
        self.env["SOCKETFILTERFW"] = str(self.root / "no-such-tool")
        code, lines = self.run_main(str(self.present))
        self.assertEqual(code, 0)
        self.assertIn("FAILED", lines[0])


if __name__ == "__main__":
    unittest.main()
