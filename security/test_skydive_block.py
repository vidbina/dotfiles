import contextlib
import io
import json
import tempfile
import unittest
from pathlib import Path

import common
import skydive_block
from testsupport import write_stub

# A fake socketfilterfw: fix/entries.json maps an entry key to the path it was
# first added with and whether it blocks, fix/calls logs every call, and
# fix/stuck makes --blockapp do nothing. With fix/shared, every path has one
# key, as copies with the same code signature do on the real firewall: --add
# on a second copy updates the first copy's entry (keeping its path) and
# resets it to Allow. --blockapp and --getappblocked look entries up by path,
# so for the second copy they find nothing (VID-859, 12-26 and 12-27).
FIREWALL_STUB = """
state = fix / "entries.json"
entries = json.loads(state.read_text()) if state.exists() else {}
with (fix / "calls").open("a") as log:
    log.write(" ".join(args) + "\\n")
by_path = {e["path"]: e for e in entries.values()}
if args[0] == "--listapps":
    print(f"Total number of apps = {len(entries)} ")
    for n, e in enumerate(entries.values(), start=1):
        print(f"{n} : {e['path']} ")
        print("             (" + ("Block" if e["blocked"] else "Allow") + " incoming connections)")
elif args[0] == "--getappblocked":
    blocked = args[1] in by_path and by_path[args[1]]["blocked"]
    print(f"The application {args[1]} is " + ("blocked" if blocked else "permitted"))
elif args[0] == "--add":
    key = "com.openai.sky.dive" if (fix / "shared").exists() else args[1]
    entries.setdefault(key, {"path": args[1]})["blocked"] = False
elif args[0] == "--blockapp" and not (fix / "stuck").exists() and args[1] in by_path:
    by_path[args[1]]["blocked"] = True
state.write_text(json.dumps(entries))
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
        self.assertEqual(self.calls(), ["--listapps"])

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
            f"skydive-block {other}: blocked (shares the firewall entry of {self.present})",
        ])
        calls = self.calls()
        last_add = max(i for i, c in enumerate(calls) if c.startswith("--add"))
        first_block = min(i for i, c in enumerate(calls) if c.startswith("--blockapp"))
        self.assertLess(last_add, first_block)
        self.assertEqual(calls[-1], "--listapps")

    def test_a_copy_without_its_own_entry_is_not_reported_failed(self):
        # 12-27: the shared entry was blocked under the ~/.codex path, the
        # ChatGPT path read "permitted", and the switch printed FAILED for it.
        (self.fix / "shared").write_text("")
        other = self.second_copy()
        self.run_main(str(self.present), other)
        code, lines = self.run_main(str(self.present), other)
        self.assertEqual(code, 0)
        self.assertNotIn("FAILED", "\n".join(lines))
        self.assertEqual(lines[1], f"skydive-block {other}: blocked (shares the firewall entry of {self.present})")

    def test_a_shared_entry_that_stays_allowed_fails_every_copy(self):
        (self.fix / "shared").write_text("")
        (self.fix / "stuck").write_text("")
        other = self.second_copy()
        code, lines = self.run_main(str(self.present), other)
        self.assertEqual(code, 1)
        self.assertTrue(all("FAILED" in line for line in lines))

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

    def test_helper_run_blocks_the_helper_despite_a_blocked_skydive(self):
        # 01-02 (VID-887): the switch runs once for Skydive and once for
        # SkydiveHelper, which has a signature of its own. Skydive's blocking
        # entry must not make the helper run skip the helper.
        self.run_main(str(self.present))
        helper = self.root / "Skydive.app/Contents/SharedSupport/SkydiveHelper.app/Contents/MacOS/SkydiveHelper"
        helper.parent.mkdir(parents=True)
        helper.write_text("")
        (self.fix / "calls").unlink()
        code, lines = self.run_main(str(helper))
        self.assertEqual(code, 0)
        self.assertEqual(lines, [f"skydive-block {helper}: blocked"])
        self.assertIn(f"--add {helper}", self.calls())
        self.assertIn(f"--blockapp {helper}", self.calls())
        entries = common.listapps_entries(
            "\n".join(f"1 : {e['path']}\n  (" + ("Block" if e["blocked"] else "Allow") + " incoming connections)"
                      for e in json.loads((self.fix / "entries.json").read_text()).values()))
        self.assertEqual(entries, {str(self.present): True, str(helper): True})

    def test_nothing_present_is_a_quiet_success(self):
        code, lines = self.run_main(self.absent)
        self.assertEqual(code, 0)
        self.assertEqual(lines, [f"skydive-block {self.absent}: absent, skipped"])
        self.assertEqual(self.calls(), [])


# The shape of real `socketfilterfw --listapps` output (12-27), with a
# placeholder home folder.
LISTAPPS = """\
Total number of apps = 3
1 : /usr/libexec/rapportd
             (Allow incoming connections)
2 : /Users/me/.codex/skydive/Skydive.app/Contents/MacOS/Skydive
             (Block incoming connections)
3 : /Applications/Some App.app/Contents/MacOS/Some App
             (Allow incoming connections)
"""
CODEX = "/Users/me/.codex/skydive/Skydive.app/Contents/MacOS/Skydive"
CHATGPT = "/Applications/ChatGPT.app/Contents/Resources/Skydive.app/Contents/MacOS/Skydive"


class ListApps(unittest.TestCase):
    def test_parses_paths_and_block_state(self):
        self.assertEqual(common.listapps_entries(LISTAPPS), {
            "/usr/libexec/rapportd": False,
            CODEX: True,
            "/Applications/Some App.app/Contents/MacOS/Some App": False,
        })

    def test_no_output_is_no_entries(self):
        self.assertEqual(common.listapps_entries(""), {})

    def test_a_copy_without_an_entry_is_covered_by_a_blocking_copy(self):
        entries = common.listapps_entries(LISTAPPS)
        self.assertEqual(common.blocking_entries([CODEX, CHATGPT], entries), {CODEX: CODEX, CHATGPT: CODEX})

    def test_a_copy_whose_own_entry_allows_is_not_covered(self):
        entries = {CODEX: True, CHATGPT: False}
        self.assertEqual(common.blocking_entries([CODEX, CHATGPT], entries), {CODEX: CODEX, CHATGPT: None})

    def test_nothing_blocking_covers_nothing(self):
        self.assertEqual(common.blocking_entries([CHATGPT], {CODEX: True}), {CHATGPT: None})


if __name__ == "__main__":
    unittest.main()
