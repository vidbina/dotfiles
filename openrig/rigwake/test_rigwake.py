"""Tests for rigwake.py (VID-752, VID-741, VID-857).

A fake `rig` records every call and the environment it was given; a temp
HOME stands in for ~/.openrig. Nothing here starts a daemon, reads the real
token or touches ~/.openrig.
"""

import io
import json
import os
import stat
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import rigwake  # noqa: E402


class FakeRig:
    """Answers `rig daemon status`, `rig ps --json` and records the rest.

    up: a list of daemon states, one per status call (last one repeats).
    ps: a list of running-rig lists, one per `rig ps` call (last repeats).
    """

    def __init__(self, up, ps=None, start_code=0):
        self.up = list(up)
        self.ps = list(ps or [[]])
        self.start_code = start_code
        self.calls = []
        self.envs = []

    def _next(self, seq):
        return seq.pop(0) if len(seq) > 1 else seq[0]

    def __call__(self, args, **kwargs):
        self.calls.append(list(args))
        self.envs.append(kwargs.get("env"))
        tail = args[1:]
        if tail == ["daemon", "status"]:
            text = "Daemon running on port 7433\n" if self._next(self.up) \
                else "Daemon not running\n"
            return subprocess.CompletedProcess(args, 0, stdout=text)
        if tail == ["ps", "--json"]:
            rows = [{"name": n, "status": "running"} for n in self._next(self.ps)]
            rows.append({"name": "zzz", "status": "stopped"})
            return subprocess.CompletedProcess(args, 0, stdout=json.dumps(rows))
        if tail[:2] == ["daemon", "start"]:
            return subprocess.CompletedProcess(args, self.start_code)
        return subprocess.CompletedProcess(args, 0)

    def commands(self):
        """Every call but the status/ps reads, as 'rig ...' strings."""
        return [" ".join(["rig", *c[1:]]) for c in self.calls
                if c[1:] not in (["daemon", "status"], ["ps", "--json"])]

    def start_env(self):
        for call, env in zip(self.calls, self.envs):
            if call[1:3] == ["daemon", "start"]:
                return call, env
        return None, None


class Base(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.home = os.path.join(tmp.name, "home")
        os.makedirs(os.path.join(self.home, ".openrig"))
        bindir = os.path.join(tmp.name, "bin")
        os.mkdir(bindir)
        self.rig_bin = os.path.join(bindir, "rig")
        with open(self.rig_bin, "w") as f:
            f.write("#!/bin/sh\nexit 0\n")
        os.chmod(self.rig_bin, 0o755)
        self.clean_path = f"{tmp.name}/nothing-here:{bindir}"
        self.env = {"HOME": self.home, "USER": "owner", "LOGNAME": "owner",
                    "SHELL": "/bin/zsh", "TMPDIR": "/tmp/owner",
                    "LANG": "en_GB.UTF-8", "SECRET_FROM_THE_SHELL": "leak",
                    "PATH": "/somewhere/else"}
        self.answers = []

    def p(self, *parts):
        return os.path.join(self.home, ".openrig", *parts)

    def ask(self, prompt):
        if not self.answers:
            raise EOFError
        return self.answers.pop(0)

    def run_main(self, args, fake, env=None):
        out, err = io.StringIO(), io.StringIO()
        code = rigwake.main([f"--path={self.clean_path}", *args],
                            env=dict(self.env if env is None else env),
                            run=fake, out=out, err=err, ask=self.ask)
        return code, out.getvalue(), err.getvalue()

    def write_state(self, rigs):
        with open(self.p("rignap-state.json"), "w") as f:
            json.dump({"rigs": rigs}, f)

    def write_token(self, value="a" * 64, mode=0o600):
        path = self.p("terminal-token")
        with open(path, "w") as f:
            f.write(value + "\n")
        os.chmod(path, mode)
        return path


class Arguments(Base):
    def test_help(self):
        code, out, _ = self.run_main(["--help"], FakeRig([False]))
        self.assertEqual(code, 0)
        self.assertIn("usage: rigwake", out)

    def test_unknown_argument(self):
        code, _, err = self.run_main(["--bogus"], FakeRig([False]))
        self.assertEqual(code, 2)
        self.assertIn("unknown argument: --bogus", err)

    def test_refuses_inside_a_seat(self):
        fake = FakeRig([False])
        env = dict(self.env, OPENRIG_NODE_ID="node-1")
        code, _, err = self.run_main(["--yes"], fake, env=env)
        self.assertEqual(code, 1)
        self.assertIn("OpenRig seat", err)
        self.assertEqual(fake.calls, [])


class Token(Base):
    def ctx(self, uid=None):
        return rigwake.Ctx(self.env, self.clean_path, out=io.StringIO(),
                           err=io.StringIO(), uid=uid)

    def test_mints_a_600_file_without_printing_it(self):
        ctx = self.ctx()
        rigwake.mint_token(ctx)
        path = self.p("terminal-token")
        self.assertEqual(stat.S_IMODE(os.lstat(path).st_mode), 0o600)
        with open(path) as f:
            token = f.read().strip()
        self.assertRegex(token, r"^[0-9a-f]{64}$")
        self.assertNotIn(token, ctx.out.getvalue() + ctx.err.getvalue())
        self.assertIn("Minted a daemon token", ctx.out.getvalue())

    def test_an_existing_token_is_kept(self):
        self.write_token("b" * 64)
        rigwake.mint_token(self.ctx())
        self.assertEqual(rigwake.read_token(self.ctx()), "b" * 64)

    def test_a_dangling_symlink_is_not_written_through(self):
        target = os.path.join(self.home, "elsewhere")
        os.symlink(target, self.p("terminal-token"))
        rigwake.mint_token(self.ctx())
        self.assertFalse(os.path.exists(target))

    def test_a_symlinked_token_is_refused(self):
        real = os.path.join(self.home, "real-token")
        with open(real, "w") as f:
            f.write("c" * 64)
        os.chmod(real, 0o600)
        os.symlink(real, self.p("terminal-token"))
        self.assertIsNone(rigwake.read_token(self.ctx()))

    def test_a_token_owned_by_someone_else_is_refused(self):
        self.write_token()
        self.assertIsNone(rigwake.read_token(self.ctx(uid=os.getuid() + 1)))

    def test_a_readable_token_is_refused(self):
        self.write_token(mode=0o644)
        self.assertIsNone(rigwake.read_token(self.ctx()))

    def test_an_empty_token_is_refused(self):
        path = self.p("terminal-token")
        open(path, "w").close()
        os.chmod(path, 0o600)
        self.assertIsNone(rigwake.read_token(self.ctx()))

    def test_a_folder_at_the_token_path_is_refused(self):
        os.mkdir(self.p("terminal-token"))
        self.assertIsNone(rigwake.read_token(self.ctx()))


class StartDaemon(Base):
    LISTED = {"HOME", "USER", "LOGNAME", "SHELL", "TMPDIR", "LANG", "PATH",
              "OPENRIG_COMPACTION_OUT_ROOT"}

    def start(self, fake=None):
        fake = fake or FakeRig([False, True])
        code, out, err = self.run_main(["--daemon-only", "--yes"], fake)
        call, env = fake.start_env()
        return code, out, err, call, env

    def test_only_the_listed_variables_plus_tokens(self):
        token = "d" * 64
        self.write_token(token)
        code, out, err, call, env = self.start()
        self.assertEqual(code, 0)
        self.assertEqual(set(env), self.LISTED | set(rigwake.TOKEN_NAMES))
        self.assertNotIn("SECRET_FROM_THE_SHELL", env)
        self.assertEqual(env["PATH"], self.clean_path)
        self.assertEqual(env["TMPDIR"], "/tmp/owner")
        self.assertEqual(env["OPENRIG_COMPACTION_OUT_ROOT"],
                         self.p("private", "compaction-restore"))
        for name in rigwake.TOKEN_NAMES:
            self.assertEqual(env[name], token)
        self.assertNotIn(token, " ".join(call))
        self.assertNotIn(token, out + err)

    def test_without_a_usable_token_the_daemon_starts_without_tokens(self):
        self.write_token(mode=0o644)
        code, _, err, _, env = self.start()
        self.assertEqual(code, 0)
        self.assertEqual(set(env), self.LISTED)
        self.assertIn("starting the daemon without tokens", err)

    def test_a_missing_token_is_minted_then_used(self):
        _, _, _, _, env = self.start()
        with open(self.p("terminal-token")) as f:
            minted = f.read().strip()
        self.assertEqual(env["OPENRIG_AUTH_BEARER_TOKEN"], minted)

    def test_rig_comes_from_the_clean_path(self):
        _, _, _, call, _ = self.start()
        self.assertEqual(call[0], self.rig_bin)

    def test_rigwake_path_overrides_the_clean_path(self):
        env = dict(self.env, RIGWAKE_PATH="/nowhere")
        fake = FakeRig([False])
        code, _, err = self.run_main(["--daemon-only", "--yes"], fake, env=env)
        self.assertEqual(code, 1)
        self.assertIn("no rig found on /nowhere", err)

    def test_defaults_fill_missing_variables(self):
        env = {"HOME": self.home}
        fake = FakeRig([False, True])
        self.run_main(["--daemon-only", "--yes"], fake, env=env)
        _, daemon_env = fake.start_env()
        self.assertEqual(daemon_env["SHELL"], "/bin/zsh")
        self.assertEqual(daemon_env["TMPDIR"], "/tmp")
        self.assertEqual(daemon_env["LANG"], "en_US.UTF-8")
        self.assertTrue(daemon_env["USER"])

    def test_the_private_folder_is_made_700(self):
        self.start()
        self.assertEqual(stat.S_IMODE(os.stat(self.p("private")).st_mode), 0o700)


class DaemonOnly(Base):
    def test_already_running_does_nothing(self):
        fake = FakeRig([True])
        code, out, _ = self.run_main(["--daemon-only"], fake)
        self.assertEqual(code, 0)
        self.assertIn("already running", out)
        self.assertEqual(fake.commands(), [])

    def test_starts_only_the_daemon(self):
        fake = FakeRig([False, True])
        code, out, _ = self.run_main(["--daemon-only", "--yes"], fake)
        self.assertEqual(code, 0)
        self.assertEqual(fake.commands(), ["rig daemon start"])
        self.assertIn("Daemon running.", out)

    def test_asks_first_and_stops_on_no(self):
        self.answers = ["n"]
        fake = FakeRig([False])
        code, out, _ = self.run_main(["--daemon-only"], fake)
        self.assertEqual(code, 1)
        self.assertIn("Nothing started.", out)
        self.assertEqual(fake.commands(), [])

    def test_a_daemon_that_does_not_come_up_fails(self):
        fake = FakeRig([False], start_code=1)
        code, _, err = self.run_main(["--daemon-only", "--yes"], fake)
        self.assertEqual(code, 1)
        self.assertIn("isn't running", err)


class Wake(Base):
    def test_daemon_up_and_no_nap_does_nothing(self):
        fake = FakeRig([True])
        code, out, _ = self.run_main([], fake)
        self.assertEqual(code, 0)
        self.assertIn("nothing to do", out)
        self.assertEqual(fake.commands(), [])

    def test_everything_already_running_removes_the_state(self):
        self.write_state(["kernel", "dotfiles"])
        fake = FakeRig([True], ps=[["kernel", "dotfiles"]])
        code, _, _ = self.run_main([], fake)
        self.assertEqual(code, 0)
        self.assertFalse(os.path.exists(self.p("rignap-state.json")))
        self.assertEqual(fake.commands(), [])

    def test_full_restore_in_order(self):
        self.write_state(["kernel", "dotfiles", "blog"])
        fake = FakeRig([False, True], ps=[[], [], ["kernel", "dotfiles", "blog"]])
        code, out, _ = self.run_main(["--yes"], fake)
        self.assertEqual(code, 0)
        self.assertEqual(fake.commands(), [
            "rig daemon start --wait-for-kernel",
            "rig start --rigs dotfiles blog",
            "rig up kernel --existing",
            "rig terminal open --all",
            "rig terminal open saved:kernel --window",
        ])
        self.assertIn("Awake: kernel dotfiles blog.", out)
        self.assertFalse(os.path.exists(self.p("rignap-state.json")))

    def test_no_state_and_daemon_down_falls_back_to_start_last(self):
        fake = FakeRig([False, True], ps=[["kernel"]])
        code, out, _ = self.run_main(["--yes"], fake)
        self.assertEqual(code, 0)
        self.assertIn("rig start --last", fake.commands())
        self.assertNotIn("rig up kernel --existing", fake.commands())
        self.assertIn("Running: kernel", out)

    def test_a_rig_still_down_keeps_the_state(self):
        self.write_state(["kernel", "dotfiles"])
        fake = FakeRig([True], ps=[["kernel"]])
        code, _, err = self.run_main(["--yes"], fake)
        self.assertEqual(code, 1)
        self.assertIn("Still down: dotfiles", err)
        self.assertTrue(os.path.exists(self.p("rignap-state.json")))

    def test_asks_before_changing_anything(self):
        self.write_state(["dotfiles"])
        self.answers = ["no"]
        fake = FakeRig([True], ps=[[]])
        code, out, _ = self.run_main([], fake)
        self.assertEqual(code, 1)
        self.assertIn("Nothing started.", out)
        self.assertEqual(fake.commands(), [])

    def test_a_failing_rig_command_is_reported_and_the_run_goes_on(self):
        self.write_state(["dotfiles"])

        class Flaky(FakeRig):
            def __call__(self, args, **kwargs):
                done = super().__call__(args, **kwargs)
                if args[1:3] == ["terminal", "open"]:
                    return subprocess.CompletedProcess(args, 1)
                return done

        fake = Flaky([True], ps=[[], [], ["dotfiles"]])
        code, _, err = self.run_main(["--yes"], fake)
        self.assertEqual(code, 0)
        self.assertIn("rig terminal open --all reported a problem", err)

    def test_an_unreadable_state_file_stops(self):
        with open(self.p("rignap-state.json"), "w") as f:
            f.write("not json")
        code, _, err = self.run_main(["--yes"], FakeRig([True]))
        self.assertEqual(code, 1)
        self.assertIn("unreadable", err)


if __name__ == "__main__":
    unittest.main()
