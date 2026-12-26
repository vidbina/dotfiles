"""Tests for rigfit. Every tmux call is faked: seats share the live server."""

import io
import subprocess
import unittest

import rigfit

SOCKET = "/private/tmp/tmux-501/openrig"
ENV = {"TMUX": f"{SOCKET},4242,3", "TMUX_PANE": "%17"}


class FakeTmux:
    """Records each tmux argv and answers display-message with the sizes given."""

    def __init__(self, sizes=("120x30", "238x61"), fail_on=None, raise_oserror=False):
        self.calls = []
        self.sizes = list(sizes)
        self.fail_on = fail_on
        self.raise_oserror = raise_oserror

    def __call__(self, argv, capture_output, text):
        if self.raise_oserror:
            raise FileNotFoundError("tmux")
        self.calls.append(argv)
        command = argv[3]
        if command == self.fail_on:
            return subprocess.CompletedProcess(argv, 1, "", "no such window\n")
        if command == "display-message":
            size = self.sizes.pop(0)
            return subprocess.CompletedProcess(argv, 0, f"@9\trigs-dev-builder:0\t{size}\n", "")
        return subprocess.CompletedProcess(argv, 0, "", "")

    def commands(self):
        return [call[3:] for call in self.calls]


def run_main(argv=(), env=ENV, fake=None):
    fake = fake or FakeTmux()
    out, err = io.StringIO(), io.StringIO()
    code = rigfit.main(list(argv), env, run=fake, out=out, err=err)
    return code, out.getvalue(), err.getvalue(), fake


class Environment(unittest.TestCase):
    def test_socket_is_the_first_field_of_tmux(self):
        self.assertEqual(rigfit.socket_path(f"{SOCKET},4242,3"), SOCKET)

    def test_outside_tmux_fails_clearly_and_runs_nothing(self):
        for env in ({}, {"TMUX_PANE": "%17"}, {"TMUX": f"{SOCKET},1,0"}, {"TMUX": "", "TMUX_PANE": ""}):
            with self.subTest(env=env):
                code, out, err, fake = run_main(env=env)
                self.assertEqual(code, 1)
                self.assertEqual(out, "")
                self.assertIn("not inside tmux", err)
                self.assertEqual(fake.calls, [])

    def test_a_pane_id_must_look_like_one(self):
        with self.assertRaises(rigfit.RigfitError):
            rigfit.pane_id("dev-builder")


class Fit(unittest.TestCase):
    def test_every_call_uses_the_inherited_socket(self):
        _, _, _, fake = run_main()
        for call in fake.calls:
            self.assertEqual(call[:3], ["tmux", "-S", SOCKET])

    def test_fits_first_then_unsets_on_the_callers_window_only(self):
        _, _, _, fake = run_main()
        self.assertEqual(fake.commands(), [
            ["display-message", "-p", "-t", "%17", rigfit.WINDOW_FORMAT],
            ["resize-window", "-A", "-t", "@9"],
            ["set-option", "-w", "-u", "-t", "@9", "window-size"],
            ["display-message", "-p", "-t", "@9", rigfit.WINDOW_FORMAT],
        ])

    def test_the_unset_comes_after_the_resize(self):
        # resize-window sets window-size to manual itself, so unsetting first
        # would leave the window pinned again.
        _, _, _, fake = run_main()
        names = [command[0] for command in fake.commands()]
        self.assertLess(names.index("resize-window"), names.index("set-option"))

    def test_never_server_wide_and_never_by_session_name(self):
        _, _, _, fake = run_main()
        for command in fake.commands():
            self.assertNotIn(command[0], ("kill-server", "kill-session"))
            self.assertNotIn("-g", command)
            self.assertNotIn("-a", command)
            target = command[command.index("-t") + 1]
            self.assertIn(target[0], "%@")

    def test_prints_one_line_with_the_size_before_and_after(self):
        code, out, err, _ = run_main()
        self.assertEqual(code, 0)
        self.assertEqual(err, "")
        self.assertEqual(out, "rigfit: rigs-dev-builder:0 (@9) 120x30 -> 238x61\n")


class Failures(unittest.TestCase):
    def test_a_failing_tmux_command_stops_and_reports(self):
        code, out, err, fake = run_main(fake=FakeTmux(fail_on="resize-window"))
        self.assertEqual(code, 1)
        self.assertEqual(out, "")
        self.assertIn("tmux resize-window failed: no such window", err)
        self.assertNotIn("set-option", [command[0] for command in fake.commands()])

    def test_missing_tmux_binary(self):
        code, _, err, _ = run_main(fake=FakeTmux(raise_oserror=True))
        self.assertEqual(code, 1)
        self.assertIn("cannot run tmux", err)

    def test_garbled_display_output(self):
        def run(argv, capture_output, text):
            return subprocess.CompletedProcess(argv, 0, "nonsense\n", "")

        code, _, err, _ = run_main(fake=run)
        self.assertEqual(code, 1)
        self.assertIn("unexpected tmux output", err)


class Arguments(unittest.TestCase):
    def test_help(self):
        code, out, _, fake = run_main(argv=["--help"])
        self.assertEqual(code, 0)
        self.assertIn("usage: rigfit", out)
        self.assertEqual(fake.calls, [])

    def test_takes_no_arguments_so_there_is_no_all(self):
        code, _, err, fake = run_main(argv=["--all"])
        self.assertEqual(code, 2)
        self.assertIn("usage: rigfit", err)
        self.assertEqual(fake.calls, [])


if __name__ == "__main__":
    unittest.main()
