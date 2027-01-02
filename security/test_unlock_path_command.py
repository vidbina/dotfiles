"""Tests for the security-unlock-path command (VID-887).

unlock-path.nix puts security-unlock-path on PATH. These tests build it with
the flake's own pinned nixpkgs (offline, from the local store) and check that
it runs unlock_path.py from the very store folder the security-watch daily
job runs, as the evaluated nix-darwin configuration says. So the owner's
command always matches the switched system, whatever ~/.dotfiles has checked
out. They also run it, against stub tools, to show that accept still refuses
without a terminal. They skip where nix is missing, as in CI's hook-tests job.
"""

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from testsupport import write_stub

HERE = Path(__file__).resolve().parent
ROOT = HERE.parent
COMMAND = "security-unlock-path"


def nix(*args: str) -> str:
    result = subprocess.run(["nix", *args], capture_output=True, text=True, check=True)
    return result.stdout.strip()


def build_command() -> Path:
    """The wrapper as home-manager installs it, built from the flake's copy."""
    expr = (
        f'let flake = builtins.getFlake "{ROOT}"; '
        "pkgs = flake.inputs.nixpkgs.legacyPackages.${builtins.currentSystem}; "
        'in builtins.head (import "${flake}/security/unlock-path.nix" { inherit pkgs; }).home.packages'
    )
    out = nix("build", "--offline", "--impure", "--no-link", "--print-out-paths", "--expr", expr)
    return Path(out) / "bin" / COMMAND


def daily_job_script() -> Path:
    """The script the security-watch-daily agent runs, from the nix-darwin config."""
    expr = (
        f'let c = (builtins.getFlake "{ROOT}").darwinConfigurations; '
        "in builtins.elemAt c.${builtins.head (builtins.attrNames c)}"
        ".config.launchd.user.agents.security-watch-daily.serviceConfig.ProgramArguments 1"
    )
    return Path(nix("eval", "--raw", "--offline", "--impure", "--expr", expr))


def exec_target(wrapper_text: str) -> Path:
    match = re.search(r'^exec \S+/bin/python3 (\S+/unlock_path\.py) "\$@"$', wrapper_text, re.M)
    if not match:
        raise AssertionError(f"no exec line in:\n{wrapper_text}")
    return Path(match.group(1))


@unittest.skipUnless(shutil.which("nix"), "nix not on PATH")
class UnlockPathCommand(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.command = build_command()
        cls.target = exec_target(cls.command.read_text())
        cls.jobs_folder = daily_job_script().parent

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        root = Path(self.tmp.name)
        (root / "bin").mkdir()
        (root / "plugins").mkdir()
        self.state = root / "state"
        # Stub tools only: the command reads nothing real here.
        self.env = {
            "PATH": "/usr/bin:/bin",
            "HOME": str(root),
            "SECURITY_WATCH_STATE": str(self.state),
            "SECURITY": write_stub(root / "bin", "security", "sys.exit(1)"),
            "UNLOCK_RIGHTS": "system.login.screensaver",
            "PLUGINS_DIR": str(root / "plugins"),
            "CUA_SOCK_DIR": str(root / "absent"),
        }

    def tearDown(self):
        self.tmp.cleanup()

    def run_command(self, *args):
        return subprocess.run([str(self.command), *args], env=self.env,
                              stdin=subprocess.DEVNULL, capture_output=True, text=True)

    def test_runs_the_script_from_the_daily_jobs_store_folder(self):
        self.assertEqual(self.target, self.jobs_folder / "unlock_path.py")
        self.assertTrue(str(self.target).startswith("/nix/store/"))
        self.assertTrue(self.target.is_file())

    def test_without_arguments_it_prints_usage(self):
        result = self.run_command()
        self.assertEqual(result.returncode, 2)
        self.assertIn(f"usage: {COMMAND} show | accept", result.stdout)

    def test_show_reads_and_records_nothing(self):
        result = self.run_command("show")
        self.assertEqual(result.returncode, 0)
        self.assertIn("baseline: missing", result.stdout)
        self.assertFalse((self.state / "unlock-baseline.json").exists())

    def test_accept_without_a_terminal_is_refused(self):
        result = self.run_command("accept")
        self.assertEqual(result.returncode, 2)
        self.assertIn("refused", result.stdout)
        self.assertFalse((self.state / "unlock-baseline.json").exists())


if __name__ == "__main__":
    unittest.main()
