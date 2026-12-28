#!/usr/bin/env python3
"""Find Homebrew cask apps that went missing from disk, and reinstall them (VID-806).

Homebrew remembers a cask as installed even after its app is deleted from
/Applications, so `brew bundle` (and with it a nix-darwin switch) sees nothing
to do. This check closes that gap. For every cask the darwin config declares
and Homebrew lists as installed, it reads the cask's app artifacts from
`brew info --cask --json=v2`. If an app is not on disk, it prints a loud
MISSING line and runs `brew reinstall --cask`. If a reinstall fails, or the app
is still missing afterwards, it exits nonzero.

Usage (run as the user, not root; `make nix-darwin-switch` runs it after the switch):
  scripts/brew_app_check.py --flake .#<host>    casks from the darwin config
  scripts/brew_app_check.py --casks a b c       casks named directly
  ... --report-only                             report, don't reinstall (exit 1 if missing)

Standard library only. Tests: scripts/test_brew_app_check.py.
"""

import argparse
import json
import os
import subprocess
import sys
from typing import Any, Callable, Dict, Iterable, List, NamedTuple, Optional, Sequence

DEFAULT_APPDIR = "/Applications"

# A command runner: argv in, (exit code, stdout) out. Injected in tests.
Runner = Callable[[Sequence[str]], "Result"]


class Result(NamedTuple):
    code: int
    stdout: str


class Missing(NamedTuple):
    """A declared, installed cask with an app that isn't on disk."""

    token: str  # full token, e.g. docker/tap/sbx, as brew reinstall wants it
    path: str


# --- Pure functions ---------------------------------------------------------


def app_paths(cask: Dict[str, Any], appdir: str = DEFAULT_APPDIR) -> List[str]:
    """Where a cask's apps live on disk, from its brew info JSON.

    Current Homebrew gives each artifact a resolved absolute "target". Without
    one, an app goes to appdir, under its explicit target name if it has one,
    else under its source's file name.
    """
    paths = []
    for artifact in cask.get("artifacts") or []:
        if not isinstance(artifact, dict) or "app" not in artifact:
            continue
        resolved = artifact.get("target")
        if isinstance(resolved, str) and resolved:
            paths.append(resolved)
            continue
        spec = artifact["app"] or []
        source = spec[0] if spec and isinstance(spec[0], str) else ""
        options = next((item for item in spec[1:] if isinstance(item, dict)), {})
        name = options.get("target") or os.path.basename(source.rstrip("/"))
        if not name:
            continue
        name = os.path.expanduser(name)
        paths.append(name if os.path.isabs(name) else os.path.join(appdir, name))
    return paths


def find_missing(
    casks: Iterable[Dict[str, Any]],
    exists: Callable[[str], bool] = os.path.exists,
    appdir: str = DEFAULT_APPDIR,
) -> List[Missing]:
    """Installed casks whose apps aren't on disk. Casks Homebrew doesn't
    list as installed are left to brew bundle, which installs them."""
    missing = []
    for cask in casks:
        if not cask.get("installed"):
            continue
        token = cask.get("full_token") or cask.get("token") or ""
        for path in app_paths(cask, appdir):
            if not exists(path):
                missing.append(Missing(token, path))
    return missing


def tokens_to_reinstall(missing: Iterable[Missing]) -> List[str]:
    """Each token once, in first-seen order: one reinstall restores all its apps."""
    seen: List[str] = []
    for item in missing:
        if item.token not in seen:
            seen.append(item.token)
    return seen


def parse_cask_names(nix_json: str) -> List[str]:
    """Cask names from `nix eval --json ...homebrew.casks` (a list of entries or names)."""
    names = []
    for entry in json.loads(nix_json):
        name = entry.get("name") if isinstance(entry, dict) else entry
        if isinstance(name, str) and name:
            names.append(name)
    return names


# --- Effects -----------------------------------------------------------------


def run(argv: Sequence[str]) -> Result:
    """Run a command, letting its stderr through to the terminal."""
    try:
        proc = subprocess.run(list(argv), stdout=subprocess.PIPE, text=True, check=False)
    except OSError as error:
        print(f"brew-app-check: cannot run {argv[0]}: {error}", file=sys.stderr)
        return Result(127, "")
    return Result(proc.returncode, proc.stdout)


def declared_casks(flake: str, runner: Runner) -> Optional[List[str]]:
    result = runner(
        ["nix", "eval", "--json", f"{flake_attr(flake)}.config.homebrew.casks"]
    )
    if result.code != 0:
        return None
    return parse_cask_names(result.stdout)


def flake_attr(flake: str) -> str:
    """.#host → .#darwinConfigurations.host"""
    ref, _, host = flake.partition("#")
    return f"{ref}#darwinConfigurations.{host}"


def cask_info(names: Sequence[str], runner: Runner) -> Optional[List[Dict[str, Any]]]:
    result = runner(["brew", "info", "--cask", "--json=v2", *names])
    if result.code != 0:
        return None
    return json.loads(result.stdout).get("casks", [])


def check(
    names: Sequence[str],
    runner: Runner = run,
    exists: Callable[[str], bool] = os.path.exists,
    out=sys.stdout,
    repair: bool = True,
) -> int:
    """Check the named casks, reinstall what's missing, and return the exit code.

    With repair=False it only reports, and any missing app makes it exit 1.
    """
    if not names:
        print("brew-app-check: no casks declared; nothing to check.", file=out)
        return 0
    casks = cask_info(names, runner)
    if casks is None:
        print("❌ brew-app-check: `brew info` failed, so apps could NOT be checked.", file=out)
        return 2
    missing = find_missing(casks, exists)
    if not missing:
        installed = sum(1 for cask in casks if cask.get("installed"))
        print(f"✅ brew-app-check: the apps of all {installed} installed casks are on disk.", file=out)
        return 0
    action = "reinstalling" if repair else "run `brew reinstall --cask` to repair"
    for item in missing:
        print(f"🚨 MISSING: {item.path} (cask {item.token}) is not on disk; {action}.", file=out)
    if not repair:
        return 1
    failed = []
    for token in tokens_to_reinstall(missing):
        result = runner(["brew", "reinstall", "--cask", token])
        still_missing = [m.path for m in missing if m.token == token and not exists(m.path)]
        if result.code != 0 or still_missing:
            failed.append(token)
            print(f"❌ REINSTALL FAILED: cask {token} (exit {result.code}).", file=out)
        else:
            print(f"✅ Reinstalled cask {token}.", file=out)
    if failed:
        print(f"❌ brew-app-check: {len(failed)} cask(s) still missing: {' '.join(failed)}", file=out)
        return 1
    return 0


def main(
    argv: Optional[Sequence[str]] = None,
    runner: Runner = run,
    exists: Callable[[str], bool] = os.path.exists,
) -> int:
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("--flake", help="flake ref with host, e.g. .#berlin26-m5pro")
    source.add_argument("--casks", nargs="+", help="cask names to check")
    parser.add_argument(
        "--report-only",
        action="store_true",
        help="print missing apps without reinstalling; exit 1 if any are missing",
    )
    args = parser.parse_args(argv)
    if os.geteuid() == 0:
        print("❌ brew-app-check: run as your user, not root; Homebrew refuses root.")
        return 2
    names = args.casks
    if args.flake:
        names = declared_casks(args.flake, runner)
        if names is None:
            print("❌ brew-app-check: could not read the casks from the darwin config.")
            return 2
    return check(names, runner, exists, repair=not args.report_only)


if __name__ == "__main__":
    sys.exit(main())
