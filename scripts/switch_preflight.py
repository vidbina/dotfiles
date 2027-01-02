#!/usr/bin/env python3
"""Refuse a real switch that would leave the live links pointing at other code.

`make nix-darwin-switch` builds the system from the folder it runs in, but the
live config links (dotfilesPath in home-darwin.nix: ~/.emacs.d, claude/skills,
openrig agent_ref paths, ...) point through ~/.dotfiles at the main checkout,
which link-dotfiles sets. So a switch run from a linked worktree, or from a
main checkout that is behind, builds one commit while the links read files
from another. On 01-02 a switch built fa8344b from .worktrees/applier while
the main checkout sat at 5495105, and files the new config names were missing.
The switch reported success.

This runs first in `make nix-darwin-switch` and exits nonzero, saying why,
unless:

  1. it runs in the main checkout, not a linked worktree (git's toplevel is
     the folder that holds the common .git);
  2. HEAD is origin/main (as last fetched), or the commit named in
     SWITCH_COMMIT, when a pinned commit is being applied.

With 1, link-dotfiles (which runs next) points ~/.dotfiles at this very
folder, so the links read the tree the switch builds. If ~/.dotfiles points
somewhere else now, that is reported, since the switch moves it. A dirty
tree is reported, not refused: tracked edits are how live config gets tried
out. `make nix-darwin-build` has no preflight, so test builds can run
from any worktree. SWITCH_PREFLIGHT=skip bypasses it, with a loud line, for
the rare switch that must run anyway.
"""

import os
import subprocess
import sys
from pathlib import Path
from typing import Callable, List, NamedTuple, Optional, Sequence


class Result(NamedTuple):
    returncode: int
    stdout: str


Runner = Callable[[Sequence[str]], Result]


class State(NamedTuple):
    toplevel: Path
    main_checkout: Path
    dotfiles_link: Optional[Path]  # where ~/.dotfiles points; None if it isn't a link
    head: str
    origin_main: Optional[str]
    pinned_name: Optional[str]  # SWITCH_COMMIT as given
    pinned: Optional[str]  # the commit it names; None if it names none
    dirty: List[str]


def problems(state: State) -> List[str]:
    """Why this switch must not run; empty when it may."""
    found = []
    if state.toplevel != state.main_checkout:
        found.append(
            f"this is a linked worktree ({state.toplevel}), not the main checkout "
            f"({state.main_checkout}). The live links read {state.main_checkout}, "
            "so switch from there after fast-forwarding it; test builds can use "
            "make nix-darwin-build here."
        )
    if state.pinned_name:
        if state.pinned is None:
            found.append(f"SWITCH_COMMIT={state.pinned_name} names no commit here.")
        elif state.head != state.pinned:
            found.append(f"HEAD is {state.head[:12]}, not the pinned SWITCH_COMMIT {state.pinned[:12]}.")
    elif state.origin_main is None:
        found.append("origin/main is unknown here; fetch, or name the commit in SWITCH_COMMIT.")
    elif state.head != state.origin_main:
        found.append(
            f"HEAD is {state.head[:12]}, origin/main is {state.origin_main[:12]}: "
            "fast-forward the main checkout first, or name the commit in SWITCH_COMMIT."
        )
    return found


def run(argv: Sequence[str]) -> Result:
    try:
        done = subprocess.run(list(argv), capture_output=True, text=True)
    except OSError as error:
        return Result(127, str(error))
    return Result(done.returncode, done.stdout.strip())


def git(runner: Runner, folder: Path, *args: str) -> Optional[str]:
    result = runner(["git", "-C", str(folder), *args])
    return result.stdout if result.returncode == 0 else None


def read_state(folder: Path, env, runner: Runner = run) -> Optional[State]:
    toplevel = git(runner, folder, "rev-parse", "--show-toplevel")
    common = git(runner, folder, "rev-parse", "--path-format=absolute", "--git-common-dir")
    head = git(runner, folder, "rev-parse", "HEAD")
    if not (toplevel and common and head):
        return None
    common_path = Path(common)
    main_checkout = common_path.parent if common_path.name == ".git" else Path(toplevel)
    link = Path(env.get("HOME", str(Path.home()))) / ".dotfiles"
    dotfiles_link = Path(os.path.realpath(link)) if link.is_symlink() else None
    status = git(runner, folder, "status", "--porcelain", "--untracked-files=no") or ""
    pinned_name = env.get("SWITCH_COMMIT") or None
    pinned = git(runner, folder, "rev-parse", "--verify", "--quiet", f"{pinned_name}^{{commit}}") if pinned_name else None
    return State(
        toplevel=Path(os.path.realpath(toplevel)),
        main_checkout=Path(os.path.realpath(main_checkout)),
        dotfiles_link=dotfiles_link,
        head=head,
        origin_main=git(runner, folder, "rev-parse", "--verify", "--quiet", "origin/main"),
        pinned_name=pinned_name,
        pinned=pinned,
        dirty=[line for line in status.splitlines() if line.strip()],
    )


def main(argv: Sequence[str], env, runner: Runner = run, out=sys.stderr) -> int:
    folder = Path(argv[0]) if argv else Path.cwd()
    if env.get("SWITCH_PREFLIGHT") == "skip":
        print("⚠️  SWITCH_PREFLIGHT=skip: switching without the checkout check", file=out)
        return 0
    state = read_state(folder, env, runner)
    if state is None:
        print(f"❌ switch refused: {folder} is not a git checkout, so the switch "
              "can't tell which tree the live links read", file=out)
        return 1
    found = problems(state)
    if found:
        print("❌ switch refused: the system would be built from one tree while "
              "its live links read another.", file=out)
        for line in found:
            print(f"   - {line}", file=out)
        print("   (SWITCH_PREFLIGHT=skip overrides this.)", file=out)
        return 1
    if state.dotfiles_link is not None and state.dotfiles_link != state.toplevel:
        print(f"⚠️  ~/.dotfiles points at {state.dotfiles_link}; this switch moves it to "
              f"{state.toplevel}", file=out)
    if state.dirty:
        print(f"⚠️  {len(state.dirty)} tracked file(s) modified in {state.toplevel}; "
              "the switch uses them as they are", file=out)
    print(f"✅ switch preflight: main checkout {state.toplevel} at {state.head[:12]}", file=out)
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], os.environ))
