"""ogh: the real gh on the owner's own GitHub token, behind Touch ID (VID-885).

The owner's token is a personal access token kept in 1Password, not a gh
login: `gh auth logout` leaves nothing stored for an agent to reach. ogh
reads it with `op read` each time it runs, which needs the owner's Touch ID
(1Password's app integration then keeps a session for that terminal), and
runs gh with it as GH_TOKEN.

The op:// reference of the token is read from a local file outside the repo,
$XDG_CONFIG_HOME/ogh/token-ref (else ~/.config/ogh/token-ref), so no vault or
item name is written down anywhere tracked.

ogh fails instead of waiting when nobody can answer Touch ID: at once when
stdin isn't a terminal (an agent or a script), and after 60 seconds
otherwise. It never prints the token or the reference.
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
from typing import Optional, Sequence

TOUCH_ID_WAIT = 60  # seconds an op read may wait for Touch ID in a terminal
NEEDS_OWNER = "ogh needs the owner at the Mac (Touch ID)"
# op://<vault>/<item>/[<section>/]<field>, with no whitespace.
REF_RE = re.compile(r"^op://[^/\s]+/[^/\s]+(?:/[^/\s]+){1,2}$")
# Variables that could make gh or its git calls use another identity or the
# agent defaults instead of the owner's token and settings.
DROPPED = ("GH_TOKEN", "GITHUB_TOKEN", "GH_ENTERPRISE_TOKEN",
           "GITHUB_ENTERPRISE_TOKEN", "GIT_CONFIG_COUNT", "GIT_CONFIG_KEY_0",
           "GIT_CONFIG_VALUE_0")


class OwnerGhError(Exception):
    """A failure to report on one line of stderr. Never holds a token or ref."""


# --- Pure functions ------------------------------------------------------


def ref_file(env: dict[str, str]) -> str:
    """Where the owner keeps the op:// reference of their token."""
    base = env.get("XDG_CONFIG_HOME") or os.path.join(env.get("HOME", ""), ".config")
    return os.path.join(base, "ogh", "token-ref")


def parse_ref(text: str) -> str:
    """The op:// reference in the file's text, or ValueError.

    The message never repeats the text, so a misplaced token can't leak."""
    lines = [line.strip() for line in text.splitlines()
             if line.strip() and not line.lstrip().startswith("#")]
    if len(lines) != 1:
        raise ValueError("the token-ref file must hold exactly one op:// reference")
    if not REF_RE.match(lines[0]):
        raise ValueError("the token-ref file doesn't hold an op://vault/item/field reference")
    return lines[0]


def touch_id_wait(stdin_is_tty: bool) -> Optional[int]:
    """Seconds to wait for Touch ID, or None to fail at once: with no
    terminal nobody is there to approve."""
    return TOUCH_ID_WAIT if stdin_is_tty else None


def child_env(env: dict[str, str], token: str, git_config_global: str) -> dict[str, str]:
    """gh's environment: the owner's token and git settings, nothing else's."""
    child = {k: v for k, v in env.items() if k not in DROPPED}
    child["GIT_CONFIG_GLOBAL"] = git_config_global
    child["GH_TOKEN"] = token
    return child


# --- I/O edge ------------------------------------------------------------


def read_ref(env: dict[str, str]) -> str:
    path = ref_file(env)
    try:
        with open(path, encoding="utf-8") as handle:
            text = handle.read()
    except FileNotFoundError:
        raise OwnerGhError(f"no token reference: put the op:// reference of your "
                           f"GitHub token in {path}") from None
    except OSError as err:
        raise OwnerGhError(f"can't read {path}: {err.strerror}") from None
    try:
        return parse_ref(text)
    except ValueError as err:
        raise OwnerGhError(f"{path}: {err}") from None


def read_token(op: str, ref: str, timeout: float, env: dict[str, str]) -> str:
    """The token from 1Password. op shows the Touch ID dialog itself."""
    try:
        proc = subprocess.run([op, "read", "--no-newline", ref],
                              stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                              stderr=subprocess.DEVNULL, text=True, env=env,
                              timeout=timeout)
    except subprocess.TimeoutExpired:
        raise OwnerGhError(f"no Touch ID within {timeout:g} s: {NEEDS_OWNER}") from None
    except OSError as err:
        raise OwnerGhError(f"can't run op: {err.strerror}") from None
    token = proc.stdout.strip()
    if proc.returncode != 0 or not token:
        raise OwnerGhError(f"1Password gave no token (op exit {proc.returncode}): "
                           f"{NEEDS_OWNER}")
    return token


def _absolute(env: dict[str, str], name: str) -> str:
    value = env.get(name, "")
    if not os.path.isabs(value):
        raise OwnerGhError(f"{name} must be an absolute path")
    return value


def main(argv: Sequence[str], env: dict[str, str], stdin_is_tty: bool) -> int:
    try:
        op = _absolute(env, "OGH_OP")
        gh = _absolute(env, "OGH_GH")
        git_config_global = _absolute(env, "OGH_GIT_CONFIG_GLOBAL")
        ref = read_ref(env)
        wait = touch_id_wait(stdin_is_tty)
        if wait is None:
            raise OwnerGhError(f"no terminal to approve in: {NEEDS_OWNER}")
        token = read_token(op, ref, wait, env)
    except OwnerGhError as err:
        print(f"ogh: {err}", file=sys.stderr)
        return 1
    os.execve(gh, [gh, *argv], child_env(env, token, git_config_global))
    return 0  # not reached: execve replaces this process


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(os.environ), sys.stdin.isatty()))
