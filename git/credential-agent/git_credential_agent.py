"""git-credential-agent: GitHub access for agent seats with their own token.

Tangled from README.org (VID-880); edit it there.

One fine-grained token per GitHub owner lives in the login keychain as a
generic password: service agent-github-<owner>, account $USER. The owner
stores each one with `git-credential-agent setup <owner>`. No subcommand
prints a token, apart from get's password= line, which only git reads.
"""

from __future__ import annotations

import os
import pwd
import re
import subprocess
import sys
from typing import Callable, Optional, Sequence
from urllib.parse import urlsplit

USAGE = """\
usage: git-credential-agent get|store|erase   (git's credential protocol)
       git-credential-agent setup <owner>
       git-credential-agent gh-exec [gh arguments]

  get      Answer git for https://github.com/<owner>/... with the token
           stored for <owner>. Needs credential.useHttpPath=true.
  store    Read git's input and do nothing; the keychain item is the store.
  erase    The same.
  setup    Store or replace <owner>'s token; security asks for it twice.
  gh-exec  Run the real gh. With git config agent.github=true it sets
           GH_TOKEN for the owner of the repo gh will act on, or outside a
           repo for GH_OWNER (else it fails); without it, gh runs unchanged.

Tokens are keychain items agent-github-<owner>. No command prints one.
"""

GITHUB_HOST = "github.com"
SERVICE_PREFIX = "agent-github-"
# security(1) exits 44 (errSecItemNotFound) when there is no such item.
ITEM_NOT_FOUND = 44
# GitHub user and organisation names: letters, digits and hyphens, at most
# 39 characters, not starting or ending with a hyphen.
OWNER_RE = re.compile(r"^[a-z0-9](?:[a-z0-9-]{0,37}[a-z0-9])?$")
# scp-like remotes: [user@]host:path, with no slash before the colon.
SCP_RE = re.compile(r"^(?:[^@/:]+@)?([^/:]+):(.*)$")
RESOLVED_RE = re.compile(r"^remote\.(.+)\.gh-resolved$")


class AgentError(Exception):
    """A failure to report on one line of stderr. Never holds a token or URL."""


# --- Pure functions ------------------------------------------------------


def parse_git_credential_input(text: str) -> dict[str, str]:
    """git's key=value lines, up to the first blank line."""
    attrs: dict[str, str] = {}
    for line in text.splitlines():
        if not line:
            break
        key, sep, value = line.partition("=")
        if sep and key:
            attrs[key] = value
    return attrs


def validate_owner(owner: str) -> str:
    """The owner, lowercased, or ValueError if it can't be a GitHub owner."""
    owner = owner.lower()
    if not OWNER_RE.match(owner):
        raise ValueError("not a GitHub owner name")
    return owner


def _owner_from_path(path: str) -> str:
    return validate_owner(path.strip("/").split("/", 1)[0])


def owner_from(value: str) -> str:
    """The lowercased owner of a github.com repo.

    Takes a remote URL (https://github.com/o/r(.git), with or without
    userinfo or a port; ssh://git@github.com/o/r; git@github.com:o/r(.git))
    or git's path= attribute (o/r.git). Raises ValueError for any other host
    and for anything malformed. The message never repeats the value, since a
    URL can carry credentials.
    """
    value = value.strip()
    if not value:
        raise ValueError("no repository location")
    if "://" in value:
        try:
            parts = urlsplit(value)
            host = (parts.hostname or "").lower()
        except ValueError:
            raise ValueError("malformed repository URL") from None
        if parts.scheme not in ("https", "http", "ssh", "git"):
            raise ValueError("unsupported URL scheme")
        path = parts.path
    else:
        match = SCP_RE.match(value)
        if not match:
            return _owner_from_path(value)
        host, path = match.group(1).lower(), match.group(2)
    if host != GITHUB_HOST:
        raise ValueError(f"not a {GITHUB_HOST} repository")
    return _owner_from_path(path)


def owner_from_repo_arg(value: str) -> str:
    """The owner in gh's [HOST/]OWNER/REPO form, or in a URL."""
    if "://" in value or SCP_RE.match(value):
        return owner_from(value)
    parts = value.strip("/").split("/")
    if len(parts) == 3:
        if parts[0].lower() != GITHUB_HOST:
            raise ValueError(f"not a {GITHUB_HOST} repository")
        return validate_owner(parts[1])
    if len(parts) == 2:
        return validate_owner(parts[0])
    raise ValueError("expected OWNER/REPO")


def keychain_service(owner: str) -> str:
    return SERVICE_PREFIX + validate_owner(owner)


def repo_flag(args: Sequence[str]) -> Optional[str]:
    """The value of gh's -R/--repo flag, if the arguments have one."""
    for i, arg in enumerate(args):
        if arg == "--":
            break
        if arg in ("-R", "--repo"):
            return args[i + 1] if i + 1 < len(args) else None
        if arg.startswith("--repo="):
            return arg[len("--repo="):]
        if arg.startswith("-R") and len(arg) > 2:
            return arg[2:]
    return None


class NoGitHubRepo(ValueError):
    """No github.com repo to act on: no GH_REPO, no -R, no github.com remote."""


NO_REPO_HINT = (f"no {GITHUB_HOST} repository here: pass -R owner/repo, "
                "set GH_REPO=owner/repo, or set GH_OWNER=<owner>")


def resolve_gh_owner(
    gh_repo: Optional[str],
    args: Sequence[str],
    resolved_remotes: Sequence[str],
    remote_url: Callable[[str], Optional[str]],
) -> str:
    """The owner of the repo gh will act on, in gh's own order: GH_REPO,
    then -R/--repo, then the remote `gh repo set-default` marked, then
    origin. A remote on another host is passed over. A GH_REPO or -R that
    isn't a github.com repo raises ValueError; finding none at all raises
    NoGitHubRepo."""
    if gh_repo:
        return owner_from_repo_arg(gh_repo)
    flag = repo_flag(args)
    if flag:
        return owner_from_repo_arg(flag)
    for name in [*resolved_remotes, "origin"]:
        url = remote_url(name)
        if url:
            try:
                return owner_from(url)
            except ValueError:
                continue
    raise NoGitHubRepo(NO_REPO_HINT)


def gh_token_owner(
    gh_repo: Optional[str],
    args: Sequence[str],
    resolved_remotes: Sequence[str],
    remote_url: Callable[[str], Optional[str]],
    gh_owner: Optional[str],
) -> str:
    """The owner whose scoped token gh gets. Inside a github.com repo that
    repo's owner, whatever GH_OWNER says. Outside one, GH_OWNER's owner, or
    NoGitHubRepo: it never falls back to the owner's own gh login."""
    try:
        return resolve_gh_owner(gh_repo, args, resolved_remotes, remote_url)
    except NoGitHubRepo:
        if not gh_owner:
            raise
    try:
        return validate_owner(gh_owner)
    except ValueError:
        raise ValueError("GH_OWNER is not a GitHub owner name") from None


# --- I/O edge ------------------------------------------------------------


def _security(env: dict[str, str]) -> str:
    return env.get("GIT_CREDENTIAL_AGENT_SECURITY", "/usr/bin/security")


def _account(env: dict[str, str]) -> str:
    return env.get("USER") or pwd.getpwuid(os.getuid()).pw_name


def find_token(owner: str, env: dict[str, str]) -> tuple[int, str]:
    """(security's exit code, the token or "")."""
    proc = subprocess.run(
        [_security(env), "find-generic-password", "-a", _account(env),
         "-s", keychain_service(owner), "-w"],
        stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
        stderr=subprocess.DEVNULL, text=True, env=env)
    token = proc.stdout.rstrip("\n") if proc.returncode == 0 else ""
    return proc.returncode, token


def setup(owner: str, env: dict[str, str]) -> int:
    service = keychain_service(owner)
    try:
        tty = open("/dev/tty", "r+")
    except OSError:
        raise AgentError("setup needs a terminal; run it yourself in Terminal") from None
    with tty:
        print(f"Paste the agent token for {owner} (keychain item {service}).",
              file=tty, flush=True)
        proc = subprocess.run(
            [_security(env), "add-generic-password", "-U", "-a", _account(env),
             "-s", service, "-l", f"agent GitHub token: {owner}", "-w"],
            stdin=tty, stdout=tty, stderr=tty, env=env)
    return proc.returncode


def token_for(owner: str, env: dict[str, str], interactive: bool,
              lookup: Callable = find_token, do_setup: Callable = setup) -> str:
    code, token = lookup(owner, env)
    if code == ITEM_NOT_FOUND and interactive and do_setup(owner, env) == 0:
        code, token = lookup(owner, env)
    if code == ITEM_NOT_FOUND:
        raise AgentError(f"no agent token for {owner}: run "
                         f"`git-credential-agent setup {owner}` in a terminal")
    if code != 0 or not token:
        raise AgentError(f"reading keychain item {keychain_service(owner)} "
                         f"failed (security exit {code})")
    return token


def credential_for(attrs: dict[str, str], env: dict[str, str],
                   interactive: bool, **kw) -> str:
    """git's answer for get: empty (decline) for anything but github.com."""
    host = attrs.get("host", "").lower().split(":", 1)[0]
    if attrs.get("protocol") != "https" or host != GITHUB_HOST:
        return ""
    path = attrs.get("path")
    if not path:
        raise AgentError("git sent no path; set "
                         "credential.https://github.com.useHttpPath=true")
    owner = owner_from(path)
    token = token_for(owner, env, interactive, **kw)
    return f"username=x-access-token\npassword={token}\n"


def _git(args: list[str], env: dict[str, str]) -> Optional[str]:
    proc = subprocess.run(["git", *args], stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                          text=True, env=env)
    return proc.stdout.strip() if proc.returncode == 0 else None


def agent_switch_on(env: dict[str, str]) -> bool:
    return _git(["config", "--bool", "agent.github"], env) == "true"


def resolved_remotes(env: dict[str, str]) -> list[str]:
    out = _git(["config", "--get-regexp", r"^remote\..*\.gh-resolved$"], env)
    names = []
    for line in (out or "").splitlines():
        match = RESOLVED_RE.match(line.split(" ", 1)[0])
        if match:
            names.append(match.group(1))
    return names


SELF_ENV = "GIT_CREDENTIAL_AGENT_SELF"      # set by the gh wrapper: its own path
GH_DIR_ENV = "GIT_CREDENTIAL_AGENT_GH_DIR"  # the folder that holds only the wrapper
GUARD_ENV = "GIT_CREDENTIAL_AGENT_IN_GH"    # set for the real gh and its children


def path_ghs(path_value: str, skip: set[str]) -> list[str]:
    """Executable gh files on PATH, in order, leaving out those resolving into skip."""
    found = []
    for folder in path_value.split(os.pathsep):
        candidate = os.path.join(folder, "gh")
        if (folder and os.path.isfile(candidate) and os.access(candidate, os.X_OK)
                and os.path.realpath(candidate) not in skip):
            found.append(candidate)
    return found


def without_folder(path_value: str, folder: str) -> str:
    gone = os.path.realpath(folder)
    return os.pathsep.join(p for p in path_value.split(os.pathsep)
                           if p and os.path.realpath(p) != gone)


def is_mise_shim(path: str) -> bool:
    """mise's shims are links to the mise binary, which reads argv[0]."""
    return os.path.basename(os.path.realpath(path)) == "mise"


def mise_which(mise: str, env: dict[str, str]) -> Optional[str]:
    """The gh that mise has active for this folder, or None."""
    proc = subprocess.run([mise, "which", "gh"], stdin=subprocess.DEVNULL,
                          stdout=subprocess.PIPE, stderr=subprocess.DEVNULL,
                          text=True, env=env)
    path = proc.stdout.strip()
    if proc.returncode == 0 and os.path.isabs(path) and os.access(path, os.X_OK):
        return path
    return None


def choose_gh(env: dict[str, str],
              which: Callable[[str, dict[str, str]], Optional[str]] = mise_which) -> str:
    """The real gh to run: the next gh on PATH after the wrapper, else nix's.

    A mise shim is asked which gh it has active here instead of being run:
    with none, a shim either fails or runs the next gh on PATH, which can be
    the wrapper again. Once the guard is set, the wrapper always runs nix's gh.
    """
    fallback = env.get("GIT_CREDENTIAL_AGENT_GH", "")
    if not os.path.isabs(fallback):
        raise AgentError("GIT_CREDENTIAL_AGENT_GH must name the real gh "
                         "by absolute path")
    me = env.get(SELF_ENV, "")
    if not os.path.isabs(me) or env.get(GUARD_ENV):
        return fallback
    skip = {os.path.realpath(me)}
    path_value = env.get("PATH", "")
    if env.get(GH_DIR_ENV):
        path_value = without_folder(path_value, env[GH_DIR_ENV])
    for candidate in path_ghs(path_value, skip):
        if not is_mise_shim(candidate):
            return candidate
        active = which(os.path.realpath(candidate), env)
        if active and os.path.realpath(active) not in skip:
            return active
    return fallback


def gh_exec(args: list[str], env: dict[str, str]) -> None:
    real_gh = choose_gh(env)
    child = dict(env)
    child[GUARD_ENV] = "1"
    child.pop(SELF_ENV, None)
    if env.get(GH_DIR_ENV):
        child["PATH"] = without_folder(env.get("PATH", ""), env[GH_DIR_ENV])
    if agent_switch_on(env):
        owner = gh_token_owner(
            env.get("GH_REPO"), args, resolved_remotes(env),
            lambda name: _git(["remote", "get-url", name], env),
            env.get("GH_OWNER"))
        child["GH_TOKEN"] = token_for(owner, env, interactive=False)
    os.execve(real_gh, [real_gh, *args], child)


def main(argv: Sequence[str], env: dict[str, str]) -> int:
    if not argv or argv[0] in ("-h", "--help", "help"):
        (sys.stdout if argv else sys.stderr).write(USAGE)
        return 0 if argv else 2
    command, args = argv[0], list(argv[1:])
    try:
        if command == "get":
            attrs = parse_git_credential_input(sys.stdin.read())
            try:
                answer = credential_for(attrs, env, sys.stderr.isatty())
            except (AgentError, ValueError):
                # quit=1 tells git to stop instead of trying a prompt.
                sys.stdout.write("quit=1\n")
                raise
            sys.stdout.write(answer)
            return 0
        if command in ("store", "erase"):
            sys.stdin.read()
            return 0
        if command == "setup":
            if len(args) != 1:
                raise AgentError("setup takes one owner, e.g. setup vidbina")
            return setup(validate_owner(args[0]), env)
        if command == "gh-exec":
            gh_exec(args, env)
            return 0  # not reached: gh_exec replaces this process
    except (AgentError, ValueError) as err:
        print(f"git-credential-agent: {err}", file=sys.stderr)
        return 1
    print(f"git-credential-agent: unknown command: {command}", file=sys.stderr)
    sys.stderr.write(USAGE)
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:], dict(os.environ)))
