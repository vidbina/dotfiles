"""Pre-job guard for the self-hosted runner (VID-855).

The runner runs this before every job, through a one-line wrapper in the nix
store that calls python3 by its store path and passes the approval settings
as arguments. A non-zero exit stops the job before any step runs.

1. Only the owner's own pushes to vidbina/dotfiles may run here. Every other
   event (pull_request, pull_request_target, workflow_dispatch, ...) is
   refused outright, with no override, even if a workflow targets this
   runner directly. These checks run first, so a refused job never reaches
   an approval prompt.
2. Then the owner approves the job on the Mac with Touch ID. The broker (a
   LaunchAgent in the owner's login session, approval-broker.swift) shows
   the job's facts in a Touch ID prompt and signs them with a Secure Enclave
   key; this hook verifies the signature against the public key pinned in
   the repo. No press, no signature: refused.
"""

import argparse
import base64
import json
import os
import secrets
import socket
import subprocess
import sys
import tempfile
import time

ALLOWED_REPO = "vidbina/dotfiles"
ALLOWED_ACTOR = "vidbina"

HEADER = "github-runner-approval-v1"
# What the prompt may show. The broker checks the same character sets, so
# what the owner sees is exactly what gets signed.
SUBJECT_CHARS = frozenset(
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"
    " ._,:;()/#@+=-"
)
PATH_CHARS = frozenset(
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789._/-"
)
SUBJECT_MAX = 72
PATH_MAX = 60
PATHS_SHOWN = 3
MAX_REPLY = 4096


class Refused(Exception):
    """The job may not run; the message says why."""


# --- 1. Who and what --------------------------------------------------------

def load_payload(path):
    """The event payload as a dict, or None if it can't be read."""
    if not path:
        return None
    try:
        with open(path, encoding="utf-8") as f:
            payload = json.load(f)
    except (OSError, ValueError):
        return None
    return payload if isinstance(payload, dict) else None


def payload_repo(payload):
    """repository.full_name from the event payload, or None."""
    repository = payload.get("repository")
    if not isinstance(repository, dict):
        return None
    name = repository.get("full_name")
    return name if isinstance(name, str) else None


def check_origin(env, payload):
    """Raise Refused unless this is the owner's push to this repo.

    env is the job's environment (a mapping), payload the parsed event
    payload or None. The checks run in a fixed order, so the first failing
    one names the reason.
    """
    repo = env.get("GITHUB_REPOSITORY", "")
    event = env.get("GITHUB_EVENT_NAME", "")
    actor = env.get("GITHUB_ACTOR", "")
    triggering_actor = env.get("GITHUB_TRIGGERING_ACTOR", "")

    if repo != ALLOWED_REPO:
        raise Refused(f"repository '{repo}' is not {ALLOWED_REPO}")
    if event != "push":
        raise Refused(f"event '{event}' is not push")

    # The pushed repository, from the event payload itself, must be this
    # repo too: the same fact as GITHUB_REPOSITORY, read from another source.
    if payload is None:
        raise Refused("no readable event payload")
    if payload_repo(payload) != ALLOWED_REPO:
        raise Refused(f"event payload does not name {ALLOWED_REPO}")

    if actor != ALLOWED_ACTOR:
        raise Refused(f"actor '{actor}' is not {ALLOWED_ACTOR}")
    # A re-run keeps the original actor but records who re-ran it here.
    if triggering_actor != ALLOWED_ACTOR:
        raise Refused(
            f"triggering actor '{triggering_actor}' is not {ALLOWED_ACTOR}"
        )


def check_config(config):
    """Raise Refused unless the wrapper supplied everything approval needs.

    config has openssl, socket and pubkey (paths; any may be empty).
    """
    openssl = config.get("openssl", "")
    if not openssl or not os.access(openssl, os.X_OK):
        raise Refused("approval tooling is missing")
    if not config.get("socket"):
        raise Refused("no approval socket configured")
    pubkey = config.get("pubkey", "")
    if not pubkey or not os.path.isfile(pubkey) or \
            os.path.getsize(pubkey) == 0:
        raise Refused(
            "no approval key is pinned yet (ci/github-runner/README.md, "
            "owner steps)"
        )


# --- 2. What the owner is shown and signs -----------------------------------

def clean(text, allowed, limit):
    """Replace every character outside allowed with '?', then cap."""
    return "".join(c if c in allowed else "?" for c in text)[:limit]


def changed_files(payload):
    """Every path the push added, removed or modified, unique and sorted.

    Long pushes may be cut short in the payload, so this is a lower bound.
    """
    commits = payload.get("commits", [])
    if not isinstance(commits, list):
        raise Refused("unreadable file list in the event payload")
    paths = set()
    for commit in commits:
        if not isinstance(commit, dict):
            raise Refused("unreadable file list in the event payload")
        for key in ("added", "removed", "modified"):
            names = commit.get(key) or []
            if not isinstance(names, list) or \
                    not all(isinstance(n, str) for n in names):
                raise Refused("unreadable file list in the event payload")
            paths.update(names)
    return sorted(paths)


def head_subject(payload):
    """The head commit's first line, or "" if the payload has none."""
    head = payload.get("head_commit") or {}
    if not isinstance(head, dict):
        raise Refused("unreadable head commit in the event payload")
    message = head.get("message") or ""
    if not isinstance(message, str):
        raise Refused("unreadable head commit in the event payload")
    return message.split("\n", 1)[0]


def prompt_facts(payload):
    """(subject, nfiles, paths) as the prompt shows them, cleaned and capped.
    """
    subject = clean(head_subject(payload), SUBJECT_CHARS, SUBJECT_MAX)
    files = changed_files(payload)
    paths = " ".join(clean(p, PATH_CHARS, PATH_MAX)
                     for p in files[:PATHS_SHOWN])
    return subject, len(files), paths


def build_message(nonce, env, facts):
    """The exact bytes the broker shows and signs, one field per line."""
    subject, nfiles, paths = facts
    lines = [
        HEADER,
        f"nonce={nonce}",
        f"repo={env.get('GITHUB_REPOSITORY', '')}",
        f"ref={env.get('GITHUB_REF', '')}",
        f"sha={env.get('GITHUB_SHA', '')}",
        f"actor={env.get('GITHUB_ACTOR', '')}",
        f"subject={subject}",
        f"nfiles={nfiles}",
        f"paths={paths}",
    ]
    return "".join(line + "\n" for line in lines)


# --- Talking to the broker --------------------------------------------------

def unix_socket_transport(path, wait, socket_factory=socket.socket,
                          clock=time.monotonic):
    """A transport: send the request, close the write side, read the reply.

    Gives up after wait seconds in total.
    """
    def transport(request):
        deadline = clock() + wait
        sock = socket_factory(socket.AF_UNIX, socket.SOCK_STREAM)
        try:
            sock.settimeout(wait)
            sock.connect(path)
            sock.sendall(request)
            sock.shutdown(socket.SHUT_WR)
            reply = b""
            while True:
                remaining = deadline - clock()
                if remaining <= 0:
                    raise TimeoutError("no answer in time")
                sock.settimeout(remaining)
                chunk = sock.recv(512)
                if not chunk:
                    return reply
                reply += chunk
                if len(reply) > MAX_REPLY:
                    raise OSError("reply too large")
        finally:
            sock.close()
    return transport


def ask_broker(transport, message):
    """The broker's raw reply, or Refused if it can't be reached in time."""
    try:
        return transport(message.encode("utf-8"))
    except (OSError, TimeoutError):
        raise Refused(
            "not approved: no answer in time, or the broker is unreachable"
        )


def signature_from(reply):
    """The DER signature in the broker's reply, or Refused."""
    text = reply.decode("utf-8", errors="replace").strip()
    if not text or text.startswith("ERR"):
        raise Refused(f"not approved: {text[:200]}")
    try:
        signature = base64.b64decode(text, validate=True)
    except ValueError:
        raise Refused("the broker's answer is not a signature")
    if not signature:
        raise Refused("the broker's answer is not a signature")
    return signature


def verify(openssl, pubkey, message, signature, run=subprocess.run):
    """True if signature is pubkey's ECDSA-SHA256 signature over message."""
    with tempfile.TemporaryDirectory() as work:
        message_file = os.path.join(work, "message")
        signature_file = os.path.join(work, "signature")
        with open(message_file, "w", encoding="utf-8") as f:
            f.write(message)
        with open(signature_file, "wb") as f:
            f.write(signature)
        result = run(
            [openssl, "dgst", "-sha256", "-verify", pubkey,
             "-signature", signature_file, message_file],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
        )
    return result.returncode == 0


# --- Entry point ------------------------------------------------------------

def parse_args(argv):
    parser = argparse.ArgumentParser(add_help=False)
    parser.add_argument("--socket", default="")
    parser.add_argument("--pubkey", default="")
    parser.add_argument("--openssl", default="")
    parser.add_argument("--wait", type=int, default=300)
    args, _ = parser.parse_known_args(argv)
    return vars(args)


def guard(env, config, transport=None, nonce=None, out=None):
    """Run every check; raise Refused at the first that fails."""
    payload = load_payload(env.get("GITHUB_EVENT_PATH", ""))
    check_origin(env, payload)
    check_config(config)
    facts = prompt_facts(payload)
    message = build_message(nonce or secrets.token_hex(16), env, facts)
    if transport is None:
        transport = unix_socket_transport(config["socket"], config["wait"])
    if out is not None:
        print(f"runner guard: waiting up to {config['wait']}s for Touch ID "
              "on the Mac", file=out, flush=True)
    signature = signature_from(ask_broker(transport, message))
    if not verify(config["openssl"], config["pubkey"], message, signature):
        raise Refused(
            "the signature does not match the pinned key and this job"
        )


def main(argv=None, env=None, out=None, err=None, transport=None):
    argv = sys.argv[1:] if argv is None else argv
    env = os.environ if env is None else env
    out = sys.stdout if out is None else out
    err = sys.stderr if err is None else err
    try:
        guard(env, parse_args(argv), transport=transport, out=out)
    except Refused as reason:
        print(f"runner guard: refusing this job: {reason}", file=err)
        return 1
    print(
        "runner guard: approved on the Mac for push to "
        f"{env['GITHUB_REPOSITORY']} by {env['GITHUB_ACTOR']}",
        file=out,
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
