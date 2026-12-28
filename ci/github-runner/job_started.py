"""Pre-job guard for the self-hosted runner (VID-855).

The runner runs this before every job, through a one-line wrapper in the nix
store that calls python3 by its store path. A non-zero exit stops the job
before any step runs. Only the owner's own pushes to vidbina/dotfiles may run
here. Every other event (pull_request, pull_request_target,
workflow_dispatch, ...) is refused outright, with no override, even if a
workflow targets this runner directly.
"""

import json
import os
import sys

ALLOWED_REPO = "vidbina/dotfiles"
ALLOWED_ACTOR = "vidbina"


class Refused(Exception):
    """The job may not run; the message says why."""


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


def main(env=None, out=None, err=None):
    env = os.environ if env is None else env
    out = sys.stdout if out is None else out
    err = sys.stderr if err is None else err
    payload = load_payload(env.get("GITHUB_EVENT_PATH", ""))
    try:
        check_origin(env, payload)
    except Refused as reason:
        print(f"runner guard: refusing this job: {reason}", file=err)
        return 1
    print(
        "runner guard: allowed push to "
        f"{env['GITHUB_REPOSITORY']} by {env['GITHUB_ACTOR']}",
        file=out,
    )
    return 0


if __name__ == "__main__":
    sys.exit(main())
