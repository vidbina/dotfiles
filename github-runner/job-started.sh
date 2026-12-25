#!/usr/bin/env bash
# Tangled from README.org
# Runs before every job on the self-hosted runner (VID-855). A non-zero exit
# stops the job before any step runs. Only the owner's own pushes to
# vidbina/dotfiles may run here. Every other event (pull_request,
# pull_request_target, workflow_dispatch, ...) is refused outright, with no
# override, even if a workflow targets this runner directly. These checks run
# before anything else, so a refused job never reaches an approval prompt.
set -u

allowed_repo="vidbina/dotfiles"
allowed_actor="vidbina"

refuse() {
  echo "runner guard: refusing this job: $1" >&2
  exit 1
}

repo="${GITHUB_REPOSITORY:-}"
event="${GITHUB_EVENT_NAME:-}"
actor="${GITHUB_ACTOR:-}"
triggering_actor="${GITHUB_TRIGGERING_ACTOR:-}"
event_path="${GITHUB_EVENT_PATH:-}"

[ "$repo" = "$allowed_repo" ] ||
  refuse "repository '$repo' is not $allowed_repo"

[ "$event" = "push" ] ||
  refuse "event '$event' is not push"

# The pushed repository, from the event payload itself, must be this repo too.
# A push can only come from this repo, so this is a second check on the same
# fact, read from a different source than GITHUB_REPOSITORY.
[ -n "$event_path" ] && [ -r "$event_path" ] ||
  refuse "no readable event payload"
grep -q "\"full_name\": *\"$allowed_repo\"" "$event_path" ||
  refuse "event payload does not name $allowed_repo"

[ "$actor" = "$allowed_actor" ] ||
  refuse "actor '$actor' is not $allowed_actor"

# A re-run keeps the original actor but records who re-ran it here.
[ "$triggering_actor" = "$allowed_actor" ] ||
  refuse "triggering actor '$triggering_actor' is not $allowed_actor"

echo "runner guard: allowed $event to $repo by $actor"
