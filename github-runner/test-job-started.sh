#!/usr/bin/env bash
# Tangled from README.org
# Red-case test for github-runner/job-started.sh (VID-855).
set -u
guard="$(dirname "$0")/job-started.sh"
failures=0

check() {
  expected="$1"; shift
  label="$1"; shift
  if env -i PATH="$PATH" "$@" bash -e "$guard" >/dev/null 2>&1; then
    got=allow
  else
    got=refuse
  fi
  if [ "$got" = "$expected" ]; then
    echo "ok   $expected: $label"
  else
    echo "FAIL expected $expected, got $got: $label"
    failures=$((failures + 1))
  fi
}

payloads="$(mktemp -d)"
trap 'rm -rf "$payloads"' EXIT
printf '{"repository": {"full_name": "vidbina/dotfiles"}}\n' > "$payloads/own.json"
printf '{"repository": {"full_name": "someone/dotfiles"}}\n' > "$payloads/fork.json"

own="GITHUB_REPOSITORY=vidbina/dotfiles GITHUB_EVENT_PATH=$payloads/own.json"
me="GITHUB_ACTOR=vidbina GITHUB_TRIGGERING_ACTOR=vidbina"

# shellcheck disable=SC2086
{
  check allow  "owner push"              $own GITHUB_EVENT_NAME=push $me
  check refuse "owner dispatch"          $own GITHUB_EVENT_NAME=workflow_dispatch $me
  check refuse "pull_request (fork PR)"  $own GITHUB_EVENT_NAME=pull_request GITHUB_ACTOR=someone GITHUB_TRIGGERING_ACTOR=someone
  check refuse "owner's pull_request"    $own GITHUB_EVENT_NAME=pull_request $me
  check refuse "pull_request_target"     $own GITHUB_EVENT_NAME=pull_request_target $me
  check refuse "push by someone else"    $own GITHUB_EVENT_NAME=push GITHUB_ACTOR=someone GITHUB_TRIGGERING_ACTOR=someone
  check refuse "re-run by someone else"  $own GITHUB_EVENT_NAME=push GITHUB_ACTOR=vidbina GITHUB_TRIGGERING_ACTOR=someone
  check refuse "another repository"      GITHUB_REPOSITORY=someone/dotfiles GITHUB_EVENT_PATH=$payloads/own.json GITHUB_EVENT_NAME=push $me
  check refuse "payload names a fork"    GITHUB_REPOSITORY=vidbina/dotfiles GITHUB_EVENT_PATH=$payloads/fork.json GITHUB_EVENT_NAME=push $me
  check refuse "no event payload"        GITHUB_REPOSITORY=vidbina/dotfiles GITHUB_EVENT_NAME=push $me
  check refuse "empty environment"
}

[ "$failures" -eq 0 ] || { echo "$failures guard case(s) failed"; exit 1; }
