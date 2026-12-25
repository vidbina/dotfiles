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

# --- Touch ID approval on the Mac (stage 2) ----------------------------------
# Only now, after every check above passed, is the owner asked. The broker
# (a LaunchAgent in the owner's login session) shows these facts in a Touch ID
# prompt and signs them with a Secure Enclave key; we verify the signature
# against the public key pinned in the repo. No press, no signature: refused.
# The tool paths and the wait come from the nix-store wrapper around this
# script, not from the job, and anything missing means refuse.
for tool in "${APPROVAL_CLIENT:-}" "${OPENSSL:-}" "${TIMEOUT:-}"; do
  [ -n "$tool" ] && [ -x "$tool" ] || refuse "approval tooling is missing"
done
[ -n "${APPROVAL_SOCKET:-}" ] || refuse "no approval socket configured"
[ -n "${APPROVAL_PUBKEY:-}" ] && [ -s "$APPROVAL_PUBKEY" ] ||
  refuse "no approval key is pinned yet (README.org, Touch ID owner steps)"

work="$(mktemp -d)" || refuse "no temp dir"
trap 'rm -rf "$work"' EXIT

nonce="$("$OPENSSL" rand -hex 16)" || refuse "no nonce"
printf '%s\n' \
  "github-runner-approval-v1" \
  "nonce=$nonce" \
  "repo=$repo" \
  "ref=${GITHUB_REF:-}" \
  "sha=${GITHUB_SHA:-}" \
  "actor=$actor" > "$work/message"

wait_seconds="${APPROVAL_WAIT:-300}"
echo "runner guard: waiting up to ${wait_seconds}s for Touch ID on the Mac"
"$TIMEOUT" "$wait_seconds" "$APPROVAL_CLIENT" request "$APPROVAL_SOCKET" \
  < "$work/message" > "$work/reply" 2>/dev/null ||
  refuse "not approved: no answer in time, or the broker is unreachable"

case "$(head -c 3 "$work/reply")" in
  ERR | "") refuse "not approved: $(head -c 200 "$work/reply")" ;;
esac
"$OPENSSL" base64 -d -A -in "$work/reply" -out "$work/signature" 2>/dev/null &&
  [ -s "$work/signature" ] ||
  refuse "the broker's answer is not a signature"
"$OPENSSL" dgst -sha256 -verify "$APPROVAL_PUBKEY" \
  -signature "$work/signature" "$work/message" >/dev/null 2>&1 ||
  refuse "the signature does not match the pinned key and this job"

echo "runner guard: approved on the Mac for $event to $repo by $actor"
