#!/usr/bin/env bash
# Tangled from README.org
# Red-case test for github-runner/job-started.sh (VID-855), with no live run
# and no Touch ID: a stub stands in for the broker and signs with a software
# P-256 key, the same algorithm and format as the Secure Enclave key.
#   - every non-owner event is refused BEFORE the broker is asked (no prompt);
#   - an owner push is allowed only with a valid signature over this job;
#   - a forged, mismatched, refused, garbled or missing answer is refused.
set -u
guard="$(dirname "$0")/job-started.sh"
failures=0
openssl_bin="$(command -v openssl)" || { echo "openssl is needed"; exit 1; }
jq_bin="$(command -v jq)" || { echo "jq is needed"; exit 1; }

t="$(mktemp -d)"
trap 'rm -rf "$t"' EXIT

# The owner's push: a hostile head-commit subject (quotes, a newline, shell
# and terminal characters) and five changed files, two of them repeated.
cat > "$t/own.json" <<'EOF'
{"repository": {"full_name": "vidbina/dotfiles"},
 "head_commit": {"message": "fix: it's \"done\" $(rm -rf ~) `x` \u001b[31m\nsecond line"},
 "commits": [
   {"added": ["a.txt"], "removed": [], "modified": ["README.org"]},
   {"added": ["b c.txt"], "removed": ["old.nix"], "modified": ["README.org", "a.txt", "z.sh"]}
 ]}
EOF
printf '{"repository": {"full_name": "someone/dotfiles"}}\n' > "$t/fork.json"

for name in good other; do
  "$openssl_bin" ecparam -name prime256v1 -genkey -noout -out "$t/$name.key" 2>/dev/null
done
"$openssl_bin" ec -in "$t/good.key" -pubout -out "$t/good.pub" 2>/dev/null

# Stand-in for `github-runner-approval-broker request <socket>`.
cat > "$t/broker" <<'EOF'
#!/usr/bin/env bash
cat > "$STUB_DIR/message"
touch "$STUB_DIR/asked"
sign() { "$OPENSSL" dgst -sha256 -sign "$1" "$2" | "$OPENSSL" base64 -A; }
case "$STUB_MODE" in
  approve)   sign "$STUB_DIR/good.key" "$STUB_DIR/message" ;;
  other-key) sign "$STUB_DIR/other.key" "$STUB_DIR/message" ;;
  other-job) sed 's/^sha=./sha=0/' "$STUB_DIR/message" > "$STUB_DIR/forged"
             sign "$STUB_DIR/good.key" "$STUB_DIR/forged" ;;
  deny)      echo "ERR not approved" ;;
  garbage)   echo "this is not a signature" ;;
  ignore)    sleep 5 ;;
esac
EOF
# Stand-in for coreutils timeout (macOS has none by default).
cat > "$t/timeout" <<'EOF'
#!/usr/bin/env perl
my $seconds = shift; alarm $seconds; exec @ARGV or die "exec: $!";
EOF
chmod +x "$t/broker" "$t/timeout"

approval="APPROVAL_CLIENT=$t/broker APPROVAL_SOCKET=$t/sock APPROVAL_PUBKEY=$t/good.pub
  OPENSSL=$openssl_bin TIMEOUT=$t/timeout JQ=$jq_bin APPROVAL_WAIT=2 STUB_DIR=$t"
job="GITHUB_REF=refs/heads/main GITHUB_SHA=2b94976fdf27feba91965cb959d34cf5df40440b"
own="GITHUB_REPOSITORY=vidbina/dotfiles GITHUB_EVENT_PATH=$t/own.json $job"
me="GITHUB_ACTOR=vidbina GITHUB_TRIGGERING_ACTOR=vidbina"

# check <allow|refuse> <asked|not-asked> <label> [VAR=value ...]
check() {
  expected="$1"; expected_asked="$2"; label="$3"; shift 3
  rm -f "$t/asked"
  if env -i PATH="$PATH" "$@" bash -e "$guard" >/dev/null 2>&1; then
    got=allow
  else
    got=refuse
  fi
  if [ -e "$t/asked" ]; then asked=asked; else asked=not-asked; fi
  if [ "$got" = "$expected" ] && [ "$asked" = "$expected_asked" ]; then
    echo "ok   $expected ($asked): $label"
  else
    echo "FAIL expected $expected ($expected_asked), got $got ($asked): $label"
    failures=$((failures + 1))
  fi
}

# shellcheck disable=SC2086
{
  # Refused before anyone is asked.
  check refuse not-asked "owner dispatch"         $approval $own GITHUB_EVENT_NAME=workflow_dispatch $me STUB_MODE=approve
  check refuse not-asked "pull_request (fork PR)" $approval $own GITHUB_EVENT_NAME=pull_request GITHUB_ACTOR=someone GITHUB_TRIGGERING_ACTOR=someone STUB_MODE=approve
  check refuse not-asked "owner's pull_request"   $approval $own GITHUB_EVENT_NAME=pull_request $me STUB_MODE=approve
  check refuse not-asked "pull_request_target"    $approval $own GITHUB_EVENT_NAME=pull_request_target $me STUB_MODE=approve
  check refuse not-asked "push by someone else"   $approval $own GITHUB_EVENT_NAME=push GITHUB_ACTOR=someone GITHUB_TRIGGERING_ACTOR=someone STUB_MODE=approve
  check refuse not-asked "re-run by someone else" $approval $own GITHUB_EVENT_NAME=push GITHUB_ACTOR=vidbina GITHUB_TRIGGERING_ACTOR=someone STUB_MODE=approve
  check refuse not-asked "another repository"     $approval GITHUB_REPOSITORY=someone/dotfiles GITHUB_EVENT_PATH=$t/own.json $job GITHUB_EVENT_NAME=push $me STUB_MODE=approve
  check refuse not-asked "payload names a fork"   $approval GITHUB_REPOSITORY=vidbina/dotfiles GITHUB_EVENT_PATH=$t/fork.json $job GITHUB_EVENT_NAME=push $me STUB_MODE=approve
  check refuse not-asked "no event payload"       $approval GITHUB_REPOSITORY=vidbina/dotfiles $job GITHUB_EVENT_NAME=push $me STUB_MODE=approve
  check refuse not-asked "no pinned key"          $approval APPROVAL_PUBKEY=$t/missing.pub $own GITHUB_EVENT_NAME=push $me STUB_MODE=approve
  check refuse not-asked "no approval tooling"    $own GITHUB_EVENT_NAME=push $me
  check refuse not-asked "empty environment"

  # The owner's push: asked, and allowed only with a valid signature.
  check allow  asked "owner push, Touch ID pressed"        $approval $own GITHUB_EVENT_NAME=push $me STUB_MODE=approve
  check refuse asked "owner push, Touch ID cancelled"      $approval $own GITHUB_EVENT_NAME=push $me STUB_MODE=deny
  check refuse asked "owner push, prompt ignored"          $approval $own GITHUB_EVENT_NAME=push $me STUB_MODE=ignore
  check refuse asked "forged answer: another key"          $approval $own GITHUB_EVENT_NAME=push $me STUB_MODE=other-key
  check refuse asked "forged answer: signed another job"   $approval $own GITHUB_EVENT_NAME=push $me STUB_MODE=other-job
  check refuse asked "forged answer: not a signature"      $approval $own GITHUB_EVENT_NAME=push $me STUB_MODE=garbage
}

# What the owner is shown is what gets signed: run the pressed case again and
# read the message the stub received.
# shellcheck disable=SC2086
env -i PATH="$PATH" $approval $own GITHUB_EVENT_NAME=push $me STUB_MODE=approve \
  bash -e "$guard" >/dev/null 2>&1
shown() {
  if grep -qxF "$1" "$t/message"; then
    echo "ok   signed and shown: $1"
  else
    echo "FAIL not in the signed message: $1"
    failures=$((failures + 1))
  fi
}
shown "subject=fix: it?s ?done? ?(rm -rf ?) ?x? ??31m"
shown "nfiles=5"
shown "paths=README.org a.txt b?c.txt"
if [ "$(grep -c '' "$t/message")" -eq 9 ]; then
  echo "ok   the subject's second line is dropped"
else
  echo "FAIL the signed message is not 9 lines"
  failures=$((failures + 1))
fi

[ "$failures" -eq 0 ] || { echo "$failures guard case(s) failed"; exit 1; }
