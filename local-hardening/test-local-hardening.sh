#!/usr/bin/env bash
# Tangled from README.org
# Red-case tests for the local account hardening (VID-857). Scratch folders and
# stubs only; nothing here touches pf, /private/tmp or the daemon.
set -u
here="$(cd "$(dirname "$0")" && pwd)"
failures=0
scratch="$(mktemp -d)"
trap 'rm -rf "$scratch"' EXIT

ok()   { echo "ok   $1"; }
fail() { echo "FAIL $1"; failures=$((failures + 1)); }
expect() { if [ "$2" = "$3" ]; then ok "$1"; else fail "$1 (expected '$3', got '$2')"; fi; }

# --- pf rule -------------------------------------------------------------
# The rule must block (not pass), quickly, outbound on loopback, TCP to 7433,
# for every user but the owner. rule_ok judges a rules file; the bad variants
# prove it rejects what would leave the port open.
rule_ok() {
  local rules
  rules="$(grep -v '^[[:space:]]*#' "$1" | grep -v '^[[:space:]]*$')"
  [ "$(printf '%s\n' "$rules" | wc -l | tr -d ' ')" = 1 ] || return 1
  for word in '^block ' ' out ' ' quick ' ' on lo0 ' ' proto tcp ' ' port 7433 ' ' user != 501$'; do
    printf '%s\n' "$rules" | grep -Eq -- "$word" || return 1
  done
}
judge_rule() {
  printf '%s\n' "$2" > "$scratch/rule.conf"
  if rule_ok "$scratch/rule.conf"; then got=accept; else got=reject; fi
  expect "pf rule: $1" "$got" "$3"
}
if rule_ok "$here/pf-openrig.conf"; then ok "pf rule: the tangled rule"; else fail "pf rule: the tangled rule"; fi
judge_rule "pass instead of block" "pass out quick on lo0 proto tcp from any to any port 7433 user != 501" reject
judge_rule "wrong port"            "block return out quick on lo0 proto tcp from any to any port 7434 user != 501" reject
judge_rule "no user clause"        "block return out quick on lo0 proto tcp from any to any port 7433" reject
judge_rule "inbound only"          "block return in quick on lo0 proto tcp from any to any port 7433 user != 501" reject
judge_rule "not quick"             "block return out on lo0 proto tcp from any to any port 7433 user != 501" reject

# --- CUAService folder ---------------------------------------------------
lock="$here/lock-cuaservice-dir.sh"
mode() { /usr/bin/stat -f %Lp "$1"; }

d="$scratch/cua"; mkdir -m 755 "$d"
: > "$d/LockScreenLoginAuthorization.sock"  # a stand-in; the script never opens it
chmod 666 "$d/LockScreenLoginAuthorization.sock"
CUASERVICE_DIR="$d" sh "$lock"; out=$?
expect "cua: exits 0 on a 755 folder" "$out" 0
expect "cua: folder becomes 700" "$(mode "$d")" 700
expect "cua: socket mode untouched" "$(mode "$d/LockScreenLoginAuthorization.sock")" 666
CUASERVICE_DIR="$d" sh "$lock"
expect "cua: a second run keeps 700" "$(mode "$d")" 700

out="$(CUASERVICE_DIR="$scratch/absent" sh "$lock" 2>&1)"; rc=$?
expect "cua: absent folder exits 0" "$rc" 0
expect "cua: absent folder is silent" "$out" ""

target="$scratch/target"; mkdir -m 755 "$target"; ln -s "$target" "$scratch/link"
CUASERVICE_DIR="$scratch/link" sh "$lock"
expect "cua: a symlinked folder is left alone" "$(mode "$target")" 755

# --- SecurityAgent plugin watch -----------------------------------------
watch="$here/watch-security-plugins.sh"
plugins="$scratch/plugins"; mkdir "$plugins"
calls="$scratch/rig-calls"; : > "$calls"
cat > "$scratch/rig" <<EOF
#!/bin/sh
echo "\$*" >> "$calls"
exit \${STUB_RIG_EXIT:-0}
EOF
chmod +x "$scratch/rig"
run_watch() {
  PLUGIN_DIR="$plugins" SEEN_FILE="$scratch/seen" RIG="$scratch/rig" STUB_RIG_EXIT="${STUB_RIG_EXIT:-0}" \
    sh "$watch" 2>/dev/null
}

run_watch
expect "watch: empty folder files nothing" "$(wc -l < "$calls" | tr -d ' ')" 0
mkdir "$plugins/CodexComputerUseAuthorizationPlugin.bundle"
run_watch
expect "watch: a new bundle files one row" "$(wc -l < "$calls" | tr -d ' ')" 1
grep -q -- "--destination operator-agent@kernel" "$calls" && ok "watch: row goes to operator-agent@kernel" || fail "watch: row goes to operator-agent@kernel"
grep -q -- "--source security-watch@dotfiles" "$calls" && ok "watch: row comes from security-watch@dotfiles" || fail "watch: row comes from security-watch@dotfiles"
run_watch
expect "watch: the same bundle isn't filed twice" "$(wc -l < "$calls" | tr -d ' ')" 1
mkdir "$plugins/Other.bundle"
STUB_RIG_EXIT=1 run_watch
grep -qx "Other.bundle" "$scratch/seen" && fail "watch: a failed filing is not remembered" || ok "watch: a failed filing is not remembered"
run_watch
expect "watch: a failed filing is retried" "$(grep -c Other.bundle "$calls")" 2

# --- daemon bearer checks ------------------------------------------------
check="$here/check-bearer-checks.sh"
status_stub() {
  cat > "$scratch/rig" <<EOF
#!/bin/sh
[ "\$1 \$2" = "status --json" ] || exit 2
printf '%s\n' '$1'
EOF
  chmod +x "$scratch/rig"
}
bearer() {
  status_stub "$2"
  if RIG="$scratch/rig" sh "$check" >/dev/null 2>&1; then got=pass; else got=fail; fi
  expect "bearer: $1" "$got" "$3"
}
bearer "both configured"   '{"daemon":{"bearerChecks":{"operator":"configured","terminal":"configured"}}}' pass
bearer "both absent"       '{"daemon":{"bearerChecks":{"operator":"absent","terminal":"absent"}}}' fail
bearer "terminal absent"   '{"daemon":{"bearerChecks":{"operator":"configured","terminal":"absent"}}}' fail
bearer "no bearerChecks"   '{"daemon":{"state":"stopped"}}' fail
bearer "not json"          'daemon down' fail

[ "$failures" -eq 0 ] || { echo "$failures local hardening case(s) failed"; exit 1; }
