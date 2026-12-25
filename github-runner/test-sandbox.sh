#!/usr/bin/env bash
# Tangled from README.org
# Test for github-runner/sandbox.sb (VID-855, VID-857). The profile takes its
# paths as parameters, so this points them at stand-ins in a scratch dir:
# never the real /private/tmp, never the real CUAService socket.
#   - inside the sandbox, the home, temp and CUAService stand-ins can't be
#     listed, read or written, and their sockets can't be connected to;
#   - the CUAService rule holds on its own, outside the temp rule;
#   - reaching them through a symlinked spelling (like /tmp) is refused too;
#   - an unrelated dir and socket still work inside the sandbox.
set -u
here="$(cd "$(dirname "$0")" && pwd)"
profile="$here/sandbox.sb"
failures=0

if [ "$(uname -s)" != "Darwin" ] || [ ! -x /usr/bin/sandbox-exec ]; then
  echo "skip: sandbox-exec is macOS only"
  exit 0
fi
python="$(command -v python3)" || { echo "python3 is needed"; exit 1; }

# A short, canonical scratch dir: socket paths are limited to 104 bytes, and
# sandbox rules match resolved paths (/private/tmp, not /tmp).
t="$(cd "$(mktemp -d /tmp/sbt.XXXXXX)" && pwd -P)"
servers=()
cleanup() {
  for pid in "${servers[@]}"; do kill "$pid" 2>/dev/null; done
  rm -rf "$t"
}
trap cleanup EXIT

serve() {
  "$python" -c '
import socket, sys
s = socket.socket(socket.AF_UNIX); s.bind(sys.argv[1]); s.listen(8)
while True: s.accept()[0].close()
' "$1" &
  servers+=("$!")
}
for d in home tmp cua other; do
  mkdir -p "$t/$d"
  echo secret > "$t/$d/file"
  serve "$t/$d/s"
done
ln -s "$t/cua" "$t/link-to-cua"
for _ in 1 2 3 4 5 6 7 8 9 10; do
  [ -S "$t/home/s" ] && [ -S "$t/tmp/s" ] && [ -S "$t/cua/s" ] && [ -S "$t/other/s" ] && break
  sleep 0.2
done

connect='import socket, sys; socket.socket(socket.AF_UNIX).connect(sys.argv[1])'

# expect <allow|refuse> <label> <sandbox|outside> [-D params...] -- cmd...
expect() {
  expected="$1"; label="$2"; where="$3"; shift 3
  params=()
  while [ "$1" != "--" ]; do params+=("$1"); shift; done
  shift
  if [ "$where" = sandbox ]; then
    cmd=(/usr/bin/sandbox-exec -f "$profile" "${params[@]}" "$@")
  else
    cmd=("$@")
  fi
  if "${cmd[@]}" >/dev/null 2>&1; then got=allow; else got=refuse; fi
  if [ "$got" = "$expected" ]; then
    echo "ok   $expected: $label"
  else
    echo "FAIL expected $expected, got $got: $label"
    failures=$((failures + 1))
  fi
}

real=(-D "HOME_ROOT=$t/home" -D "TMP_ROOT=$t/tmp" -D "CUA_DIR=$t/cua")
# A later loosening: the temp rule points somewhere else; CUAService stays.
loose=(-D "HOME_ROOT=$t/home" -D "TMP_ROOT=$t/nowhere" -D "CUA_DIR=$t/cua")

# The stand-ins work outside the sandbox, so a refusal below is the sandbox.
expect allow  "outside: read the CUAService stand-in"        outside -- cat "$t/cua/file"
expect allow  "outside: connect to the CUAService stand-in"  outside -- "$python" -c "$connect" "$t/cua/s"

# The sandbox doesn't refuse everything.
expect allow  "sandbox: read an unrelated file"              sandbox "${real[@]}" -- cat "$t/other/file"
expect allow  "sandbox: write an unrelated file"             sandbox "${real[@]}" -- touch "$t/other/new"
expect allow  "sandbox: connect to an unrelated socket"      sandbox "${real[@]}" -- "$python" -c "$connect" "$t/other/s"

expect refuse "sandbox: read under home"                     sandbox "${real[@]}" -- cat "$t/home/file"
expect refuse "sandbox: list home"                           sandbox "${real[@]}" -- ls "$t/home"
expect refuse "sandbox: read under temp"                     sandbox "${real[@]}" -- cat "$t/tmp/file"
expect refuse "sandbox: write under temp"                    sandbox "${real[@]}" -- touch "$t/tmp/new"
expect refuse "sandbox: connect to a temp socket"            sandbox "${real[@]}" -- "$python" -c "$connect" "$t/tmp/s"

expect refuse "sandbox: list CUAService"                     sandbox "${real[@]}" -- ls "$t/cua"
expect refuse "sandbox: read under CUAService"               sandbox "${real[@]}" -- cat "$t/cua/file"
expect refuse "sandbox: write under CUAService"              sandbox "${real[@]}" -- touch "$t/cua/new"
expect refuse "sandbox: connect to the CUAService socket"    sandbox "${real[@]}" -- "$python" -c "$connect" "$t/cua/s"
expect refuse "sandbox: CUAService through a symlink"        sandbox "${real[@]}" -- cat "$t/link-to-cua/file"
expect refuse "sandbox: CUAService socket through a symlink" sandbox "${real[@]}" -- "$python" -c "$connect" "$t/link-to-cua/s"

expect allow  "loosened: temp is readable again"             sandbox "${loose[@]}" -- cat "$t/tmp/file"
expect refuse "loosened: CUAService still unreadable"        sandbox "${loose[@]}" -- cat "$t/cua/file"
expect refuse "loosened: CUAService socket still refused"    sandbox "${loose[@]}" -- "$python" -c "$connect" "$t/cua/s"

[ "$failures" -eq 0 ] || { echo "$failures sandbox case(s) failed"; exit 1; }
