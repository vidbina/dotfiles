#!/usr/bin/env bash
# Tangled from README.org
# Runs after every job on the self-hosted runner (VID-855). The runner is not
# ephemeral, so empty what the job left in its workspace and temp directory.
# Only paths inside the runner's work directory are touched; the runner's
# state directory (its HOME, holding its registration) is never wiped.
set -u

work_root="/private/var/lib/github-runners/_work/dotfiles"
tmp_root="/private/var/lib/github-runners/tmp"

empty_dir() {
  case "$1" in
    "$work_root"/?*) [ -d "$1" ] && find "$1" -mindepth 1 -delete ;;
    *) echo "runner cleanup: skipping '$1', not under $work_root" >&2 ;;
  esac
}

empty_dir "${GITHUB_WORKSPACE:-}"
empty_dir "${RUNNER_TEMP:-}"
# The jobs' own temp directory (TMPDIR), set by the nix module.
[ -d "$tmp_root" ] && find "$tmp_root" -mindepth 1 -delete
exit 0
