"""Flags anything that appears in the SecurityAgent plugin folder (VID-857).

The folder is empty on this Mac; the Codex lock-screen plugin landing there
would let the CUAService socket unlock the screen. Files one queue row per
new entry to operator-agent@kernel and remembers the entry only once the row
is filed, so a failed filing is retried on the next change.

Entry names come from the filesystem, so the row shows a cleaned, capped
copy: the agent reading the row never sees raw control characters or a
name crafted to read as instructions.
"""

import argparse
import json
import os
import subprocess
import sys

PLUGIN_DIR = "/Library/Security/SecurityAgentPlugins"
SEEN_NAME = os.path.join("Library", "Application Support", "dotfiles",
                         "security-plugins.seen")
SOURCE = "security-watch@dotfiles"
DESTINATION = "operator-agent@kernel"
NAME_CHARS = set("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
                 "0123456789._-+ ")
NAME_MAX = 80


def shown(name):
    """The name as the row shows it: a small character set, capped."""
    return "".join(c if c in NAME_CHARS else "?" for c in name)[:NAME_MAX]


def entries(folder):
    """Every entry in folder, hidden ones and broken symlinks included."""
    try:
        return sorted(os.listdir(folder))
    except FileNotFoundError:
        return []


def load_seen(path):
    """Names already filed. One JSON string per line, so any name fits."""
    try:
        with open(path, encoding="utf-8") as f:
            lines = f.read().splitlines()
    except FileNotFoundError:
        return set()
    seen = set()
    for line in lines:
        try:
            name = json.loads(line)
        except ValueError:
            continue
        if isinstance(name, str):
            seen.add(name)
    return seen


def remember(path, name):
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "a", encoding="utf-8") as f:
        f.write(json.dumps(name) + "\n")


def row_args(rig, folder, name):
    label = shown(name)
    return [
        rig, "queue", "create",
        "--source", SOURCE,
        "--destination", DESTINATION,
        "--priority", "urgent",
        "--tags", "security,vid-857",
        "--summary", f"New SecurityAgent plugin: {label}",
        "--body",
        f"A new entry appeared in {folder}: {label}. This folder was empty; "
        "an OpenAI/Codex bundle here (e.g. "
        "CodexComputerUseAuthorizationPlugin.bundle) would let the "
        "CUAService socket unlock the screen. Check who installed it "
        "before anything else (VID-857).",
    ]


def file_row(rig, folder, name, run=subprocess.run):
    try:
        done = run(row_args(rig, folder, name), stdout=subprocess.DEVNULL,
                   stderr=subprocess.DEVNULL, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return False
    return done.returncode == 0


def watch(folder, seen_file, rig, err, run=subprocess.run):
    """File a row for every unseen entry. Returns the names filed."""
    if not os.path.isdir(folder):
        return []
    seen = load_seen(seen_file)
    filed = []
    for name in entries(folder):
        if name in seen:
            continue
        if file_row(rig, folder, name, run):
            remember(seen_file, name)
            filed.append(name)
        else:
            print(f"watch-security-plugins: could not file a row for "
                  f"{shown(name)}; will retry on the next change", file=err)
    return filed


def parse_args(argv, env):
    home = env.get("HOME", "")
    parser = argparse.ArgumentParser(add_help=False)
    parser.add_argument("--dir", default=PLUGIN_DIR)
    parser.add_argument("--seen", default=os.path.join(home, SEEN_NAME))
    parser.add_argument("--rig", default="rig")
    return parser.parse_args(argv)


def main(argv=None, env=None, err=None, run=subprocess.run):
    argv = sys.argv[1:] if argv is None else argv
    env = os.environ if env is None else env
    err = sys.stderr if err is None else err
    args = parse_args(argv, env)
    watch(args.dir, args.seen, args.rig, err, run)
    return 0


if __name__ == "__main__":
    sys.exit(main())
