"""rigawake auto: keep the Mac awake while rig work is pending (VID-871).

A launchd agent runs this every few minutes. It reads what is pending from
`rig` (read-only JSON), decides, and acts only through `rigawake hold` and
`rigawake release`, which own every rule about Amphetamine sessions,
including leaving the owner's own session alone. No LLM, no pmset writes.
Tangled from README.org; edit it there.

Pending means, from the kernel's design (operator-agent@kernel owns the
policy file and agreed points A and B on 2026-12-27):
- a queue row in progress, unless its seat is stuck at a prompt;
- a blocked row whose backstop is a timer or watchdog (`watchdog:<id>`)
  due within the look-ahead, whatever it is blocked on. Stuck-sweep
  backstops and rows waiting on a person without a timer don't count;
- a seat whose activity is `working`.
"""

import argparse
import json
import math
import os
import subprocess
import sys
import tomllib
from datetime import datetime, timedelta, timezone
from pathlib import Path

# The policy file's values on 2026-12-22; used for any key it lacks.
DEFAULTS = {
    "enabled": True,
    "require_ac_power": True,
    "hold_chunk_max_minutes": 120,
    "margin_minutes": 15,
    "release_grace_minutes": 15,
    "lookahead_hours": 6,
}


def load_policy(path):
    policy = dict(DEFAULTS)
    try:
        with open(path, "rb") as f:
            data = tomllib.load(f)
    except FileNotFoundError:
        return policy
    for key, default in DEFAULTS.items():
        value = data.get(key, default)
        if type(value) is type(default):
            policy[key] = value
    return policy


def parse_time(text):
    """An ISO-8601 time from rig (ending in Z) as an aware datetime."""
    if not isinstance(text, str) or not text:
        return None
    try:
        return datetime.fromisoformat(text.replace("Z", "+00:00"))
    except ValueError:
        return None


def first_json(text):
    """The first JSON value in text; rig may print a notice after it."""
    text = text.lstrip()
    if not text:
        return None
    try:
        value, _ = json.JSONDecoder().raw_decode(text)
    except ValueError:
        return None
    return value


def entries(value):
    """A list of records, whether rig sent a bare array or an envelope."""
    if isinstance(value, list):
        return value
    if isinstance(value, dict):
        for key in ("entries", "items", "rows"):
            if isinstance(value.get(key), list):
                return value[key]
    return []


def pending(rows, nodes, now, policy):
    """What keeps the Mac awake: a list of (kind, name, due) tuples.

    due is a datetime for timers, None for work happening now.
    """
    horizon = now + timedelta(hours=policy["lookahead_hours"])
    found = []
    for row in rows:
        if not isinstance(row, dict):
            continue
        qid = row.get("qitemId", "?")
        state = row.get("state")
        pickup = (row.get("pickup") or {}).get("state")
        if state == "in-progress":
            # A seat at a permission prompt doesn't move while awake.
            if pickup != "needs-input":
                found.append(("row", qid, None))
        elif state == "blocked":
            backstop = (row.get("waiting") or {}).get("nextBackstop") or {}
            mechanism = backstop.get("mechanism") or ""
            due = parse_time(backstop.get("dueAt"))
            if mechanism.startswith("watchdog:") and due and due <= horizon:
                found.append(("timer", qid, max(due, now)))
    for node in nodes:
        if not isinstance(node, dict):
            continue
        activity = (node.get("activityState") or {}).get("activity")
        if activity == "working":
            found.append(("seat", node.get("canonicalSessionName", "?"), None))
    return found


def hold_minutes(items, now, policy):
    """Minutes to hold: until the latest due time plus the margin, capped."""
    latest = max([due for _, _, due in items if due] + [now])
    until = latest + timedelta(minutes=policy["margin_minutes"])
    minutes = math.ceil((until - now).total_seconds() / 60)
    return max(1, min(minutes, policy["hold_chunk_max_minutes"]))


def describe(items):
    counts = {}
    for kind, _, _ in items:
        counts[kind] = counts.get(kind, 0) + 1
    names = ", ".join(name for _, name, _ in items[:5])
    more = f" +{len(items) - 5} more" if len(items) > 5 else ""
    summary = ", ".join(f"{n} {kind}{'s' if n > 1 else ''}"
                        for kind, n in sorted(counts.items()))
    return f"{summary} ({names}{more})"


def decide(items, state, now, on_ac, napping, policy):
    """The action for this tick: ("hold", minutes, reason), ("release",
    reason), ("wait", reason) or ("skip", reason)."""
    if not policy["enabled"]:
        return ("skip", "disabled in the policy file")
    if napping:
        return ("skip", "the rigs are napping (rignap)")
    if policy["require_ac_power"] and on_ac is False:
        if state.get("holding"):
            return ("release", "on battery")
        return ("skip", "on battery")
    if policy["require_ac_power"] and on_ac is None:
        return ("skip", "power source unknown")
    if items:
        return ("hold", hold_minutes(items, now, policy), describe(items))
    last = parse_time(state.get("last_pending_at"))
    grace = timedelta(minutes=policy["release_grace_minutes"])
    if last and now - last < grace:
        return ("wait", "nothing pending, inside the release grace")
    if state.get("holding"):
        return ("release", "nothing pending for the grace period")
    return ("wait", "nothing pending")


def run(argv, env):
    """Run a command; (exit code, stdout, stderr). A missing binary is 127."""
    try:
        done = subprocess.run(argv, capture_output=True, text=True,
                              timeout=60, env=dict(env))
    except FileNotFoundError:
        return 127, "", f"{argv[0]}: not found"
    except subprocess.TimeoutExpired:
        return 124, "", f"{argv[0]}: timed out"
    return done.returncode, done.stdout, done.stderr


def read_rig(rig, env):
    """(rows, nodes), or None when rig can't be read."""
    code, out, _ = run([rig, "queue", "list", "-A",
                        "--state", "in-progress,blocked",
                        "--full", "--json", "--limit", "1000"], env)
    rows = first_json(out) if code == 0 else None
    if rows is None:
        return None
    # Exit 3 is a partial result: some rig's seats couldn't be read.
    code, out, _ = run([rig, "ps", "--nodes", "-A", "--json",
                        "--fields", "canonicalSessionName,activityState",
                        "--limit", "1000"], env)
    nodes = first_json(out) if code in (0, 3) else None
    if nodes is None:
        return None
    return entries(rows), entries(nodes)


def on_ac_power(pmset, env):
    """True on AC, False on battery, None if pmset can't say."""
    code, out, _ = run([pmset, "-g", "batt"], env)
    if code != 0:
        return None
    if "AC Power" in out:
        return True
    if "Battery Power" in out:
        return False
    return None


def load_state(path):
    try:
        with open(path, encoding="utf-8") as f:
            state = json.load(f)
    except (OSError, ValueError):
        return {}
    return state if isinstance(state, dict) else {}


def save_state(path, state):
    path.parent.mkdir(parents=True, exist_ok=True)
    tmp = path.with_suffix(".tmp")
    tmp.write_text(json.dumps(state, indent=2) + "\n", encoding="utf-8")
    tmp.replace(path)


def log_line(path, now, text):
    path.parent.mkdir(parents=True, exist_ok=True)
    stamp = now.strftime("%Y-%m-%dT%H:%M:%SZ")
    with open(path, "a", encoding="utf-8") as f:
        f.write(f"{stamp} {text}\n")


def tick(now, env, out):
    """One evaluation. Returns the exit code."""
    home = Path(env.get("HOME") or Path.home())
    policy = load_policy(env.get("RIGAWAKE_POLICY",
                                 home / ".openrig/workspace/kernel/rigawake-policy.toml"))
    log = Path(env.get("RIGAWAKE_LOG",
                       home / ".openrig/workspace/kernel/rigawake.log"))
    state_path = home / ".openrig/rigawake-auto.json"
    napping = (home / ".openrig/rignap-state.json").exists()
    rig = env.get("RIG", "rig")
    rigawake = env.get("RIGAWAKE", "rigawake")
    pmset = env.get("PMSET", "pmset")

    state = load_state(state_path)
    on_ac = on_ac_power(pmset, env) if policy["require_ac_power"] else True

    items = []
    if policy["enabled"] and not napping and on_ac:
        read = read_rig(rig, env)
        if read is None:
            action = ("skip", "rig couldn't be read (is the daemon up?)")
            return finish(action, state, state_path, log, now, out)
        items = pending(*read, now, policy)
        if items:
            state["last_pending_at"] = now.strftime("%Y-%m-%dT%H:%M:%SZ")

    action = decide(items, state, now, on_ac, napping, policy)

    if action[0] == "hold":
        _, minutes, reason = action
        code, stdout, stderr = run([rigawake, "hold", str(minutes),
                                    "--reason", f"auto: {reason}"], env)
        result = (stdout or stderr).strip().splitlines()
        result = result[0] if result else f"exit {code}"
        if code != 0:
            action = ("skip", f"rigawake hold failed: {result}")
        else:
            verb = result.split(":", 1)[0].split(" ", 1)[0]
            # Ours after a start or an extend, or when rigawake says the
            # covering session is ours; any other session is the owner's.
            state["holding"] = (verb in ("Started", "Extended")
                                or result.startswith("Covered: our session"))
            if verb in ("Started", "Extended"):
                action = (verb.lower(), f"{minutes}m for {reason}")
            else:
                action = ("held", f"{result} [{reason}]")
    elif action[0] == "release":
        code, stdout, stderr = run([rigawake, "release"], env)
        result = (stdout or stderr).strip().splitlines()
        result = result[0] if result else f"exit {code}"
        if code != 0:
            action = ("skip", f"rigawake release failed: {result}")
        else:
            state["holding"] = False
            action = ("release", f"{action[1]}: {result}")
    return finish(action, state, state_path, log, now, out)


# Logged every time: they change the session. Others are logged only when
# their kind changes from the last tick, so the log stays one line per change.
ALWAYS_LOG = {"started", "extended", "release"}


def finish(action, state, state_path, log, now, out):
    kind, text = action[0], str(action[-1])
    line = f"{kind}: {text}"
    print(line, file=out)
    last_kind = (state.get("last") or [None])[0]
    if kind in ALWAYS_LOG or kind != last_kind:
        log_line(log, now, line)
    state["last"] = [kind, text]
    save_state(state_path, state)
    return 0


def main(argv=None, env=None, out=None, now=None):
    parser = argparse.ArgumentParser(
        prog="rigawake auto",
        description="Hold or release the Mac's awake state from rig's "
                    "pending work, once. A launchd agent runs it on a timer.")
    parser.parse_args(argv)
    env = os.environ if env is None else env
    out = sys.stdout if out is None else out
    now = datetime.now(timezone.utc) if now is None else now
    return tick(now, env, out)


if __name__ == "__main__":
    sys.exit(main())
