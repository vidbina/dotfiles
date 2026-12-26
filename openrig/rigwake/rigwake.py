"""rigwake: start the OpenRig daemon and restore the rigs rignap put to sleep.

Undoes rignap (VID-752). Reads ~/.openrig/rignap-state.json, starts the
daemon if it isn't running, restores the recorded rigs (the kernel through
`rig up kernel --existing` if the daemon didn't bring it back), opens their
viewers, and removes the state file once every recorded rig is running.
Without a state file and with the daemon down, it falls back to
`rig start --last`. --daemon-only starts the daemon and stops there.

The daemon starts with a clean environment (VID-741): only HOME, USER,
LOGNAME, SHELL, TMPDIR, LANG, a fixed PATH, OPENRIG_COMPACTION_OUT_ROOT and,
when ~/.openrig/terminal-token is usable, both bearer tokens (VID-857). The
token goes into the daemon's environment, never onto a command line and
never to stdout. It is minted into a 600 file when missing, and used only
when that file is a regular 600 file the user owns.
"""

import json
import os
import pwd
import secrets
import stat
import subprocess
import sys

USAGE = """usage: rigwake [--yes] [--daemon-only]
Start the daemon and restore the rigs rignap put to sleep.
--daemon-only starts the daemon only: no rig start, rig up or viewers."""

TOKEN_NAMES = ("OPENRIG_TERMINAL_BEARER_TOKEN", "OPENRIG_AUTH_BEARER_TOKEN")


class Stop(Exception):
    """Ends the run with an exit code; the message is already printed."""

    def __init__(self, code):
        super().__init__(code)
        self.code = code


class Ctx:
    """Everything rigwake touches, so tests can swap each piece."""

    def __init__(self, env, clean_path, run=subprocess.run, out=None,
                 err=None, ask=input, uid=None):
        self.env = env
        self.home = env.get("HOME", "")
        self.clean_path = env.get("RIGWAKE_PATH") or clean_path
        self.run = run
        self.out = sys.stdout if out is None else out
        self.err = sys.stderr if err is None else err
        self.ask = ask
        self.uid = os.getuid() if uid is None else uid

    @property
    def openrig(self):
        return os.path.join(self.home, ".openrig")

    @property
    def state_file(self):
        return os.path.join(self.openrig, "rignap-state.json")

    @property
    def token_file(self):
        return os.path.join(self.openrig, "terminal-token")

    @property
    def compaction_root(self):
        return os.path.join(self.openrig, "private", "compaction-restore")

    def say(self, text=""):
        print(text, file=self.out)

    def warn(self, text):
        print(text, file=self.err)


# --- the daemon's token --------------------------------------------------

def mint_token(ctx):
    """Write a fresh token into a new 600 file, unless something is already
    at that path (a dangling symlink included). Never prints the token."""
    path = ctx.token_file
    if os.path.lexists(path):
        return
    os.makedirs(os.path.dirname(path), exist_ok=True)
    flags = os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_NOFOLLOW
    try:
        fd = os.open(path, flags, 0o600)
    except OSError:
        ctx.warn(f"rigwake: couldn't mint {path}.")
        return
    try:
        with os.fdopen(fd, "w") as f:
            f.write(secrets.token_hex(32) + "\n")
    except OSError:
        try:
            os.unlink(path)
        except OSError:
            pass
        ctx.warn(f"rigwake: couldn't mint {path}.")
        return
    ctx.say(f"Minted a daemon token in {path} (mode 600).")


def read_token(ctx):
    """The token, or None unless the file is a non-empty regular 600 file
    the user owns. The file is opened without following symlinks and checked
    on that open handle."""
    try:
        fd = os.open(ctx.token_file, os.O_RDONLY | os.O_NOFOLLOW)
    except OSError:
        return None
    try:
        st = os.fstat(fd)
        if (not stat.S_ISREG(st.st_mode) or stat.S_IMODE(st.st_mode) != 0o600
                or st.st_uid != ctx.uid or st.st_size == 0):
            return None
        with os.fdopen(fd) as f:
            fd = None
            token = f.read().rstrip("\n")
    finally:
        if fd is not None:
            os.close(fd)
    return token or None


# --- the daemon ----------------------------------------------------------

def daemon_up(ctx):
    try:
        done = ctx.run(["rig", "daemon", "status"], capture_output=True,
                       text=True)
    except OSError:
        return False
    return (done.stdout or "").startswith("Daemon running on port")


def find_rig(clean_path):
    for d in clean_path.split(":"):
        candidate = os.path.join(d, "rig")
        if d and os.path.isfile(candidate) and os.access(candidate, os.X_OK):
            return candidate
    return None


def user_name(ctx):
    try:
        return pwd.getpwuid(ctx.uid).pw_name
    except KeyError:
        return str(ctx.uid)


def daemon_env(ctx, token):
    """The daemon's whole environment: nothing inherited but these."""
    env = {
        "HOME": ctx.home,
        "USER": ctx.env.get("USER") or user_name(ctx),
        "LOGNAME": ctx.env.get("LOGNAME") or user_name(ctx),
        "SHELL": ctx.env.get("SHELL") or "/bin/zsh",
        "TMPDIR": ctx.env.get("TMPDIR") or "/tmp",
        "LANG": ctx.env.get("LANG") or "en_US.UTF-8",
        "PATH": ctx.clean_path,
        "OPENRIG_COMPACTION_OUT_ROOT": ctx.compaction_root,
    }
    if token:
        for name in TOKEN_NAMES:
            env[name] = token
    return env


def ensure_private_dir(ctx):
    private = os.path.join(ctx.openrig, "private")
    if not os.path.isdir(private):
        os.makedirs(ctx.openrig, exist_ok=True)
        os.mkdir(private)
        os.chmod(private, 0o700)


def start_daemon(ctx, *extra):
    """Start the daemon with a clean environment. Returns True when
    `rig daemon start` exited 0."""
    rig_bin = find_rig(ctx.clean_path)
    if rig_bin is None:
        ctx.warn(f"rigwake: no rig found on {ctx.clean_path}")
        return False
    mint_token(ctx)
    token = read_token(ctx)
    if token is None:
        ctx.warn(f"rigwake: no usable token at {ctx.token_file} (a 600 file "
                 "you own); starting the daemon without tokens.")
    ensure_private_dir(ctx)
    ctx.say(f"Starting the daemon ({rig_bin})...")
    try:
        done = ctx.run([rig_bin, "daemon", "start", *extra],
                       env=daemon_env(ctx, token))
    except OSError:
        return False
    return done.returncode == 0


def start_and_check(ctx, *extra):
    if not start_daemon(ctx, *extra):
        ctx.warn("rigwake: rig daemon start reported a problem; checking "
                 "whether it came up.")
    if not daemon_up(ctx):
        ctx.warn("rigwake: the daemon isn't running. Check rig daemon logs.")
        raise Stop(1)


# --- rigs ----------------------------------------------------------------

def running_rigs(ctx):
    done = ctx.run(["rig", "ps", "--json"], capture_output=True, text=True)
    if done.returncode != 0:
        ctx.warn("rigwake: rig ps --json failed.")
        raise Stop(1)
    try:
        rows = json.loads(done.stdout)
    except ValueError:
        ctx.warn("rigwake: rig ps --json gave unreadable output.")
        raise Stop(1)
    return [r.get("name") for r in rows
            if isinstance(r, dict) and r.get("status") == "running"]


def recorded_rigs(ctx):
    try:
        with open(ctx.state_file, encoding="utf-8") as f:
            return [str(r) for r in json.load(f)["rigs"]]
    except FileNotFoundError:
        return None
    except (ValueError, KeyError, TypeError):
        ctx.warn(f"rigwake: unreadable {ctx.state_file}.")
        raise Stop(1)


def rig_cmd(ctx, args, problem):
    try:
        done = ctx.run(["rig", *args])
        ok = done.returncode == 0
    except OSError:
        ok = False
    if not ok:
        ctx.warn(f"rigwake: {problem} reported a problem.")


def remove_state(ctx):
    try:
        os.unlink(ctx.state_file)
    except FileNotFoundError:
        pass


def confirm(ctx, assume_yes):
    if assume_yes:
        return
    try:
        answer = ctx.ask("Go ahead? [y/N] ")
    except EOFError:
        answer = ""
    if answer.strip() not in ("y", "Y", "yes", "YES"):
        ctx.say("Nothing started.")
        raise Stop(1)


# --- the two modes -------------------------------------------------------

def daemon_only(ctx, assume_yes):
    if daemon_up(ctx):
        ctx.say("The daemon is already running: nothing to do.")
        return 0
    ctx.say("rigwake will start the daemon only (no rig start, no rig up, "
            "no viewers).")
    confirm(ctx, assume_yes)
    start_and_check(ctx)
    ctx.say("Daemon running.")
    return 0


def wake(ctx, assume_yes):
    recorded = recorded_rigs(ctx)
    have_state = recorded is not None
    recorded = recorded or []

    daemon_was_up = daemon_up(ctx)
    running = running_rigs(ctx) if daemon_was_up else []

    if not have_state and daemon_was_up:
        ctx.say(f"The daemon is running and no nap is recorded in "
                f"{ctx.state_file}: nothing to do.")
        return 0

    kernel_recorded = "kernel" in recorded
    to_start = [r for r in recorded if r != "kernel" and r not in running]
    kernel_needed = ((kernel_recorded or not have_state)
                     and "kernel" not in running)

    if daemon_was_up and not to_start and not kernel_needed:
        ctx.say(f"Everything recorded is already running: {' '.join(recorded)}")
        remove_state(ctx)
        ctx.say(f"Removed {ctx.state_file}.")
        return 0

    ctx.say("rigwake will:")
    if daemon_was_up:
        ctx.say("  - leave the daemon as it is (already running)")
    else:
        ctx.say("  - start the daemon with a clean environment and wait for "
                "the kernel")
    if not have_state:
        ctx.say("  - restore the rigs that were last running (rig start "
                f"--last): no state file at {ctx.state_file}")
    elif to_start:
        ctx.say(f"  - restore: {' '.join(to_start)} (rig start --rigs)")
    ctx.say("  - bring the kernel back with rig up kernel --existing if it "
            "isn't up by then")
    ctx.say("  - open viewers (rig terminal open --all, and the kernel in a "
            "window)")

    confirm(ctx, assume_yes)

    if not daemon_was_up:
        start_and_check(ctx, "--wait-for-kernel")

    running = running_rigs(ctx)
    if not have_state:
        ctx.say("No state file: restoring the rigs that were last running "
                "(rig start --last).")
        rig_cmd(ctx, ["start", "--last"], "rig start --last")
    else:
        to_start = [r for r in recorded
                    if r != "kernel" and r not in running]
        if to_start:
            ctx.say(f"Restoring: {' '.join(to_start)}")
            rig_cmd(ctx, ["start", "--rigs", *to_start], "rig start")

    running = running_rigs(ctx)
    if (kernel_recorded or not have_state) and "kernel" not in running:
        ctx.say("The kernel isn't up yet: rig up kernel --existing")
        rig_cmd(ctx, ["up", "kernel", "--existing"], "rig up kernel")

    ctx.say("Opening viewers...")
    rig_cmd(ctx, ["terminal", "open", "--all"], "rig terminal open --all")
    rig_cmd(ctx, ["terminal", "open", "saved:kernel", "--window"],
            "opening the kernel view")

    running = running_rigs(ctx)
    if not have_state:
        ctx.say()
        ctx.say(f"Running: {' '.join(running)}")
        return 0
    missing = [r for r in recorded if r not in running]
    ctx.say()
    if not missing:
        remove_state(ctx)
        ctx.say(f"Awake: {' '.join(recorded)}. Removed {ctx.state_file}.")
        return 0
    ctx.warn(f"Still down: {' '.join(missing)}. Keeping {ctx.state_file}; "
             "run rigwake again once they're fixed.")
    return 1


# --- entry ---------------------------------------------------------------

def parse(argv, ctx):
    """(assume_yes, daemon_only); --path is taken by main()."""
    assume_yes = only = False
    for arg in argv:
        if arg in ("--yes", "-y"):
            assume_yes = True
        elif arg == "--daemon-only":
            only = True
        elif arg in ("-h", "--help"):
            ctx.say(USAGE)
            raise Stop(0)
        else:
            ctx.warn(f"rigwake: unknown argument: {arg}")
            raise Stop(2)
    return assume_yes, only


def split_path_arg(argv):
    """The nix wrapper passes the clean PATH as --path=...; take it off."""
    clean_path, rest = "", []
    for arg in argv:
        if arg.startswith("--path="):
            clean_path = arg[len("--path="):]
        else:
            rest.append(arg)
    return clean_path, rest


def main(argv=None, env=None, **ctx_kwargs):
    argv = sys.argv[1:] if argv is None else argv
    env = dict(os.environ) if env is None else env
    clean_path, argv = split_path_arg(argv)
    ctx = Ctx(env, clean_path, **ctx_kwargs)
    try:
        assume_yes, only = parse(argv, ctx)
        if env.get("OPENRIG_NODE_ID"):
            ctx.warn("rigwake: this is an OpenRig seat; run rigwake from a "
                     "plain terminal.")
            return 1
        return daemon_only(ctx, assume_yes) if only else wake(ctx, assume_yes)
    except Stop as stop:
        return stop.code


if __name__ == "__main__":
    sys.exit(main())
