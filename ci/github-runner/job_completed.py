"""Post-job cleanup for the self-hosted runner (VID-855).

The runner is not ephemeral, so after every job this empties what the job
left in its workspace and temp directory. Only directories inside the
runner's work directory are touched, checked after resolving symlinks and
"..". It also empties the jobs' own temp directory (TMPDIR, set by the nix
module, because /private/tmp is off limits inside the sandbox). The runner's
state directory (its HOME, holding its registration) is never wiped. Always
exits 0: a failed cleanup must not fail the job.
"""

import os
import shutil
import sys

WORK_ROOT = "/private/var/lib/github-runners/_work/dotfiles"
TMP_ROOT = "/private/var/lib/github-runners/tmp"


def inside(root, path):
    """True if path resolves to a directory strictly below root."""
    if not path:
        return False
    real_root = os.path.realpath(root)
    real_path = os.path.realpath(path)
    return (real_path != real_root
            and real_path.startswith(real_root + os.sep))


def empty_dir(path):
    """Remove everything inside path, never following symlinks.

    Returns the error messages, if any; a missing entry is not an error.
    """
    errors = []
    try:
        entries = list(os.scandir(path))
    except OSError as e:
        return [f"cannot list '{path}': {e.strerror}"]
    for entry in entries:
        try:
            if entry.is_dir(follow_symlinks=False):
                shutil.rmtree(entry.path)
            else:
                os.unlink(entry.path)
        except FileNotFoundError:
            pass
        except OSError as e:
            errors.append(f"cannot remove '{entry.path}': {e.strerror}")
    return errors


def targets(env):
    """The directories this job may have written to, from its env."""
    return [env.get("GITHUB_WORKSPACE", ""), env.get("RUNNER_TEMP", "")]


def clean(paths, root, err):
    for path in paths:
        if not inside(root, path):
            print(f"runner cleanup: skipping '{path}', not under {root}",
                  file=err)
            continue
        if not os.path.isdir(path) or os.path.islink(path):
            continue
        for message in empty_dir(path):
            print(f"runner cleanup: {message}", file=err)


def clean_tmp(tmp_root, err):
    """Empty the jobs' temp dir, a fixed path rather than one from the job.
    """
    if not os.path.isdir(tmp_root) or os.path.islink(tmp_root):
        return
    for message in empty_dir(tmp_root):
        print(f"runner cleanup: {message}", file=err)


def main(env=None, root=WORK_ROOT, tmp_root=TMP_ROOT, err=None):
    env = os.environ if env is None else env
    err = sys.stderr if err is None else err
    clean(targets(env), root, err)
    clean_tmp(tmp_root, err)
    return 0


if __name__ == "__main__":
    sys.exit(main())
