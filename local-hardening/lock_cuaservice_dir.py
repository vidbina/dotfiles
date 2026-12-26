"""Keeps Codex Computer Use's socket folder at 700 (VID-857).

With the folder at 700 no other account can reach the socket inside,
whatever the socket's mode. Run by a launchd user agent at login and
whenever /private/tmp or the folder changes. It never opens or connects to
the socket, needs no sudo, and does nothing, silently, when the folder is
absent, is a symlink, isn't a folder or isn't owned by the user running it.

The folder is opened once without following symlinks, and the owner check
and chmod act on that open handle, so swapping the path for a symlink
between the check and the chmod changes nothing.
"""

import os
import stat
import sys

CUA_DIR = "/private/tmp/com.openai.sky.CUAService"
MODE = 0o700


def lock(path, uid=None):
    """Set path to 700 if it is a real folder owned by uid. Returns True
    when it chmodded, False when it left the path alone."""
    uid = os.getuid() if uid is None else uid
    flags = os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW
    try:
        fd = os.open(path, flags)
    except OSError:
        # Absent, a symlink (ELOOP), not a folder, or unreadable.
        return False
    try:
        st = os.fstat(fd)
        if not stat.S_ISDIR(st.st_mode) or st.st_uid != uid:
            return False
        if stat.S_IMODE(st.st_mode) != MODE:
            os.fchmod(fd, MODE)
        return True
    finally:
        os.close(fd)


def main(argv=None):
    argv = sys.argv[1:] if argv is None else argv
    lock(argv[0] if argv else CUA_DIR)
    return 0


if __name__ == "__main__":
    sys.exit(main())
