#!/bin/sh
# Tangled from README.org
# Keeps Codex Computer Use's socket folder at 700 so no other account can
# reach the socket inside (VID-857). Run by a launchd user agent at login and
# whenever /private/tmp or the folder changes. Never touches the socket.
# Silent and does nothing when the folder is absent, is a symlink, or isn't
# owned by the user running this.
dir="${CUASERVICE_DIR:-/private/tmp/com.openai.sky.CUAService}"

[ -d "$dir" ] || exit 0
[ -L "$dir" ] && exit 0
[ "$(/usr/bin/stat -f %u "$dir")" = "$(/usr/bin/id -u)" ] || exit 0
/bin/chmod 700 "$dir"
