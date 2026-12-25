#!/bin/sh
# Tangled from README.org
# Flags anything that appears in the SecurityAgent plugin folder (VID-857).
# It is empty on this Mac; the Codex lock-screen plugin landing there would let
# the CUAService socket unlock the screen. Files one queue row per new entry
# to operator-agent@kernel and remembers it, so each entry is flagged once.
dir="${PLUGIN_DIR:-/Library/Security/SecurityAgentPlugins}"
seen="${SEEN_FILE:-$HOME/Library/Application Support/dotfiles/security-plugins.seen}"
rig="${RIG:-rig}"

[ -d "$dir" ] || exit 0
/bin/mkdir -p "$(dirname "$seen")"
touch "$seen"

for entry in "$dir"/* "$dir"/.[!.]*; do
  [ -e "$entry" ] || continue
  name="$(basename "$entry")"
  grep -qxF -- "$name" "$seen" && continue
  if "$rig" queue create \
      --source security-plugin-watch@external \
      --destination operator-agent@kernel \
      --priority urgent \
      --tags security,vid-857 \
      --summary "New SecurityAgent plugin: $name" \
      --body "A new entry appeared in $dir: $name. This folder was empty; an OpenAI/Codex bundle here (e.g. CodexComputerUseAuthorizationPlugin.bundle) would let the CUAService socket unlock the screen. Check who installed it before anything else (VID-857)." \
      >/dev/null 2>&1; then
    printf '%s\n' "$name" >> "$seen"
  else
    echo "watch-security-plugins: could not file a row for $name; will retry on the next change" >&2
  fi
done
exit 0
