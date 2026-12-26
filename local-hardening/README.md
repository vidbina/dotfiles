# Local account hardening

Other accounts on this Mac could reach things only the owner should
([VID-857](https://linear.app/asabina/issue/VID-857)): the OpenRig daemon on
`127.0.0.1:7433` answers any local caller, and Codex Computer Use leaves a
world-connectable socket in `/tmp`. Today the only other accounts are service
accounts, but `_github-runner` ([ci/github-runner](../ci/github-runner/README.md),
VID-855) is a real one. This module closes what a nix-darwin switch can
close. The OpenRig tokens, the compaction folder and `~/.openrig`'s mode are
in README.org's *rigwake* and *OpenRig home permissions* sections.

| File | What it is |
|---|---|
| `default.nix` | the nix-darwin module, imported for berlin26-m5pro in `machines.nix` |
| `pf-openrig.conf` | the pf rule |
| `lock_cuaservice_dir.py` | keeps the CUAService folder at 700 |
| `watch_security_plugins.py` | files a queue row per new SecurityAgent plugin |
| `check_bearer_checks.py` | checks the daemon runs with both bearer tokens |
| `test_local_hardening.py` | their tests, run by `make test` (CI's `hook-tests` job) |

- **pf: only the owner connects to 7433.** One rule in its own anchor,
  `com.apple/dotfiles-openrig`. pf matches a loopback client's packets on the
  way out to the socket's owner, so `user != 501` drops every other account's
  connection, root's included, for `127.0.0.1` and `::1` alike. Unix sockets
  aren't covered. The anchor sits next to the runner's
  (`com.apple/dotfiles-github-runner`) rather than inside it, so either can be
  flushed or inspected alone, and it has its own loader daemon so it doesn't
  depend on the runner module staying in `machines.nix`. Both daemons run
  `pfctl -E`; each takes its own enable reference, and pf stays on host-wide
  (see the runner's README).
- **Codex Computer Use off.** `/etc/codex/requirements.toml` sets
  `[features] computer_use = false` and
  `[computer_use] allow_locked_computer_use = false`, the keys OpenAI documents
  for this ([managed configuration](https://learn.chatgpt.com/docs/enterprise/managed-configuration.md)).
  It is the lowest-precedence requirements layer: cloud admin policy and MDM
  rank above it, and this Mac has neither. Per the docs, the locked-use key
  removes the control but doesn't turn off locked use that is already enabled.
- **The CUAService folder at 700.** A user agent runs
  `lock_cuaservice_dir.py` at login and whenever `/private/tmp` or the folder
  changes. With `/private/tmp/com.openai.sky.CUAService` at 700 no other
  account can reach the socket inside, whatever the socket's mode. It never
  connects to the socket, needs no sudo (the owner owns the folder), and does
  nothing when the folder is absent, is a symlink or belongs to someone else.
  It opens the folder once without following symlinks and checks and chmods
  that open handle, so a symlink swapped in between can't redirect the chmod.
  It leaves a window each time the app recreates the folder (after a reboot or
  a service restart): from the `mkdir` until launchd fires, usually under a
  second, up to about 10 s (launchd's throttle). It doesn't stop root.
  Watching `/private/tmp` makes it fire on any change there, at most once per
  throttle window; each run is one `open` and exits, so that's cheap.
- **A watch on the SecurityAgent plugin folder.**
  `/Library/Security/SecurityAgentPlugins` is empty today. The Codex
  lock-screen plugin (`CodexComputerUseAuthorizationPlugin.bundle`) is what
  would turn the socket into a screen-unlock path, so a user agent watches the
  folder and files one queue row to `operator-agent@kernel` per new entry,
  from `security-watch@dotfiles`. An entry is remembered only once its row is
  filed, so a failed filing is retried on the next change. The row shows the
  entry's name cleaned to a small character set and capped, since a file name
  could otherwise carry text meant for the agent reading the row. VID-859's
  scheduled checks (#194) also flag this folder once a day, so a new bundle
  yields two rows: this one within seconds, and the daily one as a standing
  reminder until it's dealt with. That's intended; if it gets noisy, drop this
  agent in favour of the daily check.
- **The bearer-token check.** `rig up`, `rig start` and `rig context` can
  start a downed daemon without `rigwake`, and then it runs without tokens.
  `python3 local-hardening/check_bearer_checks.py` exits non-zero unless
  `rig status --json` reports both bearer checks as `configured`, and never
  prints a token. Nothing schedules it yet; that belongs with VID-859's daily
  listener check. The pf rule still holds when the tokens are missing.

The tests use scratch folders and stub commands only: no pf, no real socket
folder, no plugin folder, no queue and no daemon.
