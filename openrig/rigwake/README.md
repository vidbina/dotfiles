# rigwake

`rigwake` undoes `rignap` ([VID-752](https://linear.app/asabina/issue/VID-752)). It reads `~/.openrig/rignap-state.json`, starts the daemon if it isn't running, restores the recorded rigs (the kernel through `rig up kernel --existing` if the daemon didn't bring it back), opens their viewers, and removes the state file once every recorded rig is running. Without a state file and with the daemon down, it falls back to `rig start --last`.

| File | What it is |
|---|---|
| `rigwake.py` | the logic |
| `test_rigwake.py` | its tests, with a fake `rig` and a temp `HOME`; run by `make test` (CI's `hook-tests` job) |
| `default.nix` | the home-manager module: a one-line `rigwake` wrapper that runs `rigwake.py` with python3 by store path and passes the daemon's `PATH` |

## The daemon's environment

The daemon starts with a clean environment, so it doesn't inherit whatever terminal, devshell or seat `rigwake` runs from ([VID-741](https://linear.app/asabina/issue/VID-741)). It gets only:

- `HOME`, `USER`, `LOGNAME`, `SHELL`, `TMPDIR` and `LANG`, from the caller, with defaults when they're unset;
- a `PATH` of the user and system profiles plus `/opt/homebrew/bin`: `rig` and `tmux` are in the user profile, and `herdr` and `claude` in Homebrew. `RIGWAKE_PATH` overrides it, only for testing against a stub `rig`;
- `OPENRIG_COMPACTION_OUT_ROOT=~/.openrig/private/compaction-restore` ([VID-857](https://linear.app/asabina/issue/VID-857)), so seats write their compaction packets (reconstructed transcripts) inside the 700 `~/.openrig/private` instead of a shared `/tmp` folder. OpenRig starts each seat's pane with a clean environment and copies in only the names in tmux's `update-environment`, so [tmux.conf](../../tmux.conf) lists this one. Seats get it when the daemon starts them, after the next full `rignap`/`rigwake` (and once the tmux server has the new config);
- both bearer tokens, `OPENRIG_TERMINAL_BEARER_TOKEN` and `OPENRIG_AUTH_BEARER_TOKEN`, with the same value, read from `~/.openrig/terminal-token` (VID-857).

`rigwake` starts the daemon with exactly that environment. Nothing else is inherited, and the token is never on a command line, where `ps` would show it to every account.

## The token

The token is per machine. If nothing is at `~/.openrig/terminal-token`, `rigwake` mints one into a new 600 file (32 random bytes, hex) and says so, without printing it. It never writes through a symlink. The token is used only if the file is a non-empty regular file you own with mode 600; the check is made on the opened file, without following symlinks. Otherwise the daemon starts without tokens and `rigwake` says so in one line. The value is never printed and never in the nix store.

The daemon never passes its credentials on to tmux or seats (OpenRig's `adapters/tmux-credential-env.js`), so the tokens stay in the daemon. Every seat's `rig` CLI reads `~/.openrig/terminal-token` by itself (OpenRig 0.8.0, `dist/client.js`), so seats need no relaunch.

The token is not global authentication. In OpenRig 0.8.0 (`daemon/dist/middleware/auth-bearer-token.js`) only routes that mount the bearer check enforce it: terminal and transport requests check the terminal token, and operator-gated writes (Mission Control actions, pairing decisions) check the operator token. A caller without the token, such as another local account or a process that can't read the 600 file, gets 401 with `unauthorized` on those routes. Every other route behaves as before. When `rigwake` starts the daemon without tokens, nothing changes from today.

## Asking first, and --daemon-only

Like `rignap`, it refuses inside a seat and asks first (`--yes` skips). With everything already up it changes nothing: it starts nothing and opens no viewers.

`rigwake --daemon-only` starts only the daemon and stops there. Plain `rigwake` on a Mac whose seats are still running, after `rig daemon stop`, would go on to `rig start --last` (no nap recorded), `rig up kernel --existing` and `rig terminal open --all`, which could duplicate seats and viewers. Use `--daemon-only` for a daemon-only restart: `rig daemon stop`, then `rigwake --daemon-only`. It does nothing when the daemon is already running.
