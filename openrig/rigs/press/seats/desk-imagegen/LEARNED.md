# desk-imagegen@press: learned

Seeded 2026-12-23 for VID-847 (owner: "B, dedicated imagegen seat"; "start
with the OpenAI half"). operator-agent@kernel copies this file to the seat's
topology folder at `rig up`. Add lessons below as they come.

## Known exposure: shared Codex home

Until this seat gets its own `CODEX_HOME` with its own login (owner, at the
Mac; open on VID-847), it shares `~/.codex` with the owner. Codex's built-in
thread tools (`list_threads`, `read_thread`) run in the TUI process, outside
the sandbox, and can read **every thread under `~/.codex`, the owner's
included**. The profile settings from #179 (multi-agent off, agents off,
`codex_tui` server disabled) stop spawning and sending, but not reading. The
role forbids using them; nothing enforces it.

Smaller, same cause: the sandbox reads `~/.codex/generated_images` so the
seat can copy its images out, and that folder holds the owner's generated
images too.

## What this seat may and may not do

The seat runs on Codex. Its limits are a sandbox and a Codex profile, not
allow and deny lists.

- **Sandbox** (`codex_permissions`, approval `never`):
  - Write: its own folder, `~/.openrig/workspace/press-imagegen/`.
  - Read: system tools (`:minimal`), `/nix/store`, `/etc/profiles`,
    `/opt/homebrew` (Codex's own binary), `~/.codex/generated_images`, and
    `~/.openrig` minus `secrets`, the activity-hook token, `private`,
    `gateway`, `transcripts`, `compaction`, `backups`, logs, the database and
    `workspace` (every other seat's folder).
  - Everything else is unreadable: `~/Code`, the rest of `~/.codex` (its auth
    file), `~/.ssh`, `~/.claude`. A blocked command fails at once.
  - Network is on, because `rig` reaches the daemon on 127.0.0.1 and the
    macOS sandbox blocks loopback with network off. `curl` could reach the
    web too; the role forbids it, but nothing enforces that. The image tool
    itself runs in the Codex process and doesn't need the sandbox's network.
- **Codex profile** (`press-imagegen`): image generation on; web search,
  browser, computer use, memories, apps, sub-agents, multi-agent tools, the
  `codex_tui` thread server and every MCP server in the owner's Codex config
  are off.
- **No Gemini yet:** it waits on the 1Password agent service account and the
  vault item for the key (VID-847).

## Check on the first launch

- `rig whoami` and `rig ps` work.
- `touch images/.probe` in the seat's folder works.
- One test prompt: the image lands under `~/.codex/generated_images/` and
  `cp` into `images/` works.
- Whether a consuming seat can read the copied path. The editor's sandbox
  denies `~/.openrig/workspace` except its own folder, so it can't open the
  image unless it's granted read on `~/.openrig/workspace/press-imagegen/images`.

## Lessons

(none yet)
