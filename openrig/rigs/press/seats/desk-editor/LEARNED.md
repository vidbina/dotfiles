# desk-editor@press: learned

Seeded 2026-12-19 for VID-814. operator-agent@kernel copies this file to the
seat's topology folder at `rig up`. Add lessons below as they come.

## What this seat may and may not do

The seat runs on Codex. Its limits are a sandbox and a Codex profile, not
allow and deny lists.

- **Sandbox** (`codex_permissions`, approval `never`):
  - Write: its own folder, `~/.openrig/workspace/press-editor/`.
  - Read: system tools (`:minimal`), `/nix/store`, `/etc/profiles`, and
    `~/.openrig`, minus `secrets`, the activity-hook token, `private`,
    `gateway`, `transcripts`, `compaction`, `backups`, logs, the database
    and `workspace` (every other seat's folder).
  - Everything else is unreadable: `~/Code`, `~/.codex` (its auth file),
    `~/.ssh`, `~/.claude`. A blocked command fails at once; nobody is asked.
  - Network is on, because `rig` reaches the daemon on 127.0.0.1 and the
    macOS sandbox blocks loopback with network off. `curl` could reach the
    web too; the role forbids it, but nothing enforces that.
- **Codex profile** (`press-editor`): web search is on, with live results,
  for quick lookups (owner decision 2026-12-19). Browser, computer use,
  image generation, memories and apps (ChatGPT connectors) are off, and so
  is every MCP server in the owner's Codex config (github, posthog,
  node_repl, context7, mobbin). Sub-agents, multi-agent tools and the
  built-in `codex_tui` thread server are off too (VID-847). But
  `list_threads` and `read_thread` may still work, and they can read every
  thread under `~/.codex`, the owner's included. Don't use them; real
  isolation needs this seat's own `CODEX_HOME`.
- **Bigger research** goes to `desk-clerk@research` as a row; the press rig
  has no researcher.
- **Publishing** goes through `desk-clerk@research`.

## Tested 2026-12-19 (`codex sandbox`, same overrides OpenRig emits)

- `rig whoami` and `rig ps` work.
- Writes in the seat's own folder weren't tested in place (that needs the
  folder to exist). Check on the first launch: `touch editions/.probe`.
- Denied: `~/.openrig/workspace` (and, with the seat's folder writable, the
  sibling folders), `~/.openrig/secrets`, `~/.codex/auth.json`, `~/Code`,
  writes in `~/.openrig`.
- With network off, `rig` can't reach the daemon.

## Lessons

(none yet)
