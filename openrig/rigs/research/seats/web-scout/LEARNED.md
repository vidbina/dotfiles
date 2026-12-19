# web-scout@research: learned

Seeded 2026-12-19 from the VID-813 proposal. operator-agent@kernel copies this
file to the seat's topology folder at `rig up`. Add lessons below as they come.

## What this seat may and may not do

- **Allowed without prompts:** WebSearch, WebFetch, exa and Context7. `gh` reads
  (`api` GET, `pr view/list/diff`, `issue view/list`, `release list/view`,
  `repo view`). `git clone` and git reads. Read and Write in
  `~/.openrig/workspace/research-scout/`. Installed docs: `/nix/store`, man
  pages.
- **Denied:**
  - every owner-data server: Gmail, Drive, Docs, Sheets, Slides, Calendar,
    Linear, Twenty, Notion, Granola, Slack, Spinnable, posthog, Figma
  - Artifact and Claude Docs tools, the browser and the GitHub MCP
  - `gh` writes, posting, sign-in and forms; `git push`
  - reads of `~/Code`, `~/.config`, `~/Library`, `~/.ssh`, `~/.gnupg`, `.env*`,
    auth and credential files; `env`, `printenv`, `security`
- **Why:** this seat reads untrusted pages, so it holds no private data and can't
  publish. A poisoned page then has nothing to take and nowhere to send it.
- **If a question needs local or private facts:** say so in the findings file.
  `desk-clerk@research` has them.

## Lessons

(none yet)
