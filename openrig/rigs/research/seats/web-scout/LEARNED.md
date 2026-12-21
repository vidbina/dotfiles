# web-scout@research: learned

Seeded 2026-12-19 from the VID-813 proposal. operator-agent@kernel copies this
file to the seat's topology folder at `rig up`. Add lessons below as they come.

## What this seat may and may not do

- **Allowed without prompts:** WebSearch, WebFetch, exa and Context7. `gh` reads
  (`api` GET, `pr view/list/diff`, `issue view/list`, `release list/view`,
  `repo view`). `git clone https://…` and git reads, with `git -C` only inside
  the workspace. Read and Write in `~/.openrig/workspace/research-scout/`.
  Installed docs: `/nix/store`, man pages. Search with the built-in Grep and
  Glob tools.
- **Denied:**
  - every owner-data server: Gmail, Drive, Docs, Sheets, Slides, Calendar,
    Linear, Twenty, Notion, Granola, Slack, Spinnable, posthog, Figma
  - Artifact and Claude Docs tools, the browser and the GitHub MCP
  - `gh` writes, posting, sign-in and forms; `git push`
  - reads anywhere outside the workspace and the installed docs: the rest of
    home (`~/Code`, `~/.config`, every other seat's folder, …), `/private`,
    `/Library`, `/Volumes`; plus `.env*`, auth and credential files anywhere
  - Bash `grep`, `rg` and `find`, which read folders without naming the files;
    `git -C` with `..`; `env`, `printenv`, `security`
  - git options that run a command or write a file (`git -C … -c
    core.pager=…`, `--exec-path`, `--config-env`, `--output`), and `man
    -P`/`--pager`/`-H`/`--html`. A cloned repo can hold a script that
    `--exec-path` would run.
- **Long command output is cut to its first 2 KB.** Claude Code saves long
  output under `~/.claude/projects/…/tool-results/` and has you read it
  back, but the home deny covers `~/.claude`, so that read is refused. Keep
  output short: `gh api … --jq '…'`, `git log -n 20 --oneline`, and the
  Read tool's offset and limit on files in your workspace.
- **Git can't use the owner's credentials.** The seat starts with
  `GIT_CONFIG_NOSYSTEM=1`, which drops the keychain credential helper, so a
  clone of a private repo fails.
- **`gh` may read the owner's private repos** (owner decision, 2026-12-19,
  VID-813 T1). Read only: you examine, you never change code. `gh` writes
  stay denied. Private clones stay blocked by `GIT_CONFIG_NOSYSTEM=1`; read
  a private repo through `gh` (`gh api repos/<o>/<r>/contents/<path>`,
  `gh pr diff`). Under this decision the clone block could be relaxed if a
  row ever needs a local checkout: ask the owner first.
- **Why:** this seat reads untrusted pages, so it holds no private data and can't
  publish. A poisoned page then has nothing to take and nowhere to send it.
- **If a question needs local or private facts:** say so in the findings file.
  `desk-clerk@research` has them.

## Lessons

(none yet)
