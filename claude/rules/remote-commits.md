Plain `git commit`, `git push`, `git pull` and `gh` work without Touch ID on every machine managed by these dotfiles (VID-880):

- `git commit` is unsigned by default. Commits show as "Unverified" on GitHub, which is the intended signal for AI-produced work.
- `git push` and `git pull` go to GitHub over HTTPS with the scoped agent token (`agent-github-<owner>` in the login keychain), never SSH or 1Password. A missing token fails at once with "no agent token for <owner>" instead of waiting on a prompt.
- `gh` uses the same token for the repo it acts on. Outside a repo, pass `-R owner/repo`.

So use the plain commands. `git mcommit`, `git mpush` and `git mpull` still exist as plain aliases of `commit`, `push` and `pull`, so older instructions keep working; there is nothing to gain from them now.

The owner's own commands are opt-in and need Touch ID: `git ocommit` (signed), `git opush` and `git opull` (SSH with the owner's key), and `ogh` (the owner's own `gh` login, for merges and admin work). Agents don't use them.
