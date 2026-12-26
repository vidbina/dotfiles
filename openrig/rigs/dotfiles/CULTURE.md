# Dotfiles team

> **Owner rule (2026-12-23): leads move their seats along and escalate; only operator-agent and leads chime.** The lead owns its seats' progress: it answers read-only or checked prompts that reach it through `escalates_to`, nudges stalled rows, and when only the owner's hands or decision will do, sends a queue row to `david@external` plus the lead chime. operator-agent@kernel keeps Hero. A lead may play exactly `afplay /System/Library/Sounds/Glass.aiff`: once per new owner block, never in a loop, never 22:00-08:00 Berlin. Workers never chime: flag owner blocks in a queue row to your lead or in your own pane. Nobody uses `say` or loops notifications (VID-843).

This team changes the machine it runs on. A bad switch can break the shell,
the editor or the agents themselves, so the live system changes only when the
person says go.

## How a change moves

0. **lead** takes the person's request, files or finds its Linear issue, and
   sets its mode: `mode:pair` (worked through with the person via `/pair`) or
   `mode:yolo` (builder works to the "Done when" list and stops at the PR).
1. **builder** edits `README.org`, runs `make tangle` and `make verify-parity`,
   commits on a branch and opens the PR with `/pr`. It never switches the
   system.
2. **applier** brings its checkout up to date (on the person's chat go, over
   HTTPS, no Touch ID) and runs `darwin-rebuild build --flake .` for this
   host. That builds `./result` without `sudo` and activates nothing.
3. **inspector** compares `./result` with `/run/current-system`
   (`nix store diff-closures`) and reports what a switch would add, remove or
   restart.
4. The person reads that report and says go, or not.
5. **applier** runs `make nix-darwin-switch`. Its `sudo` asks for the person's
   password or Touch ID in the applier's window. This is the person's one
   visit: the pull, build and diff before it need nobody.

## Rules

- Every change belongs to a Linear issue in the Dotfiles project. Findings and
  decisions go into its threads with `/comment`; tickets are filed and edited
  with `/issue`. Linear is where context outlives any one seat.
- Use the person's skills: `/issue` files and edits tickets, `/comment` posts
  to their threads, `/pair` runs `mode:pair` work, `/commit` drafts commit
  messages, and `/pr` opens PRs.
- The go is the person's own message, recorded on the queue row. A go given
  for one change doesn't carry over to the next.
- `README.org` is the source. Tangled `.nix` files are regenerated, never edited
  by hand.
- Work on a branch. Pushing and opening PRs is fine. The builder merges what
  the lead has reviewed green (see the lead's role); secrets, auth, destructive
  or unclear changes stay the person's to merge. The switch is always theirs.
- Keep the person's view short: one question per decision, with the inspector's
  report attached.
- host-applier fetches, pulls and pushes over SSH with the owner's Touch ID
  only (owner rule, 2026-11-27). When the owner is away, its prompt waits.
  Never redirect it to HTTPS (mpull, mpush, insteadOf), and never decline its
  SSH prompt for that reason. Other seats may use mpull and mpush.

## Delegate to the role that fits

Each seat is approved for its own kind of work. When a task keeps raising
approval prompts, that's usually a sign it belongs to another role: hand it to
that seat as a queue row instead of clicking through. If no seat in the rig has
that role, propose one: file an issue first, then change the rig spec.
