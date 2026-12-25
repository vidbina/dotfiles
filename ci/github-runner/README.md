# Self-hosted GitHub Actions runner

GitHub-hosted macOS arm64 runners sometimes have no capacity, and the required
`validate` check then gets cancelled before it runs. berlin26-m5pro therefore
carries a self-hosted runner for this repo, and it is the default (VID-855).
While the repo variable `LOCAL_RUNNER` is `on`, `validate` runs here for every
push to a branch of this repo, and a PR from this repo takes its `validate`
check from the push run on its head commit. `pull_request` runs never use this
runner, so fork PRs and every run while the variable is unset use hosted
macOS; see AGENTS.md "CI workflows and branch protection".

This folder holds all of it (CONTRIBUTING.md, "What belongs in README.org"):

| File | What it is |
|---|---|
| `default.nix` | the nix-darwin module, imported for berlin26-m5pro in `machines.nix` |
| `job_started.py` | the pre-job guard |
| `job_completed.py` | the post-job cleanup |
| `test_*.py` | their tests, run by `make test` (CI's `hook-tests` job) |

Only the owner's work runs here, and third-party PRs never do, with no
override. That is enforced twice: the workflow sends only `push` events to the
runner (pushing needs write access to the repo), and a hook on the Mac refuses
any job that isn't a `push` to vidbina/dotfiles by `vidbina`, even if a
workflow targets the runner directly. Third-party PRs always run on hosted
macOS. The repo's fork-PR approval setting (all outside contributors) is not
the Mac's gate; it only keeps unreviewed fork workflows from spending hosted
minutes.

**Status: stage 1 of 2.** This stage has the push-only trigger, the hook's
refusals, the pf rule and the cleanup after each job. Stage 2 (VID-855) adds a
Touch ID approval on the Mac for every local job, signed by a Secure Enclave
key the hook verifies, and a file sandbox. **Keep `LOCAL_RUNNER` off until
stage 2 is merged and proven.**

The trade-off: while berlin26-m5pro is asleep or off, PR checks wait in the
queue until it wakes. Deleting the variable (the kill switch below) and pushing
to the PR again sends its `validate` to hosted macOS. GitHub cancels a job that
waits more than 24 hours for a runner.

Branch protection doesn't require branches to be up to date, so a push run
tests the branch head as pushed, not the head merged with main the way a
`pull_request` run does. Turning on "Require branches to be up to date" would
close that gap; it is a branch-protection setting, so it is the owner's call.

## How it is confined

The runner comes from nix-darwin's `services.github-runners` module:

- It is registered to vidbina/dotfiles only, with the extra label
  `self-hosted-macos` on top of the default `self-hosted`, `macOS` and `ARM64`.
- It runs as the dedicated `_github-runner` user and group, which nix-darwin
  creates (uid/gid 533) because `user` and `group` are left `null`. A job can
  reach that user's files, the shared nix store and the internet. It cannot
  enter the owner's home: `/Users/vidbina` is 750 and `_github-runner` is not
  in `staff`.
- A pf rule blocks every TCP and UDP connection `_github-runner` makes on
  loopback. Local services such as the OpenRig daemon (127.0.0.1:7433, which
  can type into agent seats), syncthing and ollama listen there, and some of
  them check no token for local callers. Unix sockets are not covered by pf.
- Before each job, `job_started.py` refuses the job unless it is a `push` to
  vidbina/dotfiles (checked in both `GITHUB_REPOSITORY` and the event
  payload's `repository.full_name`) whose actor and triggering actor are both
  `vidbina`. A hook that exits non-zero stops the job before any step runs.
- Both hooks run from the nix store through a one-line wrapper that calls
  python3 by its store path with `-I`, so a job can't edit the hook, shadow the
  interpreter through `PATH`, or put its own modules on `sys.path`.
- It is not ephemeral, so state persists between jobs. After each job
  `job_completed.py` empties the job's workspace and `RUNNER_TEMP`, but only
  directories that resolve to somewhere inside the work directory
  (`/private/var/lib/github-runners/_work/dotfiles`); it never follows
  symlinks. The service also empties the work directory when it starts. The
  runner's state (`/var/lib/github-runners/dotfiles`, which is also the runner
  user's `HOME`) keeps its registration and is never wiped. A job that passed
  the hook can still write there and affect later jobs; a VM per job would
  close that.
- It only picks up jobs while berlin26-m5pro is awake, one at a time.

What pf doesn't stop is reading world-readable files. Seat transcripts under
`/private/tmp/claude-compaction-restore` are world-readable today, and a
socket in `/private/tmp` is world-writable. Those live in OpenRig and the OS,
outside this repo. The owner chooses between a `sandbox-exec` profile for the
runner that denies `/private/tmp` outside its own directory, making the
restore directory 700 on the OpenRig side, or a VM runner per job. OpenRig's
daemon tokens are likewise an OpenRig setting; they would be a nice extra, but
the daemon checks no token on loopback for several endpoints by design, so the
pf rule is the fix.

The registration token lives at `/var/lib/github-runners/dotfiles.token`. That
is outside every checkout, in the runner user's home. Only the owner writes it,
it is never committed, and no agent seat reads or prints it. A registration
token is valid for an hour but is needed only for the first registration;
after that the runner keeps its own credentials in its state directory. A
config change that triggers re-registration (`url`, labels, `name`) needs a
fresh token in the same file.

## Owner steps, in order

1. **Require approval for every fork PR. This is a precondition: if it isn't
   set, do not register the runner.** This repo is public and user-owned, so
   there are no runner groups. A fork PR runs its own edited workflow, so it
   can remove the same-repo guard and target the `self-hosted-macos` label
   directly. Approval of fork-PR workflows is the only gate:

   ```sh
   gh api -X PUT repos/vidbina/dotfiles/actions/permissions/fork-pr-contributor-approval -f approval_policy=all_external_contributors
   gh api repos/vidbina/dotfiles/actions/permissions/fork-pr-contributor-approval
   ```

   The second command must print `"approval_policy":"all_external_contributors"`.
   (Set on 2026-12-25 on the owner's word; re-check it before registering.)
2. Switch (`make nix-darwin-switch`). This creates `_github-runner`, the
   runner's directories, the job hooks and the pf anchor, so the token can't
   be written before this step.
   Until step 3 the runner's launchd daemon fails to read the missing token
   file and exits. Because the module sets `KeepAlive.Crashed = false`,
   launchd restarts it after every non-crash exit, at most once every 30
   seconds (`ThrottleInterval`). Each retry logs a missing-file error to
   `/var/log/github-runners/dotfiles/launchd-stderr.log`. It registers nothing
   and is harmless, and it stops once the token exists. Do step 3 right after
   the switch.
3. Write the registration token from your own shell, never from an agent
   session. First prove the sandbox, right after the switch. Each of these
   must fail; if one succeeds, stop and don't write the token:

   ```sh
   sudo -u _github-runner ls /Users/vidbina
   sudo -u _github-runner nc -z -w 2 127.0.0.1 7433
   sudo -u _github-runner nc -z -w 2 ::1 7433
   ```

   (The hook's refusals are proven in CI: `make test` runs
   `test_job_started.py` in the `hook-tests` job.)

   Then write the token. The file must be readable by `_github-runner` only:

   ```sh
   gh api -X POST repos/vidbina/dotfiles/actions/runners/registration-token --jq .token \
     | sudo sh -c 'umask 077; tr -d "\n" > /var/lib/github-runners/dotfiles.token'
   sudo chown _github-runner:_github-runner /var/lib/github-runners/dotfiles.token
   ```

   launchd watches the token file, so the runner registers itself once the file
   exists.
4. Confirm the runner shows as Idle. Don't go on until it does:

   ```sh
   gh api repos/vidbina/dotfiles/actions/runners --jq '.runners[] | "\(.name): \(.status) busy=\(.busy)"'
   ```

   It should print the runner as `online busy=false` (Settings → Actions →
   Runners shows it as Idle).
5. **Only after stage 2 (Touch ID approval and file sandbox) is merged and its
   proofs pass**, including that `_github-runner` can't read
   `/private/tmp/claude-compaction-restore`, turn the local runner on. Until
   this step, every run stays on hosted macOS:

   ```sh
   gh variable set LOCAL_RUNNER --repo vidbina/dotfiles --body on
   ```

Also keep the required checks tied to the GitHub Actions app. Agents hold your
gh token and could post a commit status named `validate`; a check tied to the
app ignores statuses from anyone else. It is set that way today (`app_id`
15368 for both checks); confirm it before step 5:

```sh
gh api repos/vidbina/dotfiles/branches/main/protection --jq '.required_status_checks.checks'
```

Every entry should show `"app_id": 15368`. If one shows `null` or another id,
re-add that check with GitHub Actions as its source (Settings → Branches →
main → required status checks).

**pf is turned on for the whole host.** macOS ships with pf off; the
`pf-github-runner` daemon runs `pfctl -E` at boot, which enables pf for every
interface and process, not just the runner. Only this anchor's rule and
Apple's own anchors are loaded, so nothing else is blocked, but pf now stays
on. To undo it, remove `./ci/github-runner` from `machines.nix` (in
README.org's "Machine Definitions"; or the daemon and anchor from
`default.nix`) and switch, then:

```sh
sudo pfctl -a com.apple/dotfiles-github-runner -F rules
sudo pfctl -d
```

`pfctl -d` turns pf off for every user of it; skip it if something else on
the host relies on pf.

Kill switch: `gh variable delete LOCAL_RUNNER --repo vidbina/dotfiles` sends
every later run back to hosted macOS, with no switch or merge needed. A PR whose
local `validate` is already queued needs a new event to get a hosted run: push
to it, or close and reopen it, and cancel the queued push run.
