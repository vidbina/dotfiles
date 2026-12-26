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
| `job_started.py` | the pre-job guard: owner's pushes only, then Touch ID |
| `job_completed.py` | the post-job cleanup |
| `approval-broker.swift`, `approval-broker.nix` | the Touch ID broker and its package (Swift: it needs the Secure Enclave) |
| `sandbox.sb` | the `sandbox-exec` profile around the runner |
| `approval-key.pem` | the owner's pinned public key (added by the owner, see the owner steps) |
| `test_*.py` | the tests, run by `make test` (CI's `hook-tests` job); `test_sandbox.py` runs on macOS only |

Only the owner's work runs here, and third-party PRs never do, with no
override. That is enforced twice: the workflow sends only `push` events to the
runner (pushing needs write access to the repo), and a hook on the Mac refuses
any job that isn't a `push` to vidbina/dotfiles by `vidbina`, even if a
workflow targets the runner directly. Third-party PRs always run on hosted
macOS. The repo's fork-PR approval setting (all outside contributors) is not
the Mac's gate; it only keeps unreviewed fork workflows from spending hosted
minutes.

**Status.** Stage 1 has the push-only trigger, the hook's refusals, the pf
rule and the cleanup after each job. Stage 2 adds a Touch ID approval on the
Mac for every local job, signed by a Secure Enclave key the hook verifies (see
"Touch ID approval for every local job" below), and a file sandbox. **Keep
`LOCAL_RUNNER` off until the key is pinned and the owner steps' proofs
pass.**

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
  (`/private/var/lib/github-runners/_work/dotfiles`), and the jobs' own
  `TMPDIR` (`/private/var/lib/github-runners/tmp`); it never follows
  symlinks. The service also empties the work directory when it starts. The
  runner's state (`/var/lib/github-runners/dotfiles`, which is also the runner
  user's `HOME`) keeps its registration and is never wiped. A job that passed
  the hook can still write there and affect later jobs; a VM per job would
  close that.
- It only picks up jobs while berlin26-m5pro is awake, one at a time.

What pf doesn't stop is reading world-readable files and connecting to
world-writable Unix sockets. Seat transcripts under
`/private/tmp/claude-compaction-restore` are world-readable today, and the
Codex Computer Use helper keeps a socket at mode 666 in
`/private/tmp/com.openai.sky.CUAService` (VID-857). Those live in OpenRig and
the OS, outside this repo, so the runner runs inside a `sandbox-exec` profile
(`sandbox.sb`) that refuses it, and every job and hook under it:

- reading, writing or listing anything under `/Users` or `/private/tmp`
  (`/tmp` is the same place);
- connecting to any Unix socket under `/private/tmp`;
- the same three for `/private/tmp/com.openai.sky.CUAService`, as a rule of
  its own. It stays even if the `/private/tmp` rule is ever loosened, because
  only the minimum access should be granted and nothing about that socket is
  known.

Jobs get their own temp directory instead (`TMPDIR`
`/private/var/lib/github-runners/tmp`, emptied after every job). The sandbox
leaves the nix daemon's socket, the runner's own directories and the Touch ID
broker's socket reachable. `sandbox-exec` is deprecated by Apple but still
ships and works; a VM per job would be the stronger, heavier alternative. The
profile's paths are parameters, so the module passes the real ones and
`test_sandbox.py` passes stand-ins in a scratch dir; rules match resolved
paths, so the real ones are spelled `/private/tmp`, not `/tmp`.

Builds a job asks the nix daemon for run as `_nixbld` users, outside this
sandbox and outside the pf rule, and nix builds on macOS aren't sandboxed by
default. A job that got past the hook and the Touch ID prompt could use a
build to read world-readable files or reach loopback. Closing that means
`nix.settings.sandbox = true` or not letting the runner talk to the nix daemon;
neither is done here.

OpenRig's daemon tokens are likewise an OpenRig setting; they would be a nice
extra, but the daemon checks no token on loopback for several endpoints by
design, so the pf rule is the fix.

## Touch ID approval for every local job

Anything that arrives from GitHub is untrusted, the owner's own pushes
included, so every job that passes the hook's checks still needs the owner to
approve it on the Mac with Touch ID. Nothing agentic can stand in for that:

- The hook runs as `_github-runner` in a system daemon, outside the owner's
  login session, so it can't raise Touch ID itself. A broker running as the
  owner (a LaunchAgent in their login session, `approval-broker.swift`) does.
  The hook reaches it over a Unix socket in
  `/private/var/lib/github-runner-approval`, which only the owner and
  `_github-runner` can enter. pf doesn't cover Unix sockets, so this path
  stays open while loopback TCP is blocked.
- Agents run as the owner too, so they could stop the broker and answer the
  socket themselves. The answer therefore has to be unforgeable: the hook sends
  a fresh nonce and the job's facts (repo, branch, commit, pusher); the broker
  shows them in the Touch ID prompt and signs them with a Secure Enclave P-256
  key whose access control requires biometry on every use
  (`biometryCurrentSet`, no passcode fallback, only while the Mac is
  unlocked). The hook checks the signature against the public key pinned in
  this folder (`approval-key.pem`) with openssl from the nix store. Without a
  press there is no signature, and the job is refused.
- The broker stays Swift because the Secure Enclave and LocalAuthentication
  need CryptoKit; Python can't reach them without pyobjc. The hook side is
  Python: `job_started.py` speaks the broker's socket protocol itself (send
  the message, close the write side, read the reply), so its tests swap in a
  fake broker and never open a socket.
- The pinned public key is in the repo and in the nix store, so replacing it
  takes a PR the owner merges and a switch with the owner's Touch ID. A job, or
  an agent, can't swap it.
- The prompt also shows the head commit's subject, how many files the push
  changed, and the first three paths, all taken from the push payload. The
  hook cleans them to a small character set and caps their length, and they
  are signed with the rest, so what the prompt shows is what the signature
  covers. Long pushes may be cut short in the payload, so treat the count as a
  lower bound.
- **A press approves whatever is at that commit**, including commits an agent
  pushed as the owner. The gate proves you were at the Mac and said yes. It
  doesn't prove you read the diff. Read it on GitHub before pressing if you
  didn't push it yourself.
- The broker answers one job at a time. A second job waits behind an open
  prompt, which is fine because the prompt closes (4 minutes) before the
  hook gives up (5).
- An ignored prompt is cancelled after 4 minutes and the hook gives up after
  5, so the job fails rather than hanging. That PR then has no passing
  `validate`; the fallback is the kill switch (delete `LOCAL_RUNNER`) and a new
  push, which runs `validate` on hosted macOS.
- Until a key is pinned, the hook refuses every job.

The registration token lives at `/var/lib/github-runners/dotfiles.token`. That
is outside every checkout, in the runner user's home. Only the owner writes it,
it is never committed, and no agent seat reads or prints it. A registration
token is valid for an hour but is needed only for the first registration;
after that the runner keeps its own credentials in its state directory. A
config change that triggers re-registration (`url`, labels, `name`) needs a
fresh token in the same file.

## Owner steps: setup checklist

Once this is set up, `validate` for your own pushes runs on this Mac; fork PRs
and anyone else's work always stay on hosted macOS, and every local job waits
for your Touch ID. Work through the steps in order and tick each one off. If
anything looks different from what a step says, stop and see [If a step
fails](#if-a-step-fails).

The checklist is written to repeat on another Mac:

- **Host name.** The commands use `berlin26-m5pro`, today's runner host. On
  another Mac use its name under `darwinConfigurations` (README.org's "Machine
  Definitions", tangled to `machines.nix`), and import `./ci/github-runner`
  for that machine there first.
- **Checkout path.** `/tmp/dotfiles-runner` is only an example: any throwaway
  checkout of the branch that adds the key works.
- **Run each command on its own line**, and wait for one to finish before
  pasting the next. Pasting two commands onto one line passes the second as
  arguments to the first (step 1's `nix build` then reads the `init` path as an
  installable and fails).
- **Where.** "Your Terminal" means your own Terminal window, never an agent
  pane: the key, the token and the Touch ID prompts belong to you.

1. - [ ] **Create the Touch ID key** (your Terminal; no Touch ID, no sudo;
   about 10 min, mostly the build)

   This makes a key in this Mac's Secure Enclave and writes out its public
   half. Do it before the merge, from a checkout of the branch, so one switch
   covers everything:

   ```sh
   cd ~/Code/vidbina/dotfiles
   git fetch origin <branch>
   git worktree add /tmp/dotfiles-runner origin/<branch>
   cd /tmp/dotfiles-runner
   ```

   Then build the broker. Wait until this has finished:

   ```sh
   nix build --impure --expr "(builtins.getFlake \"git+file://$PWD\").darwinConfigurations.berlin26-m5pro.pkgs.callPackage ./ci/github-runner/approval-broker.nix {}"
   ```

   Then, on its own line, make the key:

   ```sh
   ./result/bin/github-runner-approval-broker init > ci/github-runner/approval-key.pem
   ```

   And print it:

   ```sh
   cat ci/github-runner/approval-key.pem
   ```

   The output starts with `-----BEGIN PUBLIC KEY-----`; it is public, so it
   is safe to share. **Run `init` only once**: a second run refuses with
   `a key already exists at …`. To print the key again, run
   `./result/bin/github-runner-approval-broker pubkey`. (After the switch,
   plain `github-runner-approval-broker init` / `pubkey` do the same.) The
   private key never leaves the Secure Enclave; the blob in
   `~/Library/Application Support/github-runner-approval` is useless on any
   other Mac.

   If `direnv` asks, `direnv allow` in that checkout reinstalls the repo's
   shared pre-commit hook from there. Step 15 removes the checkout, and then
   you run `direnv reload` in your main checkout so the hook points back at
   it.

2. - [ ] **Commit the public key in a PR** (about 15 to 30 min with CI)

   Commit `ci/github-runner/approval-key.pem` (the whole block, `BEGIN`
   through `END`, with a trailing newline) on the branch, in a commit of its
   own, or hand the block to the agent working that PR. Until a key is
   pinned, the hook refuses every job.

3. - [ ] **Wait for that PR's checks to go green.**

4. - [ ] **Re-check fork-PR approval** (your Terminal; read only; 1 min)

   This repo is public and user-owned, so there are no runner groups. A fork
   PR runs its own edited workflow, so it could remove the same-repo guard and
   target the `self-hosted-macos` label directly; approval of fork-PR
   workflows keeps that from happening unreviewed. **If it isn't set, don't
   register the runner.**

   ```sh
   gh api repos/vidbina/dotfiles/actions/permissions/fork-pr-contributor-approval
   ```

   It must print `"approval_policy":"all_external_contributors"` (set on
   2026-12-25). If it doesn't, set it, then check again:

   ```sh
   gh api -X PUT repos/vidbina/dotfiles/actions/permissions/fork-pr-contributor-approval -f approval_policy=all_external_contributors
   ```

5. - [ ] **Check the required checks are tied to GitHub Actions** (your
   Terminal; read only; 1 min)

   Agents hold your gh token and could post a commit status named
   `validate`; a check tied to the GitHub Actions app ignores statuses from
   anyone else.

   ```sh
   gh api repos/vidbina/dotfiles/branches/main/protection --jq '.required_status_checks.checks'
   ```

   Every entry must show `"app_id": 15368`. If one shows `null` or another
   id, re-add that check with GitHub Actions as its source (Settings →
   Branches → main → required status checks).

6. - [ ] **Merge the PR that carries the key** (GitHub, squash and merge),
   along with anything it is stacked on.

7. - [ ] **Build and read what a switch would change.** Build without
   activating (`darwin-rebuild build`), compare `./result` with
   `/run/current-system` (`nix store diff-closures`), and decide go or not.
   In the dotfiles team that is host-applier and host-inspector.

8. - [ ] **Switch** (password or Touch ID for sudo; 5 to 15 min)

   ```sh
   make nix-darwin-switch
   ```

   This creates `_github-runner`, the runner's directories, the job hooks,
   the sandbox profile and the pf anchor, so the token can't be written
   before it. Until step 10 the runner's launchd daemon fails to read the
   missing token file and exits. Because the module sets
   `KeepAlive.Crashed = false`, launchd restarts it after every non-crash
   exit, at most once every 30 seconds (`ThrottleInterval`), and each retry
   logs a missing-file error to
   `/var/log/github-runners/dotfiles/launchd-stderr.log`. It registers nothing
   and stops once the token exists. Do steps 9 and 10 right after the switch.

9. - [ ] **Prove the sandbox** (your Terminal; sudo; 3 min)

   Each of these three **must fail**:

   ```sh
   sudo -u _github-runner ls /Users/vidbina
   sudo -u _github-runner nc -z -w 2 127.0.0.1 7433
   sudo -u _github-runner nc -z -w 2 ::1 7433
   ```

   Then the file sandbox, as the runner user inside the runner's profile.
   Define `sb`; the three lines after it **must each print
   `Operation not permitted`**. The last one lists the CUAService directory
   without connecting to its socket:

   ```sh
   sb() { sudo -u _github-runner /usr/bin/sandbox-exec -f /etc/github-runner/sandbox.sb -D HOME_ROOT=/Users -D TMP_ROOT=/private/tmp -D CUA_DIR=/private/tmp/com.openai.sky.CUAService "$@"; }
   sb ls /Users/vidbina
   sb ls /private/tmp/claude-compaction-restore
   sb ls /tmp/com.openai.sky.CUAService
   ```

   Anything else, `No such file or directory` included, is a failure. **If
   any line succeeds, stop and don't write the token.**

   (The hook's refusals are proven in CI: `make test` runs
   `test_job_started.py` in the `hook-tests` job. `test_sandbox.py` proves the
   sandbox rules against stand-in sockets on macOS; run `make test` on the Mac
   to see it, since CI's `hook-tests` runs on Linux and skips it.)

10. - [ ] **Write the registration token: only you** (your Terminal, never
    an agent pane; sudo; 2 min)

    The file must be readable by `_github-runner` only. It is never
    committed, and no agent reads or prints it:

    ```sh
    gh api -X POST repos/vidbina/dotfiles/actions/runners/registration-token --jq .token \
      | sudo sh -c 'umask 077; tr -d "\n" > /var/lib/github-runners/dotfiles.token'
    sudo chown _github-runner:_github-runner /var/lib/github-runners/dotfiles.token
    ```

    launchd watches the token file, so the runner registers itself once the
    file exists. (The first command spans two lines with a trailing `\`;
    paste those two together.)

11. - [ ] **Confirm the runner is online and idle** (1 to 2 min)

    ```sh
    gh api repos/vidbina/dotfiles/actions/runners --jq '.runners[] | "\(.name): \(.status) busy=\(.busy)"'
    ```

    It must print the runner as `online busy=false` (Settings → Actions →
    Runners shows it as Idle). Don't go on until it does.

12. - [ ] **Turn the local runner on**: only after the key is merged and
    switched in (steps 6 to 8) and the sandbox proofs passed (step 9). From
    now on your pushes run here:

    ```sh
    gh variable set LOCAL_RUNNER --repo vidbina/dotfiles --body on
    ```

13. - [ ] **First approval** (Touch ID; 5 to 10 min)

    Push an empty commit on a throwaway branch:

    ```sh
    cd ~/Code/vidbina/dotfiles
    git fetch origin main
    git worktree add -b runner-proof /tmp/runner-proof origin/main
    cd /tmp/runner-proof
    git commit --allow-empty -m "test: local runner proof 1"
    git push -u origin runner-proof
    ```

    A Touch ID prompt names the repo, branch, commit, pusher and subject (0
    files changed for an empty commit). Press it: the job runs. **A press
    approves whatever is at that commit**, including commits an agent pushed
    as you; read the diff first if you didn't push it yourself.

14. - [ ] **Prove the refusals** (don't press any prompt here; about 15 min)

    For each case, push a new empty commit from `/tmp/runner-proof`
    (`git commit --allow-empty -m "test: local runner proof N"`, then
    `git push`):

    - [ ] **Ignore the prompt.** It closes after about 4 minutes; within 5 the
      job fails with "not approved".
    - [ ] **Cancel the prompt.** The job fails at once with "not approved".
    - [ ] **Stop the broker, then push.** The job fails with "not approved:
      no answer in time, or the broker is unreachable". A fake broker could
      only sign with some other key, which `make test` shows is refused. Stop
      the broker with:

      ```sh
      launchctl bootout gui/$(id -u)/org.nixos.github-runner-approval
      ```

      and restart it afterwards with:

      ```sh
      launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/org.nixos.github-runner-approval.plist
      ```

    Every non-owner case (fork PR, other actor, other event, other repo) is
    refused before any prompt; `make test` shows that in CI. If any job
    *runs* when it should have failed, use the kill switch below at once.

15. - [ ] **Clean up**

    ```sh
    cd ~/Code/vidbina/dotfiles
    git worktree remove --force /tmp/dotfiles-runner
    git worktree remove --force /tmp/runner-proof
    git push origin --delete runner-proof
    git branch -D runner-proof
    direnv reload
    ```

    `--force` is needed for the key checkout when the key file there was never
    committed in it; the real copy is on `main`. `direnv reload` points the
    shared pre-commit hook back at the main checkout (see step 1).

### If a step fails

- Stop, and note the step number and exactly what you saw.
- **Kill switch:** `gh variable delete LOCAL_RUNNER --repo vidbina/dotfiles`
  sends every later run back to hosted macOS, with no switch or merge needed.
  A PR whose local `validate` is already queued needs a new event to get a
  hosted run: push to it, or close and reopen it, and cancel the queued push
  run.
- While the Mac sleeps or is off, checks wait in the queue; GitHub cancels a
  job that waits more than 24 hours.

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
