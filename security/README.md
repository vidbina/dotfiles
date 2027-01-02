# Security watch scripts (VID-859)

Scheduled, read-only checks that tell the owner when this Mac's exposure changes. The launchd jobs that run these scripts, the host settings and the casks are system config, so they live in `README.org` (section "Security watch"), tangled to `security-watch.nix`. This folder holds the scripts, their tests and the mSCP build.

Nothing here fixes anything. Every script reads, writes a report and, only when something changed, hands the owner a queue row to `operator-agent@kernel` (source `security-watch@dotfiles`, tags `security,vid-859`).

| File | Run by | What it does |
|---|---|---|
| `listeners.py` | root daemon `security-watch-listeners`, daily 09:45 and at load | lists every account's listening sockets into `/Library/Logs/security-watch/listeners.txt` (mode 644) |
| `daily.py` | owner agent `security-watch-daily`, daily 10:00 | listener diff, ChatGPT/Skydive checks, monthly summaries; a row on change |
| `weekly.py` | owner agent `security-watch-weekly`, Mondays 11:00 | `brew vulns`, `vulnxscan`, `osv-scanner`; a row for new high/critical findings |
| (KnockKnock itself) | owner agent `security-watch-knockknock-export`, 1st of the month 11:50 | `KnockKnock -whosthere -skipVT` into `knockknock-export.json`; the only job that needs Full Disk Access |
| `knockknock_monthly.py` | owner agent `security-watch-knockknock`, 1st of the month 12:00 | reads that export; saves it and a one-line summary |
| `mscp_monthly.py` | root daemon `security-watch-mscp`, 1st of the month 09:30 | mSCP CIS Level 1, `--check` only |
| `skydive_block.py` | nix-darwin activation, as root, on every switch | adds every present Skydive copy to the app firewall, then blocks each, then reads the result from `--listapps` (the copies share one firewall entry, keyed to the path added first, and `--add` resets it to Allow, VID-859; a copy with no entry of its own counts as blocked when the other copy's entry blocks); changes nothing when every present copy has its own blocking entry, skips a missing one, prints FAILED and exits 1 if a copy is still allowed (activation runs it with `\|\| true`, so the switch still succeeds) |
| `unlock_path.py` | `daily.py`, and the owner at a terminal through `security-unlock-path` | reads the unlock path (authorization rights, SecurityAgentPlugins, the Computer Use socket folder) and compares it with the owner's baseline. `show` prints it, and `accept` records it after the owner types `accept`. It refuses without a terminal, so no job or agent shell can accept a baseline. |
| `secreport.py` | the owner jobs above when they finish, and the `secreport` command | rewrites the local HTML report (see below) |
| `common.py` | the scripts above | state folder, atomic file writes, run records, the queue row |
| `mscp.nix` | `security-watch.nix` | builds the mSCP compliance script from a pinned commit |
| `secreport.nix` | `home-darwin.nix` (from `README.org`) | puts `secreport` on PATH |
| `unlock-path.nix` | `home-darwin.nix` (from `README.org`) | puts `security-unlock-path` on PATH, which runs `unlock_path.py` from the switched system's store copy of this folder |

State and reports go to `~/.local/state/security-watch` (mode 700). The root jobs write to `/Library/Logs/security-watch`.

## Tests

Each script has a `test_<name>.py` beside it (unittest, standard library only). The tests run the scripts against stub tools and a fake `rig` in a temp folder: they read nothing real and create no queue rows.

```sh
python3 -m unittest discover -s security -v   # this folder
make test                                     # every folder in TEST_DIRS; CI's script-tests job runs this
```

## What the daily check looks at

- **Listeners.** One line per protocol, program, bind scope (`loopback`, `all`, or `addr` for one interface address) and port, from `lsof` for TCP listeners and UDP sockets. Ports from 49152 up count as `eph`, so a WebRTC client picking new ports every session isn't a change. The list comes from the root job, so root daemons and service accounts such as `_github-runner` are in view; the owner's own `lsof` only sees the owner's processes. If the root file is missing, the daily job falls back to the owner's `lsof` and reports a FAIL. A root file older than 26 hours is a FAIL too.
- **The owner's ChatGPT choices** (VID-858). The `chatgpt` cask updates itself outside darwin-rebuild (`auto_updates`, and `onActivation.upgrade = false`), so an update could undo them silently:
  1. the app firewall still blocks incoming connections for both Skydive copies (`~/.codex/skydive` and the one inside `ChatGPT.app`), via `socketfilterfw --listapps` (the copies share one firewall entry, keyed to one copy's path, so a copy with no entry of its own counts as blocked when the other copy's entry blocks);
  2. the unlock path still matches the baseline the owner accepted (VID-887, `unlock_path.py`). It covers three things:
     - the lock screen's authorization rights (`system.login.screensaver`, `use-login-window-ui`, `system.login.console`, `authenticate-session-owner-or-admin` and `authenticate-session-owner`), read with `security authorizationdb read`. The `created` and `modified` timestamps don't count.
     - every file in `/Library/Security/SecurityAgentPlugins`, hashed per plugin.
     - the mode and owner of the Computer Use socket folder `/private/tmp/com.openai.sky.CUAService`.

     The owner has accepted Codex Computer Use, so a running `SkyComputerUseService` or Skydive, the socket inside the folder, or the folder missing after a restart is no finding. The check fails only when one of the three differs from the baseline in `~/.local/state/security-watch/unlock-baseline.json`. It never writes that file itself. Until the owner accepts a baseline, it reports `FAIL (no baseline yet)` once.
  3. the `ChatGPT.app` version, read from its `Info.plist`, so a version change explains a new finding.
- **Host settings** (VID-859), read-only: the app firewall is on (`socketfilterfw --getglobalstate`), stealth mode is on (`--getstealthmode`), the screen asks for a password immediately (`sysadminctl -screenLock status`), and the four `com.apple.SoftwareUpdate` keys nix-darwin sets are still true. An answer the script can't parse is reported as `unknown`, not FAIL.
- **Monthly summaries**, one line each from the mSCP and KnockKnock jobs.

To accept the unlock path as it is now (after checking a change, or the first time), the owner runs this at a terminal:

```sh
security-unlock-path show     # read-only: now, the baseline, what differs
security-unlock-path accept   # type "accept" to record it
```

`security-unlock-path` runs `unlock_path.py` from the store copy of this folder that the jobs run, so it matches the switched system even when `~/.dotfiles` has another commit checked out.

A row goes out on the first run (the baseline) and whenever any of that changes. A failing check that stays failing isn't sent again. If the row can't be created, the old state is kept and the next run tries again.

## The weekly scan

| Scanner | Covers | Why this one |
|---|---|---|
| `brew vulns` (built into Homebrew) | Homebrew formulae, not casks | the only scanner that knows Homebrew's patches |
| `vulnxscan` (sbomnix) | the nix system closure | runs vulnix, grype and OSV in one pass and gives a CVSS score per finding, which the high/critical rule needs. Tried on this Mac and works on darwin; vulnix alone works too but has no severity to filter on |
| `osv-scanner` | npm globals (Homebrew's and mise's `latest` node) and pip globals (each pip's `freeze`) | OSV covers both ecosystems |

High means CVSS 7.0 or more (or the scanner's HIGH/CRITICAL). The trial on 2026-12-25 found 107 high or critical matches in the system closure, many of them old CVEs matched by name, so a row for every high finding every week would be noise. A row goes out only when a high or critical finding is **new** since the last scan, when a scanner fails, and once as a baseline on the first run. Findings in a package whose name matches a listening program are marked `LISTENING` and listed first. That match is by name, so it's a hint, not proof.

A scanner that gives no result is tried once more, 60 s later (`SCAN_RETRY_SECONDS`). If it fails again, its findings are unknown for that run, not absent (VID-877). The count then reads, for example, `High or critical findings: 16 + unknown: vulnxscan failed`, the row title ends in `(vulnxscan failed)`, and `weekly-keys.txt` keeps the last run's keys for that source. So the next good run neither reports those findings as new nor misses any that really are new.

The first scan's triage (2026-12-26) found 18 of 122 keys were false positives, mostly vulnix matching an NVD product name that belongs to something else (a Jenkins plugin called git, a Ruby gem called zlib). So the scan now does four more things:

- **Evidence.** Each nix finding shows the installed version and which of grype, OSV and vulnix matched, e.g. `(cvss 7.5, version 2.55.0, grype+vulnix)`.
- **`cve-ignore.toml`.** It lists findings known not to apply here, each with a reason, an evidence link, the date it was added and an expiry date, plus an optional `until_version`. Matching findings are hidden and counted. An entry stops hiding once it expires, or once the installed version reaches `until_version`; the report and the row then list it for review. A broken file is reported like a scanner error.
- **Unconfirmed.** A nix finding that only vulnix matched goes into the report's Unconfirmed section, not the findings or the row. If grype or OSV later agree, it counts as new.
- **Grouping.** The Homebrew and nix copies of one advisory (`openssl@3` and `openssl`) show as one line, `brew+nix openssl@3/openssl CVE-…`. It's new only if neither copy was in the last scan.

The row says how many new findings there are and how many it shows, e.g. `(122 findings, first 50 shown)`. Only confirmed findings are remembered between scans, so a finding a lapsed ignore entry brings back counts as new.

## The local report (VID-864)

Every owner job (daily, weekly, KnockKnock) keeps its result as `runs/<job>-latest.txt` and, when the result changed, the one before as `runs/<job>-previous.txt`. It then rewrites `report/index.html` in the state folder (folder 700, file 600). The page has one section per check: the host settings, the ChatGPT/Skydive/Computer Use watch, listening ports, weekly vulnerabilities, mSCP and KnockKnock. Each section shows the last run, what changed since the run before, the latest result, and `file://` links to the raw output. mSCP comes from the root job's folder, which the owner can read; the root job doesn't write the page itself, so the next daily run picks a new mSCP result up.

`secreport` rewrites the page and opens it with `open`; `secreport --no-open` only rewrites it and prints the path. The page has a content policy of `default-src 'none'` (inline style only), no script, and no remote URL, so it fetches nothing. Nothing runs a server or opens a port. A failure to write the page is printed and never fails the check itself.

## mSCP and KnockKnock

- **mSCP** ([NIST macOS Security Compliance Project](https://github.com/usnistgov/macos_security)): `mscp.nix` generates the `cis_lvl1` compliance script at build time from the `tahoe` (macOS 26) branch, pinned to a commit. A root daemon runs it monthly with `--check --quiet=1` and `--non_compliant`. `mscp_monthly.py` takes no arguments and never runs `--fix` or `--cfc`; `test_mscp_monthly.py` checks both. The script also records results in `/Library/Preferences/org.cis_lvl1.audit.plist` and `/Library/Logs/cis_lvl1_baseline.log`, as mSCP always does. Read the fails and encode the ones worth fixing in `README.org`; don't remediate with mSCP.
- **KnockKnock** ([Objective-See](https://objective-see.org/products/knockknock.html), Homebrew cask): `KnockKnock -whosthere -skipVT` monthly. It needs Full Disk Access to see everything; without it the summary says `FAILED` and the reason goes to `~/Library/Logs/security-watch.log`. VirusTotal lookups are off.

  **Why KnockKnock runs as its own job.** macOS charges Full Disk Access to the launchd job's executable (the responsible process), not to KnockKnock when something else launches it. When `knockknock_monthly.py` ran KnockKnock, that executable was the nix `python3.14` in a `/nix/store` path. Its code requirement is a bare hash (`codesign -d -r-` shows `designated => cdhash H"…"`), so a grant breaks at every python rebuild, even if the binary were copied to a fixed path. KnockKnock's requirement is its Developer ID (`identifier "com.objective-see.KnockKnock"` and team `VBG97UB4TA`), which survives updates. So `security-watch-knockknock-export` runs KnockKnock directly, and `knockknock_monthly.py` only reads its output, waiting up to ten minutes for it (launchd starts missed jobs together on wake).

  **Owner step, once, after the switch:** System Settings → Privacy & Security → Full Disk Access → add `/Applications/KnockKnock.app`. Don't grant the nix `python3`. BlockBlock isn't included: nix-darwin rewrites its launch daemons on every switch, so it would alert on each one.
