---
name: worklog
description: "Auto-log working time to the Work Log Google Calendar. Three modes: (1) collect — silent heartbeat recording via UserPromptSubmit hook, (2) sync — flush pending heartbeats across all projects to Calendar (run in a dedicated session), (3) review — show all unreviewed entries for approval. Heartbeats are never purged until the user explicitly approves them. On first use per project, backpopulates 30 days of history from git log (HITL). The skill only writes to two calendars: the Work Log calendar for the owner's time and 'Work log [agents]' for agents' time, never to any other calendar."
api_description: "Work time logging to Google Calendar with three modes: collect (hook, silent), sync (dedicated session, cross-project flush), and review (/worklog, cross-project approval). Three-state heartbeat lifecycle: pending → synced → approved."
allowed-tools: Bash Grep Read AskUserQuestion mcp__claude_ai_Google_Calendar__list_events mcp__claude_ai_Google_Calendar__create_event mcp__claude_ai_Google_Calendar__update_event mcp__claude_ai_Google_Calendar__list_calendars
---

# worklog

Auto-log working time to Google Calendar. **Three modes: collect (automatic), sync (dedicated session), and review (user-invoked).**

## Design principles

> **Collection is invisible.** The `UserPromptSubmit` hook writes heartbeats to SQLite on every user message. It's a local file write — no MCP calls, no chat output, no interruption. Work sessions never know it's happening.
>
> **Sync is explicit.** Calendar writes happen only when the user explicitly runs `/worklog sync` — typically in a dedicated session whose sole purpose is time-tracking. This session is allowed to be noisy because that's what it's for. Sync operates across ALL projects, not just the current one.
>
> **Review when ready.** `/worklog` (or `/worklog review`) is the user's single review surface across all projects. It shows everything synced since the last review. The user approves, corrects, or flags entries — on their schedule.
>
> **Heartbeats persist until approved.** Sync marks heartbeats as `synced` (written to calendar) but never purges them. Only after the user explicitly approves via review are they marked `approved` and eligible for purge.
>
> **10-minute granularity.** All timestamps round to the nearest 10-min boundary. Good enough for time allocation; not a timeclock.
>
> **Two calendars, nothing else.** The owner's time goes to the Work Log calendar resolved from config; agents' time (prompts nobody typed) goes to the calendar named exactly `Work log [agents]`. No other calendar is ever touched.
>
> **Git history as ground truth for backpopulation.** On first use per project, reconstruct 30 days of work blocks from commit timestamps. Backpopulation is HITL.

## Calendar

The calendar ID is resolved in this order (first match wins):

1. **Project-local override:** `.worklog-config` in the git root — a JSON file with `{"calendar_id": "...", "timezone": "..."}`. Gitignored. Use when a project logs to a different calendar (e.g. client work).
2. **Global default:** `~/.claude/worklog.json` — same schema. Set once, applies to all projects without a local override.
3. **First-use prompt:** If neither file exists, prompt the user for the calendar ID and timezone, then write `~/.claude/worklog.json` so they're never asked again.

```json
{
  "calendar_id": "c_abc123@group.calendar.google.com",
  "timezone": "Europe/Berlin"
}
```

**This is the only calendar for the owner's time per session.** The resolved calendar ID is used for all human blocks in that session. To switch calendars for a project, add a `.worklog-config` in its repo root.

### Agents calendar

Agent blocks (`scope: "agent"` in the plan: time when only task notifications and OpenRig deliveries arrived) go to a second calendar the owner created, named exactly **`Work log [agents]`**. Find its ID with `list_calendars`, matching the name exactly (case and brackets included). If no calendar has that name, **stop the sync and say so**: don't fall back to the Work Log calendar or any other, and don't create one. A `.worklog-config` override changes only the human calendar.

The two calendars together are the only ones the skill writes to. Same entry format in both; the calendar is the filter, so agent entries carry no prefix or colour.

## Entry format

```
{project}: {short description}
```

Two elements only. No categories, no tags, no brackets.

The project code must be a single non-whitespace token before the colon — no spaces, no special characters.

**Examples:**
- `kb: skill migration`
- `dotfiles: devenv upgrade`
- `ivos: junction tooling`
- `yo: frame routing`
- `acme: audit report`
- `widget: ci pipeline`

### Project detection

Derive the project code from the repo directory name. The heuristic: take the first path component of the repo folder name (before any hyphens that aren't part of the code), lowercased.

For repos under an org folder (e.g. `Code/asabina-de/yo-convo-bot`), the first segment of the repo name is the code: `yo`.

| Repo directory | Project code |
|---|---|
| `kb` | kb |
| `yo-convo-bot` | yo |
| `ivos-trades` | ivos |
| `widget-flutter-app` | widget |
| `dotfiles` | dotfiles |
| `acme-portal` | acme |

**Fallback:** If the directory doesn't match any known pattern, use the full directory basename lowercased as the project code.

**Override:** If the repo has a `.worklog-project` file at the root, its contents (trimmed) override the heuristic.

**First-use confirmation:** On `SessionStart`, if `.worklog-project` does not exist, the hook outputs a prompt telling the agent to confirm the heuristic-derived code with the user. On confirmation (or correction), the agent writes the code to `.worklog-project` so the user is never asked again.

### Short description

`worklog.py plan` derives it for each work block (in priority order):
1. **Branch name** recorded with the heartbeats (the most common one in the block): strip the owner prefix and ticket ID, humanize the slug (e.g. `vidbina/vid-676-auto-log-work-sessions` → `auto log work sessions`). `main`, `master` and the like say nothing and are passed over.
2. **Commit subject** of the newest commit made in the block's window in one of its folders, without type, scope and tags
3. **`misc`** as a last resort (e.g. `dotfiles: misc`)

At most 6 words. This is for calendar glanceability, not precision.

## Heartbeat database

Activity is tracked via a SQLite database at `~/.claude/worklog.db`. A `UserPromptSubmit` hook appends a heartbeat on every prompt a session receives, tagged with whether a person typed it — this captures thinking/reviewing/discussing time that git history misses, and agents' time apart from it.

### Schema

```sql
CREATE TABLE IF NOT EXISTS heartbeats (
  ts      TEXT    NOT NULL,
  project TEXT    NOT NULL,
  cwd     TEXT    NOT NULL,
  source  TEXT    DEFAULT 'claude-code',  -- which tool recorded this heartbeat
  flushed INTEGER DEFAULT 0,             -- 0 = pending, 1 = synced, 2 = approved
  branch  TEXT,                          -- the folder's branch when the heartbeat was written
  origin  TEXT                           -- 'human' or 'agent': who sent the prompt
);
CREATE INDEX IF NOT EXISTS idx_hb ON heartbeats(project, flushed);
```

**Migrations for existing databases:**

- `source`: run once by hand when it was added: `ALTER TABLE heartbeats ADD COLUMN source TEXT DEFAULT 'claude-code';`. Existing rows got `source='claude-code'`.
- `branch` and `origin` (VID-724): the hook adds them on its first write (`ALTER TABLE heartbeats ADD COLUMN branch TEXT`, likewise `origin`); nothing to run. Both are nullable, so queries that don't select them keep working.

**`origin` values:**

| Value | Meaning |
|---|---|
| `human` | a person typed the prompt |
| `agent` | nobody typed it: a background-task notification or an OpenRig delivery (see the hook below) |
| `NULL` | written before VID-724, or by another tool (`opencode`): not checked. The planner counts these as the owner's time, and flags blocks made only of old `claude-code` rows for review |

**`branch` values:**

| Value | Meaning |
|---|---|
| a branch name | the folder's checked-out branch when the heartbeat was written |
| `''` | the folder has no branch (not a repository, or a detached HEAD) |
| `NULL` | written before VID-724, or by another tool: no branch recorded |

**Source values:**

| Value | Tool |
|---|---|
| `claude-code` | Claude Code (via `UserPromptSubmit` hook) |
| `opencode` | OpenCode (via `chat.message` plugin) |

**Three flushed states:**

| Value | State | Meaning |
|---|---|---|
| 0 | pending | Heartbeat recorded, not yet written to calendar |
| 1 | synced | Flushed to calendar by sync, awaiting user review |
| 2 | approved | User signed off via review, safe to purge |

### UserPromptSubmit hook (collect mode)

`settings.json` runs `python3 <dotfiles>/claude/hooks/worklog.py heartbeat`, which reads the hook's JSON payload from stdin and appends one row with the time, project, folder (`cwd`), the folder's branch (`git branch --show-current`) and the prompt's `origin`. Since VID-832 the row also stores:

- the payload's `session_id`, `transcript_path` and `prompt_id`;
- `origin_set`, which says who set `origin`: `hook`, or `backfill` for `worklog.py backfill`;
- the OpenRig `seat`, from `OPENRIG_SESSION_NAME`, or `""` outside a rig.

**Prompts nobody typed are recorded as `origin = 'agent'`.** The hook fires on every prompt a session receives. These count as agents':
- Claude Code's background-task notifications (`<task-notification>…`);
- OpenRig deliveries: peer messages and queue wakes (a `From: seat@rig` / `To: seat@rig` envelope), the daemon's own notices (`From: daemon@kernel`), watchdog or scheduler nudges and digests (`[OpenRig …`), seat identity context (`OpenRig-generated identity context …`), bare queue wakes (`Queue handoff: qitem-…`) and restore notices (`N held messages were kept for this seat…`). OpenRig types most of these as a paste, so the hook also accepts them inside a leading `<pasted_content>` wrapper, optionally after `Recovered queue notification:` or `Urgent (marked by …):` lines (VID-828);
- scheduled-task fires (`/loop`, CronCreate, ScheduleWakeup), such as time-tracker's `/loop 3h /worklog sync`. The payload looks just like a typed prompt, so the hook reads the end of the session transcript (`transcript_path`) instead: Claude Code logs a `scheduled_task_fire` system record before it runs the hook, so if the newest user or fire record there is a fire for this prompt (within 30 minutes, or for any prompt within 5 seconds), the prompt is the fire's (VID-828). A `/worklog sync` the owner types by hand comes after the fire's own prompt record, so it stays `human`.

Everything else is `human`, including the owner's own messages to a seat in the pane where they typed them, and slash commands typed by hand. The prompt text itself is never stored.

`claude/hooks/test_worklog.py` covers the hook; CI runs it in the `script-tests` job.

### Lifecycle

1. **Hook writes heartbeats** — one per prompt, with project code, timestamp, branch and origin (`flushed=0`)
2. **User runs `/worklog sync`** — reads pending heartbeats, clusters into human and agent work blocks, writes each to its calendar
3. **Sync marks heartbeats as synced** — `UPDATE heartbeats SET flushed = 1 WHERE ...`
4. **User runs `/worklog review`** — reviews all `flushed=1` rows across all projects
5. **User approves** — `UPDATE heartbeats SET flushed = 2 WHERE ...`
6. **Periodic purge** — `DELETE FROM heartbeats WHERE flushed = 2 AND ts < datetime('now', '-30 days')`

## Sync mode (`/worklog sync`)

Flushes pending heartbeats across **all projects** to the Work Log calendar (the owner's time) and the `Work log [agents]` calendar (agents' time). This is the only mode that writes to Google Calendar.

**Intended usage:** Run in a dedicated Claude session whose sole purpose is time-tracking. The user spins up a "worklog" session, runs `/worklog sync` (or sets up a `/loop` to repeat it), and leaves it running. The sync session is allowed to produce visible output — tool calls, status messages — because the user has opted into that by opening the session.

**Only `time-tracker@admin` syncs (VID-850).** Among OpenRig seats, sync runs only in the admin rig's `time-tracker@admin`; the owner's plain sessions may still run it. Every other seat collects heartbeats and may run `plan`, but the seat guard refuses its calendar writes and `worklog.py mark` exits 3 without marking anything. In any other seat, don't start a sync: say that admin owns it and stop.

### 0. Resolve calendar config

Before reading heartbeats, resolve the calendar ID:

1. Check for `.worklog-config` in the git root of the current working directory. If found, read `calendar_id` and `timezone` from it.
2. If no project-local config, check `~/.claude/worklog.json`. If found, use its values.
3. If neither exists, prompt the user: "No worklog calendar configured. What's the Google Calendar ID for your Work Log calendar?" and "What timezone? (e.g. Europe/Berlin)". Write the response to `~/.claude/worklog.json` so they're never asked again.

Store the resolved `calendar_id` and `timezone` for use in all subsequent steps.

Then find the agents calendar: `list_calendars`, and keep the ID of the one named exactly `Work log [agents]`. If there is none, stop here and report "No calendar named 'Work log [agents]' — create it or fix its name; nothing was synced." Don't fall back to another calendar.

### 1. Plan the blocks

Don't cluster or label by hand. Run the tested planner, which reads the pending heartbeats read-only and prints JSON:

```bash
python3 ~/Code/vidbina/dotfiles/claude/hooks/worklog.py plan
```

```json
{
  "totals": {"blocks": 2, "human": 1, "agent": 1, "needs_review": 0,
             "label_from": {"branch": 2}, "heartbeats_in_blocks": 10,
             "heartbeats_absorbed": 2, "heartbeats_skipped": 4},
  "blocks": [
    {"project": "dotfiles", "scope": "human",
     "summary": "dotfiles: fix worklog heartbeats losing branch and",
     "start": "2026-12-21T14:30", "end": "2026-12-21T15:20", "label_from": "branch",
     "needs_review": false, "heartbeats": 7, "agent_absorbed": 2, "sources": {"claude-code": 7},
     "first_ts": "2026-12-21T14:34:00", "last_ts": "2026-12-21T15:14:00"},
    {"project": "dotfiles", "scope": "agent",
     "summary": "dotfiles: fix worklog heartbeats losing branch and",
     "start": "2026-12-21T15:40", "end": "2026-12-21T16:00", "label_from": "branch",
     "needs_review": false, "heartbeats": 3, "agent_absorbed": 0, "sources": {"claude-code": 3},
     "first_ts": "2026-12-21T15:41:00", "last_ts": "2026-12-21T15:49:00"}
  ],
  "skipped": {"acme": {"no_folder": 4}},
  "latest_ts": {"dotfiles": "2026-12-21T15:14:00", "acme": "2026-12-21T16:02:11"}
}
```

If `totals.blocks` is 0, report "Nothing to sync — no pending heartbeats." (adding how many were skipped, if any) and exit.

- **`scope`**: which calendar the block goes to. `human` blocks are built from heartbeats a person typed (and from unchecked `NULL`-origin rows); `agent` blocks only from agents' heartbeats. An agent heartbeat inside a human block's time adds nothing (`agent_absorbed` counts them), and one between two human blocks never joins them.
- **`skipped`**: heartbeats without a folder. Nothing can label them, and almost all came from multi-line OpenRig messages before the VID-798 fix. They never become calendar time, and `mark` leaves them pending, so they show up as skipped on every sync until reviewed.
- **`needs_review: true`**: every heartbeat in the block was written before VID-724, when the hook still counted task notifications and OpenRig deliveries, and `worklog.py backfill` (VID-830) couldn't recover its origin from the transcripts. The block may be agents working with nobody at the keyboard. Don't write these blocks on your own. Show the owner how many there are, per project and day, and ask once which to do: write them, leave them pending, or mark them synced without writing them (they stay in the database for review either way). Never delete heartbeats.

### 2. How the planner clusters (reference)

`worklog.py plan` groups each project's heartbeats into continuous work blocks using **adaptive merging**. Instead of a fixed merge window, the gap threshold grows with the size of the current cluster:

1. Sort heartbeats chronologically.
2. Walk the sorted list. For each consecutive pair, compute the gap.
3. Compute the **merge threshold** from the current cluster's heartbeat count (`N`): `min(20, 8 + N)` minutes. More heartbeats in the cluster = more confidence that work is ongoing = wider tolerance for the next gap.
   - N = 1 → 9 min threshold (new cluster, moderate window)
   - N = 2–3 → 10–11 min (establishing activity)
   - N = 5–8 → 13–16 min (focused seated work)
   - N ≥ 12 → capped at 20 min
4. If the gap exceeds the threshold, start a new block. Reset N to 1.

**Worked example** (real data from a mixed seated/road session):

```
Heartbeats: 14:34, 14:38, 14:45, 14:50, 14:58, 15:06, 15:14,
            [29 min gap],
            15:43, 15:55, 16:07,
            [29 min gap],
            16:36, 16:43,
            [87 min gap],
            18:10, 18:15, 18:22, 18:30, 18:42, 18:52

Walk-through:
  14:34        → N=1, start block A
  14:38 (+4m)  → threshold=min(20,8+1)=9, 4<9   → merge. N=2
  14:45 (+7m)  → threshold=min(20,8+2)=10, 7<10  → merge. N=3
  14:50 (+5m)  → threshold=min(20,8+3)=11, 5<11  → merge. N=4
  14:58 (+8m)  → threshold=min(20,8+4)=12, 8<12  → merge. N=5
  15:06 (+8m)  → threshold=min(20,8+5)=13, 8<13  → merge. N=6
  15:14 (+8m)  → threshold=min(20,8+6)=14, 8<14  → merge. N=7
  15:43 (+29m) → threshold=min(20,8+7)=15, 29>15 → SPLIT. Block A = 14:34–15:14
  15:43        → N=1, start block B
  15:55 (+12m) → threshold=9, 12>9               → SPLIT. Block B = 15:43–15:43
  15:55        → N=1, start block C
  16:07 (+12m) → threshold=9, 12>9               → SPLIT. Block C = 15:55–15:55
  16:07        → N=1, start block D
  16:36 (+29m) → threshold=9, 29>9               → SPLIT. Block D = 16:07–16:07
  16:36        → N=1, start block E
  16:43 (+7m)  → threshold=9, 7<9                → merge. N=2
  18:10 (+87m) → threshold=10, 87>10             → SPLIT. Block E = 16:36–16:43
  18:10        → N=1, start block F
  18:15 (+5m)  → threshold=9, 5<9                → merge. N=2
  18:22 (+7m)  → threshold=10, 7<10              → merge. N=3
  18:30 (+8m)  → threshold=11, 8<11              → merge. N=4
  18:42 (+12m) → threshold=12, 12≤12             → merge. N=5
  18:52 (+10m) → threshold=13, 10<13             → merge. N=6

Result: 6 blocks
  A: 14:30–15:20 (dense seated work — 7 heartbeats)
  B: 15:40–15:50 (single road check-in)
  C: 15:50–16:10 (single road check-in)
  D: 16:00–16:20 (single road check-in)
  E: 16:30–16:50 (brief check — 2 heartbeats)
  F: 18:10–19:00 (evening session — 6 heartbeats)
```

The dense seated block (A) stays merged because the threshold grows with each heartbeat. The sparse road check-ins (B, C, D) split correctly because the 12-min gaps exceed the threshold for small clusters. The evening session (F) merges correctly as heartbeats accumulate.

**Key insight:** the algorithm is self-correcting. Each merged heartbeat grows N, raising the threshold for the next gap. Each split resets N to 1, tightening the threshold. This means dense work earns progressively more tolerance, while sporadic check-ins stay conservative.

Each block's:
- `startTime` = first heartbeat in the cluster, rounded down to 10 min
- `endTime` = last heartbeat in the cluster + 10 min, rounded to the nearest 10 min (half up)

`claude/hooks/test_worklog.py` checks the planner against this worked example.

**Known imprecision: pre-prompt thinking time.** Heartbeats fire on user messages, not on session start. Time spent before the first prompt — reading context, researching, formulating the question — is only captured incidentally via the round-down on `startTime`. A prompt at 14:07 gets a start of 14:00 (7 min buffer); a prompt at 14:01 gets 14:00 (1 min buffer). This is inconsistent and unrelated to actual thinking time. The tail end is more generous (`+ 10 min` after the last heartbeat), which roughly compensates. Both imprecisions are a trade-off for calendar legibility at 10-minute granularity.

### 3. Find or create calendar entries

Each block goes to the calendar its `scope` names: `human` → the Work Log calendar, `agent` → `Work log [agents]`. Human and agent blocks may overlap in time; they never share a calendar, so they never extend each other.

For each block from the plan (minus any `needs_review` blocks the owner didn't approve), search for today's entries on the block's calendar matching this project:

```
list_events(
  calendarId: {the block's calendar ID},
  startTime: block date 00:00,
  endTime: block date 23:59,
  fullText: "{project}:"
)
```

**If a matching entry exists and its `endTime` is within 20 min of the block's start:** extend it by updating `endTime` to the block's `endTime`.

**If a matching entry exists but its `endTime` is >20 min before the block's start:** this is a previous work block. Create a new entry.

**If no matching entry exists:** create a new entry:
- `summary`: the block's `summary` (`{project}: {short description}`)
- `startTime`: the block's `start`
- `endTime`: the block's `end`
- `calendarId`: the block's calendar ID (by `scope`)

Use the planner's `summary` as it is. Don't look up a folder's branch at sync time: by then a worktree may be on another branch, and the main checkout sits on `main` (VID-724).

### 4. Mark heartbeats as synced

After successfully writing a project's blocks to the calendar, mark what the plan read for it as synced, using that project's `latest_ts`:

```bash
python3 ~/Code/vidbina/dotfiles/claude/hooks/worklog.py mark '{project}' '{latest_ts}'
```

It prints `{"marked": N}`. Rows without a folder (`skipped`) stay pending: they never reached the calendar, so they must not look synced (VID-830). Don't mark with your own SQL.

If the owner chose to leave a project's `needs_review` blocks pending, mark only up to the `last_ts` before its first such block instead.

### 5. Purge approved data

Clean up approved heartbeats older than 30 days:

```sql
DELETE FROM heartbeats WHERE flushed = 2 AND ts < datetime('now', '-30 days');
```

### 6. Report

After processing all projects, print a summary. When heartbeats come from multiple sources, show the breakdown, and say how many were skipped or held for review:

```
Synced {N} projects:
  dotfiles: 1 entry extended (07:30–08:20) [claude-code: 8, opencode: 4]; agents: 2 new entries
  yo: 1 new entry (09:10–10:40) [opencode: 6]
  acme: 12 heartbeats skipped (no folder); 3 blocks held for review
  kb: nothing to sync

Next sync: run `/worklog sync` again or set up `/loop 31m /worklog sync`
```

### Running sync on a loop

In a dedicated worklog session, the user can set up continuous syncing:

```
/loop 31m /worklog sync
```

This fires every 31 minutes, flushing all projects. The loop runs in the dedicated session — work sessions are never interrupted. The 31-min interval guarantees crossing at least one 30-min threshold between fires.

### Round to 10-min boundaries

The planner rounds a block's start down and its end (last heartbeat + 10 min) to the nearest 10 minutes, half up:
- start 14:07 → 14:00
- end 15:24 → 15:20, 15:25 → 15:30

## Review mode (`/worklog` or `/worklog review`)

User-invoked. Shows all synced-but-unreviewed heartbeats across **all projects**.

### 1. Read synced heartbeats

```sql
SELECT project, source, MIN(ts) as first, MAX(ts) as last, COUNT(*) as beats
FROM heartbeats
WHERE flushed = 1
GROUP BY project, source
ORDER BY MAX(ts) DESC;
```

If no synced heartbeats exist, report "Nothing to review — all entries approved." and exit.

### 2. Present the review

```
Worklog review — {N} projects with unreviewed entries

| # | Project  | Source      | First activity | Last activity | Heartbeats | Calendar entries |
|---|----------|-------------|----------------|---------------|------------|------------------|
| 1 | dotfiles | claude-code | Jun 07 05:43   | Jun 07 06:10  | 12         | 1 (extended)     |
| 2 | dotfiles | opencode    | Jun 07 06:15   | Jun 07 06:30  | 4          | 1 (extended)     |
| 3 | ivos     | claude-code | Jun 07 05:50   | Jun 07 05:55  | 2          | 1 (new)          |
| 4 | yo       | opencode    | Jun 06 14:20   | Jun 06 16:30  | 8          | 2 (new)          |

Approve all? yes / project {name} / cancel
```

Cross-reference with the Work Log calendar to show whether entries were created or extended.

### 3. Process approval

- **yes** — approve all: `UPDATE heartbeats SET flushed = 2 WHERE flushed = 1;`
- **project {name}** — approve one project: `UPDATE heartbeats SET flushed = 2 WHERE flushed = 1 AND project = '{name}';`
- **cancel** — exit without approving. Entries stay as `flushed=1`.

### 4. Handle pending heartbeats during review

If there are also `flushed=0` (pending, not yet synced to calendar) heartbeats, flush them to the calendar first, then include them in the review. This handles the case where the user runs `/worklog` before syncing.

## Backpopulation (first use per project)

On the first sync for a project (determined by zero matching entries in the Work Log calendar for that project in the last 30 days), reconstruct historical work blocks from git history.

Backpopulated entries use git commit timestamps only — they miss thinking/reviewing/discussing time between commits. The `[backfill]` postfix makes this quality distinction visible.

### Algorithm

```bash
# Get all commits by the user in the last 30 days, with timestamps and subjects
git log --format="%aI|%s" --author="David" --since="30 days ago" --all
```

**Clustering:** Group commits into work blocks using the same adaptive merging algorithm as sync mode (see Section 3). Commits are sparser than heartbeats, so the threshold naturally stays tighter — a few scattered commits won't inflate into a mega-block. Each block's:
- `startTime` = first commit in the cluster (rounded down to 10-min)
- `endTime` = last commit in the cluster + 10 min (rounded up to 10-min)
- `summary` = `{project}: {scope} [backfill]` — scope derived from the most common conventional commit scope in the cluster. Always postfixed with `[backfill]`.

**Guard:** Only backpopulate if the Work Log calendar has zero entries for this project in the 30-day window.

**HITL gate:** Backpopulation is a significant calendar mutation. Before creating any entries:

1. Present the proposed entries as a table:

```
Backpopulation for {project} — {N} work blocks from git history (last 30 days)

| # | Date | Start | End | Duration | Summary |
|---|------|-------|-----|----------|---------|
| 1 | Jun 03 | 10:20 | 12:40 | 2h20m | {project}: {derived from commits} |
| 2 | Jun 03 | 14:30 | 16:10 | 1h40m | {project}: {derived from commits} |
...

Create all {N} entries? yes / edit / cancel
```

2. Wait for explicit approval via `AskUserQuestion`.

**Cap at 100 entries.** If git history produces more than 100 work blocks, present only the 100 most recent and note how many were truncated.

After backpopulation, post a one-line summary: "Backpopulated {N} work blocks for {project} from git history (last 30 days)."

## SessionStart hook

The `SessionStart` hook handles project detection only. It does NOT bootstrap any cron or sync — that's the dedicated session's job.

If `.worklog-project` exists: output a one-line acknowledgment ("Worklog: project '{project}' — heartbeats collecting.").

If `.worklog-project` does not exist: output a prompt telling the agent to confirm the heuristic-derived code with the user and write it to `.worklog-project`.

## Anti-patterns

- **Don't write to any calendar other than the resolved Work Log calendar and `Work log [agents]`.** The Work Log ID comes from config (project-local → global → first-use prompt); the agents calendar is found by its exact name. Never override either ad-hoc, and never fall back from one to the other.
- **Don't sync in work sessions.** Sync belongs in a dedicated session. Work sessions only collect heartbeats.
- **Don't create duplicate entries.** Always search before creating. Extend existing entries within the 30-min window.
- **Don't backpopulate twice.** Check for existing entries before backpopulating.
- **Don't over-describe.** Entry summaries are 3-6 words. Calendar glanceability matters more than precision.
- **Don't purge synced heartbeats.** Only `flushed=2` (approved) rows older than 30 days are purged. Never delete `flushed=1` rows.
- **Don't round-trip on errors.** If a Calendar MCP call fails, log it once and move on. Don't retry in a loop.
