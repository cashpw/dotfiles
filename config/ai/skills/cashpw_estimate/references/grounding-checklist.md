# Grounding Checklist: Read-Only Lookups and Calibration Traps

Run only the lookups required by the active stage. Keep raw notes in reasoning
or `<appDataDir>/brain/<conversation-id>/scratch/`, never inside CitC repo
files.

## Read-Only Lookup Recipes

### 1. Codebase Surface, `OWNERS`, `BUILD`, and Languages (`cs`)

-   **Check `OWNERS` and `BUILD` separately**: Search them apart from code files
    so `--max_num_results=50` doesn't hide ownership gates in big packages.
-   **Check all languages first**: Search `f:^//depot/google3/{target_dir}/`
    without extension filters so Java, Kotlin, Rust, SQL, and configs show up;
    narrow only if 50 matches truncate.
-   **Scope blast-radius searches first**: Run `-l` on caller blast-radius
    queries to list affected files and packages before selectively inspecting
    specific call sites.
-   **Outside CitC**: Drop `--local` and swap `--corpus=local` for
    `--corpus=google3`.

```bash
# Find OWNERS and BUILD gates separately from code files
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats --corpus=local --local --experimental --max_num_results=50 -- 'f:^//depot/google3/{target_dir}/.*(OWNERS|BUILD)$'

# Scan full package and language mix; narrow only if 50 results truncate
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats --corpus=local --local --experimental --max_num_results=50 -- 'f:^//depot/google3/{target_dir}/'

# List affected files/packages for shared symbols first, then inspect specific call sites
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats --corpus=google3 --experimental --max_num_results=50 -- '{symbol_or_target}'
```

Watch for `set noparent` or external team aliases in `OWNERS`, multi-language
stacks needing extra readability reviewers, and central registries or shared
`BUILD` targets that serialize CLs.

### 2. Buganizer Tree, DAG, and Burn Rate (`issues`)

-   **Expand collapsed blocks selectively**: Render with `--verbose` first to
    inspect metadata (`descendant_issue_count`, `open_descendant_issue_count`,
    `effort`, `hotlist_ids`) and collapsed `<summary>` titles, then re-run with
    `--unzip=<id>` (e.g., `--unzip=desc_z1` or `--unzip=desc` for `cashpw-tasks`
    Acceptance Criteria and Invariants) only for needed zippies.
-   **Watch flag quirks**: Bare `render` already prints comments (`--comments`
    is a no-op unless `--fields` is set), and `--verbose` adds child counts,
    effort, and hotlist IDs.
-   **Check the right dates and avoid context blowups**: Read `Estimated start`
    and `Estimated end` from the root bug table instead of `--dates` (which
    reads TaskFlow dates), and run `list-children` before `task-graph` because
    `task-graph` dumps every full node body.

```bash
# Render issue metadata and collapsed <summary> titles first (add --unzip=<id> only for needed blocks)
issues readonly render {issue_id} --verbose

# List direct child milestones or tasks before pulling the full graph
issues readonly list-children {issue_id}

# Inspect blocking edges (warning: prints full uncollapsed node bodies)
issues readonly task-graph {issue_id}

# Check recent updates and progress in Stage 4
issues readonly list-updates {issue_id} --limit 25

# Search related dependency, quota, or launch bugs (e.g. --query="componentid:12345 status:open")
issues readonly search --query="{query}" --limit 20
```

### 3. Review Turnaround and Open CLs (`critique`)

-   **Quote queries safely**: Wrap `--query='...'` in single quotes and quote
    free-text terms; unescaped nested quotes trigger silent query auto-repair
    that drops tokens or returns empty results.
-   **Watch window truncation**: `search` prints submit time and size only
    (`CL | author | SUBMITTED | +A/-D | submit_ts | subject`), never review
    latency, and `--limit=20` in busy directories can cover under 48 hours;
    check the oldest `submit_ts` before assuming a full 30-day sample.
-   **Measure real review wait**: Run `list-comments` on 3-5 representative
    submitted CLs to compare first mail `Time:` against `submit_ts`. Omit
    `--short` (it hides `Time:`), and note plain `info` shows modified files,
    reviewers, missing approvals, and the CL header date without per-comment
    review `Time:` timestamps.

```bash
# Sample recent submitted CL pace and size in the target directory
critique readonly search --query='f:{target_dir} is:submitted from_ts:-30d' --limit=50

# Measure first-mail-to-submit review turnaround (omit --short so Time: appears)
critique readonly list-comments --cl={cl}

# Check open CLs for a person or bug
critique readonly search --query='a:{user} is:pending' --limit=25
critique readonly search --query='b:{bug_id} is:all' --limit=25

# Check modified files, missing approvals, and LGTM blockers on key CLs
critique readonly info --cl={cl}
critique readonly approval-status --cl={cl}
```

### 4. Calendar Availability (`gcalendar`, Optional)

-   **Protect privacy**: Default to `freebusy` in Stages 2-4, using `events`
    only to spot OOO and holidays. Never print private meeting titles,
    attendees, or PTO reasons; if calendar access fails, mark availability
    assumed and ask the user to confirm PTO.
-   **Avoid silent truncation**: Pass `--max 250` and scan narrow 1-2 week
    windows on busy calendars, because `events` drops extra items silently with
    no `NextPageToken` when `--max` is hit.

```bash
# Default: check free/busy blocks (RFC3339, e.g. 2026-11-10T00:00:00Z)
gcalendar readonly freebusy --email {user}@example.com --start {start_rfc3339} --end {end_rfc3339}

# Restricted: scan 1-2 week windows for OOO or holidays; never echo private titles
gcalendar readonly events --cal {user}@example.com --start {start_rfc3339} --end {end_rfc3339} --max 250 --json
```

### 5. On-Call Rotations (`rotations_cli`, Optional)

-   **Run all three read actions**: Call `get_rotation`
    (`schedule.schedule_range`) and `get_changelogs` (manual swaps) along with
    `get_assignments`, because `get_assignments` only works on `ROUND_ROBIN` and
    cron schedulers and exits 0 with empty `assignments {}` on simple or legacy
    rotations.
-   **Legacy on-call systems**: If a team tracks shifts in a legacy rotation
    system not covered by `rotations_cli`, ask the user to confirm upcoming
    shifts instead of guessing.

```bash
# Find rotation IDs for a person or team
rotations_cli --action=get_user_rotations --user_id={user}
rotations_cli --action=search --query="{team_or_service}"

# Read simple/legacy schedule_range, current_primary, and manual swaps
rotations_cli --action=get_rotation --rotation_id={rotation_id}
rotations_cli --action=get_changelogs --rotation_id={rotation_id}

# Read shifts for ROUND_ROBIN/cron schedulers (Unix seconds, e.g. 1794268800)
rotations_cli --action=get_assignments --rotation_id={rotation_id} --start_time={start_unix_secs} --end_time={end_unix_secs}
```

## Google3 Calibration Traps

-   **Small CLs, review stages, and CL holding**: Small single-concern CLs are
    safer to land, but multi-stage approvals (in-team, cross-team, `OWNERS`,
    readability) plus waiting for earlier CLs to clear before sending the next
    set create long sequential waits even when code authoring takes hours.
-   **Two-step migrations and data parity**: Adding fields, dual-writing,
    migrating readers, backfilling storage, and deleting old code span multiple
    releases; budget parity verification as its own delay.
-   **Quota and compliance queues**: Storage, accelerator, or Queries Per Second
    (QPS) quotas and security, privacy, or launch reviews run on external SLAs;
    start them early and treat their SLA as a critical-path gate.
-   **December cliff and non-OOO org drag**: Late November through early January
    slows down across US Thanksgiving, clustered PTO, thin reviewer coverage,
    and release freezes. Fixit weeks, team summits, perf cycles, and quarterly
    OKR planning also eat into capacity even when nobody is OOO.
