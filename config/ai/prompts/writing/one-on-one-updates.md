# 1:1 status updates

Use this guide when drafting concise 1:1 meeting status updates and eyes-only
supplemental prep notes. Keep shared notes scannable in under a minute so
attendees focus on asks and decisions, while keeping deep details one glance
away in your private supplemental doc.

## Templates and examples

-   Before drafting a 1:1 status update or supplemental meeting notes, read
    `references/one-on-one-templates-and-examples.md` from
    `~/.config/ai/prompts/` (or your staged `config/prompts/` or local overlay
    directory).
-   Skip loading templates and examples when only verifying or auditing rules.

## Workflow

-   Keep a single private Supplemental meeting notes doc opened in a split
    window alongside the shared 1:1 doc, using two tabs:
    -   Meeting notes: newest meeting heading at the top for PR inventories,
        rollout configs, metrics breakdowns, and talking points.
    -   Projects: source of truth for agreed-upon display names, workstream
        splits, one-sentence manager project goals, links, and attendee scoping.
-   Read the Projects tab before drafting so names, splits, and goals stay
    consistent across sessions.
-   Draft and edit inside the Meeting notes tab first so attendees who pre-read
    never see half-edited drafts.
-   Cut any bullet you would not recognize or say out loud during the meeting,
    then paste only the slim summary into the shared 1:1 doc ahead of the
    meeting (at least a couple of hours early for attendees who pre-read).

## Audience presets

Match depth and structure to the attendee instead of pasting one template into
every 1:1:

<!-- mdformat off(reason: keep compact 3-row preset table readable in GFM) -->

| Preset | Project scope | Shared project layout |
| :--- | :--- | :--- |
| Manager | All active projects | Topics & asks above Project updates; one-sentence Project goal, Status, active Blockers, Next (3-5 leaf bullets per project) |
| Tech lead / strategic | All active projects | Topics & asks above Project updates; 2-4 flat single-idea bullets directly under each project title (no Project goal or Status/Next sub-headings) |
| Collaborator | Shared projects only | Topics & asks above Project updates; Manager layout without Project goal (3-5 leaf bullets per project) |

<!-- mdformat on -->

## Rules

### Scannability and structure

-   Write one self-contained idea per bullet (a single short clause or sentence)
    so busy readers can skim in seconds.
-   Stay within the preset bullet cap per project (plus an active blocker when
    needed), moving extra detail to Supplemental meeting notes instead of
    packing multiple updates onto one line.
-   Put a single Status or Next item inline ("Status: ...", "Next: ...") instead
    of adding a nested sub-list.
-   Fold notable milestones directly into Status or Next in routine shared 1:1s,
    adding a "Since our last meeting on <date>" block in shared notes only after
    an unusual gap such as OOO or holidays.

### Decision altitude and clarity

-   State the exact rollout stage, reviewer or decision owner, and relevant
    timing in shared notes.
-   Move code mechanics (such as directory layouts, SQL queries, data pipelines,
    PR counts, app versions, and routine verification steps) to Supplemental
    meeting notes.
-   Include Blockers only when actively blocked or waiting, naming who owns
    unblocking it.
-   Use concrete state (such as "ramped to 10%", "ready to ramp") and plain
    review phrasing (such as "out for review", "merged") instead of vague health
    labels (such as "on track"), unrequested timelines, or internal review
    jargon (such as "mailed", "relocation PR").
-   Explain behavior directly in plain terms instead of using analogies (for
    example, when describing how logging works).
-   Phrase asks as direct questions rather than passive topic labels:
    -   Bad: "Quick check-in on direct support coverage while Maya is out"
    -   Good: "Who should I work with for direct support while Maya is out?"
-   Keep project names self-explanatory for infrequent readers.
-   Split sub-workstreams that move at different paces into separate project
    entries rather than hiding them under one narrow title.

### Progress verbs

-   Verify live rollout or experiment traffic before calling a feature live,
    because a merged rollout config alone is not ramped.
-   Reserve "landed" or "landing" for changes fully launched in prod:
    -   Bad: "Server API plumbing landed in pre-prod" (config merged, traffic
        not ramped)
    -   Good: "Server API plumbing is code complete and ready to ramp to
        pre-prod"
-   Use "ramped to N%" or "soaking at 100% prod" for active rollouts:
    -   Bad: "Breakdown logging is live" (at 10% prod)
    -   Good: "Breakdown logging is ramped to 10% prod"
-   Use "merged" or "code complete" for merged changes rather than ambiguous
    "completed":
    -   Bad: "Completed the rollout config"
    -   Good: "Merged the pre-prod rollout config"
-   Use "implemented" for unmerged code, naming the reviewer:
    -   Bad: "Client matching is moving through review"
    -   Good: "I've implemented the new matcher and Sam is reviewing the PRs"

### Links and comments

-   Link descriptive phrases instead of printing raw shortlinks, ticket IDs, or
    PR IDs.
-   Keep shared project entries to the header links (design, project bug) plus
    outcome links (such as a live dashboard, Demo Day deck, or launch review
    doc).
-   Keep individual PR links, rollout config paths, and code-review search URLs
    in Supplemental meeting notes.
-   Percent-encode parentheses and spaces in search URLs so Markdown links stay
    intact.
-   Answer clarifying doc comments briefly in the comment thread or link an
    issue comment instead of pasting multi-bullet deep dives inline into the
    shared meeting doc.
