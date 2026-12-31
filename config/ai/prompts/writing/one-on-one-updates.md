# 1:1 status updates

Draft concise 1:1 meeting status updates scannable in under a minute (asks and
decisions up front) alongside eyes-only supplemental prep notes.

## Templates and workflow

-   Before drafting, read `references/one-on-one-templates-and-examples.md` from
    `~/.config/ai/prompts/` (or staged `config/prompts/`); skip when only
    auditing rules.
-   Keep one private Supplemental meeting notes doc in a split window with two
    tabs: "Meeting notes" (newest heading on top for PR inventories, rollout
    configs, metrics, talking points) and "Projects" (source of truth for
    display names, workstream splits, one-sentence manager project goals, links,
    and attendee scoping).
-   Read "Projects" first, draft in "Meeting notes" so pre-readers never see
    half-edited notes, cut bullets you would not say out loud, and paste the
    slim summary into the shared doc 2+ hours before the meeting.

## Audience presets

<!-- mdformat off(reason: keep compact 3-row preset table readable in GFM) -->

| Preset | Project scope | Shared project layout |
| :--- | :--- | :--- |
| Manager | All active projects | Topics & asks above Project updates; one-sentence Project goal, Status, active Blockers, Next (3-5 leaf bullets/project) |
| Tech lead / strategic | All active projects | Topics & asks above Project updates; 2-4 flat single-idea bullets directly under project title (no Project goal or Status/Next headers) |
| Collaborator | Shared projects only | Topics & asks above Project updates; Manager layout without Project goal (3-5 leaf bullets/project) |

<!-- mdformat on -->

## Rules

### Scannability and decision altitude

-   Keep one self-contained idea per bullet within the preset cap (plus an
    active blocker if needed), moving code mechanics (directories, SQL,
    pipelines, PR counts, app versions, routine checks) to Supplemental notes.
-   Put a single Status or Next item inline ("Status: ...", "Next: ...") rather
    than nesting a sub-list.
-   Fold milestones into Status or Next, adding "Since our last meeting on
    <date>" in shared notes only after an unusual gap (OOO, holidays).
-   State exact rollout stage, reviewer or decision owner, and timing; include
    Blockers only when actively blocked or waiting, naming who owns unblocking.
-   Use "Topics & asks" to raise upward risks, priority tensions, and trade-offs
    instead of pure status lists:
    -   Keep candid talking points in Supplemental notes when the shared bullet
        should stay neutral.
-   State the current hold condition and target window instead of listing
    intermediate release or calendar dates.
-   Use concrete state ("ramped to 10%", "ready to ramp") and plain review
    phrasing ("out for review", "merged") over vague health labels ("on track"),
    unrequested timelines, or review jargon ("mailed").
-   Explain behavior directly in plain terms without analogies.
-   Split sub-workstreams moving at different paces into self-explanatory
    entries.
-   Phrase asks as direct questions:
    -   Bad: "Quick check-in on direct support coverage while Maya is out"
    -   Good: "Who should I work with for direct support while Maya is out?"

### Progress verbs

-   Verify live rollout or experiment traffic before calling a feature live (a
    merged rollout config alone is not ramped).
-   Reserve "landed" and "landing" for changes fully launched in prod:
    -   Bad: "Server API plumbing landed in pre-prod" (config merged, not
        ramped)
    -   Good: "Server API plumbing is code complete and ready to ramp to
        pre-prod"
-   Use "ramped to N%" or "soaking at 100% prod" for active rollouts instead of
    calling a 10% rollout "live".
-   Use "merged" or "code complete" over ambiguous "completed" for checked-in
    changes that are not yet ramped.
-   Use "implemented" with the reviewer's name for unmerged code in review (for
    example: "I've implemented the new matcher and Sam is reviewing the PRs").

### Links and comments

-   Link descriptive phrases instead of raw shortlinks or ticket/PR IDs; keep
    shared entries to header links (design, project bug) plus outcome links
    (dashboard, Demo Day deck, launch review).
-   Keep individual PR links, rollout config paths, and search URLs in
    Supplemental notes (percent-encoding parentheses and spaces in search URLs).
-   Answer clarifying doc comments briefly in the thread or link an issue
    comment rather than pasting deep dives into the shared meeting doc.
