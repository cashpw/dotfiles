# 1:1 status updates

Draft concise 1:1 meeting status updates scannable in under a minute (asks and
decisions up front) alongside eyes-only supplemental prep notes.

## Workflow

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

## Templates

Include only applicable sections; omit HTML comments from drafted notes.

### Manager and collaborator

```markdown
## <Mon D, YYYY> | [<Meeting title>](https://calendar.example.com/event/...)

Attendees: <Attendee full name>, <Your full name>

Notes

- Topics & asks
    - [Direct question, decision needed, or OOO heads-up]
- Project updates
    - **<Project name>** ([design](https://docs.example.com/...), [project bug](https://issues.example.com/...))
        - Project goal: [Manager only: 1 sentence (what + why); copy forward]
        - Status: [1 single-idea line, or 2-3 flat child bullets]
        - Blockers: [Only when actively blocked/waiting; name owner]
        - Next: [1 single-idea line, or 2-3 flat child bullets]
```

### Tech lead / strategic

```markdown
## <Mon D, YYYY> | [<Meeting title>](https://calendar.example.com/event/...)

Attendees: <Attendee full name>, <Your full name>

Notes

- Topics & asks
    - [Strategic question, alignment check, or OOO heads-up]
- Project updates
    - **<Project name>** ([design](https://docs.example.com/...), [project bug](https://issues.example.com/...))
        - [1 concise current-state fact]
        - [Blocker: only when blocked/waiting, naming owner]
        - [Next: 1 concrete upcoming step]
```

### Supplemental meeting notes (eyes-only)

```markdown
### <Mon D, YYYY> | <Meeting title>

- **<Project name>** ([design](https://docs.example.com/...), [project bug](https://issues.example.com/...))
    - Since our last meeting on <last meeting date>
        - [Merged PRs, offline sweeps, approvals, or staged follow-ups]
    - Details & links
        - [Rollout config path, pending PRs/search link, bugs, raw metrics]
    - Talking points & private notes
        - [Nuance, context behind an ask, or candid prep]
```

## One-idea-per-bullet contrast

### Bad

```markdown
- Divergence logging is at 100% prod, dashboard is out for review, and breakdown logging is at 10% prod; ramping to 100% next
```

### Good

```markdown
- Divergence logging is ramped to 100% prod
- [Dashboard](https://dashboards.example.com/latency) is out for review
- Breakdown logging is ramped to 10% prod
- Next: Ramp breakdown logging to 100% prod
```

## Concise annotated example (Manager preset)

```markdown
## <Mon D, YYYY> | [Alex / Jordan](https://calendar.example.com/event/123)

Attendees: Jordan Lee, Alex Rivera

Notes

- Topics & asks
    - Who should I work with for direct support while Maya is out? <!-- Direct ask -->
- Project updates
    - **Checkout retry alerts** ([design](https://docs.example.com/retry-design), [project bug](https://issues.example.com/100)) <!-- Header links only -->
        - Project goal: Reduce failed checkouts by surfacing transient retries before queues back up
        - Status: Soaking at 100% prod since Monday <!-- Inline; omit empty Blockers -->
        - Next
            - Present the [Demo Day deck](https://slides.example.com/demo) on Thursday <!-- Outcome link -->
            - Start [post-launch cleanup](https://issues.example.com/101) after soak finishes
    - **Server-side ranking: client matching** ([design](https://docs.example.com/ranking-p1), [project bug](https://issues.example.com/300))
        - Project goal: Confirm server scores map onto client data at production quality
        - Status
            - Server API plumbing is code complete and ready to ramp to pre-prod <!-- Merged != ramped -->
            - I've implemented the new matcher and Sam is reviewing the PRs <!-- PR links stay in Supplemental -->
        - Next: Align with Sam on matcher verification so reviews keep moving
```
