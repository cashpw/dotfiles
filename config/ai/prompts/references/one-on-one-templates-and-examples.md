# 1:1 status update templates and examples

Include only sections that apply to each project. HTML comments below explain
each choice; omit them from drafted notes.

## Templates

### Manager and collaborator

```markdown
## <Mon D, YYYY> | [<Meeting title>](https://calendar.example.com/event/...)

Attendees: <Attendee full name>, <Your full name>

Notes

- Topics & asks
    - [Direct question, decision needed, or OOO heads-up]
- Project updates
    - **<Project name>** ([design](https://docs.example.com/...), [project bug](https://issues.example.com/...))
        - Project goal: [Manager only: 1 short sentence covering what the project does and why it matters; copy forward once dialed in]
        - Status: [1 single-idea line, or omit inline text and use 2-3 flat child bullets for multi-workstream projects]
        - Blockers: [Include only when actively blocked or waiting; name who owns unblocking it]
        - Next: [1 single-idea line, or omit inline text and use 2-3 flat child bullets]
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
        - [Blocker: include only when actively blocked or waiting, naming who owns unblocking it]
        - [Next: 1 concrete upcoming step]
```

### Supplemental meeting notes (eyes-only)

```markdown
### <Mon D, YYYY> | <Meeting title>

- **<Project name>** ([design](https://docs.example.com/...), [project bug](https://issues.example.com/...))
    - Since our last meeting on <last meeting date>
        - [Merged PRs, offline sweeps, approvals, or staged follow-ups]
    - Details & links
        - [Rollout config path, pending PRs or review search link, tracking bugs, or raw metrics]
    - Talking points & private notes
        - [Extra nuance, context behind an ask, or candid prep]
```

## One-idea-per-bullet contrast

### Bad

```markdown
- Divergence logging is at 100% prod, the dashboard is out for review, and breakdown logging is at 10% prod; ramping to 100% next
```

### Good

```markdown
- Divergence logging is ramped to 100% prod
- [Dashboard](https://dashboards.example.com/latency) is out for review
- Breakdown logging is ramped to 10% prod
- Next: Ramp breakdown logging to 100% prod
```

## Annotated examples

### Manager shared notes

```markdown
## Dec 8, 2026 | [Alex / Jordan](https://calendar.example.com/event/123)

Attendees: Jordan Lee, Alex Rivera

Notes

- Topics & asks
    - Maya's Q1 OOO (6 weeks starting Jan 11)
        - Maya is drafting the server execution plan
        - We agreed to start a weekly engineering sync in January
        - Who should I work with for direct support while Maya is out? <!-- Direct question above Project updates -->
- Project updates
    - **Checkout retry alerts** ([design](https://docs.example.com/retry-design), [project bug](https://issues.example.com/100)) <!-- Header links only; no raw IDs -->
        - Project goal: Reduce failed checkouts by surfacing transient payment retries to on-call before queues back up <!-- What + why in 1 sentence; Manager preset only -->
        - Status: Soaking at 100% prod since Dec 2 <!-- Single status fact inline; no empty Blockers or Since -->
        - Next
            - Present the [Demo Day deck](https://slides.example.com/demo) on Dec 15 <!-- Outcome link folded onto Next -->
            - Finish the 2-week soak on Dec 16 and mark the launch shipped
            - Start [post-launch cleanup](https://issues.example.com/101)
    - **Payment latency divergence metric** ([design](https://docs.example.com/telemetry-design), [project bug](https://issues.example.com/200))
        - Project goal: Measure how often client and server latency budgets diverge so we can track alignment before unifying scoring
        - Status
            - Logging is ramped to 100% prod on Android and iOS
            - [Dashboard](https://dashboards.example.com/staging-latency) is out for review with Sam
        - Next: Finish dashboard review so the production dashboard is live <!-- Single Next item inline -->
    - **Payment latency breakdown metric** ([design](https://docs.example.com/telemetry-design), [project bug](https://issues.example.com/200)) <!-- Split into its own entry because it ships on a separate timeline -->
        - Project goal: Log raw client per-step latency breakdowns so offline joins separate real budget regressions from harmless noise
        - Status: Logging is ramped to 10% prod on Android and iOS
        - Next: Ramp breakdown logging to 100% prod
    - **Server-side ranking: client matching** ([design](https://docs.example.com/ranking-p1), [project bug](https://issues.example.com/300))
        - Project goal: Confirm we can join server-provided scores with client data at production quality so a single system can power all ranking features
        - Status
            - Server API plumbing is code complete and ready to ramp to pre-prod
            - I've implemented the new matcher and Sam is reviewing the PRs <!-- Specific state + reviewer, no PR-link clutter -->
        - Next: Align with Sam on matcher verification so reviews keep moving
```

### Tech lead shared notes

```markdown
## Dec 9, 2026 | [Taylor / Alex](https://calendar.example.com/event/456)

Attendees: Taylor Chen, Alex Rivera

Notes

- Topics & asks
    - Upcoming OOO Dec 21-30 (checkout soak ends Dec 16 right before I leave)
- Project updates
    - **Checkout retry alerts** ([design](https://docs.example.com/retry-design), [project bug](https://issues.example.com/100)) <!-- Flat bullets directly under title; no Project goal or Status/Next sub-headings -->
        - Soaking at 100% prod since Dec 2
        - Next: Present the [Demo Day deck](https://slides.example.com/demo) on Dec 15
        - Next: Start [post-launch cleanup](https://issues.example.com/101) after Dec 16
    - **Payment latency divergence metric** ([design](https://docs.example.com/telemetry-design), [project bug](https://issues.example.com/200))
        - Logging is ramped to 100% prod on Android and iOS
        - [Dashboard](https://dashboards.example.com/latency) is live in prod
    - **Payment latency breakdown metric** ([design](https://docs.example.com/telemetry-design), [project bug](https://issues.example.com/200))
        - Logging is ramped to 10% prod on Android and iOS
        - Next: Ramp to 100% prod
    - **Server-side ranking: client matching** ([design](https://docs.example.com/ranking-p1), [project bug](https://issues.example.com/300))
        - Prototype matcher is implemented and under review with Sam
        - Next: Align with Sam on a two-stage verification plan (prototype first to unblock Milestone 3, then production accuracy)
```

### Collaborator shared notes

```markdown
## Dec 8, 2026 | [Maya / Alex](https://calendar.example.com/event/789)

Attendees: Maya Patel, Alex Rivera

Notes

- Topics & asks
    - Should we kick off the weekly ranking engineering sync in January?
- Project updates <!-- Shared projects only (omits Checkout retry alerts); Manager layout without Project goal -->
    - **Payment latency breakdown metric** ([design](https://docs.example.com/telemetry-design), [project bug](https://issues.example.com/200))
        - Status: Logging is ramped to 10% prod on Android and iOS
        - Next: Ramp to 100% prod and share an initial read on mismatch direction
    - **Server-side ranking: client matching** ([design](https://docs.example.com/ranking-p1), [project bug](https://issues.example.com/300))
        - Status
            - Server API plumbing is code complete and ready to ramp to pre-prod
            - Prototype matcher is implemented and under review with Sam
        - Next: Draft the two-stage matcher verification doc for Sam
```

### Supplemental meeting notes (eyes-only)

```markdown
### Dec 8, 2026 | Alex / Jordan

- **Checkout retry alerts** ([design](https://docs.example.com/retry-design), [project bug](https://issues.example.com/100))
    - Since our last meeting on Dec 1 <!-- Activity log stays here instead of clogging the shared doc -->
        - Received 100% launch review approval
        - Staged [post-launch cleanup tasks](https://issues.example.com/101)
        - Drafted the [Demo Day deck](https://slides.example.com/demo) for Dec 15
- **Payment latency divergence metric** ([design](https://docs.example.com/telemetry-design), [project bug](https://issues.example.com/200))
    - Since our last meeting on Dec 1
        - Merged the [dashboard data pipeline](https://reviews.example.com/search?q=id:403+OR+id:404) ([tracking bug](https://issues.example.com/205))
    - Details & links
        - Final [dashboard PR](https://reviews.example.com/pr/405) ([tracking bug](https://issues.example.com/205)) <!-- Individual PR links live in Supplemental notes -->
- **Payment latency breakdown metric** ([design](https://docs.example.com/telemetry-design), [project bug](https://issues.example.com/200))
    - Since our last meeting on Dec 1
        - Merged [Android](https://reviews.example.com/pr/401) and [iOS](https://reviews.example.com/pr/402) breakdown logging PRs
    - Details & links
        - 3 metrics legend: 1. Coverage (Sam: whether client data exists), 2. Divergence (how often client and server disagree), 3. Breakdown (how they disagree per step)
    - Talking points & private notes
        - Ask who owns deciding whether the initial mismatch numbers are acceptable
- **Server-side ranking: client matching** ([design](https://docs.example.com/ranking-p1), [project bug](https://issues.example.com/300))
    - Since our last meeting on Dec 1
        - Merged the [rollout config](https://code.example.com/configs/ranking_p1.cfg) for pre-prod server-to-client API rollout
        - Merged the [first batch of client matching PRs](https://reviews.example.com/search?q=id:501+OR+id:502+OR+id:503)
    - Details & links
        - [Legacy experimental fields cleanup](https://issues.example.com/305) is implemented and [out for review](https://reviews.example.com/search?q=issue:305+is:open) <!-- Housekeeping work stays here unless blocking -->
```
