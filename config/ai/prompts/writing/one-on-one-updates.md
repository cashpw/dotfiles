# 1:1 status updates

Use this guide when drafting concise 1:1 meeting status updates for a manager or
peer.

## Template

Nested bullets under Status, Since, Next, and non-project topics show example
patterns rather than required lines; include only what applies to each project.

```markdown
## <Mon D, YYYY> | [<Meeting title>](https://calendar.example.com/event/...)

Attendees: <Manager or peer full name>, <Your full name>

Notes

- Project updates
    - **<Project name>** ([design](https://docs.example.com/...), [project bug](https://issues.example.com/...))
        - Project goal: [1-2 sentences at most covering what the project does and why it matters; pull "why" from the linked design doc or project issue and copy forward once dialed in]
        - Status: [Single-line status, or omit inline text and use nested bullets for multi-workstream projects; example nested bullets below:]
            - [Example: <Workstream>: ramped to N% prod]
            - [Example: <Workstream>: [rollout config](https://code.example.com/...) is ready to ramp to pre-prod in the experiment tool]
            - [Example: <Workstream>: I've implemented <thing> and <reviewer> is reviewing the PRs]
            - [Example: [<Cleanup, dashboard, or pipeline>](https://issues.example.com/...): implemented and [out for review](https://reviews.example.com/pr/...) ([tracking bug](https://issues.example.com/...)) (for multiple pending PRs on an issue, link a code-review search query)]
        - Blockers: [None | concise blocker]
        - Since <last meeting date> [optional; omit this block or any bullet already covered in Status; example nested bullets below:]
            - [Example: Submitted [Android](https://reviews.example.com/pr/...) and [iOS](https://reviews.example.com/pr/...) <change> PRs (link each platform when 1 PR per platform)]
            - [Example: Submitted the [<multi-PR batch>](https://reviews.example.com/search?q=id:111+OR+id:222) ([tracking bug](https://issues.example.com/...)) (use a custom code-review search instead of "(N PRs)")]
            - [Example: Staged [<cleanup or follow-up tasks>](https://issues.example.com/...)]
        - Next [example nested bullets below:]
            - [Example: <Next concrete milestone or ramp step>]
            - [Example: Finish the soak and mark the feature as complete]
- <Optional non-project topic (for example: team OOO, cross-team alignment)>
    - [Example: Brief context bullet]
    - [Example: Direct active question (for example: "Who should I work with for direct support while she's out?")]
```

## Global rules

-   Match progress verbs to actual code or launch state, and verify rollout or
    experiment traffic before calling a feature live (a merged config file alone
    is not ramped):
    -   Reserve "landed" or "landing" for changes fully launched in prod:
        -   Bad: "Server API plumbing landed in pre-prod" (config merged,
            traffic not ramped)
        -   Good: "Server API plumbing:
            [rollout config](https://code.example.com/...) is ready to ramp to
            pre-prod in the experiment tool"
    -   Use "ramped to N%" for active rollouts:
        -   Bad: "Breakdown logging is live" (at 10% prod)
        -   Good: "Breakdown logging: ramped to 10% prod"
    -   Use "submitted" or "code complete" for merged changes rather than
        ambiguous "completed":
        -   Bad: "Completed the rollout config"
        -   Good: "Submitted the [rollout config](https://code.example.com/...)
            for pre-prod"
    -   Use "implemented" for unmerged code, naming the reviewer or linking "out
        for review":
        -   Bad: "Client matching is moving through review"
        -   Good: "I've implemented the new matcher and Sam is reviewing the
            PRs"
-   Keep updates at manager altitude, focusing on progress, blockers, cross-team
    alignment, and next steps:
    -   Leave out vague health labels like "on track", unrequested time
        estimates, app version numbers, and routine verification steps.
    -   Phrase asks as direct active questions rather than passive topic labels:
        -   Bad: "Quick check-in on direct support coverage while she's out"
        -   Good: "Who should I work with for direct support while she's out?"
-   Link descriptive phrases instead of printing raw shortlinks, ticket IDs, or
    PR IDs:
    -   Percent-encode parentheses and spaces in search URLs so Markdown links
        stay intact.
-   Omit trailing periods on single-sentence list items, and keep periods on
    multi-sentence items (`- foo`, `- foo. bar.`).

## Annotated example

```markdown
## Dec 8, 2026 | [Alex / Jordan](https://calendar.example.com/event/123)

Attendees: Jordan Lee, Alex Rivera

Notes

- Project updates
    - **Checkout retry alerts** ([design](https://docs.example.com/retry-design), [project bug](https://issues.example.com/100)) <!-- Link "design" and "project bug"; omit raw IDs -->
        - Project goal: Reduce failed checkouts by surfacing transient payment retries to on-call before queues back up <!-- "Project goal:" covers both why and what in 1-2 sentences -->
        - Status: Ramped to 100% Prod (soaking since Dec 2) <!-- No "on track"; no trailing period on single-sentence item -->
        - Blockers: None
        - Since Dec 1 <!-- Nested bullets; omits "Ramped to 100%" since Status already states it -->
            - Received launch review approval
            - Staged [post-launch cleanup tasks](https://issues.example.com/101) <!-- Link cleanup to issue tracker -->
            - Drafted the [Demo Day deck](https://slides.example.com/demo) for Dec 15
        - Next
            - Present at Demo Day on Dec 15
            - Finish the 2-week soak and mark the feature as complete
            - Start [post-launch cleanup](https://issues.example.com/101)
    - **Payment latency telemetry** ([design](https://docs.example.com/telemetry-design), [project bug](https://issues.example.com/200))
        - Project goal: Measure how often client and server latency budgets diverge (1. Coverage by Sam, 2. Divergence: whether they differ, 3. Breakdown: where they differ) so we can track alignment before unifying scoring
        - Status <!-- Multi-part status uses nested bullets; no unrequested dates, app versions, or routine verification -->
            - Divergence logging: ramped to 100% Prod on Android and iOS
            - Breakdown logging: ramped to 10% Prod
            - [Dashboard](https://dashboards.example.com/staging-latency): 1 remaining PR is implemented and [out for review](https://reviews.example.com/pr/405) ([tracking bug](https://issues.example.com/205)) <!-- Single pending PR linked on "out for review" -->
        - Blockers: None
        - Since Dec 1 <!-- Only delta not already stated in Status -->
            - Submitted [Android](https://reviews.example.com/pr/401) and [iOS](https://reviews.example.com/pr/402) breakdown logging PRs <!-- 1 PR per platform linked directly -->
            - Submitted the [dashboard data pipeline](https://reviews.example.com/search?q=id:403+OR+id:404) ([tracking bug](https://issues.example.com/205)) <!-- Multi-PR custom search link + tracking bug -->
        - Next
            - Submit the final dashboard PR so the production dashboard is live
            - Ramp breakdown logging to 100% Prod
    - **Server-side ranking: Phase 1** ([design](https://docs.example.com/ranking-p1), [project bug](https://issues.example.com/300))
        - Project goal: Confirm we can join server-provided scores with on-device client data at production quality so a single system can power all ranking features
        - Status
            - Server API plumbing: [rollout config](https://code.example.com/configs/ranking_p1.cfg) is ready to ramp to pre-prod in the experiment tool <!-- Config linked in code search; verified not yet ramped -->
            - Client matching: I've implemented the new matcher and Sam is reviewing the PRs <!-- Specific state + reviewer instead of "moving through review" -->
            - [Legacy experimental fields cleanup](https://issues.example.com/305): implemented and [out for review](https://reviews.example.com/search?q=issue:305+is:open) <!-- Tracking bug on title; multi-PR search on "out for review" -->
        - Blockers: None
        - Since Dec 1
            - Submitted the [rollout config](https://code.example.com/configs/ranking_p1.cfg) for pre-prod server-to-client API rollout <!-- "Submitted", not ambiguous "Completed" -->
            - Submitted the [first batch of client matching PRs](https://reviews.example.com/search?q=id:501+OR+id:502+OR+id:503) <!-- Custom search link instead of "(3 PRs)" -->
        - Next
            - Continue working with Sam on the new matcher
- Maya's Q1 OOO (6 weeks starting Jan 11)
    - Maya is drafting the server execution plan
    - We agreed to start a weekly engineering sync in January (async is working well for now)
    - Who should I work with for direct support while she's out? <!-- Direct active question, not passive "Quick check-in on..." -->
```
