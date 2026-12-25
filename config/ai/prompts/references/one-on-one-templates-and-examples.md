# 1:1 status update templates and examples

Include only applicable sections; omit HTML comments from drafted notes.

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
