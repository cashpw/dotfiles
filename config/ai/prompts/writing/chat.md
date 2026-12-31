# External team chat writing

Use this guide strictly when drafting external team chat messages to teammates,
partner teams, reviewers, or managers. Skip it for interactive CLI replies and
personal notes.

## Fast context and no-hello bundling

External messages are read in a 3-to-5-second desktop notification or on a phone
between meetings.

-   Bundle the first message into 1 to 3 sentences so the recipient can answer
    asynchronously:
    -   Skip bare `"Hi"` or `"Quick question"` openers.
    -   Combine a greeting, plain context with a PR, issue, or doc link, what
        you already checked, and your exact question.
-   Adapt backticks to the recipient:
    -   Follow `writing/non-technical.md` (zero code class or field names) when
        messaging PMs, EMs, or TPMs.
    -   Allow a single disambiguating token after plain prose when messaging
        peer engineers.
-   Link out to an issue comment, 1-2 pager, or paste link for depth instead of
    pasting logs, multi-paragraph essays, Markdown headers, nested bullets, or
    `<details>` tags (which most chat clients do not render).
-   Explain how linked code or a config works in 1 sentence before dropping a
    link to another team's codebase.
-   Answer the obvious skeptical question briefly when announcing a rollout or
    hold (for example: why a partial client rollout holds before ramping
    further).
-   Keep technical Q&A and decisions in public channels instead of DMs:
    -   Move circling debates to a quick sync or a doc.
    -   Copy settled decisions onto the owning issue or doc.

### Example: teammate question

-   Bad (AI boilerplate and filler): "Hi team! Hope you're having a great week.
    I'm reaching out regarding our ongoing migration of the quota enforcement
    pipeline. We've observed some unexpected `PERMISSION_DENIED` errors in
    staging and wanted to pick your brain on whether we need to update the auth
    policy or if there's an alternative approach we should pursue."
-   Good (bundle context, check, and ask): "Hey Maya, our staging quota worker
    is getting `PERMISSION_DENIED` on quota checks after PR #412. I checked the
    RPC auth policy config and our service account is already in the allowlist.
    Does the server also check a separate access group in code?"

## Three-second reviewer ping

When pinging a teammate or reviewer, write 1 or 2 warm, plain sentences
explaining what the PR changes plus the PR link instead of multi-bullet pitches
or metric walls.

-   Bad: "Hi! Requesting a code-owner review on PR #412, which introduces a
    comprehensive prompt overhaul across 5 engineering surfaces with a +100%
    evaluation lift."
-   Good: "Hey! When you get a chance, could you take a look at PR #412? It
    splits our writing guides by audience so docs, issues, and PRs stay focused
    and readable. Thanks!"

## Conditional branches and multiple questions

### Conditional answers (2 branches)

Name the condition in 1 plain sentence, then show the 2 short flat branches:

> Which rollout page you check depends on whether your node is inverted:
>
> -   Inverted: check the composite node page.
> -   Not inverted: check the main release page.

### Multiple questions in one message

Answer under plain unbolded label lines (`Done`, `Blocked`, `Can start now`)
using flat bullets with one item per line, keeping each ticket's issue or PR
link and blocker owner inline:

> The staging launch is done and the prod rollout is stuck.
>
> Done
>
> -   Staging launch (#100).
> -   Dual-backend validation (#101).
>
> Blocked
>
> -   Multi-tenant validation (#102): waiting for this week's config push to
>     reach us-east.
> -   Removing the project allowlist (#103): waiting for #102 to pass.
>
> Can start now
>
> -   Issue #104 (P1, no PR yet): policy headers go out with no value.
> -   Tutorial doc (#105): PR #1003 needs a reviewer.
