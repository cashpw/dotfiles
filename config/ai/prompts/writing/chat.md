# External Google Chat Writing

Use this guide strictly when drafting **external Google Chat messages** to
teammates, partner teams, reviewers, or managers. It does not apply to
interactive Jetski CLI replies or personal Otto notes.

## Fast Context and go/nohello

External messages are read in a 3-to-5-second desktop notification or on a phone
between meetings.

-   **Bundle the first message (1 to 3 sentences)**: Skip bare `"Hi"` or
    `"Quick question"` openers. Combine greeting, plain context with a cl/, b/,
    go/, or doc link, what you already checked, and your exact question in the
    first message so the recipient can answer asynchronously.
-   **Adapt backticks by recipient**: Follow `writing/non-technical.md` (zero
    code class or field names) when messaging PMs, EMs, or TPMs; allow a single
    disambiguating token after plain prose with peer engineers.
-   **Link out for depth**: Link a bug comment, 1-2 pager, or gpaste instead of
    pasting logs, multi-paragraph essays, Markdown headers, nested bullets, or
    `<details>` tags (which Google Chat does not render).

### Example: Teammate Question

-   **Bad (AI boilerplate and filler)**: "Hi team! Hope you're having a great
    week. I'm reaching out regarding our ongoing migration of the quota
    enforcement pipeline. We've observed some unexpected `PERMISSION_DENIED`
    errors in staging and wanted to pick your brain on whether we need to update
    the RpcSP policy or if there's an alternative approach we should pursue."
-   **Good (Bundle context, check, and ask)**: "Hey Maya, our staging quota
    worker is getting `PERMISSION_DENIED` on quota checks after cl/123456789. I
    checked the RPC security policy config and our job user is already in the
    allowlist. Does the server also check a separate Ganpati group in code?"

## Three-Second Reviewer Ping

When pinging a teammate or reviewer, write 1 or 2 warm, plain sentences
explaining what the CL changes plus the cl/ link instead of multi-bullet pitches
or metric walls.

-   **Bad**: "Hi! Requesting an OWNERS review on cl/123456789, which introduces
    a comprehensive prompt overhaul across 5 engineering surfaces with a +100%
    evaluation lift."
-   **Good**: "Hey! When you get a chance, could you take a look at
    cl/123456789? It splits our writing guides by audience so docs, bugs, and
    CLs stay focused and readable. Thanks!"

## Conditional Branches and Multiple Questions

### Conditional Answers (2 Branches)

Name the condition in 1 plain sentence, then show the 2 short flat branches:

> Which rollout page you check depends on whether your node is inverted:
>
> -   **Inverted:** check the composite node page.
> -   **Not inverted:** check the main Titus page.

### Multiple Questions in One Message

Answer under plain unbolded label lines (`Done`, `Blocked`, `Can start now`)
with flat 1-item-per-line bullets, keeping each ticket's b/ or cl/ link and
blocker owner inline:

> The staging launch is done and the prod rollout is stuck.
>
> Done
>
> -   Staging launch (b/100).
> -   Dual-backend validation (b/101).
>
> Blocked
>
> -   Multi-tenant validation (b/102): waiting for this week's config push to
>     reach us-central1.
> -   Removing the project allowlist (b/103): waiting for b/102 to pass.
>
> Can start now
>
> -   b/104 (P1, no CL yet): policy headers go out with no value.
> -   Codelab doc (b/105): cl/1003 needs a reviewer.
