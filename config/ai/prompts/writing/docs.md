# 1-2 Pagers and Human Design Documents

Use this guide for 1-2 pagers and human L5/L6 Design Documents. Keep internal AI
working specs (`ai-spec.md`) separate under `writing/for-agents.md`.

## Choose the Smallest Document

-   **Design Note / 1-2 Pager (0.5-2 pages)**: Focused feature, finding, or
    single-component change.
-   **Green Doc / Proposal (1-3 pages)**: Early exploration comparing 2-3 real
    options.
-   **Full Design Doc / Blue Doc (3-10 pages)**: Cross-team or multi-quarter
    architecture; split sub-problems past ~10 pages into linked 1-pagers.

## Plain Roles Before Code Symbols

Frame human docs around **roles, boundaries, and failure modes** so an
adjacent-team engineer follows the causal chain in 60 seconds without package
names. Re-read overviews skipping code identifiers; if the logic breaks, rewrite
in plain words first.

-   **Three valid reasons to backtick a symbol**: (1) copy-paste tokens
    (`--enable_reroute_elevation_penalty`), (2) pairwise disambiguation
    (`VoiceGuidanceOptions` vs. `GuidanceOptions`), or (3) 1-2 primary public
    boundaries after plain prose. Keep prose free of backtick chains; move 3+
    names to a table or appendix.
-   **Keep plumbing out**: Move file lists, private helpers, build wiring, and
    routine tests to an appendix, Task bugs, or `ai-spec.md`.
-   **Avoid four traps**: discovery-order file narration (open with the
    verdict), kitchen-sink hedging (distill to 2 or 3 load-bearing risks),
    conflating build-time, control-plane, and runtime checks, and audience
    mismatch (`writing/non-technical.md` for managers; `writing/for-agents.md`
    for implementers).

### Contrast: Public Boundary Anchor

-   **Backtick soup**: `CapsuleMultiplexer` in `capsule/multiplexer.go` splits
    `core.Multiplexer`, `CapsuleSessionMultiplexer`, and `WithStarContext`
    across `core/BUILD` and `cli/BUILD`, pulling `Stubby` into
    `cli:local-runner`.
-   **Over-redacted**: The remote backend splits three interfaces across core,
    pulling internal RPC deps into the local binary. *(Unclear which seam
    survives.)*
-   **Balanced**: The remote capsule backend implements three multiplexer
    interfaces today, leaking internal RPC dependencies into core. Unifying
    behind `core.Multiplexer` lets the open-source runner swap in the local
    terminal backend without internal RPC packages.

## Four Purpose-Driven 1-2 Pagers

Make each 1-2 pager self-contained and match one purpose:

1.  **Idea or Finding Share**: Headline takeaway → plain mechanism and evidence
    → implications and next step (skip trade-off tables if no decision is
    asked).
2.  **Question or Input Gathering**: Context and hard constraints → numbered
    questions with your initial lean and named owners → decision forum and
    deadline.
3.  **Proposal or Decision Memo**: Ask and deadline at top → problem and stakes
    → recommended approach vs. 1-2 real alternatives in a compact table →
    accepted trade-offs and next steps (`writing/non-technical.md` for
    managers).
4.  **Share-Out or Broadcast**: Headline outcome and affected audience → 3-5
    takeaways → action required or "No action needed" → deep-dive links.

## Evidence, Prose, and Tables

-   **Prefer H2/H3 headings in 1-2 pagers and custom sections**: If a section
    needs H4+ headings, flatten it, convert repeated sub-items into a 2D table,
    or split sub-problems into linked 1-pagers.
-   **Match structure to relationship**: Write connected 2-4 sentence prose
    paragraphs for causal reasoning (*because*, *but*, trade-offs), use a 2D
    table for 3-20 numbers or multi-attribute comparisons, and reserve bullet
    lists for parallel enumerations or checklists (cap nested lists at 2 levels
    with scannable parents).
-   **Keep decisive counts and measured baselines inline**: State 1-2 decisive
    quantities and their measured baseline (for example, 412ms vs. 450ms SLO)
    right in the claim, or mark unmeasured baselines `[UNVERIFIED]` instead of
    guessing. Put 3-20 metrics in an immediate table (units once in headers,
    right-aligned numbers, zero metric backticks), and push bulk file manifests,
    corpus slices, and line-pinned links to a bottom appendix (or unique `[^id]`
    footnotes in Markdown-only docs, never in Google Docs).
-   **Fold deep-dive and agent details**: Place deep-dive or agent details in a
    bottom `## For Agents` section (flat Markdown docs) or a separate doc/tab
    (Google Docs), one topic per block.

### Contrast: Tiered Evidence Placement vs. Stat Dump or Footnote Burial

-   **Stat dump (Bad)**: "Across 6 projects (`b/123456`, `b/123457`),
    `foo/design.md` (947L, 4,918w) hit 775 backticks (15.8/100w) while GDoc
    `1abc...` had 2 (0.1/100w)."
-   **Blind footnote burial (Flawed)**: "AI design docs use more code tokens
    than human docs[^1]."
-   **Tiered evidence (Good)**: "AI design docs average 8.8-15.8 backticks per
    100 words compared with 0.0-2.3 in human Google Docs. See Appendix A for
    per-project counts and links."

## Human L5/L6 Design Docs ("Propose and Defend")

-   **Distill Section 1 and Overview (up to 1 page)**: Frame the 2 or 3
    load-bearing tensions (ownership, failure boundaries, rollback safety)
    before any code contract.
-   **Write a solution-free Objective**:
    -   *Bad*: "Store user profiles in a 3-way replicated Spanner table keyed by
        `gaia_id`."
    -   *Good*: "Serve user profile lookups under 5ms at p99 across BNS cells
        while surviving a single-zone outage."
-   **State plausible Non-Goals**: List only goals a reviewer might reasonably
    assume are in scope, each with a 1-sentence reason.
-   **Propose and defend candidly**: Compare only real alternatives (plus Status
    Quo), state upsides and dealbreakers, admit downsides of the chosen design,
    and use blunt v1 deferrals (*"We don't need to do this right now; we can
    stick with `string_join`."*) and candid motivation (*"Other features of
    Plaque (`let` statements and cascades) are somewhat complicated, so people
    cut-and-paste them without understanding them."*).
-   **One-way citations**: Human `design.md` docs never link `ai-spec.md`.

### Compact Rule Matrix (`pure.md` Style)

Use a 2D table when rules vary across two dimensions:

Called Function | Calling Context   | Allowed?
:-------------- | :---------------- | :------:
`[pure]`        | `[pure]` function | ✓
`[pure]`        | Impure function   | ✓
Impure          | `[pure]` function | ☓

### Contrast: Stage-Separated Prose vs. Symbol Dump

-   **Bad**: "While the K8s CRD (`route_extension_types.go`) and `PrepareRoute`
    (`validator.go:367`) run shallow checks, `UpsertRouteConsumer`
    (`consumer.go:267`) calls `s.xdsClient.Push()` (`xds.go:392`). Missing
    `grpcServices` in `descriptor_set_bin` returns
    `INTERNAL_NONRETRYABLE_ERROR`..."
-   **Good**:

> Attaching a route config in Kubernetes does not prove the load balancer
> enforces auth and routing. We verified two separate stages:
>
> -   **Build-time checks catch static typos:** When the allowlist names a
>     service missing from compiled proto descriptors, the config generator
>     drops the unmatched proto while copying the allowlist, causing ~3 minutes
>     of control-plane retries. Failing build validation catches typos upfront.
> -   **Runtime probes verify live enforcement:** Static checks miss manual YAML
>     edits or policy-fetch failures. Send two VIP probes: without an auth token
>     (expect HTTP 403) and with a token (expect HTTP 200 routed to the
>     backend).
