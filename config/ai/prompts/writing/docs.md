# 1-2 pagers and human design documents

Use this guide for 1-2 pagers and human design documents (for example: senior
architecture reviews) authored in Org mode (`.org`). General prose, voice, and
evidence rules live in `rules/writing-style.md`; keep AI working specs
(`ai-spec.org`) separate under `writing/for-agents.md`.

## Choose the smallest document

-   Start every multi-change project (skip for single-change fixes) with a brief
    `overview.org` hub linking active sub-docs instead of one monolith:
    -   Put shared project metadata (`Author`, `Impacted partner teams`,
        `Status`, `Tracking issue`, `Last updated`) in `overview.org`'s
        `#+begin_docmeta`; sibling human sub-docs keep only `Author`, `Status`,
        and `Last updated` (reviewers/approvers belong in a review table in the
        rich-text doc).
    -   Link active human sub-docs in order (background, problem statement,
        solution options, design, project plan, retrospective), putting the sole
        inbound pointer to `ai-spec.org` under a bottom `* For agents` heading
        in `overview.org` so human design docs never link `ai-spec.org`.
    -   In tabbed rich-text docs, map the hub to the opening `Overview` tab and
        each human sub-doc to a sibling tab, keeping `ai-spec.org` in a separate
        document to preserve the one-way fence.
-   Pick the smallest shape: design note / 1-2 pager (single-sitting change),
    proposal (2-3 real options), or full design doc (cross-team architecture;
    split sprawling sub-problems into linked sub-docs/tabs).
-   Keep each template's 1-2 sentence `#+begin_quote` scope banner below
    `#+begin_docmeta` (link existing sibling docs in place; avoid words like
    "future" or "follow-up" so wording stays valid before and after links).

### Common 1-2 pager shapes

1.  Idea, finding, or evaluation share: plain concept and verdict, compact proof
    table separating measured results from unknowns, implications, next step
    (skip trade-off tables if no decision; offer a short chat summary when a doc
    is overkill).
2.  Question or input gathering: context, constraints, numbered questions with
    initial lean and named owners, decision forum, deadline.
3.  Proposal or decision memo: ask and deadline up top, problem and stakes,
    recommended approach vs. 1-2 real alternatives in a compact table, accepted
    trade-offs, next steps (`writing/non-technical.md` for managers).
4.  Share-out or broadcast: headline outcome, affected audience, up to five
    takeaways, action required or "No action needed", deep-dive links.

## Plain roles before code symbols

-   Frame human docs around roles, boundaries, and failure modes so an adjacent
    engineer follows the causal chain without package names; re-read overviews
    skipping identifiers and rewrite in plain words if the logic breaks.
-   Wrap `=symbol=` only for copy-paste tokens (`=--enable_retry_jitter=`),
    pairwise disambiguation (`=RouteCacheOptions=` vs. `=CacheOptions=`), or 1-2
    primary public boundaries after plain prose; move 3+ symbols to a table or
    appendix.
-   Define domain terms or dichotomies before relying on them.
-   Move file lists, private helpers, build wiring, and routine tests to an
    appendix, task tickets, or `ai-spec.org`.
-   Avoid common structural traps:
    -   Narrating files in discovery order (lead with the verdict).
    -   Kitchen-sink hedging (keep 2-3 load-bearing risks).
    -   Conflating build-time, control-plane, and runtime checks.
    -   Writing for the wrong audience.

### Example: concept and verdict before mechanics and numbers

-   Bad: "Stage 2 of the reranker pipeline moved offline recall from 64.2% to
    67.8% across 14 buckets while keeping Stage 1 latency flat."
-   Good: "The new ranker surfaces better fallback routes without slowing
    responses. Offline recall improved across all regions (see table below);
    live mobile latency is still unmeasured."

### Example: plain roles with one public boundary

Bad (inline-code soup):

```org
=RemoteMultiplexer= in =remote/multiplexer.go= splits =core.Multiplexer=,
=RemoteSessionMultiplexer=, and =WithSessionContext= across =core/BUILD= and
=cli/BUILD=, pulling =internal_rpc= into =cli:local-runner=.
```

Bad (over-redacted, unclear which seam survives):

```org
The remote backend splits three interfaces across core, pulling internal RPC
deps into the local binary.
```

Good:

```org
The remote backend implements three multiplexer
interfaces[fn:multiplexer-ifaces] today, leaking internal RPC dependencies into
core. Unifying behind =core.Multiplexer= lets the open-source runner swap in the
local terminal backend without internal RPC packages.

[fn:multiplexer-ifaces] Session lifecycle (=core.Multiplexer=), remote stream
management (=RemoteSessionMultiplexer=), and session context binding
(=WithSessionContext=).
```

## Org structure, footnotes, and export

-   Use unnumbered Org headings (`*`, `**`, `***`) with `#+title:` and
    `#+begin_docmeta`:
    -   On sibling sub-docs, set `#+title:` to the doc type and `#+subtitle:` to
        the project name.
    -   Flatten level-4+ (`****`) sections into a 2D Org table (`|---+---|`) or
        a linked sub-doc.
-   Put three or more parallel items in a bulleted or numbered list instead of
    listing them after a colon or writing "First, ... Second, ... Third, ..."
    prose.
-   Group lists of five or more items under short plain lead-ins.
-   Place evidence at the right level of detail:
    -   Put 1-2 decisive numbers with a measured baseline inline (linked to
        source, or marked `[UNVERIFIED]`).
    -   Put compact metric sets in a table with units in headers and
        right-aligned unformatted numbers.
    -   Push bulk manifests and line-pinned links to a bottom appendix.
-   Use unique `[fn:id]` footnotes sparingly in Org (omit footnotes when
    drafting directly for rich-text docs):
    -   Keep each footnote to 1-3 sentences in one paragraph with no nested
        blocks or lists.
    -   Limit footnotes to 1-2 per paragraph, and never place them in table
        headers or hide core claims inside them.
-   For `ox-pandoc` or Pandoc `.docx` export, keep `=verbatim=` outside link
    labels, avoid raw HTML tags, and keep stacked metadata as a clean top list.
-   Put the working solution ahead of failed attempts in walkthroughs.
-   Separate neutral summaries from first-person thoughts in reference digests.

Use a 2D Org table when rules vary across two dimensions:

```org
| Called function | Calling context   | Allowed? |
|-----------------+-------------------+----------|
| =[pure]=        | =[pure]= function | Yes      |
| =[pure]=        | Impure function   | Yes      |
| Impure          | =[pure]= function | No       |
```

## Human design docs

-   Follow `~/.config/ai/doc-templates/design.org` for outline, Org syntax,
    metadata, and touchpoint checklist, ordering detail high-to-low.
-   Distill the overview to the concrete mechanism in plain roles and
    load-bearing tensions (ownership, failure boundaries, rollback) before any
    code contract.
-   Keep reuse at the subsystem or service level (link code search instead of
    listing helpers).
-   Use plain unbolded anchor labels (`Problem:`, `Decision:`, `Fallback:`) in
    compact memos where helpful.
-   Keep goals qualitative and free of solution mechanisms:
    -   Bad: "Store user profiles in a 3-way replicated SQL table keyed by
        `user_id`."
    -   Good: "Serve user profile lookups under 5ms at p99 across regions while
        surviving a single-zone outage."
-   List only plausible non-goals with a one-sentence reason each.
-   Compare only real alternatives (plus Status Quo), mark the winner
    `(Recommended)`, state upsides and dealbreakers candidly, admit downsides,
    and use blunt v1 deferrals.
-   Match build-time, control-plane, and runtime failures to the verification
    layer that actually catches each one instead of lumping them together.

### Example: separating build-time and runtime verification

-   Bad: "While the K8s CRD (`route_extension_types.go`) and `PrepareRoute`
    (`validator.go:367`) run shallow checks, `UpsertRouteConsumer`
    (`consumer.go:267`) calls `s.xdsClient.Push()` (`xds.go:392`). Missing
    `grpcServices` in `descriptor_set_bin` returns
    `INTERNAL_NONRETRYABLE_ERROR`..."
-   Good:

    > Attaching a route config in Kubernetes does not prove the load balancer
    > enforces auth and routing. We verified two separate stages:
    >
    > 1.  Build-time checks catch static typos. When the allowlist names a
    >     service missing from compiled schema descriptors, the config generator
    >     drops the unmatched entry while copying the allowlist, causing ~3
    >     minutes of control-plane retries. Failing build validation catches
    >     typos upfront.
    > 2.  Runtime probes verify live enforcement. Static checks miss manual YAML
    >     edits or policy-fetch failures. Send two probes: without an auth token
    >     (expect HTTP 403) and with a token (expect HTTP 200 routed to the
    >     backend).

## Partner document comments

-   Use short paragraphs with blank lines and flat lists, because rich-text
    document comments do not render Markdown tables, headings, or `<details>`
    blocks.
-   Update the shared document directly from present truth when a comment
    changes shared facts or wording, then reply briefly in the thread.
-   Answer one reviewer's narrow question in the comment thread instead of
    bending shared prose to fit their framing.
-   Leave substantive partner threads open so the partner can confirm and close
    them.

### Example: evergreen doc edit vs. comment-reactive edit

-   Bad: "As Jordan asked in the comments, we updated the Stage 2 timeout from
    5s to 10s so the earlier retry issue no longer applies."
-   Good: Edit the shared doc to state "Requests time out after 10s to cover
    cold backend retries," and reply in the thread: "Updated the timeout section
    to 10s and noted the cold retry case."

## Mechanical linting and factual boundaries

Run `lint_prose` alongside available formatters (for example: Vale on Org docs,
or `mdformat` and Markdown linters on Markdown files), and fix deterministic
findings before sharing or running a cold editing pass:

Surface                                       | Profile
:-------------------------------------------- | :--------------
Design, problem, or alternatives doc          | `human-doc`
Plan, retrospective, 1:1 update, or exec memo | `non-technical`
Chat message                                  | `chat`
Code review comment or reply                  | `review`
Bug description or comment                    | `bug`
Commit or PR description                      | `cl-desc`
Informal notes                                | `notes`

```bash
# File on disk (use --style-as-info on human-authored drafts so voice/style
# findings stay at info level while safety and syntax findings stay errors):
lint_prose --profile=human-doc --style-as-info path/to/draft.md

# Inline prose extracted from non-prose files (such as code comments):
lint_prose --profile=human-doc --style-as-info --stdin-filename=snippet.md - <<'EOF'
<extracted prose>
EOF
```

-   If `lint_prose` is not on `PATH`, replace `lint_prose` with
    `python3 -S -B ~/.config/ai/lint_prose/lint_prose.py`.
-   Keep verified metrics and facts intact, and never guess an undefined acronym
    or invent a missing baseline.
-   Stop and mark `[STRUCTURAL GAP: <what is missing>]` instead of fabricating
    prose whenever fixing a sentence would require inventing a missing design
    choice, baseline, or boundary:
    -   Bad: "Requests fall back cleanly with standard backoff." (invents an
        unstated fallback and retry policy)
    -   Good: `[STRUCTURAL GAP: specify whether cache timeouts fall back to the
        primary store or fail closed, and state the retry cap.]`
