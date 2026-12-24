# 1-2 pagers and human design documents

Use this guide for 1-2 pagers and human design documents (for example: senior
architecture reviews), authored in Org mode (`.org`). Keep internal AI working
specs (`ai-spec.org`) separate under `writing/for-agents.md`.

## Choose the smallest document

-   Start every multi-change project (skip for single-change fixes) with a brief
    `overview.org` hub linking its active sub-docs instead of one monolith:
    -   Put shared project metadata (`Author`, `Impacted partner teams`,
        `Status`, `Tracking issue`, and `Last updated`) in `overview.org`'s
        `#+begin_docmeta` block; sibling human sub-docs keep only `Author`,
        `Status`, and `Last updated`, and reviewers or approvers belong in a
        review table in the rich-text doc rather than in `docmeta`.
    -   Include links to active human sub-docs in order (background, problem
        statement, solution options, design, project plan, retrospective), and a
        bottom `* For agents` pointer to `ai-spec.org` so human design docs
        never link `ai-spec.org`.
    -   When collaborating in tabbed rich-text docs (outside Org repos), map the
        hub to the opening `Overview` tab and each human sub-doc to a sibling
        tab, keeping `ai-spec.org` in a separate document to preserve the
        one-way citation fence.
-   Design note or 1-2 pager: focused feature, finding, or single-component
    change that a reader can scan in one sitting.
-   Proposal: early exploration comparing two or three real options.
-   Full design doc: cross-team or multi-milestone architecture; split sprawling
    sub-problems into linked sub-documents or tabs when one doc grows hard to
    scan.
-   Keep each template's 1-2 sentence `#+begin_quote` scope banner below the top
    `#+begin_docmeta` block so reviewers see what the document decides and what
    it intentionally defers before reading (link existing sibling docs in place
    and avoid words like "future" or "follow-up" so the wording stays valid in
    Org and rich-text docs before and after links are added).

## Plain roles before code symbols

Roles and inline-code (`=verbatim=`) discipline:

-   Frame human docs around roles, boundaries, and failure modes so an engineer
    on an adjacent team follows the causal chain quickly without package names.
-   Re-read overviews skipping code identifiers; if the logic breaks, rewrite in
    plain words first.
-   Wrap a code symbol in Org verbatim (`=symbol=`) only for three reasons:
    -   Copy-paste tokens (for example: `=--enable_retry_jitter=`).
    -   Pairwise disambiguation (for example: `=RouteCacheOptions=` vs.
        `=CacheOptions=`).
    -   One or two primary public boundaries after plain prose.
-   Keep prose free of inline-code chains; move three or more symbol names to a
    table or appendix.

Scope and common traps:

-   Move file lists, private helpers, build wiring, and routine tests to an
    appendix, task tickets, or `ai-spec.org`.
-   Avoid four common traps:
    -   Narrating files in the order you discovered them (open with the verdict
        instead).
    -   Kitchen-sink hedging (distill to the two or three load-bearing risks).
    -   Conflating build-time, control-plane, and runtime checks.
    -   Audience mismatch (use `writing/non-technical.md` for managers and
        `writing/for-agents.md` for implementers).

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

## Common 1-2 pager shapes

Make each 1-2 pager self-contained and match one purpose:

1.  Idea or finding share: open with the headline takeaway, explain the
    mechanism and evidence in plain words, and close with implications and the
    next step (skip trade-off tables when no decision is asked).
2.  Question or input gathering: state the context and hard constraints, list
    numbered questions with your initial lean and named owners, and close with
    the decision forum and deadline.
3.  Proposal or decision memo: put the ask and deadline at the top, state the
    problem and stakes, compare the recommended approach against one or two real
    alternatives in a compact table, and close with accepted trade-offs and next
    steps (use `writing/non-technical.md` for managers).
4.  Share-out or broadcast: state the headline outcome and affected audience,
    give up to five key takeaways, state the action required or "No action
    needed", and end with deep-dive links.

## Evidence, lists, prose, and tables

Headings, prose, lists, and wording:

-   Use unnumbered Org headings (`*`, `**`, `***`) with `#+title:` (and
    `#+subtitle: <Project name>` on non-overview sibling docs, with `#+title:`
    set to the document type) plus a `#+begin_docmeta` block at the top (Org
    export numbers headings automatically), preferring level-1 (`*`) and level-2
    (`**`) headings in 1-2 pagers and custom sections:
    -   When a section needs level-4+ (`****`) headings, flatten it, convert
        repeated sub-items into a 2D Org table, or split sub-problems into
        linked 1-pagers.
-   Match structure to the relationship between ideas:
    -   Write short connected prose paragraphs for causal reasoning (because,
        but, trade-offs).
    -   Use a 2D Org table (`| ... |` with a `|---+---|` header rule) for
        compact metric comparisons or multi-attribute trade-offs, pushing bulk
        datasets to an appendix.
    -   Use bulleted (`-`) or numbered (`1.`) lists for parallel items, steps,
        or checklists, keeping nested lists to at most two levels with scannable
        parents.
-   Use lists instead of inline enumerations:
    -   Put three or more parallel items in a bulleted or numbered list instead
        of listing them after a colon or writing
        `First, ... Second, ... Third, ...` prose.
    -   Keep each bullet to one idea rather than chaining parts with `"and"`,
        using nested bullets for related sub-ideas.
    -   Group lists of five or more items under short plain lead-ins.
    -   Prefer plain unbolded bullets over walls of bullets with bold labels.
-   Keep terms plain and defined:
    -   Explain the what and the why in plain words instead of inventing
        shorthand phrases.
    -   Define domain terms or dichotomies before relying on them.

Evidence, footnotes, and doc export:

-   Place evidence at the right level of detail:
    -   State one or two decisive quantities and their measured baseline (for
        example: 412ms vs. 450ms SLO) right in the claim.
    -   Link inline (`[[url][label]]`) directly to the source for cited numbers,
        limits, and measurements (or mark unmeasured baselines `[UNVERIFIED]`).
    -   Put compact sets of related metrics in an immediate table with units
        once in headers, right-aligned numbers, and zero inline-code markup on
        metrics.
    -   Push bulk file manifests, corpus slices, and links pinned to line
        numbers to a bottom appendix.
-   Use unique `[fn:id]` footnotes selectively in Org docs for brief definitions
    and scope caveats (omit them when drafting directly for rich-text docs):
    -   Keep each footnote to 1-3 sentences in a single paragraph with no nested
        blocks or lists.
    -   Limit footnotes to 1-2 per paragraph, omit them from table headers, and
        never bury core claims or primary links inside them.
-   When exporting Org docs to rich-text docs (for example via `ox-pandoc` or
    Pandoc `.docx`), keep `=verbatim=` outside link labels, avoid raw HTML tags,
    and keep stacked metadata items as a clean top list.

Candor, attribution, and deep dives:

-   Open sentence 1 with `"No"` when a capability or evidence is absent without
    stretching weak matches into `"Yes"`.
-   Keep facts from distinct sources, files, or changes in separate clauses
    rather than merging them into one parenthetical.
-   Order walkthroughs and digests for readers:
    -   In technical walkthroughs or postmortems, put the working solution ahead
        of candid attempts that did not work.
    -   In reference digests, keep a neutral summary separate from first-person
        thoughts.
-   Place human deep dives in a bottom appendix (Org docs) or a sibling tab
    (rich-text docs), one topic per block.
-   Keep agent specs (`ai-spec.org`) and agent-only details separate: link them
    only under a bottom `* For agents` heading in the project hub `README.org`,
    or place them in a separate rich-text document.

### Example: key numbers inline, bulk data in an appendix

Bad (stat dump):

```org
Across 6 projects (#104, #105), =foo/design.org= (947L, 4,918w) hit 775
inline-code spans (15.8/100w) while doc =1abc...= had 2 (0.1/100w).
```

Bad (hiding the key number in a footnote):

```org
AI design docs use more code tokens than human docs[fn:1].
```

Good:

```org
AI design docs average 8.8-15.8 inline-code spans per 100 words compared with
0.0-2.3 in human team docs[fn:sample-scope]. See Appendix A for per-project
counts and links.

[fn:sample-scope] Measured across 6 AI-drafted design docs and 8 human team docs
audited in Q4.
```

### Example: plain bullets or connected prose over walls of bullets with bold labels

Bad:

```org
- *Latency overhead:* The extra hop adds 12ms at p99.
- *Fail-open fallback:* If the cache times out, the reader queries the primary store.
- *Clear ownership split:* Serving owns the cache fleet while storage owns the primary.
```

Good (plain bullet list):

```org
- Adding a cache hop costs 12ms at p99.
- Cache timeouts fall back directly to the primary store.
- Serving owns the cache fleet, and storage owns the primary.
```

Good (connected prose):

```org
Adding a cache hop costs 12ms at p99, and cache timeouts fall back directly to
the primary store. Serving owns the cache fleet while storage owns the primary.
```

### Example: plain explanations over invented phrases

-   Bad: "Our split dual-cold pipeline prevents model-tier inversion from
    degrading review quality."
-   Good: "Separating additive and subtractive editing across fresh prompts, and
    running review on a larger model instead of a smaller one, prevents
    automated cleanup from degrading prose."

### Example: plain phrases over coined hyphenated modifiers

-   Bad: "Write for a repo-familiar reader, skip diff-narrative comments, and
    use underscore-free test names."
-   Good: "Write for a reader familiar with the repo, skip comments that narrate
    the diff, and name tests without underscores."

### Example: main clause first and unpacked noun stacks

-   Bad: "To avoid phone CPU cost, we could replay traces offline."
-   Good: "We could replay traces offline to avoid increasing CPU usage on
    phones."

### Example: defining domain terms before using them

-   Bad: "Switching from eager fan-out to horizoned matching prevents warm-path
    fallbacks from breaking the freshness invariant."
-   Good: "Instead of scoring every candidate up front, we score only items in
    the active window (horizoned matching) so fallback lookups stay within the
    5-minute freshness bound."

### Example: one idea per bullet and grouped lists

Bad:

```org
- Migrate the config loader to read from disk and add retry backoff and emit
  timeout metrics.
- Update the CLI parser to accept JSON input and validate schema versions.
- Add unit tests for empty configs.
- Update the README deployment steps.
- Add an alert on parse errors.
- Clean up the legacy YAML fallback.
```

Good:

```org
Runtime changes:

- Read configs from disk with bounded retry backoff.
- Emit a counter when config loads time out.
- Validate schema versions on JSON CLI inputs.

Verification and cleanup:

- Add unit tests for empty configs.
- Alert on config parse errors.
- Delete the legacy YAML fallback after updating deployment docs.
```

### Example: prose that leads with the claim and standalone links

-   Bad (author lead-in): "Robert Heaton argues blog prose must survive without
    clicking links."
-   Good (claim first): "Blog prose must survive without clicking links
    (Heaton)."
-   Bad (text that depends on clicking a link): "See 'this note' (linked) for
    why I keep rough drafts off the blog."
-   Good (standalone prose): "Most notes stay private by default, so rough
    drafts never leak onto the blog."

### Example: candid voice over textbook summaries

-   Bad: "Hugo template resolution exhibits pipeline phase mismatch; a wrapper
    mitigates this."
-   Good: "I tried checking `.Destination` in `render-link.html`. It failed!
    Shortcodes hadn't expanded yet, so I moved up a layer."

### Example: avoiding AI phrasing tics and flag-state confusion

-   Bad (negative contrast and dramatic closer): "It's not just a cleanup; it's
    a shift in how teams ship. That distinction matters."
-   Good: "Separating schema validation from rollout checks stops typos from
    blocking deploys."
-   Bad (count-before-list lead-in): "We'll add lightweight counters to answer
    five health and map-skew questions:"
-   Good: "We'll add lightweight counters to answer health and map-skew
    questions:"
-   Bad (flag state framed as user identity): "The fallback path hides
    recommendations from disabled users."
-   Good: "The fallback path hides recommendations when the flag is off."

### Example: cutting bloat while keeping causes and uncertainty

-   Bad (throat-clearing and nominalization): "It is worth noting that the
    implementation of the new cooling mechanism has facilitated a significant
    reduction in core temperatures. In conclusion, the upgrade was beneficial."
-   Good: "The new cooling mechanism cut core temperatures by 15% and returned
    the system to target capacity."
-   Original (wordy): "It seems that elevated error rates in us-east4 were
    likely caused by a combination of lock contention on the global sequencer
    table and concurrent batch writes exhausting connection limits."
-   Bad (over-cut drops uncertainty and second cause): "Elevated error rates in
    us-east4 were caused by lock contention on the global sequencer table."
-   Good (cuts filler while keeping uncertainty and both causes): "Elevated
    error rates in us-east4 likely stemmed from lock contention on the global
    sequencer table and concurrent batch writes exhausting connection limits."

## Human design docs

Structure, overview, and objectives:

-   Follow `~/.config/ai/doc-templates/design.org` for the document outline,
    Org-mode syntax, status metadata, and touchpoint checklist, ordering detail
    subsections from high-level concepts down to low-level specifics so readers
    do not jump around.
-   Distill the overview to the concrete mechanism in plain roles and its
    load-bearing tensions (for example: ownership, failure boundaries, or
    rollback safety) before any code contract.
-   Keep goals qualitative and free of solution mechanisms, stating the user or
    system outcome without naming files, tables, or implementation details:
    -   Bad (goal tied to a mechanism): "Store user profiles in a 3-way
        replicated SQL table keyed by `user_id`."
    -   Good (outcome-focused goal): "Serve user profile lookups under 5ms at
        p99 across regions while surviving a single-zone outage."
-   Keep reuse and consolidation discussions at the big-picture level (naming a
    key subsystem, service, or class worth reusing, and referencing helper
    collections generally or via a code search link rather than enumerating
    individual helpers).
-   In compact memos or subsections, lead with plain unbolded anchor labels (for
    example: `Problem:`, `Decision:`, or `Fallback:`) when they help skimming
    readers jump straight to a topic.

Non-goals, alternatives, and verification:

-   List only plausible non-goals a reviewer might reasonably assume are in
    scope, each with a one-sentence reason why it is excluded.
-   Propose and defend candidly:
    -   Compare only real alternatives a smart reviewer would advocate for (plus
        Status Quo) and mark the chosen option `(Recommended)`.
    -   State upsides and dealbreakers for each option, and admit downsides of
        the chosen design.
    -   Use blunt v1 deferrals (for example: *"We don't need to do this right
        now; we can stick with `string_join`."*) and candid motivation (for
        example: *"Template macros and cascades are somewhat complicated, so
        people cut-and-paste them without understanding them."*).
-   Match build-time, control-plane, and runtime failures to the verification
    layer that can actually catch each one instead of lumping them into one
    claim:
    -   Build-time checks catch static typos and missing schema fields (for
        example: a compiled descriptor check catching an invalid service name).
    -   Control-plane checks catch config rollout or propagation failures (for
        example: verifying a generated routing config compiles and pushes
        without retries).
    -   Runtime probes verify live enforcement (for example: sending
        unauthenticated and authenticated probes to confirm HTTP 403 vs. HTTP
        200).
-   Keep citations one-way: human `design.org` docs never link `ai-spec.org`
    (the sole inbound pointer belongs under `* For agents` at the bottom of the
    project hub `README.org`).

### Example: two-dimensional rule table

Use a 2D Org table when rules vary across two dimensions:

```org
| Called function | Calling context   | Allowed? |
|-----------------+-------------------+----------|
| =[pure]=        | =[pure]= function | Yes      |
| =[pure]=        | Impure function   | Yes      |
| Impure          | =[pure]= function | No       |
```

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
    >     service missing from compiled proto descriptors, the config generator
    >     drops the unmatched proto while copying the allowlist, causing ~3
    >     minutes of control-plane retries. Failing build validation catches
    >     typos upfront.
    > 2.  Runtime probes verify live enforcement. Static checks miss manual YAML
    >     edits or policy-fetch failures. Send two probes: without an auth token
    >     (expect HTTP 403) and with a token (expect HTTP 200 routed to the
    >     backend).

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
