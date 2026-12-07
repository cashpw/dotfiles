# [Project Name]: Design Document

> Write this document for cold human engineers and partner Tech Leads to propose
> and defend the architecture, trade-offs, failure modes, and rollout safety.
> Follow `~/.config/ai/prompts/writing/docs.md`: distill Section 1 and Section
> 2.1 to the 2 or 3 load-bearing architectural tensions in plain roles before
> showing any public contract snippet, and keep exhaustive file manifests,
> `BUILD` wiring, and step-by-step agent execution plans out of human prose in a
> linked appendix doc/tab or a separate `ai-spec.md` (never linked from this
> doc). Because readers rarely click through a chain of prior documents, make
> this document self-contained: briefly summarize the problem, current system
> state, and requirements upfront, and link to existing internal docs or code
> files rather than re-explaining standard infrastructure.
>
> **Trim and merge aggressively**: A Design Document can cover anything from a
> small library refactor to a new production service. Not all sections or `####`
> sub-headings below will apply to your design: **actively delete, trim, or
> merge any sub-headings (such as Abuse, i18n, or multi-stage Rollout mechanics)
> that are irrelevant to your change** instead of leaving `"N/A"` placeholders,
> and delete all prompt blockquotes as you write.

-   **Author(s)**: @author
-   **Approvers**: @approver-1, @approver-2
-   **Impacted Partner Teams**: [Team names, or "None"]
-   **Status**: `DRAFT` | `IN_REVIEW` | `APPROVED` | `SUPERSEDED`
-   **Tracking Bug**: b/<project-bug-id> *(Link this doc in the root bug
    description so all project docs are discoverable in one place)*
-   **Last Updated**: YYYY-MM-DD

## 1. Context

### 1.1 Problem & Objective Summary

> Briefly summarize what is broken, slow, or missing today, why it matters, and
> an Objective free of solution details (desired outcome and hard constraints
> without baking in the chosen architecture) in 1 short paragraph, then link to
> the prior documents.

For full background and prior evaluations, see the
[Problem Statement](link-to-problem-statement) and
[Solution Alternatives](link-to-alternatives-doc).

### 1.2 Background & Current State

> Explain how the system works today prior to these changes using plain roles,
> focusing on the components and workflows relevant to this design. Define any
> ambiguous or conflicting domain terms upfront so they are used consistently
> across this doc, your proto messages, and your code, and link directly to
> existing google3 directories or g3doc pages.

### 1.3 Solution Requirements & Updates

> Separate **must-have** launch requirements from **nice-to-have** features or
> polish that can be deferred if the schedule slips, and state the hard limits
> this design must satisfy (SLO targets, QPS or hardware quotas, and privacy or
> security rules). Call out any requirements added, changed, or removed since
> the Problem Statement or Solution Alternatives document, plus any deferred
> questions this design resolves.

## 2. Proposed Solution

### 2.1 Overview

> Summarize the proposed design in up to one page. Lead with the 2 or 3
> load-bearing architectural tensions and clarify which data and
> responsibilities this system owns versus adjacent partner systems in plain
> prose (the causal chain should still hold if a reader skips code names). Omit
> diagrams by default; ask the user first with a 1-sentence explanation only if
> a diagram materially clarifies complex boundaries or state flow.

### 2.2 Details

> Organize, merge, or rename the sub-headings below in the way that best fits
> your system (for example, by component, by data-flow stage, or by storage vs.
> serving layer), and delete any that do not apply. Keep prose focused on roles,
> boundaries, and failure modes rather than turning this section into an
> implementation file inventory.

#### System Boundaries & Dependencies

> Specify which existing systems (such as Spanner, Colossus, Chubby, or Flume),
> upstream callers, and downstream services or libraries you depend on, any
> required QPS or hardware quota approvals, and high-level package ownership.
> Move exhaustive inventories of modified files and BUILD visibility wiring to a
> linked appendix doc/tab or a separate `ai-spec.md`.

#### Key Public Contracts

> After plain prose establishes the mechanism, show only the 1 or 2 primary
> public interface, RPC, API, or proto contracts that prove the boundary seam
> (plus GCL or Mendel flag contracts if user-facing). If integrating with legacy
> or external proto schemas, show how you translate them at the boundary so
> external models do not leak into core code. Move secondary structs, full
> schemas, and BUILD target lists out of prose.

#### Data Models & Storage

> Show concrete before/after payload examples, primary and secondary indexing
> keys, read/write consistency guarantees, which records must update in a single
> transaction versus asynchronously, and TTL or data-retention rules.

#### State, Concurrency & Idempotency

> Describe thread safety, locking, transaction boundaries, distributed leases,
> and how RPC or pipeline retries avoid duplicate side effects (idempotency).

#### Core Logic & Algorithms

> Explain non-obvious state transitions, locks, or formulas conceptually (with
> minimal pseudocode only where prose is ambiguous). Omit boilerplate,
> getters/setters, private helper names, and step-by-step code recipes.

#### Error Handling & Configuration

> Explain how errors are surfaced across component boundaries (distinguishing
> 4xx client errors vs. 5xx server errors, and which errors are safe to retry),
> how deadlines propagate downstream, and which settings can be tuned at runtime
> via GCL, flags, or Mendel configs.

#### Local Design Trade-Offs

> Explain why specific choices (such as caching eviction policies, retry backoff
> strategies, or sharding keys) were chosen over local alternatives, and admit
> downsides of the chosen approach candidly.

### 2.3 Observability & Quality Attributes

> Explain how you will monitor the system in production and meet non-functional
> requirements. Delete or merge any sub-headings below that do not apply.

#### Monitoring, Alerting & Logging

> List the Monarch metrics (counters, latencies, error rates), Automon
> dashboards, SLI/SLO alerts (paging vs. ticket), logs, and traces (Sherlog or
> Dapper) you will add.

#### Latency, Scalability & Capacity

> Describe how the design scales with traffic or data growth, backpressure or
> load-shedding behavior, and estimated CPU, memory, and storage usage.

#### Security & Privacy

> Describe authentication and authorization checks (LOAS, Ganpati ACLs, or IAM),
> PII handling, encryption, and data-wipeout compliance. If this change does not
> touch user data or auth, keep a 1-line confirmation (e.g., "No PII or user
> data stored; no Wipeout changes required.") rather than deleting this section.

#### Abuse, i18n & Accessibility

> Cover rate limiting or quota protection against runaway callers, locale and
> RTL string formatting (go/i18n), and accessibility (a11y) compliance for
> user-facing surfaces.

### 2.4 Second-Order Effects, Technical Debt & Caveats

> Discuss the downstream effects, newly unlocked work, and intentional limits of
> this design beyond the main happy path. Trim or merge any sub-headings that do
> not apply.

#### Downstream & Operational Effects

> Explain how these changes affect upstream caller latency, downstream
> dependency load or quotas, cache hit rates, build/test times, or on-call
> workflows, and how you will manage those effects.

#### Newly Unlocked Work

> Note what follow-up features, simplifications, or partner projects become
> possible or unblocked as a result of this change, linking to relevant Problem
> Statements, Solution Alternatives, design docs, or tracking bugs (b/<bug-id>).

#### Technical Debt (Retired vs. Incurred)

> Separate **Retired** debt (legacy code paths, deprecated RPCs, temporary
> flags, or storage tables removed by this design) from **Incurred** debt
> (intentional shortcuts or temporary workarounds introduced to ship faster,
> paired with a tracking bug b/<bug-id> and the criteria for paying them down).

#### Failure Modes & Fallback Behavior

> Explain what happens when upstream or downstream dependencies fail, quotas run
> out, or bad data arrives, and how the system fails safely without causing a
> wider outage.

#### Caveats & Intentional Limitations

> List edge cases, scale limits, or optimizations this design deliberately
> leaves out (blunt v1 deferrals) and why.

## 3. Alternative Solutions

> Summarize only realistic alternative architectures a smart engineer would
> advocate for (plus Status Quo), giving real upsides alongside dealbreakers and
> explaining why Section 2 wins. If a standalone Solution Alternatives document
> was written, keep this section to a 1-paragraph summary and link to it below.

For the full trade-off matrix and prototype findings, see
[Solution Alternatives](link-to-alternatives-doc).

## 4. Testing

> Detail how behavior will be verified prior to and during launch, separating
> static build-time checks, integration/E2E probers (such as Guitar or CEP),
> load tests, and how the Definition of Done from Section 1.3 will be measured
> in production.

## 5. Rollout & Rollback

> Focus on how you will safely deploy and revert this change in production (keep
> schedule estimates and milestone timelines in the Project Plan). If this
> change deploys via a standard binary push with no special mechanics, state
> that in one sentence and delete the sub-headings below.

#### Feature Flagging & Traffic Control

> Specify which tools gate the change in production (Mendel flags, GCL config
> pushes, or per-cell allowlists) and how traffic ramps across environments (dev
> → staging → autopush → prod canary → global ramp).

#### Canarying, Dark Launches & Traffic Shadowing

> Explain how behavior is verified under production load before serving live
> callers (Boq/Borg canary checks, shadowing live traffic and comparing outputs
> in Monarch, or rpcreplay tests).

#### Schema Migrations, Backfills & Wire Compatibility

> Explain how database and schema changes stay compatible while old and new
> binaries run concurrently (backwards-compatible proto changes, two-step
> Spanner migrations, dual-writes, and Flume backfills), and how data
> consistency is verified before switching reads.

#### Rollback Triggers & Kill-Switches

> State the Monarch metric or SLO thresholds that trigger a rollback, whether
> you roll back via an instant Mendel flag flip or a binary revert, how any
> stateful writes remain safe during a rollback, and when rollout flags will be
> cleaned up.

## 6. Documentation

> List the evergreen documentation to add or update so both teammates and AI
> tools can find, use, and maintain this work. Delete items or sub-headings that
> do not apply, and track the remaining deliverables in the Project Plan's
> closeout milestone.

#### Codebase & Developer Documentation

-   [Package `README.md`: quickstart, directory layout, and entry points]
-   [`ARCHITECTURE.md`: component boundaries, data flow, and system invariants]
-   [`CONTRIBUTING.md`: local dev workflow, blaze test targets, and review
    gates]
-   [Inline `.proto` / API reference comments and RFC updates]

#### Operations, Partner Guides & Discoverability

-   [Search & discoverability: g3doc pages added to `_toc.yaml` / `sitemap.md`,
    go/ links, what/ entries, and Moma search tuning]
-   [On-call playbook / runbook linked directly from Monarch alert annotations]
-   [Partner team integration guide, migration manual, or deprecation notice]

#### AI Agent Docs & Skills

-   [`AGENTS.md` / `GEMINI.md` updates: non-obvious invariants, canonical paths,
    and toolchain rules]
-   [`SKILL.md` skills, MCP tool schemas, or CLI `--help` updates for agent
    workflows]

## 7. Project Plan

For effort estimates, timelines, milestones, and high-level workstreams, see the
[Project Plan](link-to-project-plan).
