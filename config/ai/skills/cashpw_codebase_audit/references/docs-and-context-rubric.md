# Documentation and agent context rubric

Apply in `docs` mode. Focus on drift, missing tacit invariants, and context
bloat that cause wrong edits, broken commands, or wasted attention.

## 1. Drift between code and docs

Verify claims against implementation bodies, build manifests, and live wiring
rather than other docs.

-   Audit `README.md`, `ARCHITECTURE.md`, `AGENTS.md`, `GEMINI.md`, `docs/`, and
    runbooks for contradicted architecture, flags, paths, or ownership.
-   Inspect `.proto` schemas and exported headers for mismatched units (meters
    vs. mm, seconds vs. ms), changed defaults, wrong presence/nullability, and
    `deprecated = true` or obsolete enums still documented as active.
-   Verify build/test commands by audience: flag deleted/renamed targets,
    removed flags, or nonexistent binaries everywhere; in agent files
    (`AGENTS.md`, `GEMINI.md`, `CLAUDE.md`, local skills) and 1-hop scripts,
    flag commands breaking unattended runs (repo temp files, interactive
    prompts). Leave valid human examples in `README.md`/`docs/` alone.
-   Verify links exist in tree, flagging broken relative links, workstation
    `file://` URLs, and stale branch-pinned URLs.
-   Compare recent code churn (`jj log`/`git log`) against doc edit history, and
    recommend sync comments or automated checks on volatile seams that
    repeatedly drift.

## 2. Missing tacit invariants and agent guardrails

-   Inspect recent revert, rollback, and workaround commits for undocumented
    ordering rules, lock hierarchies, reload limits, wire-compatibility bounds
    (long-lived clients, replay), or fallback semantics.
-   Flag legacy helpers, superseded V1 paths, or old idioms in `{target_dir}`
    lacking a clear warning pointing to the canonical replacement (agents copy
    nearby code by default).
-   Ensure non-obvious safety constraints (auth/ACL, PII logging, rollout order,
    destructive CLI flags, secret hygiene) sit concisely where edits happen.
-   Read ancestor `AGENTS.md` and `GEMINI.md` files alongside local ones so
    local rules neither omit nor contradict subsystem invariants.
-   Capture durable contracts and pitfalls rather than transient rollout numbers
    or short-lived checklists.

## 3. Agent context overhead, consolidation, and comments

-   Audit auto-loaded tokens in `AGENTS.md`/`GEMINI.md`:
    -   Route bloated/unfocused agent files (inventories, generic coding advice,
        contradictions) to `Merge or Delete`; aim for a thin hub of local
        guardrails, verified commands, and conditional signposts to on-demand
        spokes (`docs/<topic>.md`, `CONTRIBUTING.md`, sub-`AGENTS.md`, skills).
    -   Flag files approaching harness silent truncation limits or using
        `@[label](path)` inline splicing instead of on-demand links.
    -   Judge multi-subsystem root `AGENTS.md` files on signal-to-noise rather
        than line count.
    -   Propose a new `AGENTS.md` only when concrete reverts, recurring
        pitfalls, or non-obvious commands prove agents fail without it.
-   Consolidate duplicate/conflicting docs onto one canonical owner.
-   In hot files, evaluate inline comments:
    -   Flag comments narrating syntax while omitting bounds,
        ownership/lifetime, thread safety, or workaround rationale.
    -   Flag stale commented-out code or misleading `TODO` prose (route
        wholesale dead-code sweeps to `cashpw-codebase-cleanup`).
    -   Leave formatting to linters.

## 4. Evidence and silence

-   Prove every drift claim with two citations (doc quote + path paired with
    contradicting symbol, target, schema, or commit).
-   Prioritize auto-loaded `AGENTS.md`, public schemas, runbooks, and high-churn
    code over archival notes (`Leave Alone`); emit zero findings when clean.
