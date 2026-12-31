# Writing for agents

Use this guide for persistent repo rules, issue `Agent instructions`, AI working
specs (`ai-spec.org`), and subagent or handoff briefs.

## Four agent artifact types

<!-- mdformat off(reason: keep standard GFM table rendering without wrapping) -->

| Artifact | Consumer | Focus |
| :--- | :--- | :--- |
| Persistent rules (`AGENTS.md`, `GEMINI.md`, `rules/*.md`) | Every session (always-on) | Thin hub under 24 KB: scope, commands, cross-file traps (cause, failure, rule), conditional spoke links (no symbol catalogs). |
| Issue `Agent instructions` | Single-commit implementer | `<details><summary>Agent instructions</summary>`, observable `## Acceptance criteria` (`- [ ]`), `## Invariants and boundaries`. |
| AI working specs (`ai-spec.org`) | Orchestrators, planners, workers | Org doc: AI-only banner, target floor, pinned contracts, rollback invariants, canary gates, 80/20 deferrals. |
| Subagent / handoff briefs | Leaf subagent or next session (`scratch/state.md`) | Pointer brief (no pasted files): write scope, `scratch/` paths, verified vs. inferred state, dead ends, `<= 5` line reply. |

<!-- mdformat on -->

## Hub-and-spoke rules and include traps

-   Keep persistent rule files well below the silent 24,000-byte truncation cap:
    -   Hold only scope, copy-paste commands, non-inferable cross-file traps
        (cause, failure, and rule), and conditional spoke links
        (`docs/<topic>.md`, subdirectory `AGENTS.md`, `skills/*/SKILL.md`).
-   State when an agent should open a spoke inline at the triggering step (for
    example: *"When editing tests, read `docs/testing.md`"*), and explain each
    rule in one canonical owner file:
    -   Keep spoke navigation flat at one hop.
    -   Open directly jumpable spokes with a one-line pointer back to their hub.
-   Link spokes via Markdown links or bare `@path` pointers (zero resting
    tokens) instead of `@[label](path)` includes:
    -   `@[label](path)` inlines raw text into the 24 KB cap.
    -   Single-hop wrappers work only in `always_on` `rules/*.md`, whereas
        `model_decision` rules, nested chains, includes inside `SKILL.md`, and
        relative or repo-root includes inside global hubs (`GEMINI.md`) fail to
        expand or resolve against the wrong directory.
-   Keep long-session recovery cues in `always_on` rules, because context
    compaction evicts previously read skills and spokes.
-   Place `model_decision` rules in top-level rule directories (not nested
    subdirectories, which loaders can drop silently) with observable artifact
    triggers.
-   Enforce must-read guides at blocking pre-tool gates rather than generic
    post-tool read hints:
    -   Point deny messages at the canonical guide path for the active surface,
        omitting paths not staged or readable in remote or isolated workers.

## Pin contracts and floors, leave discovery open

-   Pin observable outcomes, public contracts (schemas, flags, defaults, status
    codes, config keys, compatibility windows), and external obligations
    (visibility, codegen, catalog updates, tracked renames).
-   Pin behaviors that must not change and call out any intentional change to
    existing behavior or tests so workers do not drift silently.
-   Pin untouched boundaries and sibling-task checks in multi-task trees.
-   Pin non-obvious verification floors (*"at minimum run `<floor>`, plus all
    affected targets"* for goldens, auditors, validators, diff tests, or
    canaries).
-   Give critics clean inputs: pass the spec, diff, verification results, and
    settled human decisions or waivers, leaving out the author's scratch notes.
-   Leave `HEAD` caller discovery and bounded affected-target discovery open,
    including repository-wide build-file search on shared headers or public
    APIs.
-   Omit private helpers, local variables, and routine lint or test steps so
    agents adapt to `HEAD` drift.
-   Escalate via `[NEEDS HUMAN INPUT]` or an issue comment when contracts,
    sibling scopes, or feasibility break, or when code or tests show new facts
    that conflict with an approved plan.

## Citations and channel fences

-   Verify paths and symbols at `HEAD` (no bare line numbers): Org
    `[[path/file.h#Symbol][=Symbol=]]`; Markdown
    ``[`Symbol`](path/file.h#Symbol)``.
-   One-way fence: `ai-spec.org` may link human `design.org`, never vice versa
    (sole inbound pointer sits under bottom `* For agents` in `overview.org` or
    `README.org`).
-   Keep `ai-spec.org`, scratch docs, task IDs (`T1`, `W1`), and prompt
    mechanics out of human docs, PRs, chat, status updates, and top-level
    issues.

## Examples

Package guardrails (`AGENTS.md`), skipping exported symbol catalogs:

```markdown
- `shared/statusfile/`: atomic `$AGENT_RUN_DIR/tmp/status` via `WriteAtomic` (remote workers lack host SQLite `state.db`).
- Run repo test runner and build-file generator; discover affected callers/tests before finalizing.
- When editing tests, read [docs/testing.md](docs/testing.md).
```

Subagent brief:

-   Bad: "Edit lines 42-68 of `route_generator.go` to add `CheckDescriptor`,
    then run `go test ./pkg/routing -run TestRouteGenerator`."
-   Good: "Goal: Reject configured services missing from compiled schema
    descriptors at YAML build time. Start at
    [`GenerateRoutes`](pkg/routing/route_generator.go#GenerateRoutes); leave
    runtime auth untouched. Scope: `pkg/routing/...` (escalate via
    `[NEEDS HUMAN INPUT]` if contracts shift). Floor: `pkg/routing/...`,
    affected caller tests, and `scripts/verify_routing_e2e.sh` if present.
    Report to `<scratch/path>`; reply in `<= 5` lines."
