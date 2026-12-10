# Writing for agents

Use this guide for persistent repo rules, issue-tracker `Agent instructions`, AI
working specs (`ai-spec.org`), and subagent or handoff briefs.

## Four agent artifact types

<!-- mdformat off(reason: keep standard GFM table rendering without wrapping) -->

| Artifact | Consumer and lifespan | Distinctive focus |
| :--- | :--- | :--- |
| Persistent rules (`AGENTS.md`, `GEMINI.md`, rule files) | Every session (always-on; months) | Thin hub under 24 KB: scope, toolchain commands, cross-file traps (cause, failure, and rule), and conditional spoke links (no symbol catalogs or topic guides). |
| Issue-tracker `Agent instructions` | Single-commit implementer | `<details><summary>Agent instructions</summary>` with observable `## Acceptance criteria` (`- [ ]`) and `## Invariants and boundaries`. |
| AI working specs (`ai-spec.org`) | Orchestrators, task planners, and workers | Org-mode doc with AI-only quote banner, starting target floor, pinned contracts, concurrency and rollback invariants, canary gates, and 80/20 deferrals. |
| Subagent and handoff briefs | Leaf subagent or next session (`scratch/state.md`) | Pointer-based brief (no pasted files): write scope, `scratch/` paths, verified vs. inferred state, dead ends, and `<= 5` line status reply. |

<!-- mdformat on -->

## Hub-and-spoke agent files

Treat `AGENTS.md` and `GEMINI.md` as thin routing hubs rather than monolithic
manuals:

-   Keep hubs well below the silent truncation limit of 24,000 bytes per file
    (and keep startup or personal hubs brief):
    -   Hold only scope boundaries, copy-paste toolchain commands, non-inferable
        cross-file traps, and conditional spoke links in the hub.
-   Route deep topic guidance to spokes instead of copying it into the hub:
    -   Put testing conventions, exemplar suites, architecture deep dives, and
        runbooks in mixed-audience `docs/<topic>.md` pages (such as
        `docs/testing.md`) or `CONTRIBUTING.md` so humans and agents share one
        source of truth.
    -   Put traps local to one package in subdirectory `AGENTS.md` files.
    -   Put multi-step procedures, scripts, or checklists in reusable skills
        (`skills/*/SKILL.md`).
-   Write conditional signposts rather than duplicated summaries:
    -   State *when* an agent should open a spoke (for example: *"When writing
        or refactoring tests, read `docs/testing.md`"*).
    -   Explain each rule in one canonical owner file.
-   Link spokes on demand instead of splicing them in:
    -   Use standard Markdown links (`[docs/testing.md](docs/testing.md)`) or
        bare `@path` pointers so spokes cost zero resting tokens.
    -   Avoid `@[label](path)` includes in rules because they inline raw text
        into the 24 KB cap. Single-hop canonical wrappers are allowed in
        `rules/*.md`, while nested chains, includes inside `SKILL.md`, and
        relative or repo-root includes inside global hub files (`GEMINI.md`) are
        unsupported (they never expand or they resolve against the wrong base
        directory).

## Minimum verification floor plus discovery

Closed target lists miss newly broken callers, while vague `"ensure tests pass"`
prompts miss silent traps. Pin one-way contracts and traps concretely, and leave
caller discovery and private mechanics open.

### What to pin

-   Pin observable outcomes, externally enforced obligations, and public
    contracts:
    -   Specify external behavior, error semantics, and obligations enforced
        outside the edited package (for example: package visibility rules, code
        generation, catalog updates, or tracked file renames).
    -   Name exact schema, package, and field names, defaults, status codes, CLI
        flags, config keys, and compatibility windows.
-   Pin non-obvious traps and verification floors a local editor would miss (for
    example: golden rebuilds, rule auditors, schema validators, diff tests, or
    canary scripts):
    -   Phrase floors as *"at minimum run `<floor>`, plus all affected
        targets"*.
-   Pin untouched boundaries and sibling scopes so edits stay contained:
    -   List adjacent code or locales that must remain intact.
    -   Check sibling tasks on the parent issue before editing in a multi-task
        hierarchy.
-   Pin verified pointers and split verified facts from guesses and dead ends:
    -   Verify repo paths and symbol anchors at `HEAD` instead of citing bare
        line numbers.

### What to leave open

-   Require `HEAD` caller discovery (code search) and affected-target discovery
    instead of closed target lists:
    -   Narrow paths only when isolating stacked small-PR slices.
-   Omit private helpers, local variables, regexes, edit recipes, and routine
    formatter or unit-test checkboxes:
    -   Keep universal hygiene rules in `AGENTS.md` and skills instead of
        repeating them per task.
-   Let agents adapt private mechanics and callers when `HEAD` drifts within the
    pinned invariants:
    -   Escalate via `[NEEDS HUMAN INPUT]` or an issue comment only when public
        contracts, sibling scopes, or feasibility break.

## Citations and channel fences

-   Verify file paths and symbols at `HEAD` before citing them:
    -   In Org docs (`ai-spec.org`), use Org links with verbatim labels
        (`[[path/file.h#Symbol][=Symbol=]]`).
    -   In Markdown agent files (`AGENTS.md`, issue tracker, briefs), wrap
        linked symbols with backticks inside brackets
        (``[`Symbol`](path/file.h#Symbol)``).
-   Keep citations one-way: `ai-spec.org` may link human design docs
    (`design.org`), never vice versa (the sole allowed inbound link lives under
    a bottom `* For agents` heading in the project hub `README.org`).
-   Keep agent prose out of human surfaces:
    -   Leave `ai-spec.org`, draft scratch docs, internal task IDs (`T1`, `W1`),
        and prompt mechanics out of human docs, PRs, team chat, status updates,
        and top-level issue text.

## Examples

### Package guardrails (`AGENTS.md`)

Bad: cataloging exported functions and fields across a package (for example:
dumping every public symbol in `shared/`).

Good:

```markdown
- `shared/statusfile/`: atomic `$AGENT_RUN_DIR/tmp/status` reporting via `WriteAtomic`.
  - Remote container workers lack host SQLite `state.db` and `~/.config/runner/config.json`, so write status through `statusfile` instead of the DB.
- Run the repo test runner and build-file generator after edits.
- Discover affected callers and tests before finalizing.
- When writing or refactoring tests, read [docs/testing.md](docs/testing.md) for harness contracts and exemplar suites.
```

### Subagent brief

-   Bad: "Edit lines 42-68 of `route_generator.go` to add
    `CheckDescriptor(ctx)`, then run
    `go test ./pkg/routing -run TestRouteGenerator`."
-   Good: "Goal: Reject configured services missing from compiled schema
    descriptors at YAML build time. Start at
    [`GenerateRoutes`](pkg/routing/route_generator.go#GenerateRoutes); leave
    runtime auth untouched. Scope: `pkg/routing/...` (stop with
    `[NEEDS HUMAN INPUT]` if public contracts shift). Floor: `pkg/routing/...`,
    affected caller tests, and `scripts/verify_routing_e2e.sh` if present.
    Report to `<scratch/path>` and reply in `<= 5` lines."
