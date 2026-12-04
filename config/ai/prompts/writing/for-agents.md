# Writing for Agents

Use this guide for persistent repo rules, Buganizer `Agent instructions`, AI
working specs (`ai-spec.md`), and subagent or handoff briefs.

## Four Agent Artifact Types

<!-- disableFinding(LINE_OVER_80) -->

<!-- mdformat off(reason: standard GFM table rendering in Critique and Code Search) -->

| Artifact | Consumer and Lifespan | Distinctive Focus |
| :--- | :--- | :--- |
| **Persistent rules (`AGENTS.md`, `GEMINI.md`, `_agents/rules/*.md`)** | Every session (`always_on`; months) | Thin hub under 24 KB: scope, toolchain commands (`blaze-for-agents`), cross-file traps (*cause → failure → rule*), and conditional spoke links. No symbol catalogs or topic guides. |
| **Buganizer `Agent instructions`** | Single-commit (`one-bug-one-CL`) implementer | `<details><summary>Agent instructions</summary>` with observable `## Acceptance Criteria` (`- [ ]`) and `## Invariants & Boundaries`. |
| **AI working specs (`ai-spec.md`)** | `cashpw-lead`, `cashpw-tasks`, wave workers | AI-only banner, starting target floor, pinned contracts, concurrency/rollback invariants, canary gates, 80/20 deferrals. |
| **Subagent and handoff briefs** | Leaf subagent or next session (`scratch/state.md`) | Pointer-based brief (no pasted files): write scope, `scratch/` paths, verified vs. inferred state, dead ends, `<= 5` line `send_message`. |

<!-- mdformat on -->

<!-- enableFinding(LINE_OVER_80) -->

## Hub-and-Spoke Agent Files

Treat `AGENTS.md` and `GEMINI.md` as thin routing hubs rather than monolithic
manuals:

-   **Keep hubs lean and under the truncation cap**: Keep scope boundaries,
    copy-paste toolchain commands, non-inferable cross-file traps, and
    conditional spoke links in the hub so it stays well below Jetski's
    `24,000`-byte per-file silent truncation limit (and keep startup/personal
    hubs brief).
-   **Route deep topic guidance to spokes**:
    -   Put testing conventions, exemplar suites, architecture deep dives, and
        runbooks in mixed-audience `g3doc/<topic>.md` pages (such as
        `g3doc/testing.md`) or `CONTRIBUTING.md` so humans and agents share one
        source of truth.
    -   Put package-local traps in subdirectory `AGENTS.md` files, and put
        multi-step procedures, scripts, or checklists in Agent Skills
        (`_agents/skills/*/SKILL.md`).
-   **Write conditional signposts, not copies**: State *when* an agent should
    open a spoke (e.g., *"When writing or refactoring tests, read
    `g3doc/testing.md`"*), and explain each rule in one canonical owner file.
-   **Link on demand instead of splicing**: Use standard Markdown links
    (`[g3doc/testing.md](g3doc/testing.md)`) or bare `@path` pointers so spokes
    cost zero resting tokens; avoid `@[label](path)` includes in rules because
    they inline raw text into the `24 KB` cap.

## Minimum Verification Floor Plus Discovery

Closed target lists miss newly broken callers, while vague `"ensure tests pass"`
prompts miss silent traps. Pin one-way contracts and traps concretely; leave
caller discovery and private mechanics open.

### What to Pin

-   **Observable outcomes and coupled checks**: External behavior, error
    semantics, and obligations enforced externally (`BUILD` visibility
    narrowing, codegen like `kindgen`, catalog updates, `jj piper rename`).
-   **Public contracts**: Exact proto, package, and field names, defaults, RPC
    status codes, CLI flags, config keys, and compatibility windows.
-   **Traps and verification floors**: Checks a local editor would miss (golden
    rebuilds, `audit_rules.py`, `validate_skill_test`, difftests, canary
    scripts), phrased as *"at minimum run `<floor>`, plus all affected
    targets"*.
-   **Untouched boundaries and siblings**: Adjacent code or locales kept intact,
    plus `issues readonly list-children <parent_id>` before editing.
-   **Verified pointers and epistemic split**: Verify `http://google3/...` paths
    and `?q=symbol:<Symbol>` anchors at `HEAD` (never bare line numbers); split
    verified facts from guesses and dead ends.

### What to Leave Open

-   **Caller and target discovery**: Require `HEAD` caller (`cs`) and target
    (`test-selector`, `rdeps`) discovery instead of closed lists; narrow paths
    only for stacked go/small-cls slices.
-   **Private factoring and routine hygiene**: Omit private helpers, local
    variables, regexes, edit recipes, and routine `jj fix` or unit-test
    checkboxes (keep universal rules in `AGENTS.md` and skills).
-   **Bounded `HEAD`-drift escalation**: Adapt private mechanics and callers
    within invariants; escalate via `[NEEDS HUMAN INPUT]` or a bug comment only
    when public contracts, sibling scopes, or feasibility break.

## Citations and Channel Fences

-   **Verify before citing**: Check paths and symbols at `HEAD`; wrap linked
    symbols with backticks inside brackets
    (``[`Symbol`](http://google3/path/file.h?q=symbol:Symbol)``).
-   **One-way citation fence**: `ai-spec.md` may link human design docs (go/
    shortlinks or `design.md`), never vice versa.
-   **No agent-prose bleed**: Keep `ai-spec.md`, `experimental/.../design.md`,
    internal task IDs (`T1`, `W1`), and prompt mechanics out of human docs, CLs,
    Chat, status updates, and above-`<details>` bug text.

## Examples

### Package Guardrails (`AGENTS.md`)

-   **Bad**: Listing 60+ exported functions and fields across `shared/`.
-   **Good**:

```markdown
- `shared/statusfile/`: Atomic `$AGENT_RUN_DIR/tmp/status` reporting (`WriteAtomic`).
  - **Trap**: Remote Capsule stars lack host SQLite `state.db` and `~/.config/runner/config.json`; emit status via `statusfile` instead of DB writes.
- Run `blaze-for-agents test` (never bare `blaze`) and `glaze`; discover callers via `test-selector`.
- When writing or refactoring tests, read [g3doc/testing.md](g3doc/testing.md) for harness contracts and exemplar suites.
```

### Subagent Brief

-   **Bad**: "Edit lines 42-68 of `route_generator.go` to add
    `CheckDescriptor(ctx)`, then run
    `blaze-for-agents test //net/xds:route_generator_test`."
-   **Good**: "Goal: Reject configured services missing from compiled proto
    descriptors at YAML build time. Start at
    [`GenerateRoutes`](http://google3/net/xds/generator/route_generator.go?q=symbol:GenerateRoutes);
    leave runtime auth untouched. Scope: `//net/xds/generator/...` (stop with
    `[NEEDS HUMAN INPUT]` if public contracts shift). Floor:
    `//net/xds/generator/...`, `test-selector`/`rdeps` targets, and
    `scripts/verify_xds_e2e.sh` if present. Report to `<scratch/path>` and reply
    in `<= 5` lines via `send_message`."
