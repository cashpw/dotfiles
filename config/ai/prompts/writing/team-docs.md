# Evergreen Team Documentation

Use this guide for `README.md`, `ARCHITECTURE.md`, `g3doc/` guides, oncall
runbooks, and YAQS-style team references.

## Evergreen System Truth Only

Write for a cold teammate, partner caller, or oncaller six months from now:

-   **Describe what runs today**: Omit proposal debates (*"we considered Option
    B"*), migration diaries, and Task bug checklists.
-   **Write for an adjacent-team reader**: Lead with plain roles and expand
    domain acronyms; admit exact commands, flags, or interfaces only for
    copy-paste or boundary clarity.
-   **Keep each file to one job**:
    -   `README.md`: package purpose, layout, entry points, and Blaze commands.
    -   `ARCHITECTURE.md`: boundaries, ownership, data flow, and durable
        invariants without shifting line numbers.
    -   `g3doc/`, `CONTRIBUTING.md`, and runbooks: partner guides,
        mixed-audience testing and contributor guides (such as
        `g3doc/testing.md`), and oncall mitigation (*alert trigger → fast check
        → safe mitigation*), without decorative emojis.
    -   `AGENTS.md` and `GEMINI.md`: thin hub of non-obvious agent traps,
        toolchain overrides, and conditional signposts to `g3doc/` or
        `CONTRIBUTING.md` spokes (see `writing/for-agents.md`).
-   **Keep g3doc scannable**: Cap nested lists at 2 levels with scannable
    parents, and use `<section class="zippy" markdown="1">` for deep-dive or
    agent details in g3doc pages (never in `README.md` or index pages), one
    topic per block.

## Mental-Model Answers (YAQS Style)

1.  **Working answer in sentence 1**: Lead with the direct solution or rule in
    plain English, plus a clickable google3 or cl/ example.
2.  **Mental model in 2 or 3 sentences**: Explain *why* the system behaves that
    way so callers avoid repeating the mistake (e.g., *"Upstream/downstream in
    Mendel is only about system topology. Ramping the downstream experiment to
    100% does not change runtime behavior until the upstream trigger ramps,
    which is why we always ramp downstream first."*).
3.  **Skip support-speak**: Avoid *"Thank you for bringing this issue to our
    attention"*; when ownership lies elsewhere, name the exact owning team, tag,
    or code path.
