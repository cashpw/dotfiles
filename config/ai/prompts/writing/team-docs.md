# Evergreen team documentation

Use this guide for `README.md`, `ARCHITECTURE.md`, `docs/` guides, oncall
runbooks, and internal Q&A team references.

## Evergreen system truth only

Write for a cold teammate, partner caller, or oncaller six months from now:

-   Describe what runs today, leaving out proposal debates (*"we considered
    Option B"*), migration diaries, and task checklists.
-   Write for a reader on an adjacent team:
    -   Lead with plain roles and expand domain acronyms.
    -   Include exact commands, flags, or interfaces only for copy-paste or
        boundary clarity.
-   Keep `README.md` and `docs/` pages scannable:
    -   Break dense paragraphs into short headings or flat lists.
    -   Cap nested lists at 2 levels with scannable parents.
    -   Leave decorative emojis out of guides and runbooks.
    -   Fold deep-dive or agent details into collapsible sections (one topic per
        block), keeping them out of `README.md` and index pages.

### One job per file

-   `README.md`: package purpose, layout, entry points, and build or test
    commands.
-   `ARCHITECTURE.md`: boundaries, ownership, data flow, and durable invariants
    without shifting line numbers.
-   `docs/`, `CONTRIBUTING.md`, and runbooks:
    -   Partner guides plus mixed-audience testing and contributor guides (such
        as `docs/testing.md`).
    -   Oncall runbooks that move from alert trigger to fast diagnostic checks
        to safe mitigation steps.
-   `AGENTS.md` and `GEMINI.md`: thin hub of non-obvious agent traps, toolchain
    overrides, and conditional signposts to `docs/` or `CONTRIBUTING.md` spokes
    (see `writing/for-agents.md`).

## Answers that explain the mental model (Q&A style)

1.  Lead with the working answer in sentence 1: state the direct solution or
    rule in plain English, plus a clickable code or PR example.
2.  Explain *why* the system behaves that way in 2 or 3 sentences so callers
    avoid repeating the mistake (for example: *"Upstream and downstream in
    feature flags reflect only request topology. Ramping the downstream flag to
    100% does not change runtime behavior until the upstream trigger ramps,
    which is why we always ramp downstream first."*).
3.  Skip support-speak such as *"Thank you for bringing this issue to our
    attention"*:
    -   When ownership lies elsewhere, name the exact owning team, tag, or code
        path.
