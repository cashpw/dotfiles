---
trigger: model_decision
description: >-
  Use when authoring, editing, or linting Google3 Markdown (.md) files (g3doc,
  README.md, SKILL.md, docs) for list spacing, GFM tables, and mdformat or
  MarkdownLinter compliance. Skip for chat replies, scratch notes, or temporary
  artifacts.
---

<markdown_rules>

-   Leave blank lines above and below every list and avoid blank lines between
    items or around nested sub-lists so `mdformat` and g3doc keep lists tight
    instead of turning items into loose paragraphs.
-   Keep Markdown table cells brief without `<br>` tags or nested lists.
-   Wrap wide GitHub Flavored Markdown (GFM) tables in `mdformat off` and
    `disableFinding(LINE_OVER_80)` directives when rows exceed 80 columns so
    `mdformat` does not break GFM rendering with Hoedown colon-wrapping.
-   Follow `writing-style.md` for Google3 link syntax (`?q=symbol:`, `#heading`,
    `;l=...;rcl=...`) and prose rules.
-   Format Google3 Markdown with `mdformat` and check with `MarkdownLinter` (see
    the `md-lint` skill).

</markdown_rules>
