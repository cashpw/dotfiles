# `Cold Reader` structural check (prose)

Run a `Cold Reader` in a fresh leaf subagent (`TypeName: "self"`,
`Role: "Cold Reader"`, `Model: "inherit"`) before subtractive `Cold Editor`.
Check structure, audience fit, and proof without editing or rewriting prose.

## When to run

-   Run on human docs, evaluation summaries, multi-section updates, direct
    user-facing artifacts, and partner drafts that lack a dedicated doc-draft or
    doc-review critic.
-   Skip for 1-2 line replies, `ai-spec.org`, and leaf subagents
    (`<subagent_reminder>` present).

## Inputs

Pass only the draft file path(s), the intended reader and decision (if stated),
and the matched surface guide under `~/.config/ai/prompts/` (such as
`writing/docs.md`, `writing/non-technical.md`, or `writing/team-docs.md`). Omit
session history and author scratch notes.

## Checks

1.  Cold opening-and-headings skim:
    -   Read only the opening paragraphs, headings, and tables first.
    -   Check whether a busy reader gets the main point, ask, and audience right
        away instead of hitting percentages, stage labels, or internal mechanics
        first.
2.  Structure, proof, and present truth (flag only):
    -   Check that the draft is easy to skim, supports claims with verifiable
        proof instead of raw dumps or hidden footnotes, takes a clear position
        backed by the few deciding reasons, and writes from present truth rather
        than earlier drafts or one reviewer's comment.
    -   Look beyond starting failure shapes (for example: paragraph walls that
        need headings or flat lists, table numbers repeated in prose, or
        unsourced claims that mix facts with guesses) and flag any other
        structural barrier to comprehension or trust.

Report concrete defects (section, issue, suggested fix) or return `"None"` when
clean.
