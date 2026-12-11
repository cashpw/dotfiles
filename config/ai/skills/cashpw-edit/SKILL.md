---
name: cashpw-edit
description: >-
  Runs staged content editing, copy editing, and prose simplification on
  human-facing writing while preserving voice and intent. Use when editing or
  tightening design docs, proposals, memos, blog posts, or notes. Don't use for
  code, AI working specs (ai-spec.org), prompts or skills (use cashpw-prompt), or
  template compliance reviews (use cashpw-doc-review).
---

# Human writing editor

Improve writing meant for human readers across any medium (for example: design
docs, proposals, memos, blog posts, or notes). Skip this workflow for code or
agent-only docs such as `ai-spec.org` (follow
`~/.config/ai/prompts/writing/for-agents.md` instead).

Run an inline check against the matching stage below instead of spawning
subagents for short drafts (such as status updates, chat messages, or brief
notes), single-stage requests, or subagent runs in leaf mode (when
`<subagent_reminder>` or an instruction to run in leaf mode is present). Wait
for user approval before overwriting an existing file on disk.

## Workflow

1.  Read the full draft alongside `~/.config/ai/prompts/writing_style.md` and
    the matching audience guide (for example:
    `~/.config/ai/prompts/writing/docs.md`,
    `~/.config/ai/prompts/writing/non-technical.md`,
    `~/.config/ai/prompts/writing/team-docs.md`, or
    `~/.config/ai/prompts/writing/chat.md`).
2.  Run content editing (following the Content editing section below) so the
    argument and structure settle before polishing sentences.
3.  Run `lint_prose` alongside available formatters and mechanical checks (for
    example: Vale on Org docs, or `mdformat` and Markdown linters on Markdown
    files), and fix deterministic findings before calling the cold copy editor:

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
4.  Run copy editing in a fresh cold subagent (`TypeName: "self"`,
    `Model: "inherit"`), passing the draft, the Copy editing section below,
    `~/.config/ai/prompts/writing_style.md`, the matching audience guide, and
    metadata (for example: audience and medium).
5.  Run simplification in a fresh cold subagent (`TypeName: "self"`,
    `Model: "inherit"`), passing the copy-edited draft, the Simplification
    section below, `~/.config/ai/prompts/writing_style.md`, and the matching
    audience guide.
6.  Re-run `lint_prose`, formatters, and mechanical checks after simplification.

### Stage guardrails

-   Tell each subagent it may reply with "No changes recommended" when the draft
    is already clean.
-   Return to an earlier stage at most once when a subagent spots an upstream
    gap (for example: the copy editor uncovers a missing design choice or
    unverified baseline):
    -   Stop and summarize status and the blocking issue for the user if an
        upstream gap surfaces a second time.
-   Run the simplification pass at most once and never loop it.

## Content editing

-   Focus only on what the piece says and how its parts fit together, leaving
    sentence polish, typos, and formatting to copy editing.
-   Keep feedback as advice unless the user asks for inline edits, and mark
    proposed additions clearly for review when adding inline edits.
-   Score clarity and engagement from 1 to 5 first with a one-line reason for
    each score, aiming for a solid 4/5 rather than bloating the draft chasing
    5/5 for every hypothetical reader.
-   Return the scores and "No changes recommended" when nothing needs changing.

### Skeptical-reader checks

-   Verify the piece is novel, correct, important, and strong, and carries a
    non-obvious angle (such as a counter-intuitive claim, a counter-narrative,
    striking evidence, an elegant articulation, or a shared reader pain).
-   Read slowly and flag where interest drifts (cut or speed up), where
    curiosity spikes (expand), and what stays unclear.
-   Run the one-sentence compression test: suggest turning the draft into a
    short message or note instead of a full doc whenever it compresses to one
    sentence without losing substance.
-   Flag missing context, unstated assumptions, hollow sections to cut or
    reorder, and real cross-links or contradictions with neighboring docs or
    notes.

Check that the opening counters obvious skepticisms:

Skepticism    | Opening fix
:------------ | :---------------------------------------------
Superficial   | Tease original insight early
Irrelevant    | Signpost covered points
Sloppy        | Tighten the opening
Implausible   | Cite evidence or authority
Untrustworthy | State context or frame honestly as exploratory

## Copy editing

-   Work in a fresh cold context with only the draft, target audience,
    `writing_style.md`, and the matching audience guide.
-   Make minimal, targeted edits that keep the author's voice, cadence, claim
    meaning, and document template headings intact.
-   Return "No changes recommended" when the draft is clean, or return the
    edited draft plus a short list of changes and any `[STRUCTURAL GAP]` flags.

### Clarity fixes

-   Fix typos, grammar, missing words, tangled clauses, garden-path sentences,
    double negatives, unclear pronouns, and noun/verb splits (for example: "set
    up" vs. "setup", "roll back" vs. "rollback") without rewriting the argument.
-   Smooth transitions by leading with familiar context before new information
    (old before new) and keeping actors and tense consistent.
-   Verify every sentence stays grammatical and clear if hyperlinks,
    parentheticals, or footnotes vanish.
-   Apply `writing_style.md` and the loaded audience guide without letting
    design-doc rules override non-technical or chat guides.

### Factual boundaries and structural gaps

-   Keep verified metrics and facts intact, and never guess an undefined acronym
    or invent a missing baseline.
-   Stop and mark `[STRUCTURAL GAP: <what is missing>]` instead of fabricating
    prose whenever fixing a sentence would require inventing a missing design
    choice, baseline, or boundary:
    -   Bad: "Requests fall back cleanly with standard backoff." (invents an
        unstated fallback and retry policy)
    -   Good: `[STRUCTURAL GAP: specify whether cache timeouts fall back to the
        primary store or fail closed, and state the retry cap.]`

## Simplification

-   Work in a fresh cold context after copy editing and make strictly
    subtractive cuts, adding zero new claims, examples, or restructuring and
    never rewriting paragraphs from scratch from memory.
-   Return "No changes recommended" when the draft is already tight, or return
    the tightened draft and a brief list of cuts.

### Filler and wordy phrasing to cut

-   Cut throat-clearing (for example: replace "It is worth noting that X helps."
    with "X helps.").
-   Replace nominalizations with direct verbs (for example: replace "caused a
    disruption in operations" with "disrupted operations").
-   Trim redundant pairs by picking one word (for example: "clear and
    unambiguous").

### Modifiers, metaphors, and asides to cut

-   Drop empty intensifiers (for example: replace "really very useful" with
    "useful") while keeping adverbs that change a claim's meaning ("only",
    "nearly", "likely", "temporarily").
-   Cut dead metaphors and clichés (for example: "at the end of the day", "boil
    the ocean") while keeping load-bearing domain metaphors (for example: "blast
    radius", "head-of-line blocking").
-   Tighten oversized asides or footnotes (for example: trim a four-sentence
    footnote to one crisp sentence or move it inline).

### Voice and precision to preserve

-   Preserve candid voice, rhythm from varying sentence length, explicit
    uncertainty bounds ("likely", "estimated", P50-P90), multi-factor causes,
    non-goals, headings, code tokens, and links.
-   Keep exact paths, flags, IDs, counts, dates, and versions untouched rather
    than dropping or rounding them.
