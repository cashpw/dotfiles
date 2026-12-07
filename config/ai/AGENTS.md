# AI prompts, rules, skills, and templates

This directory (`config/ai/`) is the single source of truth for executable
prompts, rules, skills, and document templates safe for personal dotfiles.

## Source of truth and modularity

-   Keep prompts and skills generic and modular by default so the vast majority
    live here.
-   Put machine- or work-specific details (for example: internal paths, issue
    trackers, review tools, or internal reference docs) in thin local or work
    overlays outside this repo rather than branching environment logic inside
    shared files.
-   Keep a clean semantic split with personal notes (`~/proj/notes`):
    -   Notes own essays, rationale, personal or blog mechanics, and live prose
        examples.
    -   Link from notes to this directory rather than duplicating executable
        prompts or tangling `.org` files outward.

## Formatting Bad/Good examples

-   Use plain ASCII with unbolded `Bad:` and `Good:` labels (no bolding or
    emoji).
-   Use labeled paired lines (`- Bad: ...` and `- Good: ...`) for sentence or
    paragraph contrasts.
-   Use subheadings with fenced blocks for multi-line code or document excerpts.
-   Reserve compact Markdown tables strictly for short one-line phrase or cut
    swaps where every cell fits cleanly on one line without wrapping or `<br>`.
