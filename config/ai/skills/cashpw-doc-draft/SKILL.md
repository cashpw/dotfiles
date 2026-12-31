---
name: cashpw-doc-draft
description: >-
  Aligns on scope, options, touchpoints, milestones, or outcomes upfront, then
  batch-drafts a Problem Statement, Solution Options, Design Document, Project
  Plan, or Retrospective following ~/.config/ai/doc-templates/*.org with a cold
  source-check critic. Use when drafting any of those five human project docs.
  Don't use for AI working specs (ai-spec.org) or doc reviews
  (cashpw-doc-review).
---

# Project document drafting

Align on direction and verified raw-source facts upfront in chat, batch-draft
the full Org doc to `scratch/` in one pass against its canonical template, and
run a cold source-check critic before human review. Keep AI working specs
separate in `ai-spec.org`.

## Doc-type routing

Read the matched template under `~/.config/ai/doc-templates/` and writing
guide(s) under `~/.config/ai/prompts/writing/` via `read_file` before asking
questions or drafting.

<!-- mdformat off(reason: keep standard GFM table rendering without wrapping) -->

| Doc type | Template | Guide(s) | `lint_prose` |
| :--- | :--- | :--- | :--- |
| Problem | `problem-statement.org` | `docs.md` | `human-doc` |
| Options | `solution-options.org` | `docs.md` (+ `non-technical.md` for PM/EM/TPM) | `human-doc` |
| Design | `design.org` | `docs.md` | `human-doc` |
| Plan | `project-plan.org` | `non-technical.md`, `docs.md` | `non-technical` |
| Retro | `retrospective.org` | `docs.md`, `non-technical.md` | `non-technical` |

<!-- mdformat on -->

Stage recon, Gate 1 Alignment Brief, and bounds:

-   Problem:
    -   Verify baseline metrics, dashboards, and postmortems from raw sources.
    -   Align in Gate 1 on problem boundary, non-scope, verified baseline
        evidence or missing baseline instrumentation, and open questions; keep
        technical solutions out.
-   Options:
    -   Verify candidate boundaries, partner interfaces, resource footprints,
        and prototype findings from raw sources.
    -   Align in Gate 1 on 1-3 ranked options (including status quo),
        differentiating criteria, P50-P90 ranges, and any throwaway spike worth
        running before drafting; defer low-level schemas and rollout mechanics.
-   Design:
    -   Verify callers, wire/API contracts, big-picture reuse candidates, fluent
        local test exemplars, and `T8` local invariants from raw sources.
    -   Align in Gate 1 on direction (if unsettled), expected depth and scope
        (focused feature vs. multi-milestone architecture), big-picture reuse
        candidates, and `design.org`'s `T1`-`T8` triage verdicts (`TRIGGERED`,
        `SKIPPED` + 1-sentence falsifiable verified fact, `SPIKE NEEDED`) saved
        to `scratch/<slug>-triage.md`.
    -   Draft at Senior/Staff "propose and defend" altitude, tag deferred
        triggered measurements `[UNVERIFIED: ...]`, strip `T1`-`T8`, and omit
        schedules and task lists.
-   Plan:
    -   Inspect the Design document and raw sources for rollout mechanics,
        review or migration bottlenecks, and external dependencies or quota lead
        times.
    -   Align in Gate 1 on milestone slicing (`M1`..`Mn`), headcount and
        allocation, calendar freezes, critical path, and P50-P90 ranges; omit
        architectural debates and per-change tasks, and wait for approval before
        filing child milestone issues.
-   Retro:
    -   Mine primary records first (root issue tree, child issues, tracking
        list, submitted changes, live code/docs, prior docs).
    -   Align in Gate 1 on reconstructed milestone windows, headline outcomes,
        design divergences, still-open child issues, and missing metric or
        effort actuals before drafting.

## Rules and human gates

-   Treat the template and loaded writing guide(s) as canonical for `docmeta`,
    Org syntax, structure, and stage rules: keep and tailor `#+begin_quote`
    below `#+begin_docmeta`, and strip all `#+begin_comment` blocks (plus
    `design.org`'s touchpoint checklist).
-   Dispatch parallel `Reader` subagents (`TypeName: "self"`,
    `Model: "inherit"`, <= 10-process cap; skip `architect`, `reviewer`,
    `planner`, which lack `write_file` access to `scratch/`) to verify raw code,
    schemas, configs, tests, issues, and metrics instead of summaries.
-   Mark missing metrics, quotas, allocations, dates, or choices with
    `[NEEDS HUMAN INPUT: ...]` instead of guessing.
-   Run any approved throwaway spike (`options`/`design`) in an isolated
    `branch` or `share` workspace, discard its code afterward, and carry only
    verified seams and measurements into the draft (and
    `scratch/<slug>-triage.md`).
-   Hold strictly to two human gates: Gate 1 (Alignment Brief before spiking or
    drafting) and Gate 2 (explicit approval before editing the target Org file
    or tracker issues).

## Steps

1.  Read the matched template and writing guide(s) without editing target files.
2.  Ask only for missing context: project hub (`overview.org` or `Overview`
    tab), prior docs, target path, root tracking issue, and stage inputs
    (problem area, options, risks, capacity/freezes, or tracking list/outcomes).
3.  Dispatch parallel `Reader`s to verify the stage recon targets above against
    raw sources.
4.  Gate 1: share a concise Alignment Brief in chat covering the stage items
    above (saving `design` `T1`-`T8` verdicts to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-triage.md`) plus
    readers and approvers, likely skeptic objections or proof expectations, and
    any needed 1:1 pre-clearing; wait for approval.
5.  Batch-draft the full doc to
    `<appDataDir>/brain/<conversation-id>/scratch/<slug>-draft.org` in one pass
    (section-by-section only if requested). Run `lint_prose --profile=<profile>`
    (fallback: `python3 -S -B ~/.config/ai/lint_prose/lint_prose.py`) and fix
    deterministic findings first.
6.  Run one fresh `Critic` (`TypeName: "self"`, `Role: "Critic"`,
    `Model: "inherit"`) with the draft, template, guide(s), and
    `scratch/<slug>-triage.md` (`design`) to check:
    -   Cold skim of openings, headings, and tables (main point, ask, and
        audience clear alone), plus anything that hurts skimmability, hides key
        points, or writes from earlier drafts instead of present truth (for
        example: paragraph walls or table numbers repeated in prose).
    -   Raw-source accuracy, stage bounds, scope banner, cross-section
        repetition, and stage invariants (`design`: `T1`-`T8` omissions,
        unverified skip adjectives, speculative scope, helper-list bloat;
        `plan`: milestone ID and P50-P90 consistency; `retro`: dates,
        divergences, permanent doc updates, and open issue states; output zero
        findings when clean).
7.  Patch real defects, re-run `lint_prose --profile=<profile> --style-as-info`,
    run one strictly subtractive cold pass (cut dead weight only, add zero
    claims/restructuring, `NO_CHANGES` when tight; skip `ai-spec.org`) with the
    loaded guide(s), and present the draft plus open `[NEEDS HUMAN INPUT: ...]`
    / `[UNVERIFIED: ...]` items.
8.  Gate 2: write to the target Org file (or create/update tracker issues on
    `plan`/`retro`) only on explicit approval, and remind the Human Lead to link
    the doc from `overview.org` / `Overview` tab and root tracking issue.
