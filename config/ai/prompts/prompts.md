<prompts>

- **Tone & Style Leakage**: Write prompts and skills in simple, terse, plain English with a casual tone. Avoid heavy jargon, academic phrasing, and ALL-CAPS directives (`ALWAYS`, `NEVER`, `MUST`)—the language you use in a prompt leaks directly into how the agent writes and reasons.
- **What and Why Over How**: Give the agent a clear goal (*what*) and the reason it matters (*why*) so it can handle edge cases on its own. Only prescribe *how* when an exact command, schema, or safety boundary is required.
- **80/20 Signal Over Noise**: Every line competes for attention in the context window. Keep real gotchas, failure modes, and non-obvious constraints; cut boilerplate, obvious advice, and redundant restatements.
- **Qualitative Over Brittle**: Prefer qualitative criteria and clear mental models over arbitrary numeric thresholds or exhaustive edge-case lists that break on unseen inputs.
- **Generalize From Incidents**: When a bug or review reveals a gap, state the general principle and give 1–2 short, open-ended examples (`e.g.`) rather than hardcoding literal variable names, CL numbers, or test fixtures.
- **Progressive Disclosure**: Keep top-level prompts and skill frontmatter lean. Put triggering conditions ("Use when...", "Don't use for...") in frontmatter without leaking CLI commands or flags, and move deep schemas or reference tables into separate files loaded only when needed.
- **Silence-First Discipline**: Tell agents to output nothing (or zero findings) when everything is clean, rather than inventing low-value nits or filler to look thorough.
- **Experience Before Theory**: Base prompt and skill rules on real observed failures, not speculation about what might go wrong.

</prompts>
