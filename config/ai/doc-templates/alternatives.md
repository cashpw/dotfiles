# [Project name]: Solution alternatives

> Keep this document concise and scannable in one sitting. Use it to align
> stakeholders on a high-level technical direction before writing a detailed
> Design document. Because readers rarely click through a chain of prior
> documents, make this document self-contained: briefly summarize the problem
> upfront, highlight any requirements that changed since the Problem statement,
> and compare high-level system boundaries rather than low-level code schemas.
> Delete the prompt blockquotes as you write.

-   Author(s): @author
-   Approvers: @approver-1, @approver-2
-   Impacted partner teams: [Team names, or "None"]
-   Status: `draft` | `review` | `current` | `needs update` | `obsolete`
-   Project hub: [README.md](README.md) *(omit if standalone; link all active
    project docs from the hub)*
-   Tracking issue: `<issue-id>` *(link this doc in the root issue description
    so all project docs are discoverable in one place)*
-   Last updated: YYYY-MM-DD

## 1. Context and requirements

### 1.1. Problem summary

> Summarize what is broken, slow, or missing today, why it matters, and the
> required outcome in a short paragraph, then link to the Problem statement.

For full background and problem details, see the
[Problem statement](link-to-problem-statement).

### 1.2. Solution requirements and updates

> List the key criteria and hard limits (Definition of done, SLO targets, QPS or
> hardware quotas, and privacy rules) that differentiate the candidate options
> below. Explicitly call out any requirements or constraints added, modified, or
> removed since the Problem statement.

## 2. Comparison

> Compare the candidate approaches across the differentiating criteria from
> Section 1.2, steady-state resource cost, engineering effort (`P50`-`P90`), and
> cross-team coupling. Include a minimalist or extend-existing option and
> `Status quo / Do nothing` (or a non-engineering workaround) when relevant, and
> omit rows where all options perform identically.

<!-- mdformat off(reason: standard GFM table rendering) -->

Criterion / requirement | (Recommended) [Approach name] | [Alternative name] | [Alternative name / Status quo]
:---------------------- | :---------------------------- | :----------------- | :------------------------------
[Key requirement 1] | <How it meets/misses> | <How it meets/misses> | <How it meets/misses>
[Key constraint / SLO] | <Impact> | <Impact> | <Impact>
Steady-state resource / quota cost | <Compute, storage, or quota impact> | <Compute, storage, or quota impact> | <Compute, storage, or quota impact>
Partner team coupling | <None / Low / High> | <None / Low / High> | <None / Low / High>
Estimated effort (`P50`-`P90`) | <e.g., 3w - 5w> | <e.g., 6w - 10w> | <e.g., 0w (or ongoing toil)>

<!-- mdformat on -->

## 3. Recommended solution: [Descriptive approach name]

### 3.1. High-level approach

> Describe the high-level architecture, component boundaries, and data flow in
> 1-2 short paragraphs of plain prose (omit diagrams by default; ask the reader
> first with a single-sentence reason only if a diagram materially clarifies
> complex boundaries). Include any prototype results, benchmark numbers, or
> throwaway spikes specific to this option (or link to Section 5.1 if shared
> across options).

### 3.2. Why we recommend this solution

> Explain why this approach beats the alternatives in Section 4, how it meets
> the requirements in Section 1.2, and the primary trade-offs or risks we accept
> by choosing it.

## 4. Rejected alternatives

### 4.1. [Descriptive alternative name, e.g., Extend existing system X]

> Present the strongest version of this alternative at the same level of detail
> as the recommended solution. Summarize its pros, cons, and prototype or
> capacity findings against Section 1.2, and state the specific dealbreaker or
> trade-off that ruled it out.

### 4.2. [Descriptive alternative name]

> Describe how this approach works, its empirical trade-offs, and why it was
> rejected in favor of Section 3.

## 5. Shared findings and deferred scope

### 5.1. Shared empirical findings and prototypes

> Detail any baseline measurements, system investigations, capacity math, or
> throwaway prototypes that apply to more than one option above. Delete this
> subsection if all evidence is specific to individual options.

### 5.2. Questions deferred to the design document

> List lower-level implementation questions (such as exact API or RPC field
> names, retry tuning, or rollout steps) that do not affect which high-level
> approach wins and will be resolved in the Design document.
