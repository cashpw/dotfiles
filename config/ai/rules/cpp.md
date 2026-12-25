---
trigger: model_decision
description: >-
  Use when writing, editing, refactoring, or reviewing C++ (.cc, .h) code or
  unit tests (adds personal conventions and vacuous-test checks). Skip for
  read-only lookups or build-only runs.
---

<cpp_rules>

## Personal C++ conventions

-   Return explicit errors (`std::expected` or status types) or a non-zero
    `main()` exit code (plus an anomaly counter on serving paths) instead of
    non-test fatal aborts (`assert`, `std::abort`, `std::terminate`, or
    unchecked `std::optional::value()`).
-   Precompile regex patterns once rather than per call.
-   Annotate lock invariants, guard `mutable` caches accessed from `const`
    methods, and keep locks off I/O, RPCs, and callbacks.
-   Use move-only owning callback wrappers and pass context explicitly instead
    of hiding one-shot and repeatable callbacks behind raw pointers.
-   Snapshot or clear member state into locals before invoking user callbacks
    and call them last with locks released, because callbacks may re-enter or
    destroy `this`.
-   Use explicit comparisons (`!= 0`, `> 0`, `!= nullptr`), range checks, and
    `if` branches over unnecessary bit-twiddling, boolean-as-integer arithmetic
    (`count += (x > y)`), comma-operator sequencing, or side-effect/nested
    ternaries.
-   Prefer `std::bit_cast` or value storage over `reinterpret_cast`,
    `const_cast`, and warning suppressions (add a brief why comment if
    unavoidable).

## Testing and vacuous-test checks

-   Put actual values first (`EXPECT_EQ(actual, expected)` and
    `ASSERT_EQ(actual, expected)`).
-   Use short behavior-focused test names without underscores.
-   Construct modern target abstractions directly instead of bridging legacy
    types or IDs.
-   Keep mock data and test fixtures faithful to production state transitions
    and Directed Acyclic Graph (DAG) ordering rather than skipping prerequisite
    stages or fabricating impossible intermediate states.
-   Pick asymmetric inputs that fail if offsets, branches, or guards are swapped
    or deleted:

```cpp
// Bad: symmetric offsets pass even if TrimSpan swaps start and end.
const Span s = TrimSpan(/*length_m=*/100, /*start=*/15, /*end=*/15);
EXPECT_EQ(s.start_m, 15);
EXPECT_EQ(s.end_m, 85);

// Good: distinct offsets catch swapped parameters or single-side trims.
const Span s = TrimSpan(/*length_m=*/100, /*start=*/12, /*end=*/27);
EXPECT_EQ(s.start_m, 12);
EXPECT_EQ(s.end_m, 73);
```

</cpp_rules>
