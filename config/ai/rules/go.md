---
trigger: model_decision
description: >-
  Use when writing, editing, refactoring, or reviewing Go (.go) code or tests
  (adds personal conventions and vacuous-test checks). Skip for read-only
  lookups or build-only runs.
---

<go_rules>

## Personal Go conventions

-   Return concrete types by default; return an interface deliberately when
    hiding hazardous orchestration methods (for example: `Refill()` behind
    `io.Reader`).
-   Handle `Close()` errors explicitly (including in `*_test.go`, via
    `t.Cleanup` or a helper) rather than discarding them silently.
-   Format `t.Errorf`/`t.Fatalf` with `got` before `want`
    (`Func(in) = %v, want %v`) and `cmp.Diff(want, got)` with `(-want +got)` for
    structs and slices.
-   Use `wantErr bool` directly over test-only sentinel errors; reserve
    `err.Error()` substring checks for documented messages from your own
    package.

## Vacuous-test check

Pick inputs that fail if the guard under test is removed:

```go
// Bad: one oversized file in dirA passes even if totalBytes resets before dirB.
if err := StageDirs([]int{150}, []int{10}, 100); !errors.Is(err, ErrTooLarge) {
    t.Errorf("StageDirs([150], [10], 100) err = %v, want %v", err, ErrTooLarge)
}

// Good: each dir fits alone; only the combined total triggers ErrTooLarge.
if err := StageDirs([]int{60}, []int{60}, 100); !errors.Is(err, ErrTooLarge) {
    t.Errorf("StageDirs([60], [60], 100) err = %v, want %v", err, ErrTooLarge)
}
```

</go_rules>
