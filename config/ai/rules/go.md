---
trigger: model_decision
description: >-
  Use alongside go-readability when writing, editing, refactoring, or reviewing
  Google3 Go (.go) code, tests, or Go BUILD targets (adds personal conventions
  and Bad-to-Good contrasts). Skip for read-only lookups or build-only runs.
---

<go_rules>

## Google3 Go Conventions

-   Follow go/go-style and manage Go `BUILD` dependencies with `glaze <pkg>`.
-   Import `"google3/base/go/flag"` instead of stdlib `"flag"`.
-   Return concrete types from producer packages by default (defining small
    1-to-2 method consumer interfaces to decouple boundaries), returning an
    interface deliberately when hiding hazardous orchestration methods (e.g.,
    `Refill()` behind `io.Reader`).
-   If callers must import two packages together to use either meaningfully,
    merge them into one cohesive package so internals stay unexported.
-   Avoid in-band sentinel returns like `-1` or `""` (return `(val, bool)` or
    `(val, error)` instead), and declare error returns as `error`, not a
    concrete pointer type, so callers never receive a typed-nil `error`.
-   Use `time.Duration` over raw integer `_ms` or `_sec` variables.
-   Format errors with `%v` across RPC or public boundaries so downstream error
    types stay internal; reserve `%w` for documented sentinel contracts callers
    inspect with `errors.Is` or `errors.As`.
-   Keep error paths flat with early guard clauses.
-   Keep Go functions under cognitive complexity 15 by extracting focused
    helpers rather than deeply nesting branches or loops.
-   Handle `Close()` errors explicitly (including in `*_test.go`, e.g., in
    `t.Cleanup` or a helper) instead of discarding them silently.
-   Keep mutexes off I/O, RPCs, and callbacks, and ensure every spawned
    goroutine has a cancellation trigger and join (`errgroup` or
    `sync.WaitGroup`) before teardown.
-   Structure tests by shared behavior: use separate success and error
    table-driven loops (`for _, tc := range tests { t.Run(tc.name, ...) }`) for
    shared logic (avoiding hybrid `if wantErr` tables) and separate top-level
    `Test*` functions for distinct scenarios, reserving sequential `t.Run`
    blocks for distinct logic sharing non-trivial setup.
-   Format `t.Errorf` and `t.Fatalf` messages with the function under test,
    short inputs (or `tc.name` when inputs are large), and `got` before `want`
    (`Func(in) = %v, want %v`); use `cmp.Diff(want, got)` with `(-want +got)`
    for structs and slices, and direct equality for scalars.
-   Sync async test checks with channels or signals instead of `time.Sleep`.
-   Verify error semantics with `errors.Is`, `errors.As`, or `wantErr bool`
    instead of matching `err.Error()` substrings; skip matching external package
    error wording, reserve string checks for documented own-package message
    properties, and skip test-only sentinels when `wantErr bool` suffices.

## Pattern Contrasts (Bad → Good)

### Small consumer interface over fat producer interface

```go
// Bad: producer exports a wide interface for its single concrete store.
type Store interface {
    Lookup(ctx context.Context, id string) (*Record, error)
    Put(ctx context.Context, r *Record) error
    Delete(ctx context.Context, id string) error
}

// Good: producer returns concrete *SpannerStore; consumer narrows what it uses.
type recordReader interface {
    Lookup(ctx context.Context, id string) (*Record, error)
}
```

### Own canonical RPC error contracts over blind downstream forwarding

```go
// Bad: leaks internal storage error via %w across RPC boundary, breaking retries.
rec, err := s.Lookup(ctx, id)
if err != nil {
    return nil, fmt.Errorf("looking up record %q: %w", id, err)
}

// Good: map domain errors explicitly; hide internal storage details with %v.
rec, err := s.Lookup(ctx, id)
if errors.Is(err, store.ErrNotFound) {
    return nil, status.Errorf(codes.NotFound, "record %q not found", id)
}
if err != nil {
    return nil, status.Errorf(codes.Internal, "looking up record %q: %v", id, err)
}
```

### Bounded `errgroup` with `ctx` cancellation over unbounded goroutine fan-out

```go
// Bad: unbounded fan-out over caller slice ignores ctx and drops errors.
for _, id := range ids {
    go func(id string) { _ = fetch(ctx, id) }(id)
}

// Good: cap concurrency, propagate cancellation, and return first error.
g, gctx := errgroup.WithContext(ctx)
g.SetLimit(maxConcurrency)
for _, id := range ids {
    g.Go(func() error { return fetch(gctx, id) })
}
if err := g.Wait(); err != nil {
    return err
}
```

### Split table tests with `got`-before-`want` and `errors.Is` over hybrid or sequential `t.Run`

```go
// Bad: sequential t.Run (or hybrid if wantErr), want-before-got, and error text check.
func TestParsePort(t *testing.T) {
    t.Run("valid", func(t *testing.T) {
        got, err := ParsePort("8080")
        if err != nil || got != 8080 {
            t.Fatalf("expected 8080, got %d (err=%v)", got, err)
        }
    })
    t.Run("out of range", func(t *testing.T) {
        _, err := ParsePort("70000")
        if err == nil || !strings.Contains(err.Error(), "out of range") {
            t.Fatalf("expected out of range error, got %v", err)
        }
    })
}

// Good: split success/error tables, Func(in) = got, want, and errors.Is.
func TestParsePort(t *testing.T) {
    tests := []struct {
        name string
        raw  string
        want int
    }{
        {name: "http_alt", raw: "8080", want: 8080},
        {name: "max_port", raw: "65535", want: 65535},
    }
    for _, tc := range tests {
        t.Run(tc.name, func(t *testing.T) {
            got, err := ParsePort(tc.raw)
            if err != nil {
                t.Fatalf("ParsePort(%q) err = %v, want nil", tc.raw, err)
            }
            if got != tc.want {
                t.Errorf("ParsePort(%q) = %d, want %d", tc.raw, got, tc.want)
            }
        })
    }
}

func TestParsePort_Errors(t *testing.T) {
    tests := []struct {
        name    string
        raw     string
        wantErr error
    }{
        {name: "out_of_range", raw: "70000", wantErr: ErrPortRange},
        {name: "non_numeric", raw: "abc", wantErr: ErrPortSyntax},
    }
    for _, tc := range tests {
        t.Run(tc.name, func(t *testing.T) {
            if _, err := ParsePort(tc.raw); !errors.Is(err, tc.wantErr) {
                t.Errorf("ParsePort(%q) err = %v, want %v", tc.raw, err, tc.wantErr)
            }
        })
    }
}
```

</go_rules>
