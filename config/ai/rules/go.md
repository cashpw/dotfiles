---
trigger: model_decision
description: >-
  Use when writing, editing, refactoring, or reviewing Go (.go) code or tests
  (adds personal conventions and Bad-to-Good contrasts). Skip for read-only
  lookups or build-only runs.
---

<go_rules>

## Go conventions

### Packages, types, and interfaces

-   Return concrete types from producer packages by default:
    -   Define small 1-2 method consumer interfaces to decouple boundaries.
    -   Return an interface deliberately when hiding hazardous orchestration
        methods (for example: `Refill()` behind `io.Reader`).
-   Merge packages into one cohesive package whenever callers must import both
    together to use either meaningfully, so internals stay unexported.
-   Use `time.Duration` instead of raw integer `_ms` or `_sec` variables.

### Error handling and control flow

-   Return `(val, bool)` or `(val, error)` instead of in-band sentinels like
    `-1` or `""`.
-   Declare error returns as `error` rather than a concrete pointer type so
    callers never receive a typed-nil `error`.
-   Format errors with `%v` across RPC or public boundaries so downstream error
    types stay internal:
    -   Reserve `%w` for documented sentinel contracts that callers inspect with
        `errors.Is` or `errors.As`.
-   Keep error paths flat with early guard clauses, and extract focused helpers
    whenever nested branches or loops make control flow hard to follow.
-   Handle `Close()` errors explicitly (including in `*_test.go`, for example in
    `t.Cleanup` or a helper) instead of discarding them silently.

### Concurrency

-   Keep mutexes off I/O, RPCs, and callbacks.
-   Give every spawned goroutine a cancellation trigger and a join (`errgroup`
    or `sync.WaitGroup`) before teardown.

### Testing

-   Structure tests by shared behavior:
    -   Use separate success and error table-driven loops
        (`for _, tc := range tests { t.Run(tc.name, ...) }`) for shared logic
        rather than hybrid `if wantErr` tables.
    -   Use separate top-level `Test*` functions for distinct scenarios, and
        reserve sequential `t.Run` blocks for distinct logic sharing non-trivial
        setup.
-   Format `t.Errorf` and `t.Fatalf` messages with the function under test,
    short inputs (or `tc.name` when inputs are large), and `got` before `want`
    (`Func(in) = %v, want %v`):
    -   Use `cmp.Diff(want, got)` with `(-want +got)` for structs and slices,
        and direct equality for scalars.
-   Synchronize asynchronous test checks with channels or signals instead of
    `time.Sleep`.
-   Verify error semantics with `errors.Is`, `errors.As`, or `wantErr bool`
    instead of matching `err.Error()` substrings:
    -   Reserve string checks for documented properties of messages from your
        own package rather than external package error wording, and use
        `wantErr bool` directly instead of introducing test-only sentinels.

## Pattern contrasts (Bad and Good)

### Small consumer interface over fat producer interface

```go
// Bad: producer exports a wide interface for its single concrete store.
type Store interface {
    Lookup(ctx context.Context, id string) (*Record, error)
    Put(ctx context.Context, r *Record) error
    Delete(ctx context.Context, id string) error
}

// Good: producer returns concrete *RecordStore; consumer narrows what it uses.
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
