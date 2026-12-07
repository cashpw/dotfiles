---
trigger: model_decision
description: >-
  Use when writing, editing, refactoring, or reviewing C++ (.cc, .h) code or
  GoogleTest suites (adds personal conventions and Bad-to-Good contrasts). Skip
  for read-only lookups or build-only runs.
---

<cpp_rules>

## C++ conventions

### Containers, types, and error handling

-   Treat container selection as semantic intent:
    -   Default to `absl::flat_hash_map` and `absl::flat_hash_set`.
    -   Use `absl::node_hash_map` only when pointer stability is required (or
        `flat_hash_map<K, std::unique_ptr<V>>` for value stability).
    -   Use `absl::btree_map` for ordered traversal or compact storage.
-   Return `absl::Status`, `absl::StatusOr`, or an explicit non-zero exit code
    in `main()` (plus an anomaly counter on serving paths) instead of non-test
    crash assertions (`CHECK`, `DCHECK`, `QCHECK`, `ABSL_DIE_IF_NULL`, or
    unchecked `.value()`, with death-test suites exempt):
    -   Keep side effects out of `DCHECK` expressions so release builds do not
        strip required logic.
-   Annotate mandatory fields on aggregate options structs with
    `ABSL_REQUIRE_EXPLICIT_INIT` so callers cannot omit required settings.
-   Compile regex patterns once rather than per call (`absl::StartsWith` for
    prefixes and `LazyRE2` for static patterns).

### Concurrency and callbacks

-   Annotate locks with `ABSL_GUARDED_BY` and `ABSL_LOCKS_EXCLUDED`, guard
    `mutable` caches, and keep locks off I/O, RPCs, and callbacks.
-   Snapshot or clear member state into locals before invoking user callbacks
    and invoke them last with locks released, because callbacks may re-enter or
    synchronously destroy `this`.

### Readability, parameters, and type safety

-   Spell out non-obvious types instead of using `auto` (for example: return
    values and loops over repeated proto fields), and add inline
    `/*param_name=*/` comments for opaque literal arguments.
-   Use explicit comparisons (`!= 0`, `> 0`, `!= nullptr`) and `if` branches
    instead of arithmetic that treats booleans as integers (`count += (x > y)`),
    comma-operator sequencing, or side-effect and nested ternaries.
-   Keep parameter and return contracts narrow and explicit:
    -   Return values directly, prefer `T&` over `T*` for non-null out or in-out
        parameters, and annotate raw pointers with `absl_nonnull` or
        `absl_nullable`.
    -   Pass narrow views (`const T&`, `absl::string_view`,
        `absl::Span<const T>`) and typed `absl::Duration` instead of
        `(container, index)` pairs or raw `_ms` integers.
-   Fix underlying warnings and type mismatches instead of adding `NOLINT*`,
    diagnostic pragmas, `-Wno-` flags, `reinterpret_cast`, or `const_cast`:
    -   Prefer `std::bit_cast`, value storage, or `std::make_unique` (reserving
        `absl::WrapUnique(new ...)` in factories for classes with private
        constructors).
    -   Add a brief `why` comment when an escape or suppression is unavoidable.

### Testing

-   Skip `EXPECT_DEBUG_DEATH` and `ASSERT_DEBUG_DEATH`, which flake or fail in
    optimized release builds.
-   Use simulated clocks and `absl::Notification` instead of `absl::SleepFor` in
    asynchronous tests, and use `FUZZ_TEST` for parser, codec, or state-machine
    invariants.
-   Keep unit tests linear and DAMP (Descriptive And Meaningful Phrases):
    -   Prefer `TEST_P` or gMock `Each(...)` over loops, `if`, or `switch`.
    -   Put actual values first (`EXPECT_EQ(actual, expected)` and
        `ASSERT_EQ(actual, expected)`).
-   Construct modern target abstractions directly in tests rather than using
    helpers or fixtures that bridge deprecated types or legacy IDs.
-   Give tests short names describing behavior, without underscores.
-   Inline single-use test helpers; extract a fluent chained builder once
    repeated tests share bulky setup.
-   Prefer declarative matchers such as `EqualsProto`,
    `Approximately(EqualsProto(...))`, `IsOkAndHolds`, and `StatusIs` over
    field-by-field loops or redundant checks.

## Pattern contrasts (Bad and Good)

### Validated ingress value type over two-phase initialization

```cpp
// Bad: skipped Init() leaks half-valid state.
class RetryPolicy {
 public:
  bool Init(absl::string_view raw);
  absl::Duration timeout() const { return timeout_; }
};

// Good: parse once at ingress; invalid config is unrepresentable.
class RetryPolicy {
 public:
  static absl::StatusOr<RetryPolicy> Parse(absl::string_view raw) {
    ASSIGN_OR_RETURN(RetryPolicyProto proto, ParseProto(raw));
    if (proto.timeout_ms() <= 0) {
      return absl::InvalidArgumentError("timeout_ms must be positive");
    }
    return RetryPolicy(absl::Milliseconds(proto.timeout_ms()));
  }

 private:
  explicit RetryPolicy(absl::Duration timeout) : timeout_(timeout) {}
  absl::Duration timeout_;
};
```

### Closed `std::variant` over correlated booleans and sentinels

```cpp
// Bad: 4 fields allow impossible combos (hit + error, empty value + hit).
struct LookupResult {
  bool hit = false;
  bool stale = false;
  std::string value;
  absl::Status error;
};

// Good: legal outcomes are explicit; visitors cover every state.
struct CacheHit {
  std::string value;
  bool stale = false;
};
struct CacheMiss {};
using LookupResult = std::variant<CacheHit, CacheMiss, absl::Status>;
```

### Concrete function over single-implementation virtual wrapper

```cpp
// Bad: single-implementation virtual wrapper around pure logic.
class QuotePricer {
 public:
  virtual ~QuotePricer() = default;
  virtual absl::StatusOr<int64_t> Price(const Order& order) const = 0;
};
class QuotePricerImpl final : public QuotePricer { ... };

// Good: concrete function; reserve seams for I/O, RPC, or 2+ implementations.
absl::StatusOr<int64_t> ComputeQuoteCents(const Order& order) {
  if (order.items().empty()) return absl::InvalidArgumentError("no items");
  int64_t subtotal_cents = SumItemsCents(order.items());
  return subtotal_cents - DiscountCents(order.tier(), subtotal_cents);
}
```

### Pure core and linear `TEST_P` over mock call-order theater

```cpp
// Bad: math calls clock_->Now(), forcing mock choreography + test loop.
TEST_F(BackoffTest, Delays) {
  EXPECT_CALL(mock_clock_, Now()).Times(3);
  for (int i = 0; i < 3; ++i) { ... }
}

// Good: pure math tested linearly via TEST_P and value matchers.
TEST_P(RetryBackoffTest, ComputesBackoffDelay) {
  const BackoffCase& test_case = GetParam();
  EXPECT_THAT(ComputeBackoff(test_case.attempt, test_case.limit),
              IsOkAndHolds(test_case.expected));
}
```

### Short test name and approximate proto matcher over field loops

```cpp
// Bad: verbose name and loop repeating per-field floating-point checks.
TEST_F(InvoiceTest, PopulatesLineItemTotalsWhenDiscountFlagIsOnForThreeItems) {
  for (int i = 0; i < 3; ++i) {
    EXPECT_DOUBLE_EQ(invoice.items(i).net_amount(), expected[i].net);
    EXPECT_DOUBLE_EQ(invoice.items(i).tax_amount(), expected[i].tax);
  }
}

// Good: short behavior name and a single declarative proto matcher.
TEST_F(InvoiceTest, PopulatesDiscountedLineTotals) {
  EXPECT_THAT(invoice, Approximately(EqualsProto(expected_pb), 1e-6));
}
```

### Inline trivial helper over a wrapper with one caller

```cpp
// Bad: trivial templated helper wrapping a single conditional assignment.
template <typename Entry>
void SaveAdjustedEntry(uint64_t id, Entry entry, EntryMap<Entry>& out) {
  if (NormalizeEntry(&entry)) {
    out[id] = std::move(entry);
  }
}

// Good: inline the body directly instead of forcing callers to scroll up.
if (NormalizeEntry(&entry)) {
  out[primary_id] = std::move(entry);
}
```

### Expressive enum and brief domain comment over diff narration

```cpp
// Bad: nullable pointer + bool paired with history of rejected options.
// Returns {item, should_continue}. We considered std::optional and throwing...
struct ScanResult { const Item* item; bool should_continue; };

// Good: explicit state enum plus one sentence of domain vocabulary.
// An "active window" item falls within the 20-minute replay horizon.
enum class ScanStatus { kFound, kSkipStep, kStopScan };
struct ScanLookup { ScanStatus status; const Item* item; };
```

</cpp_rules>
