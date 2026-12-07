---
trigger: model_decision
description: >-
  Use when designing, evolving, or critiquing shared APIs, schemas, wire
  contracts, or core data structures and concrete before/after prototypes help
  anchor trade-offs. Hand off general design and storage rules to
  design-and-architecture.md and data-and-concurrency.md. Skip for localized
  edits, routine leaf code, or pure formatting/style reviews.
---

<api_and_data_exemplars>

## Evolution lessons

### Type, wire, and callback pitfalls

-   Keep shared types opaque with explicit presence:
    -   Exposing struct layout or overloading `0` and `""` calcifies layout,
        drops zero overrides on merge, and conflates `0` with `UNKNOWN` during
        outages.
-   Use stable tags or IDs on the wire and extend core generated types through
    separate targets:
    -   Putting source names (`full_name()`) on the wire breaks clients on
        rename, and splicing stubs into core generated files pulls thousands of
        dependencies.
-   Audit callers, cut optional speedbumps, and treat `_light` forks as bloat
    alarms:
    -   Adding optional knobs and micro-performance hooks swells headers until
        callers fork `_light` copies.
-   Use `absl::AnyInvocable` for callbacks and pass context explicitly:
    -   Hiding one-shot and repeatable callbacks behind one raw pointer that
        captures context loses ownership checks and wastes CPU.

### Architecture and storage pitfalls

-   Split graph entity IDs or handles from mutable capability:
    -   Giving entities raw pointers to neighbors and roots allows ambient
        mutation that blocks multithreading and forces `const_cast`.
-   Derive views one-way and layer orchestration above ("Build Above, Not
    Between"):
    -   Placing one bidirectional solver between heterogeneous domains stalls
        teams on divergent invariants.
-   Migrate data at rest, mint external IDs paired with Read ACLs, and refuse
    untyped string bags:
    -   Read-time DAO `if`-shims break batch, export, and deletion readers.
    -   Exposing database row IDs calcifies storage keys.
    -   Accepting untyped string bags turns opaque strings into hidden control
        flow.
-   Gate unrelated migrations with independent temporary booleans:
    -   Sharing one monolithic `protocol_version` enum lets a single rollback
        block later changes.

## Before-and-after contrasts

### Collaborators in constructor vs. per-call work

```cpp
// Bad: per-call date_range in constructor forces a new object per call.
class ReportGenerator {
 public:
  ReportGenerator(Database* absl_nonnull database, DateRange date_range);
  absl::StatusOr<Report> Generate() const;
};
// Good: collaborators in constructor, per-call work on method.
class ReportGenerator {
 public:
  ReportGenerator(Database* absl_nonnull database,
                  Formatter* absl_nonnull formatter);
  absl::StatusOr<Report> Generate(DateRange date_range) const;
};
```

### Core domain noun over narrow feature or bag

```cpp
// Bad: mirrors today's ask or invites unrelated cargo.
absl::Status DeliverPizza(absl::Span<const Pizza> pizzas);
absl::Status Deliver(const DeliveryList& arbitrary_items);
// Good: models the slow-moving core domain noun.
absl::Status Deliver(const FoodOrder& order);
```

### Chained access (Hide Delegate vs. Remove Middleman)

```cpp
// Bad: caller reaches through user to wire account and config.
SendMail(user.account().mailbox(), user.email_config(), message);
// Good (Hide Delegate): coherent coordinator owns action.
user.SendMail(message);
// Good (Remove Middleman): holder adds no logic; pass owners.
SendMail(mailbox, email_config, message);
```

### Hostile re-entrant callback safety

```cpp
// Bad: callback may re-enter or delete `this` before cleanup.
void Notifier::Fire() {
  if (listener_ != nullptr) {
    listener_();
    listener_ = nullptr;  // Potential use-after-free.
  }
}
// Good: move to local first; invoke last (locks released).
void Notifier::Fire() {
  absl::AnyInvocable<void() &&> listener = std::move(listener_);
  listener_ = nullptr;
  if (listener != nullptr) std::move(listener)();
}
```

### Single-owner fields, output-only state, verb RPC, and `oneof`

```protobuf
// Bad: mutable state, default collision, boolean soup.
message Book {
  string state = 1;          // Client and server mutate.
  int32 retention_days = 2;  // Clobbered by default.
  bool filter_by_author = 3;
  bool filter_by_tag = 4;
}
// Good: single-owner fields, output-only state, verb RPC, oneof.
message Book {
  enum State { STATE_UNSPECIFIED = 0; STATE_DRAFT = 1; STATE_PUBLISHED = 2; }
  State state = 1 [(google.api.field_behavior) = OUTPUT_ONLY];
  int32 requested_retention_days = 2;
  int32 effective_retention_days = 3
      [(google.api.field_behavior) = OUTPUT_ONLY];
  bool reconciling = 4 [(google.api.field_behavior) = OUTPUT_ONLY];
}
message BookFilter {
  oneof criterion { string author = 1; string tag = 2; }
}
// Transition via verb RPC (PublishBook returns FAILED_PRECONDITION).
```

### Honest name and narrowed return over silent no-op

```cpp
// Bad: hides silent no-op when source lacks language.
void CopyLanguage(const Request& source, Response& destination) {
  if (source.has_language()) destination.set_language(source.language());
}
// Good: honest lookup with explicit presence; caller mutates.
std::optional<std::string> FindLanguage(const Request& request) {
  if (!request.has_language()) return std::nullopt;
  return request.language();
}
```

</api_and_data_exemplars>
