---
trigger: model_decision
description: >-
  Use when designing, evolving, or critiquing shared APIs, schemas,
  wire contracts, or core data structures and concrete before/after
  prototypes help anchor trade-offs. Hand off general design and
  storage rules to design-and-architecture.md and
  data-and-concurrency.md. Skip for localized edits, routine leaf code,
  or pure formatting/style reviews.
---

<api_and_data_exemplars>

## Evolution Scars (Temptation → Failure → Move)

1.  **Layout or zero-as-absent**: Expose struct layout or equate absent/unknown
    with `0`/`""` → layout calcifies, merges drop zero overrides, outages equate
    `0` with `UNKNOWN` → keep shared types opaque with explicit presence.
2.  **Wire names and spliced codegen**: Put source names (`full_name()`) on
    wires or splice stubs into core generated files → renames break wires and
    pull thousands of deps → use stable tags/IDs and extend via separate
    targets.
3.  **Option creep and `_light` forks**: Add "optional" knobs and micro-perf
    hooks → headers swell 10x until callers fork `_light` → audit callers, cut
    optional speedbumps, treat `_light` forks as bloat alarms.
4.  **Raw callbacks and ambient context**: Hide one-shot and repeatable
    callbacks behind one raw pointer capturing context → lost ownership checks
    and fleet CPU burn → use `absl::AnyInvocable` and explicit context.
5.  **Identity conflated with capability**: Give graph entities raw pointers to
    neighbors and root → ambient mutation blocks multithreading and forces
    `const_cast` → split entity ID/handle from mutable capability.
6.  **Central solver vs. derived views**: Put one bidirectional solver between
    heterogeneous domains → divergent invariants stall teams → derive views
    one-way and layer orchestration above ("Build Above, Not Between").
7.  **DAO shims, DB IDs, and string bags**: Add read-time DAO `if`-shims, expose
    DB row IDs, add string bags → batch/export/deletion readers break, keys
    calcify, bags become control flow → migrate at rest, mint external IDs +
    Read ACLs, refuse untyped bags.
8.  **Monolithic `protocol_version`**: Gate unrelated changes on one enum → one
    rollback blocks later migrations → use independent temporary booleans.

## Before/After Contrasts (Bad → Good)

### Collaborators in ctor vs. per-call work

```cpp
// Bad: per-call date_range in ctor forces new object per call.
class ReportGenerator {
 public:
  ReportGenerator(Database* absl_nonnull database, DateRange date_range);
  absl::StatusOr<Report> Generate() const;
};
// Good: collaborators in ctor; per-call work on method.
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
    listener_ = nullptr;  // Potential UAF.
  }
}
// Good: move to local first; invoke last (locks released).
void Notifier::Fire() {
  absl::AnyInvocable<void() &&> listener = std::move(listener_);
  listener_ = nullptr;
  if (listener != nullptr) std::move(listener)();
}
```

### Single-owner fields, output-only state, verb RPC, `oneof`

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
// Transition via verb RPC (PublishBook -> FAILED_PRECONDITION).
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
