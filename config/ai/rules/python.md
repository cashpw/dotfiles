---
trigger: model_decision
description: >-
  Use alongside python-readability when writing, editing, refactoring, or
  reviewing Google3 Python (.py) code, tests, or Python BUILD targets (adds
  personal conventions and Bad-to-Good contrasts). Skip for standalone stdlib
  scratch scripts or read-only lookups.
---

<python_rules>

## Google3 Python Conventions

-   Run Google3 Python targets or code importing `google3`, `absl`, or `_pb2`
    protos via `BUILD` rules (`blaze-for-agents`), because bare `python3` lacks
    Blaze runfiles and import paths (stdlib-only inline scratch scripts may use
    `python3 - << 'EOF'`).
-   Use `py_library`, `py_binary`, and `py_test` with `type_checking = True` for
    new targets (`pytype_*` macros are deprecated); keep existing target config.
-   Format with `pyformat`, and prefer `immutabledict` and `frozenset` for
    module constants.
-   Use triple-quoted strings with indented continuation lines or
    `textwrap.dedent` over explicit `\n` joins.
-   Prefer `collections.abc` abstract views (`Sequence`, `Mapping`) in
    parameters and read-only returns.

## Pattern Contrasts (Bad → Good)

### Pure core and cap over interleaved I/O and brittle mocks

```python
# Bad: policy and RPC braided; branch tests need mocks.
def evict_stale(client: StoreClient, now: float) -> list[str]:
  ids = [
      entry.id for entry in client.list()
      if entry.age(now) > entry.ttl and not entry.pinned
  ]
  if ids:
    client.delete_batch(ids[:100])
  return ids[:100]

# Good: pure policy over plain inputs; thin I/O shell calls delete_batch.
def select_evictions(
    entries: Sequence[Entry], now: float, cap: int = 100
) -> Sequence[str]:
  """Returns up to cap stale, unpinned entry IDs eligible for eviction."""
  return [
      entry.id for entry in entries
      if entry.age(now) > entry.ttl and not entry.pinned
  ][:cap]
```

### Split functions over boolean flag creep

```python
# Bad: shared helper grows mode flags for divergent callers.
def fmt(item: Item, *, compact: bool = False, owner: bool = False) -> str:
  if compact:
    return f"{item.id}:{item.name}"
  out = f"{item.id} {item.name}"
  return f"{out} ({item.owner})" if owner else out

# Good: inline and split into focused concrete functions.
def fmt_compact(item: Item) -> str:
  """Formats an item as a compact ID-and-name label."""
  return f"{item.id}:{item.name}"

def fmt_detail(item: Item) -> str:
  """Formats an item with its ID, name, and owner."""
  return f"{item.id} {item.name} ({item.owner})"
```

### Concrete function over single-impl `Protocol`

```python
# Bad: single-impl Protocol and wrapper for pure math.
class ScorePolicy(Protocol):
  def score(self, item: Item) -> float: ...
class DefaultScorePolicy: ...

# Good: plain function; add a Protocol only at an I/O seam or 2+ impls.
def score_item(item: Item) -> float:
  """Computes the freshness-weighted score for an item."""
  return item.weight * item.freshness_ratio
```

</python_rules>
