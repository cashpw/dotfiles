---
trigger: model_decision
description: >-
  Use when writing, editing, or reviewing Python (.py) code or tests (personal
  conventions and vacuous-test checks). Skip for stdlib scratch scripts or
  read-only lookups.
---

<python_rules>

## Personal Python conventions

-   Use `collections.abc` views (`Sequence`, `Mapping`, `Set`) in signatures and
    immutable constants (`MappingProxyType`/`immutabledict`, `frozenset`).
-   Check key presence (`key in d`) and `is None` over
    `bool(d.get('enabled', False))` (`bool('false')` is `True`) or `or` defaults
    (conflates `[]` with `None`):

```python
# Bad: hides missing key; bool('false') is True; 'or' conflates []/None.
enabled = bool(payload.get('enabled', False))
profiles = payload.get('profiles') or ('default',)

# Good: explicit key presence, type check, and 'is None'.
if 'enabled' not in payload or not isinstance(payload['enabled'], bool):
  raise ValueError('enabled must be bool')
raw = payload.get('profiles')
profiles = ('default',) if raw is None else tuple(raw)
```

## Vacuous-test check

Wrap dynamic loops in `with self.subTest(...):`; pick inputs that fail if the
guard is deleted (avoid `all(...)` on empty outputs):

```python
# Bad: filter leaves 1 item; all([]) is True.
got = select_recent(('a', 'b'), keep=frozenset({'a'}), max_items=1)
self.assertTrue(all(x == 'a' for x in got))

# Good: 2 items pass so deleting max_items=1 fails.
got = select_recent(('a', 'b', 'c'), keep=frozenset({'a', 'b'}), max_items=1)
self.assertSequenceEqual(got, ('a',))
```

</python_rules>
