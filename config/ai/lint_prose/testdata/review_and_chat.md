Done.

Consider renaming `retry_cap` to `max_retries` so the flag name matches the struct field.

Wait until the queue drains before closing the socket, otherwise the final batch
drops silently.

- Keep `timeout_ms` bounded below 30 seconds.
- Add a regression test for the empty-batch case.

```python
# Fenced suggestion — leverage teh helper safely here.
def drain_queue(max_retries: int) -> None:
  return None
```

LGTM once the timeout bound test is in place.
