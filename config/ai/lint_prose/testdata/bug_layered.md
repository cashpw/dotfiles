Retries stall when `RetryQueue` drains `WorkerPool` after an `HTTP 503` burst,
so clients leverage teh fallback path and hit a error rate spike.

Track MTR drops before enabling the rollout flag[^1].

<details>

<summary>Reproduction and implementation pointers</summary>

- Inspect `RetryQueue`, `WorkerPool`, `ShardCache`, and `EvictionLoop`.
- Capture LAP trace counts during the five-minute soak window.
- Confirm the drain loop exits cleanly after two retry cycles.

```bash
./run_soak --workers=4 --duration=300s
```

</details>

[^1]: Observed during overnight staging runs.
