# Cache eviction design

The local cache evicts cold entries under memory pressure so tail latency stays
flat during traffic bursts. Because stale keys grow unbounded after a schema
upgrade, the worker may drop older buckets first and could trigger a short
refill spike while warm entries repopulate[^1].

We track Lane Aware Polyline (LAP) lookups over HTTP and expose API metrics for
SLOs in JSON. Once the feature is enabled, the flag is required in every cell
and the cache is configured with a fixed memory cap. Run the test harness and
the fuzz harness before merging any eviction change, and check README.org for
local setup steps.

- Keep cache entries bounded per shard.
  - Evict cold keys before rejecting new writes.

## Comparison

| Policy | Code entry point | Memory cap | Notes |
| :--- | :--- | :--- | :--- |
| LRU | `EvictionPolicy::SelectLru` | 256 MB | Default in `cache_core.cc` |
| Clock | `EvictionPolicy::SelectClock` | 256 MB | Lower lock contention |

```text
This fenced block contains — em-dashes, leverage, robust, and UNKN safely.
```

## Appendix

- Core symbols: `CacheManager`, `ShardRouter`, `EvictionPolicy`, `MetricsSink`

## For agents

- Internal spec pointer and `MAX_RETRY_COUNT` invariants stay under this section.

[^1]: Measured over a 24-hour soak test on staging hardware.
