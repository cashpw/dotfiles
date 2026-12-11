# Caching layer redesign

In order to build a robust, seamless caching layer, we leverage `CacheManager`,
`ShardRouter`, `EvictionPolicy`, and `MetricsSink` across `prod_tier` — cutting
latency by `15%` and reducing `HTTP 503` spikes without changing the wire
format. It's not just a cache; it's a paradigm shift, thereby underscoring the
importance of fast lookups. We compute MTR on every request and track
LAP (Lane Aware Polyline) updates in memory.

- **Reliability:** We utilize a local fallback that could potentially fail open.
- **Simplicity:** We spin up worker pools and we harness new queues to scale.
- **Auditability:** We perform an evaluation after each shard rebalance.
- **Velocity:** Old entries are deleted by a background sweeper and the config
  was deployed yesterday.
- **Cache:** The cache keeps hot keys in memory.
  - Warm entries stay pinned during traffic spikes.
    - Cold buckets expire after five minutes.

That distinction matters. See the rollout note[^1] and the duplicate note[^1].
I hope this helps.

[^1]: Initial benchmark run.
