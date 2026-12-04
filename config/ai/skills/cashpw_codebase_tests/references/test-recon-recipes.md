# Test Suite Recon Recipes

Run these read-only commands during Wave-1 test recon alongside the shared
recon recipes
(`~/.config/ai/skills/cashpw_codebase_map/references/recon-recipes.md`, which
already cover Piper churn, rollback/revert CL search, and base
`kind("(.*_test|test_suite) rule", ...)` target lists). Normalize `{target_dir}`
to a Google3-relative path with no leading `//` or `google3/` and no trailing
`/`.

## 1. Blaze Test Tags, Sizes, and Fan-In

Confirm a `BUILD` file exists in or above `{target_dir}` before running Blaze
queries. Run Blaze queries serially in one workspace to avoid Blaze client lock
stalls, pass `--keep_going` on `//...` subtrees, and inspect the parsed JSON
envelope per the shared recon recipes. Note that `attr("tags", ".+", ...)`
matches empty `"[]"`, so always match explicit tag names or `[A-Za-z0-9_-]`.

```bash
# 1. Tests with silent exclusion, local/serial, external, sanitizer-skip, or flaky tags:
blaze-for-agents query --keep_going \
  'let t = kind(".*_test rule", //{target_dir}/...) in attr("tags", "(\\[|, )(manual|notap|norapid|local|exclusive|flaky|external|requires-net:external|notsan|noasan|nomsan|nosan|noubsan|nozapfhahn)(\\]|,)", $t)'

# 2. Tests setting flaky = True (or 1) directly on the rule:
blaze-for-agents query --keep_going \
  'let t = kind(".*_test rule", //{target_dir}/...) in attr("flaky", "true|1", $t)'

# 3. Heavy runtime tier (effective timeout long/eternal >= 900s, excluding manual):
blaze-for-agents query --keep_going \
  'let t = kind(".*_test rule", //{target_dir}/...) except attr("tags", "(\\[|, )manual(\\]|,)", //{target_dir}/...) in attr("timeout", "long|eternal", $t)'

# 4. Large or enormous test rules:
blaze-for-agents query --keep_going \
  'let t = kind(".*_test rule", //{target_dir}/...) in attr("size", "large|enormous", $t)'

# 5. Full resolved rule definition (deps, data, tags, shard_count, macro output):
blaze-for-agents query --keep_going \
  --output=build '//{target_dir}:{test_target}'

# 6. Direct outbound dependencies of a heavy test (excluding implicit toolchain deps):
blaze-for-agents query --keep_going \
  --noimplicit_deps 'deps(//{target_dir}:{test_target}, 1)'
```

Fast static `cs` fallback when scanning `BUILD` files without running Blaze
(keep alternation unquoted in `cs` because quoting turns regex alternation into
a literal phrase search, and swap `--corpus=google3` for
`--corpus=local --local` when checking uncommitted CitC edits):

```bash
cs --tool_tag=JETSKI --format=agent --color=never --nostats --corpus=google3 \
  --experimental --max_num_results=30 -- \
  'f:^//depot/google3/{target_dir}/.*BUILD$ (tags|flaky).*(manual|notap|norapid|local|exclusive|flaky|external|notsan|noasan|nomsan|nosan|noubsan|nozapfhahn|True)'
```

## 2. TAP Blueprint Inclusion and CI Health

Search the default Code Search corpus (omitting `--corpus=google3` so configs
are included, and excluding `experimental/` personal copies) to find covering
blueprints (such as `*.blueprint` and `blueprint.textproto` snapshots). If
`{target_dir}` returns zero matches, walk up to its parent directory prefix
(e.g., `pkg/shared`).

```bash
cs --tool_tag=JETSKI --format=agent --color=never --nostats --experimental \
  --max_num_results=15 -- \
  'f:(\.blueprint$|blueprint\.textproto$) -f:^//depot/google3/experimental/ "{target_dir_or_parent}"'
```

Read matched blueprints for `test_patterns` (especially `-//...` exclusions),
`test_tag_filter`, `on_demand` nightly flags, and sanitizer units, then query
the discovered `{tap_project_id}`:

```bash
# Current TAP project status (PASSING/FAILING/BROKEN) and last green CL (filter with jq to avoid 22+ KB/project dumps):
tap-for-agents get-project-status \
  --project_id={tap_project_id} \
  | jq '.project_statuses[] | {project_id, status, status_string, last_green_cl: .last_green.cl, last_green_time: .last_green.submit_time, last_finished_cl: .last_finished.cl, all_results_available}'

# Targets currently failing at HEAD (filter with jq to skip large passing lists):
tap-for-agents culpritfinder get-build-cop-status \
  --project_id={tap_project_id} \
  | jq '{project_id, passing_groups: (.passing_target_groups | length), nonpassing_target_groups}'

# Recent CI postsubmit cycles (supports --project_type=TAP|GUITAR|GUITAR_V3|KOKORO):
test-fusion-for-agents get-postsubmit-history \
  '{ci_project_name}' --project_type=TAP --page_size=10
```

## 3. Flakes, Build-vs-Run Timing, and Memory/Input Footprint

Query flake-tracker stability data via `flakes-cli` (see the installed `flakes`
skill for extra flags). Pass targets positionally (never `--target`). Empty
`score` `[]` means no recent flaky runs were recorded; empty `counts` `[]`
alongside active TAP enrollment means zero flakes observed with an `Unverified`
recent mainline sample count (common on zero-churn targets pruned by TAP).

```bash
# Flakiest targets across a TAP project (run batch query before single targets):
flakes-cli target-list tap-project {tap_project_id} \
  --by_score --output_records_limit=20

# Top recurring flake failure clusters in a TAP project:
flakes-cli clusters \
  --tap_project={tap_project_id} --output_records_limit=10

# Per-target HMM score and execution counts across build configs (opt, tsan, arm):
flakes-cli score //{target_dir}:{test_target}
flakes-cli counts //{target_dir}:{test_target}
```

Use the CI `sponge` CLI (never bare system `moreutils` `sponge`, which blocks
on stdin). Sort `get-target-history` and `sponge postsubmit` output by
`start_time` or `cl` before picking a `{sponge_uuid}`, and check
`invocation.invocationAttributes.labels` to confirm whether the invocation came
from mainline TAP or a multi-target Rapid release build:

```bash
# Recent postsubmit runs with Sponge invocation UUIDs:
tap-for-agents culpritfinder get-target-history \
  --target="//{target_dir}:{test_target}" --limit=10

# Alternative TSS postsubmit lookup (returns empty results[] if unindexed):
sponge postsubmit \
  --target=//{target_dir}:{test_target} --limit=5 --json

# Separate build/link duration from actual test execution duration with invocation and config context:
sponge export \
  --invocation_id={sponge_uuid} --target=//{target_dir}:{test_target} \
  --field_mask="invocation.timing,invocation.invocationAttributes.labels,configurations.configurationAttributes,actions.id,actions.timing"

# Inspect peak memory usage and input file stats (flags heavy testdata fan-in):
sponge status \
  --invocation_id={sponge_uuid} --target=//{target_dir}:{test_target} \
  --output_memory_usage --json
```

**Graceful `Unverified` degradation**: For targets outside TAP or Rapid (e.g.,
experimental packages, manual-only rules, or Guitar-only suites),
`tap-for-agents culpritfinder get-target-history` exits `1`
(`NotFoundException: No executions found`) and `sponge postsubmit` returns
`results: []`. Record CI flake and timing metrics as `Unverified` with that
reason rather than guessing.

## 4. Bug-Escape Diffstats and Static Smell Scans

Pull recent bug-fix and revert CLs using the `critique readonly search` recipe
in shared recon recipes
(`~/.config/ai/skills/cashpw_codebase_map/references/recon-recipes.md`, drop
`from_ts:-180d` while keeping `--limit=25` on zero-churn targets so older
creation and bug-fix CLs still surface), then inspect each candidate CL's
diffstat to verify whether it touched a test:

```bash
critique readonly diff \
  --cl={cl_number} --stat
```

Scan `{target_dir}` for non-deterministic test primitives, skipped tests, and
golden or replay update scripts (swap `--corpus=google3` for
`--corpus=local --local` when auditing uncommitted CitC edits):

```bash
# Non-deterministic waits, wall clocks, or unseeded RNG in test files:
cs --tool_tag=JETSKI --format=agent --color=never --nostats --corpus=google3 \
  --experimental --max_num_results=25 -- \
  'f:^//depot/google3/{target_dir}/.*_test\.(cc|go|py|java|ts)$ (SleepFor|time\.Sleep|time\.sleep|absl::Now|time\.Now|std::rand|rand\()'

# Skipped or disabled test cases (case:yes avoids lowercase "disabled_" noise):
cs --tool_tag=JETSKI --format=agent --color=never --nostats --corpus=google3 \
  --experimental --max_num_results=25 -- \
  'case:yes f:^//depot/google3/{target_dir}/.*_test\.(cc|go|py|java|ts)$ (DISABLED_|t\.Skip|@unittest\.skip|@pytest\.mark\.skip|@Ignore)'

# Golden, snapshot, and RecordIO/replay harnesses or update scripts:
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats --corpus=google3 \
  --experimental --max_num_results=25 -- \
  'f:^//depot/google3/{target_dir}/ (update_golden|UPDATE_GOLDENS|golden|recordio|replay)'
```
