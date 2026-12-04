# Codebase Recon Recipes

Run these read-only commands during boundary checks and deep mapping so the
system map reflects live callers, recent churn, and active wiring rather than
static source reads alone. Normalize `{target_dir}` to a Google3-relative path
with no leading `//` or `google3/` and no trailing `/` before substituting into
commands below. All commands are safe to run in `jj` CitC workspaces.

## Temporal Churn and Scar Tissue

Check recent history to spot volatile hotspots, repeat fixes, and in-flight
migrations before judging unfamiliar seams.

-   **Critique CL search** (wrap the query in outer single quotes and free-text
    terms in inner double quotes; valid atoms include `f:`, `a:`, `d:`,
    `from_ts:`, `to_ts:`, `is:submitted`, `is:pending`, and `b:`):

    ```bash
    # Recent submitted churn (last 90 days) in target_dir:
    critique readonly search \
      --query='f:^//depot/google3/{target_dir}/ is:submitted from_ts:-90d' \
      --limit=25

    # Reverts, rollbacks, workarounds, and fixes (last 180 days):
    critique readonly search \
      --query='f:^//depot/google3/{target_dir}/ (d:"rollback" OR d:"revert" OR d:"workaround" OR d:"fix") is:submitted from_ts:-180d' \
      --limit=20

    # Pending in-flight CLs touching target_dir:
    critique readonly search \
      --query='f:^//depot/google3/{target_dir}/ is:pending' --limit=10
    ```

-   **Per-file Piper history (`g4 filelog`)**: Inspect compact change logs on
    small directories (capped with `head` so large trees stay bounded) or trace
    move-aware history (`-i`) on specific hotspots (`-s` hides integration
    noise, `-L` prints 250-char descriptions, `-m` caps entries per file):

    ```bash
    g4 filelog -s -L -m 5 //depot/google3/{target_dir}/... | head -n 80
    g4 filelog -i -s -L -m 15 //depot/google3/{target_dir}/{hot_file}
    ```

-   **Recurring `TODO(b/...)` bug check**: Check status on bug IDs cited across
    hotspots so already-closed debt or stalled migrations stand out:

    ```bash
    issues readonly render {issue_id} \
      --fields status,title,resolved_time
    issues readonly batch-get \
      --issue_ids={issue_id1},{issue_id2}
    ```

## Structural Dossier via Blaze Query

Confirm a `BUILD` file exists in or above `{target_dir}` before running Blaze
queries. Pass `--keep_going` on `//...` subtrees, and scope `rdeps` to the
enclosing `{subsystem_root}` rather than the whole monorepo (`//...`).

`blaze-for-agents query` returns a JSON envelope (`query_result.type` is
`"content"` or `"local path"`), so inspect the parsed payload instead of piping
stdout directly to `wc -l` or nesting subshell queries.

```bash
# 1. Target and rule-kind inventory:
blaze-for-agents query --keep_going \
  --output=label_kind '//{target_dir}/...'

# 2. 1-hop external outbound dependencies (rules only, excluding implicit toolchain deps and in-package source files):
blaze-for-agents query --keep_going \
  --noimplicit_deps 'kind(".* rule", deps(//{target_dir}/..., 1) except //{target_dir}/...)'

# 3. 1-hop inbound callers within the enclosing subsystem:
blaze-for-agents query --keep_going \
  'rdeps(//{subsystem_root}/..., //{target_dir}/..., 1) except //{target_dir}/...'

# 4. Publicly visible exported surface:
blaze-for-agents query --keep_going \
  'attr("visibility", "public", //{target_dir}/...)'

# 5. Test and test_suite inventory:
blaze-for-agents query --keep_going \
  'kind("(.*_test|test_suite) rule", //{target_dir}/...)'
```

## Google3-Wide Callers, Liveness, and Local Edits

Pair scoped Blaze queries with Code Search to catch callers outside
`{subsystem_root}`, check production config wiring, and inspect local CitC
edits.

```bash
# Google3-wide BUILD callers outside target_dir (unquoted regex matches : / and closing "):
cs --tool_tag=JETSKI --format=agent --color=never --nostats --corpus=google3 \
  --experimental --max_num_results=30 -- \
  'f:BUILD$ -f:^//depot/google3/{target_dir}/ //{target_dir}[:/"]'

# Production wiring, Borg/Boq configs, and experiment flag liveness (omit --corpus=google3 so default Piper corpus includes //depot/configs/ and //depot/company/):
cs --tool_tag=JETSKI --format=agent --color=never --nostats \
  --experimental --max_num_results=30 -- \
  'f:(\.borg|\.gcl|\.textproto|googledata/experiments/) ({binary_or_flag_name})'
```

-   **Distinguish `visibility` grants from `deps` callers**: Inspect matched
    `BUILD` lines from the caller query above so `visibility` grants or
    `package_group` lists are not miscounted as live `deps` callers.
-   **Uncommitted CitC edits**: Run `cs` from the workspace `google3` root with
    `--corpus=local --local` when mapping unsubmitted local edits so searches
    reflect the active working copy rather than `HEAD` alone.
-   **Monorepo-wide lookups**: Switch to `--corpus=google3` (dropping `--local`)
    when counting `google3` `BUILD` callers outside the local subtree, or omit
    `--corpus=...` altogether (keeping `--experimental`) when checking configs
    across `//depot/configs/` and `//depot/company/`.
