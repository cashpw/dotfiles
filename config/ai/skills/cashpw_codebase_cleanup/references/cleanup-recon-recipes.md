# Cleanup Recon Recipes

Run these read-only commands during `cashpw-codebase-cleanup` audits to prove
liveness before recommending any deletion or unwind. Reuse the shared recon
recipes (`~/.config/ai/skills/cashpw_codebase_map/references/recon-recipes.md`)
for baseline target inventory, 1-hop `deps`/`rdeps`, `visibility:public`, and
directory churn. Normalize `{target_dir}` to a Google3-relative path with no
leading `//` or `google3/` and no trailing `/`.

## 1. Dual-Corpus Code Search Liveness

Always pair `--corpus=google3` with a default-corpus search (omitting
`--corpus=google3` while keeping `--experimental`). Passing `--corpus=google3`
silently excludes every Piper path outside `//depot/google3/` (such as
`//depot/configs/`, `//depot/company/`, and `//depot/branches/`) and exits `0`
with empty output, which causes false-positive dead-code calls on binaries,
flags, and alert or config wiring.

```bash
# 1. Google3 callers (BUILD, code, protos, templates, bindings) outside target_dir:
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=30 -- \
  '-f:^//depot/google3/{target_dir}/ ({symbol_or_target})'

# 2. Dedicated non-google3 Piper check (prevents google3 hits from crowding out
#    //depot/configs/, //depot/company/, and //depot/branches/):
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --experimental --max_num_results=30 -- \
  '-f:^//depot/google3/ ({symbol_or_target})'

# 3. Borg, Boq, GCL, BCL, and textproto wiring across the default Piper corpus
#    (search bare flag stems to catch FLAGS_, --, and --no, plus numeric Mendel flag IDs):
cs --tool_tag=JETSKI --format=agent --color=never --nostats \
  --experimental --max_num_results=30 -- \
  'f:(\.borg|\.gcl|\.bcl|\.textproto|\.textpb|googledata/experiments/) ({bare_flag_stem_or_mendel_id})'

# 4. Dynamic registration, reflection, and cross-language binding scan inside target_dir:
cs --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=30 -- \
  'f:^//depot/google3/{target_dir}/ (alwayslink|REGISTER_|JNIEXPORT|py_clif_cc|swig_library|DescriptorPool|FindFieldByName)'

# 5. Orphaned testdata or fixture reference check (search both filename and parent dir):
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=20 -- \
  '({testdata_filename_or_dir})'
```

-   Quote colon-containing Blaze labels with `OR` (e.g.,
    `("//pkg:target1" OR "//pkg:target2")`) because unquoted colons trip `cs`
    filter parsing and `|` fails between quoted literals.
-   For binary and Mendel flags, search the bare flag stem (catching
    `FLAGS_<stem>`, `--<stem>`, and `--no<stem>`) and any numeric Mendel flag
    IDs so config overrides are not missed.
-   Run with `--corpus=local --local` from the workspace `google3/` root when
    auditing uncommitted CitC edits so local removals and additions are visible.
-   Also check `f:^//depot/google3/{target_dir}/.*\.(clif|swig)$` when auditing
    C++ packages so standalone binding files are caught alongside `BUILD` rules.

## 2. BUILD Unused Targets, `alwayslink`, and `exports`

Confirm a `BUILD` file exists in or above `{target_dir}` before running Blaze
queries (inspecting the JSON envelope per the shared recon recipes, and using
shared recon recipes for `visibility:public`). Remember that `rdeps(U, X, 1)`
includes `X` itself (distance 0), so subtract the candidate explicitly.

```bash
# 1. Libraries or binaries with zero direct callers outside target_dir inside subsystem_root:
blaze-for-agents query --keep_going \
  'kind(".*_(library|binary) rule", //{target_dir}/...) except deps(//{subsystem_root}/... except //{target_dir}/..., 1)'

# 2. Direct inbound callers for one specific candidate inside subsystem_root (empty = 0 callers):
blaze-for-agents query --keep_going \
  'rdeps(//{subsystem_root}/..., //{target_dir}:{target}, 1) except //{target_dir}:{target}'

# 3. Targets marked alwayslink = 1 (link-time registration guard):
blaze-for-agents query --keep_going \
  'attr("alwayslink", "1", //{target_dir}/...)'

# 4. Targets re-exporting transitive deps via exports (can hide true callers):
blaze-for-agents query --keep_going \
  'attr("exports", ".+", //{target_dir}/...)'
```

-   **Filter Query #1 before calling any target dead**: Query #1 lists only
    *externally* unreferenced targets inside `{subsystem_root}`, so it also
    returns live internal helpers used inside `{target_dir}`, entry-point
    binaries, shared-package callers sitting outside `{subsystem_root}`, and
    every target when `target_dir == subsystem_root`. Filter every candidate
    through Query #2 plus monorepo-wide `cs` `f:BUILD$` checks.
-   **Keep `BUILD` checks read-only**: Do not run `/usr/bin/build_cleaner`
    during a cleanup audit because it modifies `BUILD` files in place. Inspect
    `BUILD` files and `# buildcleaner: keep` comments read-only, then route
    confirmed dep cleanups to the `build-cleaner` skill.

## 3. Mendel Flags, Launches, and Rollout Status

Resolve the owning Mendel `{system}` from the `.gcl` file path first rather than
guessing from directory names (files under one product experiment subtree can
belong to a different owning system). Pass a `google3/` prefix to `--filepath`.

```bash
# 1. Resolve owning Mendel system from a .gcl file path:
mendel-ai system list \
  --filepath=google3/{path_to_gcl_file}

# 2. Inspect flag phase, default value, owners, and is_client_flag:
mendel-ai flag list \
  --system={system} --feature={FeatureName} --limit=50
mendel-ai flag get \
  --system={system} --feature={FeatureName} --name={flag_name}

# 3. Inspect launches and run read-only --dry_run finalizability / deletability checks:
mendel-ai launch list \
  --system={system} --feature={FeatureName} --limit=50
mendel-ai launch get \
  --system={system} --name={LaunchName}
mendel-ai launch finalize \
  --system={system} --name={LaunchName} --dry_run
mendel-ai launch delete \
  --system={system} --name={LaunchName} --dry_run

# 4. Check live allocated mods (watch for grouped or only_if_triggered arms):
mendel_client --system={system} \
  show allocated experiments 2>&1 | grep "{StudyOrLaunchName}"

# 5. Check whether a prior override or deprecation CL finished rolling out to PROD:
cl_status_cli status \
  --changelist={cl_number}
```

-   `launch finalize --dry_run` and `launch delete --dry_run` are read-only and
    catch `NOT_FULLY_RAMPED` (such as 99% holdbacks), `DOWNSTREAM`
    (`only_if_triggered = true`), and `IS_RUNNING` without editing workspace
    files.
-   For launches nested inside a feature or flag, add
    `--feature={FeatureName} --flag={flag_name}` (or pass
    `--fully_qualified_name={FullLaunchName}`) to `launch get`, `finalize`, and
    `delete`.
-   `cl_status_cli status` reports no directly owning projects on shared
    libraries; add `--discover_downstream` to trace transitive Rapid and CDPush
    rollouts.

## 4. Closed `TODO(b/...)` / `TODO: b/...` Debt and Pending CL Checks

Scan `TODO(b/...)` and `TODO: b/...` markers in `{target_dir}`, batch-query
their Buganizer status via the `issues readonly` commands in shared recon
recipes, and check both directory-level (shared recon recipes) and per-symbol
pending Critique CLs before declaring freshly landed scaffolding dead.

```bash
# 1. Scan TODO(b/...) and TODO: b/... markers inside target_dir:
cs --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=50 -- \
  'f:^//depot/google3/{target_dir}/ TODO(\(|:\s*)b/[0-9]+'

# 2. Check pending CLs referencing a candidate symbol or flag across Piper:
critique readonly search \
  --query='"{symbol_or_flag_name}" is:pending' --limit=10
```

-   Inspect the full bug resolution with `issues readonly render` before
    flagging a closed `TODO(b/...)` or `TODO: b/...` workaround as safe to
    delete, because `WONTFIX` or `DUPLICATE` bugs may still leave the workaround
    load-bearing.
