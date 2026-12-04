# Documentation Recon Recipes

Run these read-only commands alongside the shared recon recipes
(`~/.config/ai/skills/cashpw_codebase_map/references/recon-recipes.md`,
which already cover baseline code churn, revert and workaround CLs,
`TODO(b/...)` status checks, Blaze target inventory, and uncommitted
`--corpus=local --local` CitC queries). Normalize `{target_dir}` and its
enclosing `{subsystem_root}` (e.g., `pkg/subsystem` for a nested package) to
Google3-relative paths with no leading `//` or `google3/` and no trailing `/`
before substituting.

## Dual-Corpus Doc, Playbook, and Agent File Discovery

Run `cs` with `--corpus=google3` for in-tree and `google3`-wide docs, then run a
second query dropping `--corpus=google3` (default Piper corpus) so docs under
`//depot/configs/` and `//depot/company/` are never silently excluded.

```bash
# 1. In-tree docs and agent files (README, g3doc/, AGENTS.md, ARCHITECTURE.md):
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=30 -- \
  'f:^//depot/google3/{target_dir}/.*(\.md$|README)'

# 2. Parent/sibling catalogs and subsystem g3docs (catches omission-drifted
#    catalogs and prose-only feature g3docs):
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=30 -- \
  'f:^//depot/google3/{subsystem_root}/([^/]*\.md$|g3doc/.*\.md$)'

# 3. Subsystem agent instruction files and _agents/ directories:
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=30 -- \
  'f:^//depot/google3/{subsystem_root}/(.*(AGENTS|GEMINI|CLAUDE)\.md$|_agents/.*\.md$)'

# 4. External google3 g3docs and operational playbooks referencing target_dir
#    (append -f:^//depot/google3/experimental/ when target_dir is outside experimental/):
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=30 -- \
  'f:(\.md$|/g3doc/|googledata/production/playbooks/) -f:^//depot/google3/{target_dir}/ ("{target_dir}" OR "{service_or_flag_name}")'

# 5. Default Piper corpus (drop --corpus=google3) for //depot/configs/ and
#    //depot/company/ docs, team wikis, and agent files:
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --experimental --max_num_results=30 -- \
  'f:^//depot/(configs|company)/.*(\.md$|README) ("{target_dir}" OR "{service_or_binary_name}")'

# 6. Protobuf schemas inside target_dir (for field, unit, and enum comment checks):
cs -l --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=30 -- \
  'f:^//depot/google3/{target_dir}/.*\.proto$'
```

-   **Walk ancestor agent files and linked playbooks**: Check `AGENTS.md` and
    `GEMINI.md` at each parent prefix above `{subsystem_root}` up to the
    top-level directory (plus `<subsystem>/_agents/` dirs), and follow outbound
    playbook or runbook links from `README.md`, `OWNERS`, and alert configs even
    when those docs do not repeat `{target_dir}` literally.
-   **Exclude `experimental/` noise on production targets**: Append
    `-f:^//depot/google3/experimental/` to Query #4 whenever `{target_dir}` is
    outside `experimental/` so personal scratch copies do not crowd out team
    docs.

## Doc Churn vs. Code Churn and Site Freshness

Compare doc edit history against the 90-day code churn, 180-day revert, and
per-file `g4 filelog` queries in the shared recon recipes to spot high-churn
code with untouched docs.

```bash
# Submitted CLs touching Markdown files in target_dir (last 365 days):
critique readonly search \
  --query='f:^//depot/google3/{target_dir}/.*\.md$ is:submitted from_ts:-365d' \
  --limit=20
```

-   **Submitted g3doc site freshness**: When `{target_dir}` owns or feeds a
    submitted `g3doc/` site, check site-wide review date bounds, page counts,
    and error counts (passing only a clean site root matching
    `^/[a-zA-Z0-9_./-]+$` to prevent URL or shell-injection errors; inspect
    page-level `freshness:` headers via `cs` or direct file reads):

    ```bash
    g3doc site -- '/{g3doc_site_root}'
    ```

## Sync Anchors, Build Commands, and Link Verification

Extract sync markers, build/test commands, and link references across in-tree
and discovered sibling docs, then verify targets against live `BUILD` files and
`go/` link resolution.

```bash
# Existing IfThisThenThat (IfChange / ThenChange) sync anchors and g3doc freshness headers:
cs --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=20 -- \
  'f:^//depot/google3/{target_dir}/ ( LINT\.If[C]hange OR "freshness:" )'

# Build/test commands and target paths cited in docs (check against live BUILD):
cs --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=20 -- \
  'f:^//depot/google3/{target_dir}/.*\.md$ (blaze\ (build|test|run)|//{target_dir})'

# Extract go/ shortlinks, http://google3/ links, and ?cl=head links:
cs --tool_tag=JETSKI --format=agent --color=never --nostats \
  --corpus=google3 --experimental --max_num_results=20 -- \
  'f:^//depot/google3/{target_dir}/.*\.md$ (go/[a-zA-Z0-9_/-]+|http://google3/|\?cl=head)'

# Verify critical go/ shortlinks resolve (exits non-zero when missing;
# pass BypassSandbox: true in sandboxed terminals that declare it so the corp go-links RPC can reach the network):
golinks resolve go/{link_name}
```

-   **Checking `http://google3/<path>` targets and sibling docs**: Confirm
    referenced paths exist under `<repo-root>/<path>`
    (or the active workspace when auditing local edits) across both in-tree
    files and discovered sibling docs or skills, and catch workstation-only
    `file://` URLs by reading docs directly (avoiding `cs` `file:` filter
    warnings).
