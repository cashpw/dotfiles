<jj>

-   **Workspace detection & VCS boundaries**:
    -   In CitC, `.jj/` sits at client root
        (`/google/src/cloud/<user>/<client>/`), not `.../google3/`. Check
        `jj root` (or `.jj` up-tree) first; if absent (Piper-only or
        `jj-export-*`), use `g4`.
    -   `head`/`cosmos` workspaces can lag behind `jj-export-*` CLs; check
        `/google/src/files/head/depot/google3` or `g4 pending` for latest state.
    -   Never run `g4 submit` or `g4 patch` in a `jj` repo (desyncs `jj`); use
        `jj piper submit`.
-   **Google3 `jj` safety & landmines**:
    -   Never run multiple `jj` commands in parallel in one turn; concurrent
        working-copy snapshots race and diverge.
    -   Bound revsets (`mutable()`, `immutable()`, `immutable_heads()..@`,
        `@-..@`); avoid `jj log -r ::@` (thousands of lines) and never use
        `divergent()` (panics in Google3 `jj`; filter `divergent` in `-T` over
        `mutable()` instead).
    -   Never run `jj diff --from` without explicit target paths (e.g.,
        `jj diff --from <r1> --to <r2> <path>` or against `cl/<id>@piper`):
        cross-base diffs scan the monorepo (>10 GB RAM, 15+ min hang). Use
        `jj diff -r @` for single-commit diffs.
    -   Never use `jj piper mail -n` as a dry run; it still exports and notifies
        reviewers. Use `jj piper upload` for silent drafts.
    -   Avoid unnecessary `jj piper sync` uploads on in-review CLs unless
        rebasing is needed; new snapshots invalidate Robot Author Snapshot
        Approval.
-   **Commit descriptions & `JJCOPY:` preservation**:
    -   When a description has apostrophes or backticks, write it to a scratch
        file and run `jj describe --stdin < <file>` instead of `jj describe -m`.
    -   `jj describe` overwrites the full description: read
        `jj log --no-graph -T description -r @` first, keep all `JJCOPY:` lines,
        and place them after the body and before footer tags (`BUG=`, `FIXED=`,
        `TAG=agy`), as `jj piper upload` requires.
-   **Moves, copies & history verification**:
    -   Track moves/copies via `jj piper rename <src> <dst>` or
        `jj piper copy <src> <dst>` (or `--after`, plus `-r <rev>` for other
        revisions). They record
        `JJCOPY: //depot/google3/<src> -> //depot/google3/<dst>` (renames also
        delete `<src>` in the same commit).
    -   `jj piper upload` strips `JJCOPY:` from Critique descriptions
        (expected), and pending-CL CLI commands (`g4 describe`, `g4 opened`,
        `jj show`) always show `add`/`delete`. Verify "Moved"/"Branched" history
        in the Critique Web UI and tell reviewers to check there.

</jj>
