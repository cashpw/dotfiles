# Blog Publishing Runbook (`cashpw.com`)

Author, export, preview, and deploy `:public:` Org notes from `~/proj/notes` to `https://cashpw.com`.

## Architecture

`~/proj/notes` (`:public:`) -> `lisp/cashpw-blog.el` (direct `rg`/Elisp scanner + derived `'cashpw-hugo` backend + fail-closed staging verifier) -> `~/proj/cashpw.com` -> Hugo `0.167.0` + plain-CSS `themes/hugo-tufte` -> GitHub Pages.

-   **Zero global state mutation**: Scans `~/proj/notes` directly on disk without opening user buffers or touching `org-roam`/`org-mem`/`org-id`. Defaults (`cashpw-blog-notes-dir`, `cashpw-blog-site-dir`, `cashpw-blog-transclude-allowlist`) are independent of agenda path overrides.
-   **Derived `'cashpw-hugo` backend**: Transcodes footnotes to inline `{{< sidenote >}}`, supports `epigraph` and `quote2..5`, redacts non-public `id:`/`roam:`/`file:` links to plain text, resolves `:DIR:` attachments, rewrites single-key `[cite:@key]` to public reference notes, prunes empty `* Bibliography` headings, and strips internal tags (`public`, `concept`, `hastodo`, `has_gallery`, `meta`) without fabricating `categories`.
-   **Fail-closed staging**: Stages output in a temp dir and verifies zero private UUID leaks, zero raw `id:`/`#+transclude:`/placeholder artifacts, `/ox-hugo/` image paths, 100% `relref` validity (including `content/_index.md`), and an isolated `hugo --gc --minify --panicOnWarning` build before syncing `~/proj/cashpw.com`. Both full and single-file exports also reject `:public:` notes containing unreviewed `# [agent-added]`/`# [/agent-added]` fences or `#+agent_*:` file-option keywords (`#+agent_source:`, `#+agent_draft:`) outside code/comment blocks or `:noexport:` subtrees, while ignoring `#+agent_*:` in the backlink scanner and letting ordinary `# @agent:` comments and `#+begin_comment` blocks strip cleanly.

## Keybindings (`SPC m m b`) and CLI

| Key | Command | Action |
| :--- | :--- | :--- |
| `SPC m m b e` | `cashpw-blog-export-buffer` | Save and export current `:public:` note (errors if private). |
| `SPC m m b E` | `cashpw-blog-export-all` | Stage, verify (with Hugo build), and atomically sync all `:public:` notes. |
| `SPC m m b d` | `cashpw-blog-export-dry-run` | Full stage + verification with zero writes to `~/proj/cashpw.com`. |
| `SPC m m b p` | `cashpw-blog-mark-public` | Add `:public:`, merge duplicate `#+filetags:`, ensure `:ID:` and `#+date:`, warn if `:LAST_MODIFIED:` missing. |
| `SPC m m b u` | `cashpw-blog-unmark-public` | Remove `:public:` and warn if `content/_index.md` still links via `relref`. |
| `SPC m m b s` | `cashpw-blog-server-toggle` | Start/stop `hugo server -D --port 1313` in `*cashpw-blog-hugo*` (stops on Emacs exit). |
| `SPC m m b o` | `cashpw-blog-preview-buffer` | Start preview server if needed and open `http://localhost:1313/posts/<uuid>/`. |
| `SPC m m b P` | `cashpw-blog-publish` | Export all, show `git status --short` + `git diff --stat`, prompt `y-or-n-p`, then commit and push `origin main`. |

CLI: `~/proj/dotfiles/scripts/blog-export [--notes-dir DIR] [--site-dir DIR] [--file FILE] [--dry-run] [--no-verify-hugo] [--allow-transclude-dir DIR]`.

## User Journeys

### 1. Mark a Note Public and Author

Press `SPC m m b p` in the note buffer, then follow these conventions:

-   **Images**: Place files in the note's `:DIR:` folder and link `[[file:image.png]]`, or link explicitly via `[[file:attachments/<prefix>/<uuid>/image.png]]`. Use `#+attr_html: :class fullwidth` and `#+caption:` above standalone images.
-   **Epigraphs**: `#+begin_epigraph :author "Author" :cite Work :detail p.1` ... `#+end_epigraph`.
-   **Nested blockquotes**: Org 10.0 cannot nest `#+begin_quote`; use `#+begin_quote2`..`#+begin_quote5`.
-   **Prompts**: `#+begin_prompt` ... `#+end_prompt` for prompts addressed to non-human agents (distinct from `#+begin_quote`; exported as `<div class="prompt">` and styled in `hugo-tufte`).
-   **Sidenotes and math**: Org footnotes (`[fn:1]`, `[fn::...]`) export as inline sidenotes. Math is explicit opt-in via `math: true` front matter.
-   **Agent annotations and style rewrites**: Insert list-safe `# @agent:` comments (`SPC l a a`), jump across markers (`SPC l a l`), unwrap reviewed `# [agent-added]` blocks (`SPC l a k`), or rewrite a region to the writing style guide (`SPC l w`).
-   **Pre-export check**: Check `SPC l a l` for unresolved `# @agent:` comments (the exporter strips them silently) before running `SPC m m b d` or `blog-export`. Confirm any unfinished `* TODO` heading carries `:noexport:` (or sits under a `:noexport:` ancestor) so blank draft headers do not leak into the published post.

### 2. Fast Single-Note Export and Preview

In Emacs: `SPC m m b e`, then `SPC m m b s` and `SPC m m b o`. From the shell:

```bash
~/proj/dotfiles/scripts/blog-export --file ~/proj/notes/<note>.org
hugo -s ~/proj/cashpw.com server -D
```

### 3. Full Deterministic Export, Verification, and Diff Review

```bash
# Confirm public note count and all 5 cross-repo transclusion anchors
rg -l -i --no-ignore --max-depth 1 '^[ \t]*#\+filetags:.*:public:' ~/proj/notes | wc -l
rg -n --glob '*.org' ':ID:[ \t]+(17012046-9e32-465e-aecc-6221d41a4c9b|8ddef015-b20c-4555-a310-52f833677bc2|a888bc99-bf31-4827-80cd-577e1c669853|1488894d-b724-4539-a6d1-d6153b7eb343|75b0b447-f2a3-4e69-9cb6-2ec2996ce05d)' ~/proj/dotfiles/config/doom

# Dry-run verification (zero writes), then full atomic export
~/proj/dotfiles/scripts/blog-export --dry-run
~/proj/dotfiles/scripts/blog-export

# Standalone strict Hugo check and site diff review
hugo -s ~/proj/cashpw.com --gc --minify --panicOnWarning --destination /tmp/cashpw-verify && rm -rf /tmp/cashpw-verify
git -C ~/proj/cashpw.com status --short && git -C ~/proj/cashpw.com diff --stat
```

### 4. Deploy and Push Order

1.  **Pre-flight SSH agent** (forwarded `shpool`/`tmux` SSH sockets time out when detached; re-attach forwarding if needed):

    ```bash
    ssh-add -l && ssh -o BatchMode=yes -T git@github.com
    ```

2.  **Push theme submodule first if changed** (so CI submodule checkout resolves the pinned commit):

    ```bash
    git -C ~/proj/cashpw.com/themes/hugo-tufte push origin main
    ```

3.  **Commit and push `~/proj/cashpw.com` `main`**: Run `SPC m m b P` (confirms via `y-or-n-p`), or:

    ```bash
    git -C ~/proj/cashpw.com add -A && git -C ~/proj/cashpw.com commit -m "Update blog posts" && git -C ~/proj/cashpw.com push origin main
    ```

GitHub Actions (`.github/workflows/gh-pages.yml`) builds with Hugo `0.167.0` and deploys `https://cashpw.com`.

### 5. Safely Un-publish a Note

1.  Run `SPC m m b u` (`cashpw-blog-unmark-public`).
2.  If warned that `~/proj/cashpw.com/content/_index.md` still links to the note via `relref`, edit `content/_index.md` first.
3.  Run `SPC m m b E` or `~/proj/dotfiles/scripts/blog-export` to prune the old `.md` file and verify zero broken `relref` links.

## File Ownership Boundary

-   **Generated (overwritten/pruned by exporter)**: `content/posts/*.md`, `static/ox-hugo/*`.
-   **Hand-maintained (never overwritten)**: `content/_index.md`, `config.yml`, `layouts/partials/toc.html`, `.github/workflows/gh-pages.yml`, and the 7 root icon/manifest files in `static/`.

## Troubleshooting Traps

-   **Bare local figure `src=`**: `[[file:foo.png]]` missing from `:DIR:` -> verifier aborts -> add asset to `:DIR:` or link `[[file:attachments/.../foo.png]]`.
-   **Disallowed/missing `#+transclude:`**: target `:ID:` outside allowlist or inside a symlink -> export fails closed -> keep anchors in real files under `~/proj/dotfiles/config/doom`.
-   **Broken `relref` on `content/_index.md`**: un-published note still linked on home page -> verifier and Hugo fail -> update `content/_index.md` before exporting.
-   **Private UUID or artifact leak**: non-public UUID or raw `id:`/`#+transclude:` escaped -> verifier aborts before modifying `~/proj/cashpw.com` -> fix note or tag private subtree `:noexport:`.
-   **Unreviewed agent markers on `:public:` note**: `# [agent-added]` / `# [/agent-added]` fences or `#+agent_*:` file-option keywords (`#+agent_source:`, `#+agent_draft:`) outside code/comment blocks or `:noexport:` subtrees -> full and single-file exports abort before syncing `~/proj/cashpw.com` -> review and remove the markers via `SPC l a l` (jump to markers) and `SPC l a k` (unwrap `# [agent-added]` block), and use `SPC l a a` to insert list-safe `# @agent:` comments (ordinary `# @agent:` comments and `#+begin_comment` blocks strip cleanly on export).
-   **SSH push hangs (`exit 124`)**: detached `shpool`/`tmux` SSH agent socket -> push times out -> reconnect with active SSH agent forwarding and confirm `ssh-add -l`.
