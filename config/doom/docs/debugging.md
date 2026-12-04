# Personal Doom Emacs Debugging Guide

Troubleshooting reference for headless Doom verification, Org Agenda buffer safety, `use-package!` deferral, and batch byte-compilation.

## Isolated Headless Daemon Verification

Use an isolated daemon when diagnosing startup errors that do not reproduce in `--batch`, inspecting live Org Agenda formatting or AST hooks, or verifying full personal + `~/.config/doom-local/` loading without disturbing an active Emacs server.

1.  Pick a unique socket name (for example `doom-verify-$$`) so `emacsclient` never touches your main editing daemon.
2.  Start the headless daemon with a valid `TERM` (inside `tmux` if you want an interactive PTY) and query it via `emacsclient --socket-name`:

```bash
SOCK="doom-verify-$$"
TERM=xterm-256color emacs --daemon="$SOCK"

# Confirm server readiness
emacsclient --socket-name "$SOCK" --eval 't'

# Evaluate targeted diagnostic checks
emacsclient --socket-name "$SOCK" --eval '(list (bound-and-true-p cashpw/personal-config-loaded-p) (locate-library "ox-hugo") (fboundp (quote cashpw-blog-publish)))'

# Audit *Messages* and *Warnings* for startup errors or AST warnings
emacsclient --socket-name "$SOCK" --eval '(with-current-buffer "*Messages*" (buffer-string))'
emacsclient --socket-name "$SOCK" --eval '(when (get-buffer "*Warnings*") (with-current-buffer "*Warnings*" (buffer-string)))'

# Always shut down cleanly to avoid orphan processes
emacsclient --socket-name "$SOCK" --eval '(kill-emacs)'
```

## Org Agenda Buffer-Safety (`org-element-at-point` Warnings)

-   **Cause**: Org Agenda aggregates entries from multiple buffer types, including non-Org sources such as diary buffers. Custom helpers run from `org-agenda-prefix-format` or `org-agenda-cmp-user-defined` evaluate in the source item's buffer; calling `org-entry-get`, `org-entry-properties`, or `org-get-tags` outside `org-mode` invokes `org-element-at-point`.
-   **Failure**: Opening the agenda emits `Warning (org-element): 'org-element-at-point' cannot be used in non-Org buffer`.
-   **Rule**:
    1.  Guard every agenda formatting or sorting helper with `(derived-mode-p 'org-mode)` and return a safe default spacer or fallback when false:

        ```elisp
        (defun cashpw/org-agenda-icon ()
          (if (not (derived-mode-p 'org-mode))
              "  "
            (let ((properties (org-entry-properties (point))))
              ...)))
        ```

    2.  Check `~/.config/doom-local/` if a personal fix appears ignored: functions redefined in `config-local.el` load after `config-personal.el` and shadow personal definitions.

## `use-package!` Deferral and Void-Function Errors

-   **Cause**: `use-package-always-defer` is `nil` in this Doom setup, so bare `use-package!` blocks load eagerly at startup unless they specify `:defer`, `:after`, `:commands`, `:hook`, or `:mode`. Conversely, calling a function defined inside an `(after! <pkg> ...)` or `:after`-deferred block before `<pkg>` loads fails.
-   **Failure**: Startup or interactive keybinding eval raises `Symbol's function definition is void`, or omitted deferral adds seconds to startup.
-   **Rule**: Put top-level interactive entrypoints outside `(after! ...)` (using explicit `require` inside the command) and add `:commands`/`:hook`/`:mode`/`:after` deferral to non-critical packages:

```elisp
(use-package! scheduled-alert
  :config
  (scheduled-alert-cancel-all))
```

## Batch Byte-Compilation False Positives

-   **Cause**: Running plain `emacs --batch -f batch-byte-compile` on tangled Doom files (`config-personal.el`) evaluates Doom macros such as `map!` without Doom's macro environment loaded.
-   **Failure**: Emits false positives such as `Wrong type argument: proper-list-p, ("d" . "agenDa")`.
-   **Rule**:
    -   Verify tangled Doom configs with `TERM=dumb ~/.config/emacs/bin/doom -! --pager cat sync` and `doom -! --pager cat doctor`, plus an isolated daemon check when needed.
    -   Reserve plain batch byte-compilation with `byte-compile-error-on-warn t` for standalone libraries under `lisp/*.el` (and delete any generated `.elc` files afterward so stale bytecode is never committed).
