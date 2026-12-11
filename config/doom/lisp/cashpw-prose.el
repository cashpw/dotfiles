;;; cashpw-prose.el --- Prose linting with Harper (Eglot) and lint_prose (Flymake) -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: tools, convenience, wp
;; Package-Requires: ((emacs "29.1"))
;; Version: 0.1.0

;;; Commentary:

;; Live prose linting for Doom Emacs pairing:
;;
;; 1. `harper-ls' over Eglot (`cashpw-prose-harper-server' +
;;    `cashpw-prose-harper-mode') for offline English grammar and spelling,
;;    reversible buffer-local `flyspell-mode' handoff, CAPF cleanup,
;;    `flymake-diagnostic-functions' preservation, and Evil `z=' / `zg' /
;;    `zG' / `]s' / `[s' parity.
;; 2. `lint_prose' over a native asynchronous Flymake backend
;;    (`cashpw-prose-flymake' + `cashpw-prose-lint-mode') covering Org,
;;    Markdown/GFM, plain text, Git/JJ/changelist commit buffers, email
;;    compose buffers, and `emacs-everywhere' popups, with `zG' (`C-u zG'
;;    to edit) and `zg' fallback adding approved acronyms/terms to
;;    `lint_prose''s machine-local glossary.
;;
;; Keep the Harper user dictionary (`~/.config/harper-ls/dictionary.txt') and
;; `lint_prose' user glossary (`~/.config/lint_prose/glossary.txt') local and
;; untracked so machine-local terms never land in public dotfiles.

;;; Code:

(require 'cl-lib)
(require 'eglot)
(require 'eieio)
(require 'flymake)
(require 'subr-x)

(declare-function cashpw/machine-p "config")
(declare-function cashpw/org--archive-buffer-p "config-personal")
(declare-function eglot--managed-buffers "eglot" (server))
(declare-function eglot-range-region "eglot" (range &optional markers))
(declare-function eglot-uri-to-path "eglot" (uri))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function evil-normalize-keymaps "evil-core" (&optional state))
(declare-function flyspell-mode "flyspell" (&optional arg))
(declare-function org-at-heading-p "org" (&optional ignored))
(declare-function org-at-item-p "org-list" ())
(declare-function org-at-table-p "org-table" (&optional table-type))
(declare-function org-element-context "org-element" (&optional element))
(declare-function org-element-lineage "org-element" (datum &optional types with-self))
(declare-function org-element-property "org-element" (property node))
(declare-function org-element-type "org-element" (node))
(declare-function refactor "refactor" (beg &optional end rkind interactive))
(declare-function refactor-backend-execute "refactor" (backend action))

(defvar eglot--TextDocumentIdentifier-cache)
(defvar eglot--managed-mode)
(defvar eglot-managed-mode-hook)
(defvar eglot-server-programs)
(defvar eglot-workspace-configuration)
(defvar emacs-everywhere-mode)
(defvar flyspell-mode)
(defvar git-commit-filename-regexp)
(defvar git-commit-mode)
(defvar majutsu-jjdescription-mode)
(defvar org-complex-heading-regexp)

;;; Customization

(defgroup cashpw-prose nil
  "Live prose linting with `harper-ls' and `lint_prose'."
  :group 'tools)

(defcustom cashpw-prose-max-file-length 120000
  "Maximum buffer length in characters eligible for live prose linting.
Matches `harper-ls' default file-length limit and prevents huge files from
triggering background linting."
  :type '(choice (const :tag "No limit" nil) natnum)
  :group 'cashpw-prose)

(defcustom cashpw-prose-lint-prose-program "lint_prose"
  "Executable name or absolute path for the `lint_prose' CLI."
  :type 'string
  :group 'cashpw-prose)

(defcustom cashpw-prose-python-executable "python3"
  "Python executable used with `-S -B' when `lint_prose' is a `.py' script.
Set to nil to invoke `cashpw-prose-lint-prose-program' directly via shebang."
  :type '(choice (const :tag "Invoke directly" nil) string)
  :group 'cashpw-prose)

(defcustom cashpw-prose-glossary-file nil
  "Optional path overriding `lint_prose''s personal glossary file.
When nil, uses `LINT_PROSE_GLOSSARY_PATH' if non-empty, otherwise
`~/.config/lint_prose/glossary.txt'."
  :type '(choice (const :tag "Auto-discover (env or default)" nil) file)
  :group 'cashpw-prose)

(defcustom cashpw-prose-harper-program "harper-ls"
  "Executable name or absolute path for the `harper-ls' language server."
  :type 'string
  :group 'cashpw-prose)

(defcustom cashpw-prose-harper-config nil
  "Optional `:harper-ls' overrides merged into `eglot-workspace-configuration'.
When nil, `:dialect' and disabled `:linters' are read from `lint_prose''s
sibling `profiles.json' (falling back to `cashpw-prose--default-harper-config')
with `:diagnosticSeverity' defaulting to \"hint\".  Explicit keys set here
override those defaults (with `:linters' merged per rule).  Intentionally
omits `:userDictPath' so Harper keeps its local untracked user dictionary
(`~/.config/harper-ls/dictionary.txt')."
  :type 'plist
  :group 'cashpw-prose)

;;; Internal Constants & State

(defconst cashpw-prose--default-harper-config
  '(:dialect "American"
    :diagnosticSeverity "hint"
    :linters (:UseTitleCase :json-false
              :UseEllipsisCharacter :json-false
              :Dashes :json-false
              :NumericRangeEnDash :json-false))
  "Fallback `:harper-ls' config used when `lint_prose''s `profiles.json' is absent.
Intentionally omits `:userDictPath' so Harper keeps its local untracked
user dictionary (`~/.config/harper-ls/dictionary.txt'), and disables
Unicode punctuation replacements so plain ASCII authoring stays clean.")

(defconst cashpw-prose--eglot-explicit-modes
  '((org-mode :language-id "org")
    (fig-commit-mode :language-id "gitcommit")
    (gfm-mode :language-id "markdown")
    (markdown-mode :language-id "markdown")
    (jj-commit-mode :language-id "jjdescription")
    (jj-mail-mode :language-id "plaintext"))
  "Explicit prose major modes prepended ahead of Eglot's built-in `marksman'.
`fig-commit-mode' precedes `gfm-mode' and `markdown-mode' so `eglot--languageId'
matches `gitcommit' before its parent Markdown modes.")

(defconst cashpw-prose--mode-hooks
  '(org-mode-hook
    markdown-mode-hook
    gfm-mode-hook
    fig-commit-mode-hook
    text-mode-hook
    jj-commit-mode-hook
    jj-mail-mode-hook
    message-mode-hook
    notmuch-message-mode-hook
    git-commit-setup-hook
    majutsu-jjdescription-setup-hook
    emacs-everywhere-mode-hook)
  "Mode hooks that activate prose Flymake and Harper Eglot checks.")

(defconst cashpw-prose--git-commit-filename-re
  "/\\(?:COMMIT_EDITMSG\\|MERGE_MSG\\|SQUASH_MSG\\|TAG_EDITMSG\\)\\'"
  "Fallback regexp matching standard Git commit message buffers.")

(defconst cashpw-prose--org-non-prose-elements
  '(property-drawer drawer node-property
    src-block example-block fixed-width
    comment comment-block
    verbatim code inline-src-block
    latex-fragment latex-environment
    timestamp clock planning
    macro babel-call inline-babel-call)
  "Org element types whose contents are syntax or code rather than prose.")

(defconst cashpw-prose--org-prose-keywords
  '("TITLE" "SUBTITLE" "DESCRIPTION" "CAPTION")
  "Org `#+KEYWORD:' names whose values contain user-facing prose.")

(defvar cashpw-prose--workspace-config-wrapper nil
  "Cons `(WRAPPER . ORIGINAL)' tracking a wrapped workspace-config function.")

(defvar-local cashpw-prose--had-flyspell nil
  "Non-nil when `flyspell-mode' was enabled before `cashpw-prose-harper-mode'.")

(defvar-local cashpw-prose--flymake-proc nil
  "Current in-flight `lint_prose' Flymake subprocess for this buffer.")

;;; Buffer Classification

(defun cashpw-prose--phone-p ()
  "Return non-nil when running on the `personal-phone' machine profile."
  (and (fboundp 'cashpw/machine-p)
       (cashpw/machine-p 'personal-phone)))

(defun cashpw-prose--archive-buffer-p ()
  "Return non-nil when the current buffer visits an Org archive file."
  (or (and (fboundp 'cashpw/org--archive-buffer-p)
           (cashpw/org--archive-buffer-p (current-buffer)))
      (and buffer-file-name
           (string-match-p "\\.org_archive\\'" buffer-file-name))))

(defun cashpw-prose--git-commit-buffer-p ()
  "Return non-nil when the current buffer is a Git commit message buffer."
  (or (bound-and-true-p git-commit-mode)
      (and buffer-file-name
           (string-match-p
            (if (and (boundp 'git-commit-filename-regexp)
                     (stringp git-commit-filename-regexp))
                git-commit-filename-regexp
              cashpw-prose--git-commit-filename-re)
            buffer-file-name))))

(defun cashpw-prose--jj-description-buffer-p ()
  "Return non-nil when the current buffer is a Jujutsu description buffer."
  (or (bound-and-true-p majutsu-jjdescription-mode)
      (and buffer-file-name
           (string-match-p "\\.jjdescription\\'" buffer-file-name))))

;;;###autoload
(defun cashpw-prose-buffer-p (&optional buffer)
  "Return non-nil when BUFFER (default current) is a lintable prose buffer.
Uses an explicit allowlist across Org, Markdown/GFM, exact `text-mode',
Git/JJ/changelist commit modes, email compose modes, and `emacs-everywhere',
while excluding archives, read-only, hidden, remote, oversized, and
`p4-spec-mode' buffers."
  (with-current-buffer (or buffer (current-buffer))
    (and (not buffer-read-only)
         (not (string-prefix-p " " (buffer-name)))
         (not (derived-mode-p 'p4-spec-mode))
         (not (cashpw-prose--archive-buffer-p))
         (not (and buffer-file-name (file-remote-p buffer-file-name)))
         (not (and default-directory (file-remote-p default-directory)))
         (not (and cashpw-prose-max-file-length
                   (> (buffer-size) cashpw-prose-max-file-length)))
         (or (eq major-mode 'text-mode)
             (derived-mode-p 'org-mode
                             'markdown-mode
                             'gfm-mode
                             'fig-commit-mode
                             'jj-commit-mode
                             'jj-mail-mode
                             'message-mode
                             'notmuch-message-mode)
             (bound-and-true-p emacs-everywhere-mode)
             (bound-and-true-p git-commit-mode)
             (bound-and-true-p majutsu-jjdescription-mode)))))

;;; Executable Resolution

(defun cashpw-prose--resolve-executable (program fallback-name)
  "Resolve PROGRAM via absolute path, `PATH', or `~/.local/bin/FALLBACK-NAME'."
  (cond
   ((and (stringp program) (file-name-absolute-p program))
    (when (file-executable-p program)
      program))
   ((and (stringp program) (executable-find program)))
   (t
    (let ((fallback (expand-file-name fallback-name "~/.local/bin")))
      (when (file-executable-p fallback)
        fallback)))))

(defun cashpw-prose--resolve-lint-prose ()
  "Return executable path for `lint_prose', or nil if unavailable."
  (cashpw-prose--resolve-executable cashpw-prose-lint-prose-program "lint_prose"))

(defun cashpw-prose--resolve-harper ()
  "Return executable path for `harper-ls', or nil if unavailable."
  (cashpw-prose--resolve-executable cashpw-prose-harper-program "harper-ls"))

;;; Harper Eglot Server & Workspace Config

(defclass cashpw-prose-harper-server (eglot-lsp-server) ()
  :documentation "Eglot LSP server subclass for `harper-ls'.
Preserves server identity under `eglot-booster-mode' and suppresses dynamic
file-watch registration over slow or FUSE-backed workspaces.")

(cl-defmethod eglot-register-capability
  ((_server cashpw-prose-harper-server)
   (_method (eql workspace/didChangeWatchedFiles))
   _id &rest _params)
  "Ignore `workspace/didChangeWatchedFiles' registrations for `harper-ls'."
  (ignore))

(defun cashpw-prose--harper-buffer-for-uri (server uri)
  "Return the live buffer managed by SERVER for LSP URI, or nil."
  (when-let* ((path (and (stringp uri)
                         (ignore-errors (expand-file-name (eglot-uri-to-path uri))))))
    (or (cl-loop for buf in (and (fboundp 'eglot--managed-buffers)
                                 (eglot--managed-buffers server))
                 when (and (buffer-live-p buf)
                           (with-current-buffer buf
                             (or (equal buffer-file-name path)
                                 (equal (car-safe eglot--TextDocumentIdentifier-cache)
                                        path))))
                 return buf)
        (get-file-buffer path))))

(defun cashpw-prose--adjacent-snake-p (beg end)
  "Return non-nil when BEG..END is a subword of an underscore identifier.
Requires an alphanumeric character on the far side of an adjacent `_' so
Org underline or Markdown italic spans like `_typo_' are not suppressed."
  (let ((case-fold-search nil))
    (or (and (> (- beg (point-min)) 1)
             (eq (char-before beg) ?_)
             (let ((ch (char-before (1- beg))))
               (and ch (string-match-p "[A-Za-z0-9]" (char-to-string ch)))))
        (and (> (- (point-max) end) 1)
             (eq (char-after end) ?_)
             (let ((ch (char-after (1+ end))))
               (and ch (string-match-p "[A-Za-z0-9]" (char-to-string ch))))))))

(defun cashpw-prose--code-identifier-at-p (beg end)
  "Return non-nil when buffer text between BEG and END is a code identifier.
Matches `camelCase'/`PascalCase' (`[a-z][A-Z]'), acronym-prefixed PascalCase
(`[A-Z]\\{3,\\}[a-z]', keeping 2-cap Shift-slip typos like `THe'), and
`snake_case' identifiers."
  (when (< beg end)
    (let ((case-fold-search nil)
          (word (buffer-substring-no-properties beg end)))
      (or (string-match-p "[a-z][A-Z]" word)
          (string-match-p "[A-Z]\\{3,\\}[a-z]" word)
          (string-match-p "_" word)
          (cashpw-prose--adjacent-snake-p beg end)))))

(defun cashpw-prose--org-non-prose-at-p (pos)
  "Return non-nil when POS sits inside non-prose Org syntax.
Covers heading metadata (stars, TODO keyword, priority, `:tags:'), drawers
(`:PROPERTIES:', `:LOGBOOK:'), code/verbatim markup (`=verbatim=', `~code~',
`src_lang{...}'), Org link targets (`[[id:...][desc]]', keeping `desc' linted),
non-prose blocks (`#+begin_example', `#+begin_src', fixed-width, comments),
and non-prose `#+KEYWORD:' lines."
  (when (and (derived-mode-p 'org-mode)
             (< pos (point-max)))
    (save-excursion
      (goto-char pos)
      (or
       ;; Org heading metadata: stars (1), TODO (2), priority (3), tags (5).
       ;; Group 4 (heading title prose) falls through to element checks so
       ;; inline `=verbatim=' inside a heading is masked while prose stays linted.
       (and (fboundp 'org-at-heading-p)
            (org-at-heading-p)
            (boundp 'org-complex-heading-regexp)
            (save-excursion
              (beginning-of-line)
              (when (looking-at org-complex-heading-regexp)
                (cl-some (lambda (grp)
                           (let ((gb (match-beginning grp))
                                 (ge (match-end grp)))
                             (and gb ge (<= gb pos) (< pos ge))))
                         '(1 2 3 5)))))
       (when (require 'org-element nil t)
         (condition-case nil
             (let ((ctx (org-element-context)))
               (cl-some
                (lambda (el)
                  (let ((type (org-element-type el)))
                    (or (memq type cashpw-prose--org-non-prose-elements)
                        (and (eq type 'link)
                             (let ((cb (org-element-property :contents-begin el))
                                   (ce (org-element-property :contents-end el)))
                               (not (and cb ce (<= cb pos) (< pos ce)))))
                        (and (eq type 'keyword)
                             (not (member
                                   (upcase (or (org-element-property :key el) ""))
                                   cashpw-prose--org-prose-keywords))))))
                (org-element-lineage ctx nil t)))
           (error nil)))))))

(defun cashpw-prose--list-or-table-span-p (beg end)
  "Return non-nil when BEG..END spans a table row or multi-item bullet list.
Suppresses false `LongSentences' diagnostics caused by periodless list items
or table rows being concatenated into one sentence."
  (save-excursion
    (let ((is-org (derived-mode-p 'org-mode))
          (limit (max beg (1- end)))
          (list-items 0)
          (found nil)
          (more t))
      (goto-char beg)
      (beginning-of-line)
      (while (and more (not found) (<= (point) limit))
        (cond
         ((if is-org
              (and (fboundp 'org-at-table-p) (org-at-table-p))
            (looking-at-p "^[ \t]*|"))
          (setq found t))
         ((if is-org
              (and (fboundp 'org-at-item-p) (org-at-item-p))
            (looking-at-p "^[ \t]*[-*+][ \t]+"))
          (cl-incf list-items)
          (when (>= list-items 2)
            (setq found t))))
        (when (or (eobp) (not (zerop (forward-line 1))))
          (setq more nil)))
      found)))

(defun cashpw-prose--leading-indent-span-p (beg end)
  "Return non-nil when BEG..END is leading horizontal indentation on a line.
Suppresses false `Spaces' diagnostics Harper emits on nested list indentation
while keeping mid-line repeated-space diagnostics active."
  (and (< beg end)
       (save-excursion
         (goto-char beg)
         (and (= beg (line-beginning-position))
              (<= end (line-end-position))
              (string-match-p "\\`[ \t]+\\'"
                              (buffer-substring-no-properties beg end))))))

(defun cashpw-prose--suppress-harper-diag-p (diag)
  "Return non-nil when Harper LSP diagnostic plist DIAG should be suppressed.
Must be called with the target buffer current."
  (when-let* ((range (plist-get diag :range))
              (region (condition-case nil
                          (eglot-range-region range)
                        (error nil))))
    (let* ((code (plist-get diag :code))
           (beg (min (max (car region) (point-min)) (point-max)))
           (end (min (max (cdr region) beg) (point-max))))
      (or (cashpw-prose--org-non-prose-at-p beg)
          (and (equal code "LongSentences")
               (cashpw-prose--list-or-table-span-p beg end))
          (and (equal code "Spaces")
               (cashpw-prose--leading-indent-span-p beg end))
          (and (equal code "SpellCheck")
               (cashpw-prose--code-identifier-at-p beg end))))))

(defun cashpw-prose--filter-harper-diagnostics (server uri diagnostics)
  "Filter noisy Harper DIAGNOSTICS for SERVER and URI.
Returns DIAGNOSTICS unchanged when empty or when URI has no live buffer;
otherwise returns a vector with suppressed diagnostics removed."
  (if (or (null diagnostics) (zerop (length diagnostics)))
      diagnostics
    (if-let* ((buf (cashpw-prose--harper-buffer-for-uri server uri)))
        (with-current-buffer buf
          (save-excursion
            (save-restriction
              (widen)
              (vconcat
               (cl-loop for diag across diagnostics
                        unless (cashpw-prose--suppress-harper-diag-p diag)
                        collect diag)))))
      diagnostics)))

(cl-defmethod eglot-handle-notification :around
  ((server cashpw-prose-harper-server)
   (method (eql textDocument/publishDiagnostics))
   &rest params)
  "Filter noisy `harper-ls' diagnostics before Eglot reports them to Flymake."
  (let* ((uri (plist-get params :uri))
         (diagnostics (plist-get params :diagnostics))
         (filtered (if (and uri diagnostics)
                       (cashpw-prose--filter-harper-diagnostics
                        server uri diagnostics)
                     diagnostics))
         (next-params (if (eq filtered diagnostics)
                          params
                        (plist-put (copy-sequence params) :diagnostics filtered))))
    (apply #'cl-call-next-method server method next-params)))

;;;###autoload
(defun cashpw-prose-harper-p (&optional server)
  "Return non-nil when SERVER (default current Eglot server) is `harper-ls'."
  (let ((srv (or server
                 (and (fboundp 'eglot-current-server)
                      (eglot-current-server)))))
    (and srv (cl-typep srv 'cashpw-prose-harper-server))))

(defun cashpw-prose--eglot-program-entry-p (entry)
  "Return non-nil when `eglot-server-programs' ENTRY is for Harper."
  (let ((contact (cdr-safe entry)))
    (and (consp contact)
         (eq (car contact) 'cashpw-prose-harper-server))))

(defun cashpw-prose--register-eglot-programs (harper-program)
  "Register `cashpw-prose-harper-server' in `eglot-server-programs' idempotently.
Prepends explicit prose modes ahead of built-in `marksman' and appends
`text-mode' at the tail so `yaml-mode', `html-mode', and `latex-mode' are
not hijacked.  Uses HARPER-PROGRAM as the server command."
  (let* ((contact (list 'cashpw-prose-harper-server harper-program "--stdio"))
         (explicit-entry (cons cashpw-prose--eglot-explicit-modes contact))
         (text-entry (cons '(text-mode :language-id "plaintext") contact))
         (filtered (cl-remove-if #'cashpw-prose--eglot-program-entry-p
                                 eglot-server-programs)))
    (setq eglot-server-programs
          (append (list explicit-entry) filtered (list text-entry)))))

(defun cashpw-prose--profiles-json-path (&optional program)
  "Return readable sibling `profiles.json' path for `lint_prose' PROGRAM, or nil.
Checks alongside PROGRAM first, then alongside `(file-truename PROGRAM)' so
symlinked executables like `~/.local/bin/lint_prose' locate their config."
  (let ((exe (or program (cashpw-prose--resolve-lint-prose))))
    (when (and (stringp exe) (not (string-empty-p exe)))
      (let* ((local-dir (file-name-directory (expand-file-name exe)))
             (local-path (and local-dir (expand-file-name "profiles.json" local-dir)))
             (true-exe (ignore-errors (file-truename exe)))
             (true-dir (and true-exe (file-name-directory true-exe)))
             (true-path (and true-dir (expand-file-name "profiles.json" true-dir))))
        (cond
         ((and local-path (file-regular-p local-path) (file-readable-p local-path))
          local-path)
         ((and true-path (file-regular-p true-path) (file-readable-p true-path))
          true-path))))))

(defun cashpw-prose--valid-harper-token-p (value)
  "Return trimmed VALUE when it is a valid Harper dialect or rule token."
  (when (stringp value)
    (let ((trimmed (string-trim value)))
      (when (and (not (string-empty-p trimmed))
                 (not (string-prefix-p "-" trimmed))
                 (not (string-match-p "[ \t\r\n,]" trimmed)))
        trimmed))))

(defun cashpw-prose--load-harper-profiles-defaults (&optional program)
  "Load `:dialect' and `:linters' defaults from `lint_prose''s `profiles.json'.
Looks for `profiles.json' next to PROGRAM (defaulting to
`cashpw-prose--resolve-lint-prose') and its `file-truename'.  Returns a plist
with present valid `:dialect' and/or `:linters' keys, or nil when
`profiles.json' is missing, unreadable, malformed, or defines neither key."
  (when-let* ((path (cashpw-prose--profiles-json-path program)))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents path)
          (goto-char (point-min))
          (let* ((payload (json-parse-buffer :object-type 'hash-table
                                             :array-type 'list
                                             :null-object :null
                                             :false-object :json-false))
                 (result nil))
            (when (hash-table-p payload)
              (when-let* ((dialect (cashpw-prose--valid-harper-token-p
                                    (gethash "harper_dialect" payload))))
                (setq result (plist-put result :dialect dialect)))
              (let* ((missing (make-symbol "missing"))
                     (rules (gethash "harper_disabled_rules" payload missing)))
                (when (and (not (eq rules missing))
                           (listp rules)
                           (cl-every #'cashpw-prose--valid-harper-token-p rules))
                  (let ((linters nil))
                    (dolist (rule rules)
                      (let ((trimmed (string-trim rule)))
                        (setq linters
                              (plist-put linters
                                         (intern (concat ":" trimmed))
                                         :json-false))))
                    (setq result (plist-put result :linters linters))))))
            result))
      (error nil))))

(defun cashpw-prose--merge-plists (base overrides)
  "Return a new plist merging OVERRIDES onto BASE.
For keys present in both plists, values in OVERRIDES replace those in BASE."
  (let ((merged (copy-sequence base)))
    (cl-loop for (key val) on overrides by #'cddr
             do (setq merged (plist-put merged key val)))
    merged))

(defun cashpw-prose--effective-harper-config (&optional program)
  "Build the effective `:harper-ls' workspace configuration plist.
Combines `cashpw-prose--default-harper-config', valid `:dialect' and `:linters'
defaults loaded from `lint_prose''s sibling `profiles.json' (via PROGRAM or
`cashpw-prose--resolve-lint-prose'), and explicit overrides from
`cashpw-prose-harper-config' (merging `:linters' per rule).  Omits `:linters'
when empty so JSON encoding does not emit a null linters map."
  (let* ((base (cashpw-prose--merge-plists
                cashpw-prose--default-harper-config
                (cashpw-prose--load-harper-profiles-defaults program)))
         (overrides cashpw-prose-harper-config)
         (override-linters (plist-member overrides :linters))
         (effective-linters
          (cond
           ((not override-linters) (copy-sequence (plist-get base :linters)))
           ((null (cadr override-linters)) nil)
           (t (cashpw-prose--merge-plists
               (plist-get base :linters) (cadr override-linters)))))
         (config (cashpw-prose--merge-plists
                  (list :dialect (plist-get base :dialect)
                        :diagnosticSeverity (plist-get base :diagnosticSeverity))
                  overrides)))
    (if effective-linters
        (plist-put config :linters effective-linters)
      (cl-remf config :linters)
      config)))

(defun cashpw-prose--merge-workspace-config (existing harper-config)
  "Return Eglot workspace config merging `:harper-ls' HARPER-CONFIG.
Preserves EXISTING entries whether EXISTING is nil, an alist (for example
`:ccls' on macOS), a plist, or a unary function."
  (cond
   ((null existing)
    ;; Store as an alist so downstream `(add-to-list 'eglot-workspace-configuration ...)'
    ;; calls stay structurally valid; `eglot--workspace-configuration-plist'
    ;; converts alists into plists identically.
    (list (cons :harper-ls harper-config)))
   ((functionp existing)
    (let* ((orig (if (and cashpw-prose--workspace-config-wrapper
                          (eq existing (car cashpw-prose--workspace-config-wrapper)))
                     (cdr cashpw-prose--workspace-config-wrapper)
                   existing))
           (wrapper (lambda (server)
                      (cashpw-prose--merge-workspace-config
                       (funcall orig server)
                       harper-config))))
      (setq cashpw-prose--workspace-config-wrapper (cons wrapper orig))
      wrapper))
   ((and (consp existing) (consp (car existing)))
    (cons (cons :harper-ls harper-config)
          (cl-remove :harper-ls existing :key #'car-safe :test #'eq)))
   ((and (consp existing) (keywordp (car existing)))
    (plist-put (copy-sequence existing) :harper-ls harper-config))
   (t
    (list (cons :harper-ls harper-config)))))

(defun cashpw-prose--eglot-language-id (orig-fn &optional server)
  "Adjust `eglot--languageId' for `cashpw-prose-harper-server' buffers.
Return nil for unmanaged non-prose buffers so a running `harper-ls' server
cannot auto-attach to archives, read-only buffers, oversized files, or
non-prose `text-mode' derivatives.  Override commit minor modes running on
`text-mode' to report `gitcommit' or `jjdescription'."
  (let* ((srv (or server
                  (and (fboundp 'eglot-current-server)
                       (eglot-current-server))))
         (lang (if server (funcall orig-fn server) (funcall orig-fn))))
    (cond
     ((not (and lang (cl-typep srv 'cashpw-prose-harper-server)))
      lang)
     ((and (not (bound-and-true-p eglot--managed-mode))
           (not (cashpw-prose-buffer-p)))
      nil)
     ((cashpw-prose--git-commit-buffer-p)
      "gitcommit")
     ((cashpw-prose--jj-description-buffer-p)
      "jjdescription")
     (t lang))))

(defun cashpw-prose--eglot-maybe-activate-p (&rest _)
  "Prevent `harper-ls' from auto-attaching to non-prose buffers.
Installed as `:before-while' advice on `eglot--maybe-activate-editing-mode'."
  (or (not (cashpw-prose-harper-p))
      (cashpw-prose-buffer-p)))

;;; Harper Code Actions & Minor Mode

(defun cashpw-prose--harper-dict-command (arg)
  "Return the Harper dictionary LSP command name for prefix argument ARG.
No prefix selects user dictionary, `C-u' selects workspace dictionary, and
`C-u C-u' selects file dictionary."
  (let ((num (if arg (prefix-numeric-value arg) 1)))
    (cond
     ((>= num 16) "HarperAddToFileDict")
     ((>= num 4) "HarperAddToWSDict")
     (t "HarperAddToUserDict"))))

(defun cashpw-prose--action-slot (action slot)
  "Read SLOT (a symbol) from EIEIO `refactor-action' or plist ACTION."
  (if (and (fboundp 'eieio-object-p) (eieio-object-p action))
      (slot-value action slot)
    (plist-get action (intern (concat ":" (symbol-name slot))))))

(defun cashpw-prose--action-command (action)
  "Extract the LSP command string from `refactor-action' ACTION, or nil.
Supports both bare LSP `Command' objects (string `:command') and `CodeAction'
objects (nested `:command' plist)."
  (let* ((data (cashpw-prose--action-slot action 'data))
         (cmd (plist-get data :command)))
    (cond
     ((stringp cmd) cmd)
     ((listp cmd) (plist-get cmd :command))
     (t nil))))

(defun cashpw-prose--harper-action-bounds ()
  "Return `(BEG END)' bounds for Harper code actions at point."
  (cond
   ((use-region-p)
    (list (region-beginning) (region-end)))
   (t
    (let* ((all-diags (and (fboundp 'flymake-diagnostics)
                           (flymake-diagnostics (point) (point))))
           (eglot-diags
            (if (fboundp 'flymake-diagnostic-backend)
                (cl-remove-if-not
                 (lambda (diag)
                   (eq (flymake-diagnostic-backend diag) 'eglot-flymake-backend))
                 all-diags)
              all-diags)))
      (cond
       (eglot-diags
        (cl-loop for diag in eglot-diags
                 minimizing (flymake-diagnostic-beg diag) into beg
                 maximizing (flymake-diagnostic-end diag) into end
                 finally (cl-return (list beg end))))
       ((when-let* ((bounds (bounds-of-thing-at-point 'word)))
          (list (car bounds) (cdr bounds))))
       (t
        (list (point) (point))))))))

;;;###autoload
(defun cashpw-prose-harper-correct-at-point ()
  "Invoke interactive code actions (`refactor') at point for Harper fixes."
  (interactive)
  (require 'refactor nil t)
  (unless (fboundp 'refactor)
    (user-error "Interactive Harper corrections require `refactor' support"))
  (call-interactively #'refactor))

(defun cashpw-prose--glossary-path ()
  "Resolve the target `lint_prose' personal glossary file path.
Checks `cashpw-prose-glossary-file', then non-empty `LINT_PROSE_GLOSSARY_PATH',
then `~/.config/lint_prose/glossary.txt'.  Signals `user-error' if the path is
an existing directory."
  (let* ((env-path (let ((raw (getenv "LINT_PROSE_GLOSSARY_PATH")))
                     (when (stringp raw)
                       (let ((trimmed (string-trim raw)))
                         (unless (string-empty-p trimmed)
                           trimmed)))))
         (raw-path (cond
                    ((and (stringp cashpw-prose-glossary-file)
                          (not (string-empty-p
                                (string-trim cashpw-prose-glossary-file))))
                     (string-trim cashpw-prose-glossary-file))
                    (env-path env-path)
                    (t "~/.config/lint_prose/glossary.txt")))
         (expanded (expand-file-name raw-path)))
    (when (file-directory-p expanded)
      (user-error "Glossary path is a directory: %s" expanded))
    expanded))

(defun cashpw-prose--normalize-glossary-term (term)
  "Validate and trim glossary TERM, signaling `user-error' if empty or multiline."
  (unless (stringp term)
    (user-error "No glossary term at point"))
  (let ((trimmed (string-trim term)))
    (when (string-empty-p trimmed)
      (user-error "Glossary term must not be empty"))
    (when (string-match-p "[\r\n]" trimmed)
      (user-error "Glossary term must be a single line"))
    trimmed))

(defun cashpw-prose--normalize-extracted-term (term)
  "Normalize auto-extracted TERM, stripping plural `s' from uppercase acronyms."
  (let ((trimmed (string-trim term))
        (case-fold-search nil))
    (if (string-match-p "\\`[A-Z]\\{3,\\}s\\'" trimmed)
        (substring trimmed 0 -1)
      trimmed)))

(defun cashpw-prose--unexpanded-acronym-diag-at-point ()
  "Return the `cashpw-prose-flymake' unexpanded-acronym diagnostic at point.
Skips reverse-definition findings (`ACR (Full Name)'), which should be
rewritten rather than silenced via the glossary."
  (when (and (fboundp 'flymake-diagnostics)
             (fboundp 'flymake-diagnostic-backend)
             (fboundp 'flymake-diagnostic-text))
    (cl-find-if
     (lambda (diag)
       (and (eq (flymake-diagnostic-backend diag) 'cashpw-prose-flymake)
            (let ((raw (flymake-diagnostic-text diag)))
              (when (stringp raw)
                (let ((text (string-trim raw)))
                  (and (string-prefix-p "[unexpanded-acronym] " text)
                       (not (string-match-p "expanded in reverse order" text))))))))
     (flymake-diagnostics (point) (point)))))

(defun cashpw-prose--glossary-term-at-point ()
  "Return a candidate glossary term from region, acronym diagnostic, or word."
  (cond
   ((use-region-p)
    (let ((text (string-trim
                 (buffer-substring-no-properties
                  (region-beginning) (region-end)))))
      (unless (string-empty-p text)
        text)))
   (t
    (let ((diag (cashpw-prose--unexpanded-acronym-diag-at-point)))
      (or (when diag
            (let ((span (string-trim
                         (buffer-substring-no-properties
                          (flymake-diagnostic-beg diag)
                          (flymake-diagnostic-end diag)))))
              (when (and (not (string-empty-p span))
                         (not (string-match-p "[ \t\r\n()]" span)))
                (cashpw-prose--normalize-extracted-term span))))
          (when-let* ((bounds (bounds-of-thing-at-point 'word)))
            (let ((word (buffer-substring-no-properties
                         (car bounds) (cdr bounds))))
              (unless (string-empty-p word)
                (cashpw-prose--normalize-extracted-term word)))))))))

(defun cashpw-prose--read-glossary-terms (path)
  "Return list of existing non-comment glossary terms from PATH."
  (when (file-exists-p path)
    (with-temp-buffer
      (insert-file-contents path)
      (cl-loop for line in (split-string (buffer-string) "\n")
               for trimmed = (string-trim line)
               unless (or (string-empty-p trimmed)
                          (string-prefix-p "#" trimmed))
               collect trimmed))))

(defun cashpw-prose--append-glossary-term (term path)
  "Append TERM to glossary file PATH if not already present.
Returns `added' when written, or `exists' when TERM is already recorded."
  (let ((existing (cashpw-prose--read-glossary-terms path)))
    (if (member term existing)
        'exists
      (let* ((dir (file-name-directory path))
             (attrs (and (file-exists-p path) (file-attributes path)))
             (needs-leading-nl
              (and attrs
                   (> (file-attribute-size attrs) 0)
                   (with-temp-buffer
                     (insert-file-contents path)
                     (not (eq (char-before (point-max)) ?\n)))))
             (coding-system-for-write 'utf-8-unix))
        (when dir
          (make-directory dir t))
        (write-region (concat (if needs-leading-nl "\n" "") term "\n")
                      nil path 'append 'silent)
        'added))))

(defun cashpw-prose--refresh-lint-prose-flymake ()
  "Re-run Flymake in the current buffer when `cashpw-prose-flymake' is active."
  (when (and (bound-and-true-p flymake-mode)
             (fboundp 'flymake-start)
             (memq #'cashpw-prose-flymake flymake-diagnostic-functions))
    (flymake-start)))

;;;###autoload
(defun cashpw-prose-add-glossary-term (&optional arg term)
  "Add the term or acronym at point to `lint_prose''s personal glossary.
Uses the active region, the highlighted `[unexpanded-acronym]' diagnostic, or
the word at point (normalizing plural uppercase acronyms like `LAPs' to `LAP').
With prefix ARG (`C-u') or when nothing is at point, prompts in the minibuffer.
When called non-interactively, TERM overrides extraction from point.  Appends
to `cashpw-prose-glossary-file', `LINT_PROSE_GLOSSARY_PATH', or
`~/.config/lint_prose/glossary.txt' and refreshes Flymake."
  (interactive "P")
  (let* ((candidate (or term (cashpw-prose--glossary-term-at-point)))
         (chosen (if (and (null term) (or arg (null candidate)))
                     (read-string "Add lint_prose glossary term: " candidate)
                   candidate))
         (normalized (cashpw-prose--normalize-glossary-term chosen))
         (path (cashpw-prose--glossary-path))
         (status (cashpw-prose--append-glossary-term normalized path))
         (short-path (abbreviate-file-name path)))
    (when (use-region-p)
      (deactivate-mark))
    (cashpw-prose--refresh-lint-prose-flymake)
    (if (eq status 'added)
        (message "Added \"%s\" to lint_prose glossary (%s)" normalized short-path)
      (message "\"%s\" is already in lint_prose glossary (%s)" normalized short-path))
    normalized))

;;;###autoload
(defun cashpw-prose-harper-add-word (&optional arg)
  "Add the flagged word at point to a Harper dictionary in one keystroke.
With no prefix ARG, runs `HarperAddToUserDict'; if Harper has no action at
point and `lint_prose' flagged an unexpanded acronym at point, falls back to
`cashpw-prose-add-glossary-term'.  With `C-u', runs `HarperAddToWSDict'.
With `C-u C-u', runs `HarperAddToFileDict'."
  (interactive "P")
  (require 'refactor nil t)
  (unless (and (fboundp 'refactor) (fboundp 'refactor-backend-execute))
    (user-error "Harper dictionary actions require `refactor' support"))
  (unless (cashpw-prose-harper-p)
    (user-error "Current buffer is not managed by `harper-ls'"))
  (pcase-let* ((target-cmd (cashpw-prose--harper-dict-command arg))
               (`(,beg ,end) (cashpw-prose--harper-action-bounds))
               ;; Pass nil RKIND so bare LSP Command actions (nil :kind) are kept.
               (actions (refactor beg end nil nil))
               (match (cl-find target-cmd actions
                               :key #'cashpw-prose--action-command
                               :test #'equal)))
    (cond
     (match
      (refactor-backend-execute (cashpw-prose--action-slot match 'backend) match)
      (message "%s" (or (cashpw-prose--action-slot match 'title) target-cmd))
      match)
     ((and (null arg) (cashpw-prose--unexpanded-acronym-diag-at-point))
      (cashpw-prose-add-glossary-term nil))
     (t
      (user-error "No Harper %s action at point" target-cmd)))))

(defvar cashpw-prose-lint-mode-map (make-sparse-keymap)
  "Keymap active in prose buffers checked by `cashpw-prose-flymake'.")

(defvar cashpw-prose-harper-mode-map (make-sparse-keymap)
  "Keymap active in buffers managed by `harper-ls'.")

(with-eval-after-load 'evil
  (evil-define-key* '(normal visual) cashpw-prose-lint-mode-map
    (kbd "zG") #'cashpw-prose-add-glossary-term)
  (evil-define-key* 'motion cashpw-prose-lint-mode-map
    (kbd "]s") #'flymake-goto-next-error
    (kbd "[s") #'flymake-goto-prev-error)
  (evil-define-key* 'normal cashpw-prose-harper-mode-map
    (kbd "z=") #'cashpw-prose-harper-correct-at-point
    (kbd "zg") #'cashpw-prose-harper-add-word)
  (evil-define-key* '(normal visual) cashpw-prose-harper-mode-map
    (kbd "zG") #'cashpw-prose-add-glossary-term)
  (evil-define-key* 'motion cashpw-prose-harper-mode-map
    (kbd "]s") #'flymake-goto-next-error
    (kbd "[s") #'flymake-goto-prev-error))

;;;###autoload
(define-minor-mode cashpw-prose-lint-mode
  "Buffer-local minor mode active while `cashpw-prose-flymake' is enabled.
Provides Evil `zG' (`cashpw-prose-add-glossary-term') and `]s' / `[s' Flymake
diagnostic navigation even when `harper-ls' is not attached."
  :lighter nil
  :keymap cashpw-prose-lint-mode-map
  (when (fboundp 'evil-normalize-keymaps)
    (evil-normalize-keymaps)))

;;;###autoload
(define-minor-mode cashpw-prose-harper-mode
  "Buffer-local minor mode active while `harper-ls' manages the buffer.
Handles reversible `flyspell-mode' handoff, drops Eglot CAPF, restores
`cashpw-prose-flymake' after Eglot resets `flymake-diagnostic-functions',
and enables Evil spell-key parity (`z=', `zg', `zG', `]s', `[s')."
  :lighter nil
  :keymap cashpw-prose-harper-mode-map
  (if cashpw-prose-harper-mode
      (progn
        (setq cashpw-prose--had-flyspell (bound-and-true-p flyspell-mode))
        (when (and cashpw-prose--had-flyspell (fboundp 'flyspell-mode))
          (flyspell-mode -1))
        (remove-hook 'completion-at-point-functions #'eglot-completion-at-point t)
        (unless (cashpw-prose--phone-p)
          (add-hook 'flymake-diagnostic-functions #'cashpw-prose-flymake nil t)
          (when (and (bound-and-true-p flymake-mode)
                     (get-buffer-window (current-buffer) t))
            (flymake-start '(post-command on-display)))))
    (when cashpw-prose--had-flyspell
      (setq cashpw-prose--had-flyspell nil)
      (when (fboundp 'flyspell-mode)
        (flyspell-mode 1))))
  (when (fboundp 'evil-normalize-keymaps)
    (evil-normalize-keymaps)))

(defun cashpw-prose--eglot-managed-mode-hook ()
  "Toggle `cashpw-prose-harper-mode' when `harper-ls' attaches or detaches."
  (if (and (bound-and-true-p eglot--managed-mode)
           (cashpw-prose-harper-p))
      (cashpw-prose-harper-mode 1)
    (when (bound-and-true-p cashpw-prose-harper-mode)
      (cashpw-prose-harper-mode -1))))

;;; `lint_prose' Flymake Backend

(defun cashpw-prose--buffer-lint-spec ()
  "Return lint options plist for the current buffer.
Result has keys `:profile', `:syntax', and `:no-required-footers'."
  (cond
   ((or (derived-mode-p 'fig-commit-mode 'jj-commit-mode 'jj-mail-mode)
        (cashpw-prose--jj-description-buffer-p))
    (list :profile "cl-desc" :syntax "commit" :no-required-footers t))
   ((cashpw-prose--git-commit-buffer-p)
    (list :profile "human-doc" :syntax "commit" :no-required-footers nil))
   ((derived-mode-p 'notmuch-message-mode 'message-mode)
    (list :profile "human-doc" :syntax "email" :no-required-footers nil))
   ((derived-mode-p 'org-mode)
    (list :profile "human-doc" :syntax "org" :no-required-footers nil))
   (t
    (list :profile "human-doc" :syntax "markdown" :no-required-footers nil))))

(defun cashpw-prose--build-command (program spec filename)
  "Build the `lint_prose' argument list for PROGRAM, SPEC, and FILENAME.
Passes `--no-harper' because Emacs runs `harper-ls' directly over Eglot.
When PROGRAM resolves (via `file-truename') to a `.py' script and
`cashpw-prose-python-executable' is available, invokes `python3 -S -B' to
skip site-customization startup overhead."
  (let* ((true-path (file-truename program))
         (python (and cashpw-prose-python-executable
                      (executable-find cashpw-prose-python-executable)))
         (prefix (if (and python (string-suffix-p ".py" true-path))
                     (list python "-S" "-B" true-path)
                   (list program)))
         (args (append
                (list (concat "--profile=" (plist-get spec :profile))
                      (concat "--syntax=" (plist-get spec :syntax))
                      "--format=json"
                      "--no-harper"
                      (concat "--stdin-filename="
                              (if (and (stringp filename)
                                       (not (string-empty-p filename)))
                                  filename
                                "<stdin>")))
                (when (plist-get spec :no-required-footers)
                  (list "--no-required-footers"))
                (list "-"))))
    (append prefix args)))

(defun cashpw-prose--severity-type (severity)
  "Map `lint_prose' SEVERITY string to a Flymake diagnostic type symbol."
  (pcase severity
    ("error" :error)
    ("warning" :warning)
    (_ :note)))

(defun cashpw-prose--single-line (text)
  "Collapse embedded line breaks in TEXT into spaces and trim whitespace."
  (if (stringp text)
      (string-trim (replace-regexp-in-string "[\n\r]+" " " text))
    ""))

(defun cashpw-prose--format-message (rule message fix)
  "Format single-line Flymake diagnostic text for RULE, MESSAGE, and FIX.
Emits `[RULE] MESSAGE', appending ` (FIX)' when FIX is non-empty."
  (let* ((clean-rule (cashpw-prose--single-line rule))
         (clean-msg (cashpw-prose--single-line message))
         (clean-fix (cashpw-prose--single-line fix))
         (base (if (string-empty-p clean-rule)
                   clean-msg
                 (format "[%s] %s" clean-rule clean-msg))))
    (if (string-empty-p clean-fix)
        base
      (format "%s (%s)" base clean-fix))))

(defun cashpw-prose--finding-region (buffer line col match)
  "Compute a line-clamped `(BEG . END)' region in BUFFER for LINE, COL, MATCH.
Highlights MATCH literally when it occurs at `(LINE, COL)' on that line;
otherwise clamps safely within line bounds so out-of-range columns never
spill onto the following line."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (forward-line (max 0 (1- (if (integerp line) line 1))))
        (let* ((bol (line-beginning-position))
               (eol (line-end-position))
               (beg (if (and (integerp col) (> col 0))
                        (min eol (+ bol (1- col)))
                      (save-excursion
                        (goto-char bol)
                        (skip-chars-forward " \t")
                        (point))))
               (match-len (if (stringp match) (length match) 0)))
          (cond
           ((and (> match-len 0)
                 (<= (+ beg match-len) eol)
                 (string= (buffer-substring-no-properties beg (+ beg match-len))
                          match))
            (cons beg (+ beg match-len)))
           ((< beg eol)
            (goto-char beg)
            (if (looking-at "[^ \t\n]+")
                (cons beg (min eol (match-end 0)))
              (cons beg (min eol (1+ beg)))))
           ((< bol eol)
            (cons (max bol (1- eol)) eol))
           (t
            (cons bol eol))))))))

(defun cashpw-prose--parse-json-output (stdout-buf source-buf)
  "Parse `lint_prose --format=json' from STDOUT-BUF for SOURCE-BUF.
Return a list of Flymake diagnostic objects."
  (with-current-buffer stdout-buf
    (goto-char (point-min))
    (let* ((payload (json-parse-buffer :object-type 'hash-table
                                       :array-type 'list
                                       :null-object nil
                                       :false-object nil))
           (findings (and (hash-table-p payload)
                          (gethash "findings" payload))))
      (unless (and (hash-table-p payload) (listp findings))
        (error "Unexpected JSON root shape from lint_prose"))
      (cl-loop for item in findings
               when (hash-table-p item)
               collect
               (let* ((line (gethash "line" item))
                      (col (gethash "col" item))
                      (rule (gethash "rule" item))
                      (severity (cashpw-prose--severity-type
                                 (gethash "severity" item)))
                      (match (gethash "match" item))
                      (msg (gethash "message" item))
                      (fix (gethash "fix" item))
                      (region (cashpw-prose--finding-region
                               source-buf line col match))
                      (text (cashpw-prose--format-message rule msg fix)))
                 (flymake-make-diagnostic
                  source-buf (car region) (cdr region) severity text))))))

;;;###autoload
(defun cashpw-prose-flymake (report-fn &rest _args)
  "Flymake backend running `lint_prose' asynchronously over stdin.
Calls REPORT-FN with Flymake diagnostics.  Short-circuits cleanly for
non-prose buffers, non-displayed buffers, phone hosts, or missing binaries."
  (let ((program (unless (cashpw-prose--phone-p)
                   (cashpw-prose--resolve-lint-prose))))
    (cond
     ((or (null program)
          (not (cashpw-prose-buffer-p))
          (not (get-buffer-window (current-buffer) t)))
      (funcall report-fn nil))
     (t
      (when (process-live-p cashpw-prose--flymake-proc)
        (kill-process cashpw-prose--flymake-proc))
      (let* ((source (current-buffer))
             (spec (cashpw-prose--buffer-lint-spec))
             (filename (or buffer-file-name (buffer-name)))
             (cmd (cashpw-prose--build-command program spec filename))
             (stdout-buf (generate-new-buffer " *cashpw-prose-flymake*"))
             (stderr-buf (generate-new-buffer " *cashpw-prose-flymake-stderr*"))
             (stderr-proc (make-pipe-process
                           :name "cashpw-prose-flymake-stderr"
                           :buffer stderr-buf
                           :noquery t
                           :sentinel #'ignore))
             (default-directory temporary-file-directory)
             (proc
              (make-process
               :name "cashpw-prose-flymake"
               :noquery t
               :connection-type 'pipe
               :buffer stdout-buf
               :stderr stderr-proc
               :command cmd
               :sentinel
               (lambda (p _event)
                 (when (memq (process-status p) '(exit signal))
                   (unwind-protect
                       (when (and (buffer-live-p source)
                                  (eq p (buffer-local-value
                                         'cashpw-prose--flymake-proc source)))
                         (with-current-buffer source
                           (setq cashpw-prose--flymake-proc nil))
                         (if (and (eq (process-status p) 'exit)
                                  (memq (process-exit-status p) '(0 1)))
                             (condition-case err
                                 (let ((diags (cashpw-prose--parse-json-output
                                               stdout-buf source)))
                                   (funcall report-fn diags))
                               (error
                                (let ((msg (format "cashpw-prose: invalid JSON output: %s"
                                                   (error-message-string err))))
                                  (flymake-log :warning "%s" msg)
                                  (funcall report-fn :panic :explanation msg))))
                           (let* ((err-text
                                   (if (buffer-live-p stderr-buf)
                                       (cashpw-prose--single-line
                                        (with-current-buffer stderr-buf
                                          (buffer-string)))
                                     ""))
                                  (msg (format "cashpw-prose exited with status %s%s"
                                               (process-exit-status p)
                                               (if (string-empty-p err-text)
                                                   ""
                                                 (concat ": " err-text)))))
                             (flymake-log :warning "%s" msg)
                             (funcall report-fn :panic :explanation msg))))
                     (when (process-live-p stderr-proc)
                       (delete-process stderr-proc))
                     (when (buffer-live-p stdout-buf)
                       (kill-buffer stdout-buf))
                     (when (buffer-live-p stderr-buf)
                       (kill-buffer stderr-buf))))))))
        (setq cashpw-prose--flymake-proc proc)
        (condition-case nil
            (save-restriction
              (widen)
              (process-send-region proc (point-min) (point-max))
              (process-send-eof proc))
          (file-error nil)))))))

;; Read-only external analyzer: safe on `/tmp' and fileless buffers in Flymake 1.4.8+.
(put 'cashpw-prose-flymake 'flymake-always-safe t)

;;; Setup & Hooks

(defun cashpw-prose--enable-buffer ()
  "Register prose Flymake and Harper Eglot in the current prose buffer."
  (when (and (not (cashpw-prose--phone-p))
             (cashpw-prose-buffer-p))
    (when (cashpw-prose--resolve-lint-prose)
      (add-hook 'flymake-diagnostic-functions #'cashpw-prose-flymake nil t)
      (cashpw-prose-lint-mode 1)
      (unless (bound-and-true-p flymake-mode)
        (flymake-mode 1)))
    (when (and buffer-file-name
               (cashpw-prose--resolve-harper)
               (not (bound-and-true-p eglot--managed-mode)))
      (eglot-ensure))))

(defun cashpw-prose--setup-harper (harper-program)
  "Configure Eglot for `harper-ls' using HARPER-PROGRAM."
  (cashpw-prose--register-eglot-programs harper-program)
  (setq-default eglot-workspace-configuration
                (cashpw-prose--merge-workspace-config
                 (default-value 'eglot-workspace-configuration)
                 (cashpw-prose--effective-harper-config)))
  (advice-add 'eglot--languageId :around #'cashpw-prose--eglot-language-id)
  (advice-add 'eglot--maybe-activate-editing-mode
              :before-while #'cashpw-prose--eglot-maybe-activate-p)
  (add-hook 'eglot-managed-mode-hook #'cashpw-prose--eglot-managed-mode-hook))

;;;###autoload
(defun cashpw-prose-setup ()
  "Wire up live prose linting with `harper-ls' and `lint_prose'.
Maps `\\.jjdescription\\'' to `text-mode' in `auto-mode-alist'.  Skips Eglot
and Flymake hook registration on `personal-phone' or when executables are
absent."
  (add-to-list 'auto-mode-alist '("\\.jjdescription\\'" . text-mode) 'append)
  (unless (cashpw-prose--phone-p)
    (let ((harper (cashpw-prose--resolve-harper))
          (lint-prose (cashpw-prose--resolve-lint-prose)))
      (when harper
        (cashpw-prose--setup-harper harper))
      (when (or harper lint-prose)
        (dolist (hook cashpw-prose--mode-hooks)
          (add-hook hook #'cashpw-prose--enable-buffer))))))

(provide 'cashpw-prose)
;;; cashpw-prose.el ends here
