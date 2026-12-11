;;; cashpw-prose-test.el --- Tests for cashpw-prose.el -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic, offline ERT suite for `cashpw-prose'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'eglot)
(require 'flymake)
(require 'org)
(unless (boundp 'org-archive-tag)
  (require 'org-archive nil t))
(unless (fboundp 'org-check-running-clock)
  (require 'org-clock nil t))
(require 'refactor nil t)
(require 'cashpw-prose)

;; Declare optional minor-mode variables dynamic so `let' bindings work under
;; `lexical-binding: t'.
(defvar emacs-everywhere-mode nil)
(defvar flyspell-mode nil)
(defvar git-commit-mode nil)
(defvar majutsu-jjdescription-mode nil)

;; Define minimal test major modes when optional packages are not on `load-path'.
(unless (fboundp 'markdown-mode)
  (define-derived-mode markdown-mode text-mode "Markdown"))
(unless (fboundp 'gfm-mode)
  (define-derived-mode gfm-mode markdown-mode "GFM"))
(unless (fboundp 'fig-commit-mode)
  (define-derived-mode fig-commit-mode gfm-mode "FigCommit"))
(unless (fboundp 'jj-commit-mode)
  (define-derived-mode jj-commit-mode text-mode "JJCommit"))
(unless (fboundp 'jj-mail-mode)
  (define-derived-mode jj-mail-mode text-mode "JJMail"))
(unless (fboundp 'message-mode)
  (define-derived-mode message-mode text-mode "Message"))
(unless (fboundp 'notmuch-message-mode)
  (define-derived-mode notmuch-message-mode message-mode "NotmuchMessage"))
(unless (fboundp 'yaml-mode)
  (define-derived-mode yaml-mode text-mode "YAML"))
(unless (fboundp 'html-mode)
  (define-derived-mode html-mode text-mode "HTML"))
(unless (fboundp 'latex-mode)
  (define-derived-mode latex-mode text-mode "LaTeX"))
(unless (fboundp 'rst-mode)
  (define-derived-mode rst-mode text-mode "RST"))
(unless (fboundp 'p4-spec-mode)
  (defun p4-spec-mode ()
    "Test stand-in mimicking `p4-spec-mode' (does not derive from `text-mode')."
    (kill-all-local-variables)
    (setq major-mode 'p4-spec-mode)))

;;; Fixture Helpers

(defmacro cashpw-prose-test--with-buffer (name &rest body)
  "Create a non-hidden buffer named NAME, run BODY in it, and kill it."
  (declare (indent 1))
  `(let ((buf (generate-new-buffer ,name)))
     (unwind-protect
         (with-current-buffer buf
           ,@body)
       (when (buffer-live-p buf)
         (with-current-buffer buf (set-buffer-modified-p nil))
         (kill-buffer buf)))))

(defmacro cashpw-prose-test--with-temp-dir (var &rest body)
  "Bind VAR to a temporary directory and delete it after BODY."
  (declare (indent 1))
  `(let ((,var (make-temp-file "cashpw-prose-test-" t)))
     (unwind-protect
         (progn ,@body)
       (when (file-directory-p ,var)
         (delete-directory ,var t)))))

(defmacro cashpw-prose-test--with-servers (bindings &rest body)
  "Bind Eglot server test instances per BINDINGS `((VAR CLASS) ...)' and clean up."
  (declare (indent 1))
  (let ((procs-sym (make-symbol "procs"))
        (bufs-sym (make-symbol "bufs")))
    `(let (,procs-sym ,bufs-sym)
       (unwind-protect
           (let ,(mapcar
                  (lambda (spec)
                    (pcase-let ((`(,var ,class) spec))
                      `(,var
                        (let* ((buf (generate-new-buffer " *cashpw-prose-srv*"))
                               (proc (make-pipe-process
                                      :name ,(symbol-name var)
                                      :buffer buf
                                      :noquery t
                                      :sentinel #'ignore)))
                          (push proc ,procs-sym)
                          (push buf ,bufs-sym)
                          (make-instance ',class :name ,(symbol-name var)
                                         :process proc)))))
                  bindings)
             ,@body)
         (dolist (p ,procs-sym)
           (when (process-live-p p) (delete-process p)))
         (dolist (b ,bufs-sym)
           (when (buffer-live-p b) (kill-buffer b)))))))

(defun cashpw-prose-test--write-executable (path content)
  "Write executable script CONTENT to PATH."
  (with-temp-file path
    (insert content))
  (set-file-modes path #o755)
  path)

(defun cashpw-prose-test--wait-until (pred &optional timeout)
  "Accept process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5.0))))
    (while (and (not (funcall pred))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall pred)))

;;; Buffer Classification Tests

(ert-deftest cashpw-prose-test-buffer-predicate-allowlist-and-exclusions ()
  "Verify allowlisted prose surfaces and all buffer exclusions."
  ;; Allowlisted major modes.
  (dolist (mode '(org-mode
                  markdown-mode
                  gfm-mode
                  fig-commit-mode
                  text-mode
                  jj-commit-mode
                  jj-mail-mode
                  message-mode
                  notmuch-message-mode))
    (cashpw-prose-test--with-buffer "prose-test.txt"
      (funcall mode)
      (should (cashpw-prose-buffer-p))))
  ;; Minor modes on `text-mode' or `fundamental-mode'.
  (cashpw-prose-test--with-buffer "COMMIT_EDITMSG"
    (text-mode)
    (let ((git-commit-mode t))
      (should (cashpw-prose-buffer-p))))
  (cashpw-prose-test--with-buffer "editor.jjdescription"
    (text-mode)
    (let ((majutsu-jjdescription-mode t))
      (should (cashpw-prose-buffer-p))))
  (cashpw-prose-test--with-buffer "emacs-everywhere-1"
    (fundamental-mode)
    (let ((emacs-everywhere-mode t))
      (should (cashpw-prose-buffer-p))))
  ;; Excluded non-prose modes (including `text-mode' derivatives).
  (dolist (mode '(yaml-mode html-mode latex-mode rst-mode emacs-lisp-mode p4-spec-mode))
    (cashpw-prose-test--with-buffer "non-prose-test"
      (funcall mode)
      (should-not (cashpw-prose-buffer-p))))
  ;; `p4-spec-mode' stays excluded even if `emacs-everywhere-mode' were active.
  (cashpw-prose-test--with-buffer "p4-spec-test"
    (p4-spec-mode)
    (let ((emacs-everywhere-mode t))
      (should-not (cashpw-prose-buffer-p))))
  ;; Org archive exclusion via filename suffix and helper function.
  (cashpw-prose-test--with-buffer "notes.org_archive"
    (org-mode)
    (setq buffer-file-name "/tmp/notes.org_archive")
    (should-not (cashpw-prose-buffer-p)))
  (cashpw-prose-test--with-buffer "archive-via-fn.org"
    (org-mode)
    (cl-letf (((symbol-function 'cashpw/org--archive-buffer-p)
               (lambda (_buf) t)))
      (should-not (cashpw-prose-buffer-p))))
  ;; Read-only, hidden, TRAMP remote, and oversized exclusions.
  (cashpw-prose-test--with-buffer "readonly.org"
    (org-mode)
    (setq buffer-read-only t)
    (should-not (cashpw-prose-buffer-p)))
  (with-temp-buffer
    (org-mode)
    (should (string-prefix-p " " (buffer-name)))
    (should-not (cashpw-prose-buffer-p)))
  (cashpw-prose-test--with-buffer "remote.org"
    (org-mode)
    (setq buffer-file-name "/ssh:example.com:/tmp/remote.org")
    (should-not (cashpw-prose-buffer-p)))
  (cashpw-prose-test--with-buffer "remote-dir.org"
    (org-mode)
    (setq default-directory "/ssh:example.com:/tmp/")
    (should-not (cashpw-prose-buffer-p)))
  (cashpw-prose-test--with-buffer "size-check.org"
    (org-mode)
    (let ((cashpw-prose-max-file-length 10))
      (insert (make-string 10 ?a))
      (should (cashpw-prose-buffer-p))
      (insert "b")
      (should-not (cashpw-prose-buffer-p)))))

;;; Eglot Server Programs, Language IDs, and Workspace Config Tests

(ert-deftest cashpw-prose-test-eglot-server-programs-precedence ()
  "Verify Harper prepends prose modes ahead of `marksman' and appends `text-mode'."
  (let ((eglot-server-programs
         (list
          '(markdown-mode . ("marksman" "server"))
          '((yaml-ts-mode yaml-mode) . ("yaml-language-server" "--stdio"))
          '(html-mode . ("vscode-html-language-server" "--stdio"))
          '((latex-mode tex-mode) . ("texlab")))))
    ;; Register twice to confirm idempotency (no duplicate entries).
    (cashpw-prose--register-eglot-programs "harper-ls")
    (cashpw-prose--register-eglot-programs "harper-ls")
    (should (= (cl-count-if #'cashpw-prose--eglot-program-entry-p
                            eglot-server-programs)
               2))
    ;; Prose modes resolve to `cashpw-prose-harper-server' with exact language IDs.
    (pcase-dolist (`(,mode . ,expected-lang)
                   '((org-mode . "org")
                     (fig-commit-mode . "gitcommit")
                     (gfm-mode . "markdown")
                     (markdown-mode . "markdown")
                     (jj-commit-mode . "jjdescription")
                     (jj-mail-mode . "plaintext")
                     (text-mode . "plaintext")))
      (let* ((lookup (eglot--lookup-mode mode))
             (langs (car lookup))
             (contact (cdr lookup))
             (matched-lang
              (cl-loop for (m . lid) in langs
                       when (provided-mode-derived-p mode m)
                       return lid)))
        (should (eq (car contact) 'cashpw-prose-harper-server))
        (should (equal matched-lang expected-lang))))
    ;; Non-prose `text-mode' derivatives keep their own LSP servers.
    (dolist (mode '(yaml-mode html-mode latex-mode))
      (let ((contact (cdr (eglot--lookup-mode mode))))
        (should-not (eq (car-safe contact) 'cashpw-prose-harper-server))))))

(ert-deftest cashpw-prose-test-eglot-language-id-and-guards ()
  "Verify `eglot--languageId', `eglot-register-capability', and activation guards."
  (cashpw-prose-test--with-servers ((harper cashpw-prose-harper-server)
                                    (other eglot-lsp-server))
    ;; `workspace/didChangeWatchedFiles' is a no-op on Harper servers.
    (should-not (eglot-register-capability
                 harper 'workspace/didChangeWatchedFiles "id-1" :watchers []))
    ;; Commit minor modes and filenames override `"plaintext"'.
    (cashpw-prose-test--with-buffer "COMMIT_EDITMSG"
      (text-mode)
      (let ((git-commit-mode t))
        (should (equal (cashpw-prose--eglot-language-id (lambda (&rest _) "plaintext") harper)
                       "gitcommit"))))
    (cashpw-prose-test--with-buffer "COMMIT_EDITMSG"
      (text-mode)
      (setq buffer-file-name "/tmp/repo/.git/COMMIT_EDITMSG")
      (should (equal (cashpw-prose--eglot-language-id (lambda (&rest _) "plaintext") harper)
                     "gitcommit")))
    (cashpw-prose-test--with-buffer "editor.jjdescription"
      (text-mode)
      (let ((majutsu-jjdescription-mode t))
        (should (equal (cashpw-prose--eglot-language-id (lambda (&rest _) "plaintext") harper)
                       "jjdescription"))))
    (cashpw-prose-test--with-buffer "editor-1.jjdescription"
      (text-mode)
      (setq buffer-file-name "/tmp/editor-1.jjdescription")
      (should (equal (cashpw-prose--eglot-language-id (lambda (&rest _) "plaintext") harper)
                     "jjdescription")))
    ;; Unmanaged non-prose buffers (archive, read-only, YAML) return nil for Harper.
    (cashpw-prose-test--with-buffer "notes.org_archive"
      (org-mode)
      (setq buffer-file-name "/tmp/notes.org_archive")
      (should-not (cashpw-prose--eglot-language-id (lambda (&rest _) "org") harper))
      ;; Non-Harper servers pass through untouched.
      (should (equal (cashpw-prose--eglot-language-id (lambda (&rest _) "org") other)
                     "org")))
    (cashpw-prose-test--with-buffer "config.yaml"
      (yaml-mode)
      (should-not (cashpw-prose--eglot-language-id (lambda (&rest _) "plaintext") harper)))
    ;; Already-managed buffer keeps its language ID even if toggled read-only.
    (cashpw-prose-test--with-buffer "managed.org"
      (org-mode)
      (setq buffer-read-only t)
      (let ((eglot--managed-mode t))
        (should (equal (cashpw-prose--eglot-language-id (lambda (&rest _) "org") harper)
                       "org"))))
    ;; `:before-while' activation guard blocks non-prose buffers only for Harper.
    (cashpw-prose-test--with-buffer "notes.org_archive"
      (org-mode)
      (setq buffer-file-name "/tmp/notes.org_archive")
      (cl-letf (((symbol-function 'eglot-current-server) (lambda () harper)))
        (should-not (cashpw-prose--eglot-maybe-activate-p)))
      (cl-letf (((symbol-function 'eglot-current-server) (lambda () other)))
        (should (cashpw-prose--eglot-maybe-activate-p))))
    (cashpw-prose-test--with-buffer "active.org"
      (org-mode)
      (cl-letf (((symbol-function 'eglot-current-server) (lambda () harper)))
        (should (cashpw-prose--eglot-maybe-activate-p))))))

(ert-deftest cashpw-prose-test-workspace-config-merge ()
  "Verify `:harper-ls' merges cleanly with nil, alist, plist, and function configs."
  (let* ((cashpw-prose-harper-config nil)
         (cfg (cl-letf (((symbol-function 'cashpw-prose--resolve-lint-prose)
                         (lambda () nil)))
                (cashpw-prose--effective-harper-config)))
         (cashpw-prose--workspace-config-wrapper nil))
    ;; Default fallback config never injects `:userDictPath' and disables
    ;; title-case and Unicode punctuation rewrites.
    (should-not (plist-member cfg :userDictPath))
    (should (equal (plist-get cfg :dialect) "American"))
    (should (equal (plist-get cfg :diagnosticSeverity) "hint"))
    (let ((linters (plist-get cfg :linters)))
      (should (eq (plist-get linters :UseTitleCase) :json-false))
      (should (eq (plist-get linters :UseEllipsisCharacter) :json-false))
      (should (eq (plist-get linters :Dashes) :json-false))
      (should (eq (plist-get linters :NumericRangeEnDash) :json-false)))
    ;; Merging into nil yields an alist compatible with downstream `add-to-list'.
    (let* ((from-nil (cashpw-prose--merge-workspace-config nil cfg))
           (after-cc (cons '((:ccls . ((:clang . (:extraArgs ["-I/foo"]))))) from-nil))
           (normalized (cl-loop for (section . v) in after-cc
                                collect (if (keywordp section) section
                                          (intern (format ":%s" section)))
                                collect v)))
      (should (equal (alist-get :harper-ls from-nil) cfg))
      (should (equal (plist-get normalized :harper-ls) cfg)))
    ;; Merging into existing `:ccls' alist preserves `:ccls' without duplicating `:harper-ls'.
    (let* ((existing '((:ccls . (:clang (:extraArgs ["-I/opt"])))))
           (merged (cashpw-prose--merge-workspace-config existing cfg))
           (merged2 (cashpw-prose--merge-workspace-config merged cfg)))
      (should (equal (alist-get :ccls merged2) '(:clang (:extraArgs ["-I/opt"]))))
      (should (equal (alist-get :harper-ls merged2) cfg))
      (should (= (cl-count :harper-ls merged2 :key #'car) 1)))
    ;; Merging into existing plist preserves other sections.
    (let* ((existing '(:pylsp (:plugins (:ruff (:enabled t)))))
           (merged (cashpw-prose--merge-workspace-config existing cfg)))
      (should (equal (plist-get merged :pylsp) '(:plugins (:ruff (:enabled t)))))
      (should (equal (plist-get merged :harper-ls) cfg)))
    ;; Merging into a unary function wraps once and stays idempotent.
    (let* ((calls 0)
           (base-fn (lambda (_server)
                      (cl-incf calls)
                      '(:pylsp (:enabled t))))
           (wrapped1 (cashpw-prose--merge-workspace-config base-fn cfg))
           (wrapped2 (cashpw-prose--merge-workspace-config wrapped1 cfg))
           (res (funcall wrapped2 nil)))
      (should (functionp wrapped2))
      (should (= calls 1))
      (should (equal (plist-get res :pylsp) '(:enabled t)))
      (should (equal (plist-get res :harper-ls) cfg)))))

(ert-deftest cashpw-prose-test-harper-profiles-ssot-and-fallback ()
  "Verify `profiles.json' SSOT loading, user override merging, and safe fallback."
  (cashpw-prose-test--with-temp-dir dir
    (let* ((pkg-dir (expand-file-name "pkg" dir))
           (bin-dir (expand-file-name "bin" dir))
           (py-script (expand-file-name "lint_prose.py" pkg-dir))
           (symlink-bin (expand-file-name "lint_prose" bin-dir))
           (profiles-path (expand-file-name "profiles.json" pkg-dir)))
      (make-directory pkg-dir t)
      (make-directory bin-dir t)
      (cashpw-prose-test--write-executable py-script "#!/usr/bin/env python3\n")
      (make-symbolic-link py-script symlink-bin)
      ;; Missing `profiles.json' falls back cleanly to built-in defaults.
      (let ((cashpw-prose-harper-config nil))
        (cl-letf (((symbol-function 'cashpw-prose--resolve-lint-prose)
                   (lambda () symlink-bin)))
          (should-not (cashpw-prose--load-harper-profiles-defaults))
          (should (equal (cashpw-prose--effective-harper-config)
                         cashpw-prose--default-harper-config))))
      ;; Valid `profiles.json' next to symlink target drives `:dialect' and `:linters'.
      (with-temp-file profiles-path
        (insert "{\"version\":\"1\",\"harper_dialect\":\"British\","
                "\"harper_disabled_rules\":[\"UseTitleCase\",\"Spaces\"]}"))
      (cl-letf (((symbol-function 'cashpw-prose--resolve-lint-prose)
                 (lambda () symlink-bin)))
        (let* ((cashpw-prose-harper-config nil)
               (cfg (cashpw-prose--effective-harper-config))
               (linters (plist-get cfg :linters)))
          (should-not (plist-member cfg :userDictPath))
          (should (equal (plist-get cfg :dialect) "British"))
          (should (equal (plist-get cfg :diagnosticSeverity) "hint"))
          (should (eq (plist-get linters :UseTitleCase) :json-false))
          (should (eq (plist-get linters :Spaces) :json-false))
          (should-not (plist-member linters :Dashes)))
        ;; User overrides in `cashpw-prose-harper-config' merge on top of `profiles.json'.
        (let* ((cashpw-prose-harper-config
                '(:diagnosticSeverity "warning"
                  :codeActions (:ForceStable t)
                  :linters (:Spaces t :LongSentences :json-false)))
               (cfg (cashpw-prose--effective-harper-config))
               (linters (plist-get cfg :linters)))
          (should (equal (plist-get cfg :dialect) "British"))
          (should (equal (plist-get cfg :diagnosticSeverity) "warning"))
          (should (equal (plist-get cfg :codeActions) '(:ForceStable t)))
          (should (eq (plist-get linters :UseTitleCase) :json-false))
          (should (eq (plist-get linters :Spaces) t))
          (should (eq (plist-get linters :LongSentences) :json-false)))
        ;; Explicit `:dialect' override in `cashpw-prose-harper-config' wins.
        (let* ((cashpw-prose-harper-config '(:dialect "Canadian"))
               (cfg (cashpw-prose--effective-harper-config)))
          (should (equal (plist-get cfg :dialect) "Canadian"))
          (should (eq (plist-get (plist-get cfg :linters) :UseTitleCase) :json-false)))
        ;; `cashpw-prose--setup-harper' wires the effective SSOT config into Eglot.
        (let ((orig-ws (default-value 'eglot-workspace-configuration))
              (orig-progs eglot-server-programs)
              (orig-hook eglot-managed-mode-hook)
              (orig-wrapper cashpw-prose--workspace-config-wrapper)
              (had-lang-adv (advice-member-p #'cashpw-prose--eglot-language-id
                                             'eglot--languageId))
              (had-act-adv (advice-member-p #'cashpw-prose--eglot-maybe-activate-p
                                            'eglot--maybe-activate-editing-mode))
              (cashpw-prose-harper-config nil))
          (unwind-protect
              (progn
                (setq-default eglot-workspace-configuration
                              '((:ccls . (:clang (:extraArgs ["-I/opt"])))))
                (cashpw-prose--setup-harper "/bin/harper-ls")
                (let* ((ws (default-value 'eglot-workspace-configuration))
                       (harper-ws (alist-get :harper-ls ws)))
                  (should (equal (alist-get :ccls ws)
                                 '(:clang (:extraArgs ["-I/opt"]))))
                  (should (equal (plist-get harper-ws :dialect) "British"))
                  (should (equal (plist-get harper-ws :diagnosticSeverity) "hint"))
                  (should (equal (plist-get harper-ws :linters)
                                 '(:UseTitleCase :json-false :Spaces :json-false)))))
            (setq-default eglot-workspace-configuration orig-ws)
            (setq eglot-server-programs orig-progs
                  eglot-managed-mode-hook orig-hook
                  cashpw-prose--workspace-config-wrapper orig-wrapper)
            (unless had-lang-adv
              (advice-remove 'eglot--languageId #'cashpw-prose--eglot-language-id))
            (unless had-act-adv
              (advice-remove 'eglot--maybe-activate-editing-mode
                             #'cashpw-prose--eglot-maybe-activate-p)))))
      ;; Empty `harper_disabled_rules' omits `:linters' instead of emitting nil or stale rules.
      (with-temp-file profiles-path
        (insert "{\"harper_dialect\":\"Canadian\",\"harper_disabled_rules\":[]}"))
      (cl-letf (((symbol-function 'cashpw-prose--resolve-lint-prose)
                 (lambda () symlink-bin)))
        (let* ((cashpw-prose-harper-config nil)
               (cfg (cashpw-prose--effective-harper-config)))
          (should (equal (plist-get cfg :dialect) "Canadian"))
          (should (equal (plist-get cfg :diagnosticSeverity) "hint"))
          (should-not (plist-member cfg :linters)))
        (let* ((cashpw-prose-harper-config '(:linters (:LongSentences :json-false)))
               (cfg (cashpw-prose--effective-harper-config)))
          (should (equal (plist-get cfg :linters) '(:LongSentences :json-false)))))
      ;; Legacy or partial `profiles.json' falls back per missing key.
      (with-temp-file profiles-path
        (insert "{\"harper_dialect\":\"Australian\"}"))
      (cl-letf (((symbol-function 'cashpw-prose--resolve-lint-prose)
                 (lambda () symlink-bin)))
        (let* ((cashpw-prose-harper-config nil)
               (cfg (cashpw-prose--effective-harper-config)))
          (should (equal (plist-get cfg :dialect) "Australian"))
          (should (equal (plist-get cfg :linters)
                         (plist-get cashpw-prose--default-harper-config :linters)))))
      ;; Malformed JSON or invalid field types fall back cleanly without errors.
      (dolist (bad-json '("{corrupt json"
                          "[1, 2, 3]"
                          "{\"harper_dialect\":42,\"harper_disabled_rules\":null}"
                          "{\"harper_dialect\":\"   \",\"harper_disabled_rules\":[\"UseTitleCase\",\"\"]}"))
        (with-temp-file profiles-path
          (insert bad-json))
        (cl-letf (((symbol-function 'cashpw-prose--resolve-lint-prose)
                   (lambda () symlink-bin)))
          (let ((cashpw-prose-harper-config nil))
            (should-not (cashpw-prose--load-harper-profiles-defaults))
            (should (equal (cashpw-prose--effective-harper-config)
                           cashpw-prose--default-harper-config))))))))

;;; Harper Minor Mode & Action Tests

(ert-deftest cashpw-prose-test-harper-mode-flyspell-capf-and-flymake ()
  "Verify reversible `flyspell-mode' handoff, CAPF removal, and Flymake re-add."
  (cashpw-prose-test--with-servers ((harper cashpw-prose-harper-server)
                                    (other eglot-lsp-server))
    ;; Case 1: `flyspell-mode' was ON -> turns off on attach, restores on detach.
    (cashpw-prose-test--with-buffer "handoff.org"
      (org-mode)
      (let ((flyspell-mode t)
            (flyspell-calls nil)
            (normalize-count 0)
            (eglot--managed-mode t))
        (setq-local completion-at-point-functions
                    (list #'eglot-completion-at-point #'ispell-completion-at-point))
        (setq-local flymake-diagnostic-functions (list #'eglot-flymake-backend))
        (cl-letf (((symbol-function 'flyspell-mode)
                   (lambda (arg)
                     (push arg flyspell-calls)
                     (setq flyspell-mode (> arg 0))))
                  ((symbol-function 'evil-normalize-keymaps)
                   (lambda (&rest _) (cl-incf normalize-count)))
                  ((symbol-function 'eglot-current-server)
                   (lambda () harper))
                  ((symbol-function 'cashpw/machine-p)
                   (lambda (&rest _) nil)))
          (cashpw-prose--eglot-managed-mode-hook)
          (should cashpw-prose-harper-mode)
          (should-not flyspell-mode)
          (should (equal flyspell-calls '(-1)))
          (should-not (memq #'eglot-completion-at-point completion-at-point-functions))
          (should (memq #'cashpw-prose-flymake flymake-diagnostic-functions))
          (should (= normalize-count 1))
          ;; Detach restores `flyspell-mode'.
          (setq eglot--managed-mode nil)
          (cashpw-prose--eglot-managed-mode-hook)
          (should-not cashpw-prose-harper-mode)
          (should flyspell-mode)
          (should (equal flyspell-calls '(1 -1)))
          (should (= normalize-count 2)))))
    ;; Case 2: `flyspell-mode' was OFF -> stays OFF on detach.
    (cashpw-prose-test--with-buffer "no-flyspell.txt"
      (text-mode)
      (let ((flyspell-mode nil)
            (flyspell-calls nil)
            (eglot--managed-mode t))
        (cl-letf (((symbol-function 'flyspell-mode)
                   (lambda (arg) (push arg flyspell-calls)))
                  ((symbol-function 'eglot-current-server)
                   (lambda () harper))
                  ((symbol-function 'cashpw/machine-p)
                   (lambda (&rest _) nil)))
          (cashpw-prose--eglot-managed-mode-hook)
          (should cashpw-prose-harper-mode)
          (setq eglot--managed-mode nil)
          (cashpw-prose--eglot-managed-mode-hook)
          (should-not cashpw-prose-harper-mode)
          (should (null flyspell-calls)))))
    ;; Case 3: Non-Harper server never enables `cashpw-prose-harper-mode'.
    (cashpw-prose-test--with-buffer "other-lsp.org"
      (org-mode)
      (let ((eglot--managed-mode t))
        (cl-letf (((symbol-function 'eglot-current-server)
                   (lambda () other)))
          (cashpw-prose--eglot-managed-mode-hook)
          (should-not cashpw-prose-harper-mode))))))

(ert-deftest cashpw-prose-test-harper-add-word-and-correct ()
  "Verify `zg' selects bare Command and nested CodeAction payloads with `rkind=nil'."
  (cashpw-prose-test--with-servers ((harper cashpw-prose-harper-server))
    (let* ((make-act
          (lambda (title kind data)
            (if (fboundp 'make-instance)
                (if (class-p 'refactor-action)
                    (make-instance 'refactor-action
                                   :title title :kind kind
                                   :backend 'eglot :data data)
                  (list :title title :kind kind :backend 'eglot :data data))
              (list :title title :kind kind :backend 'eglot :data data))))
         (actions
          (list
           ;; Spelling replacement (CodeAction with nested HarperRecordLint command).
           (funcall make-act "Replace with: forbid" 'quickfix
                    '(:kind "quickfix"
                      :title "Replace with: forbid"
                      :command (:command "HarperRecordLint" :title "Record")))
           ;; Live `harper-ls 3.4.0' bare LSP Command objects (string :command, nil :kind).
           (funcall make-act "Add \"florbazoid\" to the user dictionary." nil
                    '(:command "HarperAddToUserDict"
                      :title "Add \"florbazoid\" to the user dictionary."
                      :arguments ["florbazoid" "file:///tmp/a.org"]))
           ;; Also test nested CodeAction fallback shape for WSDict.
           (funcall make-act "Add \"florbazoid\" to the workspace dictionary." nil
                    '(:title "Add \"florbazoid\" to the workspace dictionary."
                      :command (:command "HarperAddToWSDict"
                                :arguments ["florbazoid" "file:///tmp/a.org"])))
           (funcall make-act "Add \"florbazoid\" to the file dictionary." nil
                    '(:command "HarperAddToFileDict"
                      :title "Add \"florbazoid\" to the file dictionary."
                      :arguments ["florbazoid" "file:///tmp/a.org"]))))
         (seen-rkind :unset)
         (seen-interactive :unset)
         (executed nil))
    (cashpw-prose-test--with-buffer "spell.org"
      (org-mode)
      (insert "This has florbazoid here.")
      (goto-char (point-min))
      (search-forward "florb")
      (cl-letf (((symbol-function 'eglot-current-server) (lambda () harper))
                ((symbol-function 'refactor)
                 (lambda (_beg _end rkind interactive)
                   (setq seen-rkind rkind
                         seen-interactive interactive)
                   actions))
                ((symbol-function 'refactor-backend-execute)
                 (lambda (backend action)
                   (push (cons backend (cashpw-prose--action-command action))
                         executed))))
        ;; No prefix -> HarperAddToUserDict.
        (cashpw-prose-harper-add-word nil)
        (should (null seen-rkind))
        (should (null seen-interactive))
        (should (equal (car executed) '(eglot . "HarperAddToUserDict")))
        ;; C-u -> HarperAddToWSDict.
        (cashpw-prose-harper-add-word '(4))
        (should (equal (car executed) '(eglot . "HarperAddToWSDict")))
        ;; C-u C-u -> HarperAddToFileDict.
        (cashpw-prose-harper-add-word '(16))
        (should (equal (car executed) '(eglot . "HarperAddToFileDict"))))
      ;; Missing matching action signals `user-error'.
      (cl-letf (((symbol-function 'eglot-current-server) (lambda () harper))
                ((symbol-function 'refactor) (lambda (&rest _) nil))
                ((symbol-function 'refactor-backend-execute) #'ignore))
        (should-error (cashpw-prose-harper-add-word nil) :type 'user-error))
      ;; `z=' invokes `refactor' interactively.
      (let ((called nil))
        (cl-letf (((symbol-function 'refactor)
                   (lambda (&rest _)
                     (interactive)
                     (setq called t))))
          (cashpw-prose-harper-correct-at-point)
          (should called)))))))

(ert-deftest cashpw-prose-test-glossary-path-append-and-normalization ()
  "Verify glossary path resolution, idempotent appends, validation, and plural stems."
  (cashpw-prose-test--with-temp-dir dir
    (let* ((env-glossary (expand-file-name "env/custom.txt" dir))
           (override-glossary (expand-file-name "override.txt" dir))
           (process-environment
            (cons (concat "LINT_PROSE_GLOSSARY_PATH=" env-glossary)
                  (cl-remove-if (lambda (s)
                                  (string-prefix-p "LINT_PROSE_GLOSSARY_PATH=" s))
                                process-environment))))
      ;; Custom defcustom overrides env var; env var overrides default.
      (let ((cashpw-prose-glossary-file override-glossary))
        (should (equal (cashpw-prose--glossary-path) override-glossary)))
      (let ((cashpw-prose-glossary-file nil))
        (should (equal (cashpw-prose--glossary-path) env-glossary)))
      ;; Existing directory path signals `user-error'.
      (let ((cashpw-prose-glossary-file dir))
        (should-error (cashpw-prose--glossary-path) :type 'user-error))
      ;; Creates missing parent directories and writes cleanly.
      (should (eq (cashpw-prose--append-glossary-term "LAP" env-glossary) 'added))
      (should (equal (with-temp-buffer
                       (insert-file-contents env-glossary)
                       (buffer-string))
                     "LAP\n"))
      ;; Re-adding existing term is a no-op returning `exists'.
      (should (eq (cashpw-prose--append-glossary-term "LAP" env-glossary) 'exists))
      ;; Existing file without trailing newline and with comments appends cleanly.
      (with-temp-file override-glossary
        (insert "# Header comment\nMTR"))
      (should (eq (cashpw-prose--append-glossary-term "MTR" override-glossary) 'exists))
      (should (eq (cashpw-prose--append-glossary-term "QRS" override-glossary) 'added))
      (should (equal (with-temp-buffer
                       (insert-file-contents override-glossary)
                       (buffer-string))
                     "# Header comment\nMTR\nQRS\n"))
      ;; Plural uppercase acronyms normalize to singular; ordinary words stay intact.
      (should (equal (cashpw-prose--normalize-extracted-term "LAPs") "LAP"))
      (should (equal (cashpw-prose--normalize-extracted-term "OPENAPIs") "OPENAPI"))
      (should (equal (cashpw-prose--normalize-extracted-term "Classes") "Classes"))
      (should (equal (cashpw-prose--normalize-extracted-term "ABs") "ABs"))
      ;; Empty or multiline terms signal `user-error'.
      (should-error (cashpw-prose--normalize-glossary-term "   ") :type 'user-error)
      (should-error (cashpw-prose--normalize-glossary-term "LAP\nMTR") :type 'user-error))))

(ert-deftest cashpw-prose-test-add-glossary-term-and-zg-fallback ()
  "Verify `zG' (`C-u zG', region, refresh) and `zg' fallback on unexpanded acronyms."
  (cashpw-prose-test--with-servers ((harper cashpw-prose-harper-server))
    (cashpw-prose-test--with-temp-dir dir
      (let* ((glossary (expand-file-name "glossary.txt" dir))
             (cashpw-prose-glossary-file glossary)
             (refresh-count 0))
        (cashpw-prose-test--with-buffer "glossary.org"
          (org-mode)
          (insert "Use LAPs, C++, and MTR (Missed Turn Rate) cleanly.\n")
          (let ((flymake-mode t)
                (flymake-diagnostic-functions (list #'cashpw-prose-flymake)))
            (cl-letf (((symbol-function 'flymake-start)
                       (lambda (&rest _) (cl-incf refresh-count))))
              ;; Word at point normalizes `LAPs' -> `LAP' and refreshes Flymake.
              (goto-char (point-min))
              (search-forward "LA")
              (should (equal (cashpw-prose-add-glossary-term nil) "LAP"))
              (should (= refresh-count 1))
              ;; Active region saves literal non-word phrase `C++'.
              (goto-char (point-min))
              (search-forward "C++")
              (set-mark (match-beginning 0))
              (goto-char (match-end 0))
              (let ((transient-mark-mode t))
                (activate-mark)
                (should (equal (cashpw-prose-add-glossary-term nil) "C++"))
                (should-not (use-region-p)))
              ;; `C-u zG' prompts with candidate and writes edited value.
              (goto-char (point-min))
              (search-forward "LA")
              (cl-letf (((symbol-function 'read-string)
                         (lambda (_prompt initial &rest _)
                           (should (equal initial "LAP"))
                           "AcmeRouter")))
                (should (equal (cashpw-prose-add-glossary-term '(4)) "AcmeRouter")))
              ;; `zg' falls back to glossary when Harper has no action and
              ;; `cashpw-prose-flymake' flagged an unexpanded acronym.
              (goto-char (point-min))
              (search-forward "MTR")
              (let* ((mtr-beg (match-beginning 0))
                     (mtr-end (match-end 0))
                     (unexp-diag (flymake-make-diagnostic
                                  (current-buffer) mtr-beg mtr-end :warning
                                  "[unexpanded-acronym] Unexpanded acronym \"MTR\"."))
                     (rev-diag (flymake-make-diagnostic
                                (current-buffer) mtr-beg mtr-end :warning
                                "[unexpanded-acronym] Acronym \"MTR\" is expanded in reverse order.")))
                (goto-char mtr-beg)
                (cl-letf (((symbol-function 'eglot-current-server) (lambda () harper))
                          ((symbol-function 'refactor) (lambda (&rest _) nil))
                          ((symbol-function 'refactor-backend-execute) #'ignore)
                          ((symbol-function 'flymake-diagnostic-backend)
                           (lambda (_d) 'cashpw-prose-flymake))
                          ((symbol-function 'flymake-diagnostics)
                           (lambda (&rest _) (list unexp-diag))))
                  ;; `C-u zg' (explicit Harper WSDict) does NOT fall back to glossary.
                  (should-error (cashpw-prose-harper-add-word '(4)) :type 'user-error)
                  ;; Plain `zg' falls back and adds `MTR'.
                  (should (equal (cashpw-prose-harper-add-word nil) "MTR")))
                ;; Reverse-order diagnostic does NOT trigger `zg' glossary fallback.
                (cl-letf (((symbol-function 'eglot-current-server) (lambda () harper))
                          ((symbol-function 'refactor) (lambda (&rest _) nil))
                          ((symbol-function 'refactor-backend-execute) #'ignore)
                          ((symbol-function 'flymake-diagnostic-backend)
                           (lambda (_d) 'cashpw-prose-flymake))
                          ((symbol-function 'flymake-diagnostics)
                           (lambda (&rest _) (list rev-diag))))
                  (should-error (cashpw-prose-harper-add-word nil) :type 'user-error)))
              (should (equal (cashpw-prose--read-glossary-terms glossary)
                             '("LAP" "C++" "AcmeRouter" "MTR"))))))))))

(defun cashpw-prose-test--make-lsp-diag (code beg end &optional message)
  "Build an LSP Diagnostic plist for CODE spanning buffer positions BEG..END."
  (let* ((pos-fn (lambda (pt)
                   (save-excursion
                     (goto-char pt)
                     (list :line (1- (line-number-at-pos pt))
                           :character (- pt (line-beginning-position)))))))
    (list :range (list :start (funcall pos-fn beg)
                       :end (funcall pos-fn end))
          :code code
          :severity 4
          :source "Harper"
          :message (or message (format "Diagnostic %s" code)))))

(defun cashpw-prose-test--diag-for-substr (code substr &optional occurrence)
  "Build an LSP Diagnostic plist for CODE matching SUBSTR in current buffer."
  (save-excursion
    (goto-char (point-min))
    (dotimes (_ (or occurrence 1))
      (search-forward substr))
    (cashpw-prose-test--make-lsp-diag code (match-beginning 0) (match-end 0))))

(ert-deftest cashpw-prose-test-harper-filter-org-lists-tables-and-syntax ()
  "Verify Harper filter suppresses Org lists/tables `LongSentences' and Org syntax leaks."
  ;; Org document with drawers, keywords, heading metadata, inline code, lists,
  ;; tables, example blocks, and real prose errors.
  (cashpw-prose-test--with-buffer "filter-org.org"
    (org-mode)
    (insert "#+title: My teh title\n"
            "#+filetags: :asdfqwer:zxcvbn:\n"
            ":PROPERTIES:\n"
            ":ID: 2861894c-6fdf-43a9-be61-75718c7435d4\n"
            ":END:\n"
            "\n"
            "* TODO [#A] Heading with =InlineCode= and teh :mytagasdf:noexport:\n"
            ":LOGBOOK:\n"
            "- State \"DONE\" from \"TODO\" [2026-12-09 Wed 10:00]\n"
            ":END:\n"
            "\n"
            "Here are items:\n"
            "- First bullet point with several words and no period\n"
            "  - Nested bullet point with leading spaces and  double spaces\n"
            "- Second bullet point with several more words and no period\n"
            "\n"
            "| HeadA | HeadB |\n"
            "|-------+-------|\n"
            "| Alpha one two | Beta three four |\n"
            "\n"
            "Paragraph with =CodeThing=, ~OtherThing~, =multi word asdfqwer=, and src_python{qwer()}.\n"
            "See [[id:859e14c9-6f6a-4b6e-beda-e09083df7926][My teh note]] and [[file:foo_bar.org]].\n"
            "\n"
            "#+begin_example\n"
            "examplejunk\n"
            "#+end_example\n"
            "\n"
            "This is a genuinely long ordinary paragraph sentence without a period so it keeps LongSentences active.\n")
    ;; Suppressed Org non-prose diagnostics.
    (dolist (spec '(("SpellCheck" "asdfqwer" 1)     ; #+filetags
                    ("SpellCheck" "6fdf" 1)         ; :PROPERTIES: :ID:
                    ("ToDoHyphen" "TODO" 1)         ; heading TODO keyword
                    ("SpellCheck" "InlineCode" 1)   ; =InlineCode= in heading
                    ("SpellCheck" "mytagasdf" 1)    ; heading tag
                    ("SplitWords" "noexport" 1)     ; heading tag
                    ("ToDoHyphen" "TODO" 2)         ; :LOGBOOK: drawer
                    ("SpellCheck" "CodeThing" 1)    ; =verbatim=
                    ("SpellCheck" "OtherThing" 1)   ; ~code~
                    ("SpellCheck" "asdfqwer" 2)     ; multi-word =verbatim=
                    ("SpellCheck" "qwer" 1)         ; src_python{...}
                    ("SpellCheck" "beda" 1)         ; [[id:UUID][desc]] target
                    ("SpellCheck" "foo_bar" 1)      ; bare [[file:...]] link
                    ("SpellCheck" "examplejunk" 1))) ; #+begin_example
      (pcase-let ((`(,code ,substr ,occ) spec))
        (should (cashpw-prose--suppress-harper-diag-p
                 (cashpw-prose-test--diag-for-substr code substr occ)))))
    ;; Real prose errors inside `#+title:', heading title, and link description are preserved.
    (should-not (cashpw-prose--suppress-harper-diag-p
                 (cashpw-prose-test--diag-for-substr "The" "teh" 1)))
    (should-not (cashpw-prose--suppress-harper-diag-p
                 (cashpw-prose-test--diag-for-substr "The" "teh" 2)))
    (should-not (cashpw-prose--suppress-harper-diag-p
                 (cashpw-prose-test--diag-for-substr "The" "teh" 3)))
    ;; `LongSentences' spanning bulleted list (including lead-in line) is suppressed.
    (let* ((list-beg (save-excursion (goto-char (point-min)) (search-forward "Here are items:") (match-beginning 0)))
           (list-end (save-excursion (goto-char (point-min)) (search-forward "no period\n\n") (match-end 0))))
      (should (cashpw-prose--suppress-harper-diag-p
               (cashpw-prose-test--make-lsp-diag "LongSentences" list-beg list-end))))
    ;; `LongSentences' spanning Org table (even with end at col 0 of next paragraph) is suppressed.
    (let* ((tbl-beg (save-excursion (goto-char (point-min)) (search-forward "HeadA") (match-beginning 0)))
           (tbl-end (save-excursion (goto-char (point-min)) (search-forward "Paragraph with") (match-beginning 0))))
      (should (cashpw-prose--suppress-harper-diag-p
               (cashpw-prose-test--make-lsp-diag "LongSentences" tbl-beg tbl-end))))
    ;; `Spaces' on leading nested-bullet indentation is suppressed, while
    ;; mid-line double spaces stay active.
    (let* ((indent-beg (save-excursion (goto-char (point-min)) (search-forward "  - Nested") (match-beginning 0)))
           (indent-end (+ indent-beg 2))
           (mid-beg (save-excursion (goto-char (point-min)) (search-forward "and  double") (+ (match-beginning 0) 3)))
           (mid-end (+ mid-beg 2)))
      (should (cashpw-prose--suppress-harper-diag-p
               (cashpw-prose-test--make-lsp-diag "Spaces" indent-beg indent-end)))
      (should-not (cashpw-prose--suppress-harper-diag-p
                   (cashpw-prose-test--make-lsp-diag "Spaces" mid-beg mid-end))))
    ;; `LongSentences' on a genuine ordinary Org paragraph stays active.
    (let* ((para-beg (save-excursion (goto-char (point-min)) (search-forward "This is a genuinely") (match-beginning 0)))
           (para-end (save-excursion (goto-char (point-min)) (search-forward "active.") (match-end 0))))
      (should-not (cashpw-prose--suppress-harper-diag-p
                   (cashpw-prose-test--make-lsp-diag "LongSentences" para-beg para-end)))))
  ;; Plaintext bullet list `LongSentences' is also suppressed while prose stays active.
  (cashpw-prose-test--with-buffer "filter-email.txt"
    (text-mode)
    (insert "- First email bullet without a period\n"
            "- Second email bullet without a period\n"
            "\n"
            "Ordinary long prose paragraph in plain text stays checked.\n")
    (let* ((list-beg (point-min))
           (list-end (save-excursion (goto-char (point-min)) (search-forward "Second email bullet without a period\n") (point)))
           (para-beg (save-excursion (goto-char (point-min)) (search-forward "Ordinary long") (match-beginning 0)))
           (para-end (save-excursion (goto-char (point-min)) (search-forward "checked.") (match-end 0))))
      (should (cashpw-prose--suppress-harper-diag-p
               (cashpw-prose-test--make-lsp-diag "LongSentences" list-beg list-end)))
      (should-not (cashpw-prose--suppress-harper-diag-p
                   (cashpw-prose-test--make-lsp-diag "LongSentences" para-beg para-end))))))

(ert-deftest cashpw-prose-test-harper-filter-identifiers-and-eglot-dispatch ()
  "Verify code-identifier filtering and `eglot-handle-notification' `:around' dispatch."
  (cashpw-prose-test--with-servers ((harper cashpw-prose-harper-server)
                                    (other eglot-lsp-server))
    (cashpw-prose-test--with-temp-dir dir
      (let* ((file (expand-file-name "identifiers.org" dir))
             (uri (eglot-path-to-uri file)))
        (when (slot-exists-p harper 'project)
          (setf (slot-value harper 'project) (cons 'transient dir)))
        (when (slot-exists-p other 'project)
          (setf (slot-value other 'project) (cons 'transient dir)))
        (cashpw-prose-test--with-buffer "identifiers.org"
          (org-mode)
          (setq buffer-file-name file)
          (setq-local eglot--TextDocumentIdentifier-cache (list file 0))
          (setq-local flymake-no-changes-timeout 0.5)
          (insert "Check InternalNames, camelCaseName, HTMLParser, IOError, foo_asdfqwer, barqwer_baz.\n"
                  "Keep teh, THe, _mispelled_, goldens, and truncations.\n")
          (let* ((suppressed
                  (list
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "InternalNames")
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "camelCaseName")
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "HTMLParser")
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "IOError")
                   ;; Harper splits snake_case on `_', flagging only the unknown subword.
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "asdfqwer")
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "barqwer")))
                 (kept
                  (list
                   (cashpw-prose-test--diag-for-substr "The" "teh")
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "THe")
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "mispelled")
                   (cashpw-prose-test--diag-for-substr "SpellCheck" "goldens")
                   (cashpw-prose-test--diag-for-substr "MassNouns" "truncations")))
                 (all-diags (vconcat suppressed kept))
                 (reported :unset)
                 (eglot--managed-mode t))
            (cl-letf (((symbol-function 'eglot--managed-buffers)
                       (lambda (_srv) (list (current-buffer))))
                      ((symbol-function 'eglot-current-server)
                       (lambda () harper))
                      ((symbol-function 'eglot-server-capable)
                       (lambda (&rest _) nil)))
              (eglot-flymake-backend (lambda (diags &rest _) (setq reported diags)))
              ;; Harper server filters all 6 code identifiers and preserves all 5 real findings.
              (eglot-handle-notification
               harper 'textDocument/publishDiagnostics
               :uri uri :diagnostics all-diags)
              (should (= (length reported) (length kept)))
              (should (equal
                       (mapcar (lambda (d)
                                 (buffer-substring-no-properties
                                  (flymake-diagnostic-beg d)
                                  (flymake-diagnostic-end d)))
                               reported)
                       '("teh" "THe" "mispelled" "goldens" "truncations")))
              ;; Empty diagnostic vector clears reported diagnostics.
              (eglot-handle-notification
               harper 'textDocument/publishDiagnostics
               :uri uri :diagnostics [])
              (should (null reported))
              ;; Non-Harper LSP server passes all diagnostics through untouched.
              (eglot-handle-notification
               other 'textDocument/publishDiagnostics
               :uri uri :diagnostics all-diags)
              (should (= (length reported) (length all-diags))))))))))

;;; `lint_prose' CLI Spec, Parsing, and Flymake Lifecycle Tests

(ert-deftest cashpw-prose-test-lint-prose-spec-and-command ()
  "Verify profile/syntax routing across all 6 surfaces and `python3 -S -B' invocation."
  ;; Surface routing checks.
  (cashpw-prose-test--with-buffer "COMMIT_EDITMSG"
    (text-mode)
    (let ((git-commit-mode t))
      (should (equal (cashpw-prose--buffer-lint-spec)
                     '(:profile "human-doc" :syntax "commit" :no-required-footers nil)))))
  (dolist (mode '(fig-commit-mode jj-commit-mode jj-mail-mode))
    (cashpw-prose-test--with-buffer "cl-desc.txt"
      (funcall mode)
      (should (equal (cashpw-prose--buffer-lint-spec)
                     '(:profile "cl-desc" :syntax "commit" :no-required-footers t)))))
  (cashpw-prose-test--with-buffer "edit.jjdescription"
    (text-mode)
    (setq buffer-file-name "/tmp/edit.jjdescription")
    (should (equal (cashpw-prose--buffer-lint-spec)
                   '(:profile "cl-desc" :syntax "commit" :no-required-footers t))))
  (dolist (mode '(message-mode notmuch-message-mode))
    (cashpw-prose-test--with-buffer "*unsent mail*"
      (funcall mode)
      (should (equal (cashpw-prose--buffer-lint-spec)
                     '(:profile "human-doc" :syntax "email" :no-required-footers nil)))))
  (cashpw-prose-test--with-buffer "emacs-everywhere-2026"
    (org-mode)
    (setq buffer-file-name "/tmp/emacs-everywhere-2026")
    (should (equal (cashpw-prose--buffer-lint-spec)
                   '(:profile "human-doc" :syntax "org" :no-required-footers nil))))
  (dolist (mode '(markdown-mode gfm-mode text-mode))
    (cashpw-prose-test--with-buffer "doc.md"
      (funcall mode)
      (should (equal (cashpw-prose--buffer-lint-spec)
                     '(:profile "human-doc" :syntax "markdown" :no-required-footers nil)))))
  ;; Symlinked `.py' uses `python3 -S -B'; non-`.py' runs directly.
  (cashpw-prose-test--with-temp-dir dir
    (let* ((py-script (cashpw-prose-test--write-executable
                       (expand-file-name "lint_prose.py" dir) "#!/usr/bin/env python3\n"))
           (py-link (expand-file-name "lint_prose" dir))
           (bin-script (cashpw-prose-test--write-executable
                        (expand-file-name "lint_prose_bin" dir) "#!/bin/sh\n"))
           (spec '(:profile "cl-desc" :syntax "commit" :no-required-footers t)))
      (make-symbolic-link py-script py-link)
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (name) (when (equal name "python3") "/usr/bin/python3"))))
        (let ((cmd-py (cashpw-prose--build-command py-link spec "/tmp/x.jjdescription"))
              (cmd-bin (cashpw-prose--build-command bin-script spec "/tmp/x.jjdescription")))
          (should (equal (cl-subseq cmd-py 0 4)
                         (list "/usr/bin/python3" "-S" "-B" (file-truename py-script))))
          (should (member "--profile=cl-desc" cmd-py))
          (should (member "--syntax=commit" cmd-py))
          (should (member "--format=json" cmd-py))
          (should (member "--no-harper" cmd-py))
          (should (member "--stdin-filename=/tmp/x.jjdescription" cmd-py))
          (should (member "--no-required-footers" cmd-py))
          (should (equal (car (last cmd-py)) "-"))
          (should (equal (car cmd-bin) bin-script))
          (should (member "--no-harper" cmd-bin))
          (should-not (member "-S" cmd-bin)))))))

(ert-deftest cashpw-prose-test-flymake-parsing-clamping-and-formatting ()
  "Verify `flymake-always-safe', JSON parsing, region clamping, and single-line text."
  (should (eq (get 'cashpw-prose-flymake 'flymake-always-safe) t))
  (cashpw-prose-test--with-buffer "parse.org"
    (org-mode)
    (insert "First line utilizes filler.\n"
            "Short\n"
            "\n"
            "Last line.\n")
    (let ((json-text
           (concat
            "{\"version\":\"1\",\"findings\":["
            ;; Literal match on line 1 col 12 (`utilizes').
            "{\"line\":1,\"col\":12,\"rule\":\"cashpw.Slop\",\"severity\":\"warning\","
            "\"match\":\"utilizes\",\"message\":\"Use direct verbs.\\nAvoid filler.\","
            "\"fix\":\"use\\ninstead\"},"
            ;; Synthetic match + out-of-range column on line 2 (`Short').
            "{\"line\":2,\"col\":999,\"rule\":\"backtick-density\",\"severity\":\"error\","
            "\"match\":\"2.50/100w\",\"message\":\"Too many code spans.\",\"fix\":\"\"},"
            ;; Empty line 3 info diagnostic.
            "{\"line\":3,\"col\":1,\"rule\":\"note-rule\",\"severity\":\"info\","
            "\"match\":\"\",\"message\":\"Informational note.\",\"fix\":\"\"}"
            "]}")))
      (with-temp-buffer
        (insert json-text)
        (let ((diags (cashpw-prose--parse-json-output (current-buffer)
                                                      (get-buffer "parse.org"))))
          (should (= (length diags) 3))
          ;; Diag 1: exact literal match span + single-line `[rule] msg (fix)'.
          (let ((d1 (nth 0 diags)))
            (should (eq (flymake-diagnostic-type d1) :warning))
            (should (equal (with-current-buffer "parse.org"
                             (buffer-substring-no-properties
                              (flymake-diagnostic-beg d1)
                              (flymake-diagnostic-end d1)))
                           "utilizes"))
            (should (equal (cashpw-prose--format-message
                            "cashpw.Slop" "Use direct verbs.\nAvoid filler." "use\ninstead")
                           "[cashpw.Slop] Use direct verbs. Avoid filler. (use instead)"))
            (should (equal (string-trim (flymake-diagnostic-text d1))
                           "[cashpw.Slop] Use direct verbs. Avoid filler. (use instead)"))
            (should-not (string-match-p "[\n\r]" (flymake-diagnostic-text d1))))
          ;; Diag 2: col 999 clamped to line 2 (never walks onto line 3).
          (let ((d2 (nth 1 diags)))
            (should (eq (flymake-diagnostic-type d2) :error))
            (with-current-buffer "parse.org"
              (should (= (line-number-at-pos (flymake-diagnostic-beg d2)) 2))
              (should (= (line-number-at-pos (flymake-diagnostic-end d2)) 2)))
            (should (equal (string-trim (flymake-diagnostic-text d2))
                           "[backtick-density] Too many code spans.")))
          ;; Diag 3: empty line 3 stays on line 3 with `:note' severity.
          (let ((d3 (nth 2 diags)))
            (should (eq (flymake-diagnostic-type d3) :note))
            (with-current-buffer "parse.org"
              (should (= (line-number-at-pos (flymake-diagnostic-beg d3)) 3))
              (should (= (line-number-at-pos (flymake-diagnostic-end d3)) 3)))))))))

(ert-deftest cashpw-prose-test-flymake-async-exit-codes-and-cancellation ()
  "Verify async Flymake handles exit 0/1/2, stderr isolation, non-visible skip, and cancellation."
  (cashpw-prose-test--with-temp-dir dir
    (let* ((exit0-bin (cashpw-prose-test--write-executable
                       (expand-file-name "fake-clean" dir)
                       "#!/bin/sh\ncat >/dev/null\nprintf '{\"version\":\"1\",\"findings\":[]}\\n'\nexit 0\n"))
           (exit1-bin (cashpw-prose-test--write-executable
                       (expand-file-name "fake-findings" dir)
                       (concat "#!/bin/sh\ncat >/dev/null\n"
                               "printf 'lint_prose: skipped vale (not_found)\\n' >&2\n"
                               "printf '{\"version\":\"1\",\"findings\":[{\"line\":1,\"col\":1,"
                               "\"rule\":\"em-dash\",\"severity\":\"error\",\"match\":\"foo\","
                               "\"message\":\"Bad dash.\",\"fix\":\"use comma\"}]}\\n'\n"
                               "exit 1\n")))
           (exit2-bin (cashpw-prose-test--write-executable
                       (expand-file-name "fake-error" dir)
                       "#!/bin/sh\ncat >/dev/null\nprintf 'bad config\\n' >&2\nexit 2\n"))
           (badjson-bin (cashpw-prose-test--write-executable
                         (expand-file-name "fake-badjson" dir)
                         "#!/bin/sh\ncat >/dev/null\nprintf '{not json'\nexit 0\n"))
           (slow-bin (cashpw-prose-test--write-executable
                      (expand-file-name "fake-slow" dir)
                      "#!/bin/sh\ncat >/dev/null\nsleep 2\nprintf '{\"version\":\"1\",\"findings\":[]}\\n'\nexit 0\n"))
           (cashpw-prose-python-executable nil))
      ;; Non-visible buffer short-circuits synchronously without spawning a process.
      (cashpw-prose-test--with-buffer "hidden-win.org"
        (org-mode)
        (insert "foo bar\n")
        (let ((cashpw-prose-lint-prose-program exit1-bin)
              (called nil))
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) nil))
                    ((symbol-function 'cashpw/machine-p) (lambda (&rest _) nil)))
            (cashpw-prose-flymake (lambda (&rest args) (setq called args)))
            (should (equal called '(nil)))
            (should-not cashpw-prose--flymake-proc))))
      ;; Exit 0 (clean) reports empty diagnostics list.
      (cashpw-prose-test--with-buffer "async-clean.org"
        (org-mode)
        (insert "Clean prose.\n")
        (let ((cashpw-prose-lint-prose-program exit0-bin)
              (result :pending))
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                    ((symbol-function 'cashpw/machine-p) (lambda (&rest _) nil)))
            (cashpw-prose-flymake (lambda (&rest args) (setq result args)))
            (should (cashpw-prose-test--wait-until (lambda () (not (eq result :pending)))))
            (should (equal result '(nil))))))
      ;; Exit 1 with stderr noise still parses stdout JSON cleanly.
      (cashpw-prose-test--with-buffer "async-findings.org"
        (org-mode)
        (insert "foo bar\n")
        (let ((cashpw-prose-lint-prose-program exit1-bin)
              (result :pending))
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                    ((symbol-function 'cashpw/machine-p) (lambda (&rest _) nil)))
            (cashpw-prose-flymake (lambda (&rest args) (setq result args)))
            (should (cashpw-prose-test--wait-until (lambda () (not (eq result :pending)))))
            (should (= (length (car result)) 1))
            (should (equal (string-trim (flymake-diagnostic-text (caar result)))
                           "[em-dash] Bad dash. (use comma)")))))
      ;; Exit 2 reports `:panic'.
      (cashpw-prose-test--with-buffer "async-err.org"
        (org-mode)
        (insert "foo bar\n")
        (let ((cashpw-prose-lint-prose-program exit2-bin)
              (result :pending))
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                    ((symbol-function 'cashpw/machine-p) (lambda (&rest _) nil)))
            (cashpw-prose-flymake (lambda (&rest args) (setq result args)))
            (should (cashpw-prose-test--wait-until (lambda () (not (eq result :pending)))))
            (should (eq (car result) :panic))
            (should (string-match-p "bad config" (plist-get (cdr result) :explanation))))))
      ;; Invalid JSON reports `:panic'.
      (cashpw-prose-test--with-buffer "async-badjson.org"
        (org-mode)
        (insert "foo bar\n")
        (let ((cashpw-prose-lint-prose-program badjson-bin)
              (result :pending))
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                    ((symbol-function 'cashpw/machine-p) (lambda (&rest _) nil)))
            (cashpw-prose-flymake (lambda (&rest args) (setq result args)))
            (should (cashpw-prose-test--wait-until (lambda () (not (eq result :pending)))))
            (should (eq (car result) :panic)))))
      ;; Superseding run cancels stale process and ignores its sentinel.
      (cashpw-prose-test--with-buffer "async-cancel.org"
        (org-mode)
        (insert "foo bar\n")
        (let ((stale-called nil)
              (fresh-result :pending))
          (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) t))
                    ((symbol-function 'cashpw/machine-p) (lambda (&rest _) nil)))
            (let ((cashpw-prose-lint-prose-program slow-bin))
              (cashpw-prose-flymake (lambda (&rest _) (setq stale-called t))))
            (let ((first-proc cashpw-prose--flymake-proc)
                  (cashpw-prose-lint-prose-program exit1-bin))
              (should (process-live-p first-proc))
              (cashpw-prose-flymake (lambda (&rest args) (setq fresh-result args)))
              (should (cashpw-prose-test--wait-until
                       (lambda () (not (eq fresh-result :pending)))))
              (should-not (process-live-p first-proc))
              (should-not stale-called)
              (should (= (length (car fresh-result)) 1)))))))))

(ert-deftest cashpw-prose-test-setup-guards ()
  "Verify `cashpw-prose-setup' registers `.jjdescription' and honors phone/binary guards."
  (let ((auto-mode-alist (copy-sequence auto-mode-alist))
        (eglot-server-programs (copy-sequence eglot-server-programs))
        (org-mode-hook nil))
    ;; On `personal-phone', only `auto-mode-alist' updates; hooks stay clean.
    (cl-letf (((symbol-function 'cashpw/machine-p)
               (lambda (profile) (eq profile 'personal-phone)))
              ((symbol-function 'cashpw-prose--resolve-harper) (lambda () "/bin/harper-ls"))
              ((symbol-function 'cashpw-prose--resolve-lint-prose) (lambda () "/bin/lint_prose")))
      (cashpw-prose-setup)
      (should (equal (assoc "\\.jjdescription\\'" auto-mode-alist)
                     '("\\.jjdescription\\'" . text-mode)))
      (should-not (memq #'cashpw-prose--enable-buffer org-mode-hook))
      (should-not (cl-some #'cashpw-prose--eglot-program-entry-p eglot-server-programs))))
  ;; When binaries are absent on desktop, setup degrades quietly.
  (let ((auto-mode-alist (copy-sequence auto-mode-alist))
        (eglot-server-programs (copy-sequence eglot-server-programs))
        (org-mode-hook nil))
    (cl-letf (((symbol-function 'cashpw/machine-p) (lambda (&rest _) nil))
              ((symbol-function 'cashpw-prose--resolve-harper) (lambda () nil))
              ((symbol-function 'cashpw-prose--resolve-lint-prose) (lambda () nil)))
      (cashpw-prose-setup)
      (should-not (memq #'cashpw-prose--enable-buffer org-mode-hook))
      (should-not (cl-some #'cashpw-prose--eglot-program-entry-p eglot-server-programs))))
  ;; Enabling a prose buffer with `lint_prose' activates `cashpw-prose-lint-mode'.
  (cashpw-prose-test--with-buffer "enable-lint.org"
    (org-mode)
    (let ((flymake-mode t))
      (cl-letf (((symbol-function 'cashpw/machine-p) (lambda (&rest _) nil))
                ((symbol-function 'cashpw-prose--resolve-lint-prose)
                 (lambda () "/bin/lint_prose"))
                ((symbol-function 'cashpw-prose--resolve-harper)
                 (lambda () nil)))
        (cashpw-prose--enable-buffer)
        (should cashpw-prose-lint-mode)
        (should (memq #'cashpw-prose-flymake flymake-diagnostic-functions))))))

(provide 'cashpw-prose-test)
;;; cashpw-prose-test.el ends here
