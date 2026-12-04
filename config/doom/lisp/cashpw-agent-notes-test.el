;;; cashpw-agent-notes-test.el --- Tests for cashpw-agent-notes.el -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic offline ERT suite for `cashpw-agent-notes'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-list)
(unless (boundp 'org-archive-tag)
  (require 'org-archive nil t))
(unless (fboundp 'org-check-running-clock)
  (require 'org-clock nil t))
(require 'cashpw-agent-notes)

(defvar evil-local-mode nil)

;;; Fixture Helpers

(defmacro cashpw-agent-notes-test--with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory, deleting it after BODY."
  (declare (indent 1))
  `(let ((,var (make-temp-file "cashpw-agent-notes-test-" t)))
     (unwind-protect
         (progn ,@body)
       (when (file-directory-p ,var)
         (delete-directory ,var t)))))

(defun cashpw-agent-notes-test--write-file (path content)
  "Write CONTENT to PATH, creating parent directories as needed."
  (make-directory (file-name-directory path) t)
  (with-temp-file path
    (insert content))
  path)

;;; Tests

(ert-deftest cashpw-agent-notes-test-insert-comment-list-and-paragraph-indent ()
  "Verify indentation preservation, EOL cursor placement, and Evil insert hook."
  ;; Nested unordered bullet, ordered list, continuation line, comment, heading, paragraph.
  (with-temp-buffer
    (org-mode)
    (insert "* Heading\n"
            "Paragraph text\n"
            "  # existing comment\n"
            "    - nested bullet\n"
            "  1. ordered item\n"
            "  - multi-line item\n"
            "    continuation text\n"
            "  * indented star bullet\n")
    ;; 1. Nested unordered bullet: 4 spaces + "- " -> 6 spaces, plus Evil call.
    (goto-char (point-min))
    (search-forward "- nested")
    (let ((evil-local-mode t)
          (evil-called nil))
      (cl-letf (((symbol-function 'evil-insert-state)
                 (lambda () (setq evil-called t))))
        (cashpw-agent-notes-insert-comment))
      (should evil-called)
      (should (eolp))
      (should (equal (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position))
                     "      # @agent: ")))
    ;; 2. Ordered list: 2 spaces + "1. " -> 5 spaces.
    (goto-char (point-min))
    (search-forward "1. ordered")
    (cashpw-agent-notes-insert-comment)
    (should (eolp))
    (should (equal (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))
                   "     # @agent: "))
    ;; 3. Continuation line inside plain list stays at body col (4 spaces).
    (goto-char (point-min))
    (search-forward "continuation text")
    (cashpw-agent-notes-insert-comment)
    (should (equal (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))
                   "    # @agent: "))
    ;; Confirm Org list remains intact (not split around inserted comments).
    (goto-char (point-min))
    (search-forward "1. ordered")
    (should (eql (length (org-list-struct)) 3))
    ;; 4. Existing indented comment preserves leading whitespace.
    (goto-char (point-min))
    (search-forward "# existing")
    (cashpw-agent-notes-insert-comment)
    (should (equal (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))
                   "  # @agent: "))
    ;; 5. Heading inserts at column 0 (never treated as star list bullet).
    (goto-char (point-min))
    (search-forward "* Heading")
    (cashpw-agent-notes-insert-comment)
    (should (equal (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))
                   "# @agent: "))
    ;; 6. Indented star bullet: 2 spaces + "* " -> 4 spaces.
    (goto-char (point-min))
    (search-forward "* indented star")
    (cashpw-agent-notes-insert-comment)
    (should (equal (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))
                   "    # @agent: "))
    ;; 7. Normal paragraph inserts at column 0.
    (goto-char (point-min))
    (search-forward "Paragraph text")
    (cashpw-agent-notes-insert-comment)
    (should (equal (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position))
                   "# @agent: "))))

(ert-deftest cashpw-agent-notes-test-keep-block-removes-fences-and-errors-outside ()
  "Verify `[agent-added]' fence removal preserves enclosed prose and list indent."
  ;; Case 1: List-indented fences with mixed case, cursor in prose.
  (with-temp-buffer
    (org-mode)
    (insert "- item one\n"
            "  # [agent-added]\n"
            "  Added continuation.\n"
            "  # [/AGENT-ADDED]\n"
            "- item two\n")
    (goto-char (point-min))
    (search-forward "  Added")
    (cashpw-agent-notes-keep-block)
    (should (equal (buffer-string)
                   "- item one\n  Added continuation.\n- item two\n"))
    (should (looking-at-p " continuation\\."))
    ;; List stays unbroken after fence removal.
    (goto-char (point-min))
    (should (eql (length (org-list-struct)) 2)))
  ;; Case 2: Nested blocks only strip innermost fence pair around point.
  (with-temp-buffer
    (insert "# [agent-added]\n"
            "Outer line\n"
            "# [agent-added]\n"
            "Inner line\n"
            "# [/agent-added]\n"
            "# [/agent-added]\n")
    (goto-char (point-min))
    (search-forward "Inner line")
    (cashpw-agent-notes-keep-block)
    (should (equal (buffer-string)
                   "# [agent-added]\nOuter line\nInner line\n# [/agent-added]\n")))
  ;; Case 3: Cursor on opening fence line strips pair cleanly even at EOB without newline.
  (with-temp-buffer
    (insert "# [agent-added]\nKept line\n# [/agent-added]")
    (goto-char (point-min))
    (cashpw-agent-notes-keep-block)
    (should (equal (buffer-string) "Kept line")))
  ;; Case 4: Errors outside block or when fences only exist inside src/comment blocks.
  (with-temp-buffer
    (insert "Plain text\n"
            "#+begin_src org\n"
            "# [agent-added]\n"
            "Literal example\n"
            "# [/agent-added]\n"
            "#+end_src\n"
            "#+begin_comment\n"
            "# [agent-added]\n"
            "Commented example\n"
            "# [/agent-added]\n"
            "#+end_comment\n")
    (goto-char (point-min))
    (should-error (cashpw-agent-notes-keep-block) :type 'user-error)
    (search-forward "Literal example")
    (should-error (cashpw-agent-notes-keep-block) :type 'user-error)
    (goto-char (point-min))
    (search-forward "Commented example")
    (should-error (cashpw-agent-notes-keep-block) :type 'user-error)))

(ert-deftest cashpw-agent-notes-test-scan-markers-rg-and-fallback-parity ()
  "Verify block-aware marker scanning (`rg' vs fallback) and jump command."
  (cashpw-agent-notes-test--with-temp-dir root
    (let* ((true-root (file-truename root))
           (real-note
            (file-truename
             (cashpw-agent-notes-test--write-file
              (expand-file-name "alpha.org" true-root)
              (concat
               "#+title: Alpha\n"
               "#+agent_draft: [2026-12-03 Thu 10:00]\n"
               "#+agent_source: [[id:1234]]\n\n"
               "Body line\n"
               "# @agent: rewrite intro\n"
               "  - item\n"
               "    # @agent [BLOCKED]: need source\n\n"
               "#+begin_comment\n"
               "Regular private comment without mention.\n"
               "#+end_comment\n\n"
               "#+begin_comment\n"
               "Context line\n"
               "@agent: clarify example\n"
               "#+end_comment\n\n"
               "# [agent-added]\n"
               "New draft sentence.\n"
               "# [/agent-added]\n"))))
           ;; Code/example/export literals must all be ignored.
           (_ignored-note
            (cashpw-agent-notes-test--write-file
             (expand-file-name "literals.org" true-root)
             (concat
              "#+begin_src python\n"
              "# @agent: ignore python comment\n"
              "# [agent-added]\n"
              "#+agent_draft: ignored\n"
              "#+end_src\n\n"
              "#+begin_example\n"
              "#+begin_comment\n"
              "@agent: ignore example comment block\n"
              "#+end_comment\n"
              "#+end_example\n\n"
              "#+begin_export html\n"
              "# @agent: ignore export\n"
              "#+end_export\n")))
           ;; Hidden dotfiles, nested subdirs, and symlinks must be skipped.
           (_hidden
            (cashpw-agent-notes-test--write-file
             (expand-file-name ".hidden.org" true-root)
             "# @agent: hidden\n"))
           (_nested
            (cashpw-agent-notes-test--write-file
             (expand-file-name "sub/nested.org" true-root)
             "# @agent: nested\n"))
           (expected
            (list
             (list :file real-note :line 2 :kind 'file-option
                   :text "#+agent_draft: [2026-12-03 Thu 10:00]")
             (list :file real-note :line 3 :kind 'file-option
                   :text "#+agent_source: [[id:1234]]")
             (list :file real-note :line 6 :kind 'comment
                   :text "# @agent: rewrite intro")
             (list :file real-note :line 8 :kind 'comment
                   :text "# @agent [BLOCKED]: need source")
             (list :file real-note :line 14 :kind 'comment-block
                   :text "@agent: clarify example")
             (list :file real-note :line 19 :kind 'added-block
                   :text "# [agent-added]"))))
      (make-directory (expand-file-name "dir.org" true-root) t)
      (ignore-errors
        (make-symbolic-link real-note
                            (expand-file-name "symlink.org" true-root)
                            t))
      ;; Real rg path (if rg exists) and forced Elisp fallback must agree identically.
      (when (executable-find "rg")
        (should (equal (cashpw-agent-notes-scan-markers true-root) expected)))
      (let ((fallback-markers
             (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
               (cashpw-agent-notes-scan-markers true-root))))
        (should (equal fallback-markers expected)))
      ;; Jump opens selected file and moves to target line.
      (let (opened-buf)
        (unwind-protect
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt collection &rest _)
                         (caar (cl-remove-if-not
                                (lambda (entry)
                                  (string-match-p "need source" (car entry)))
                                collection)))))
              (cashpw-agent-notes-jump true-root)
              (setq opened-buf (current-buffer))
              (should (equal (file-truename (buffer-file-name)) real-note))
              (should (eql (line-number-at-pos) 8)))
          (when (buffer-live-p opened-buf)
            (kill-buffer opened-buf)))))))

(ert-deftest cashpw-agent-notes-test-rewrite-directive-directory-gating ()
  "Verify rewrite directive activates inside `cashpw-agent-notes-dir' only."
  (cashpw-agent-notes-test--with-temp-dir root
    (let* ((notes-dir (expand-file-name "notes" root))
           (outside-dir (expand-file-name "other" root))
           (inside-file (cashpw-agent-notes-test--write-file
                         (expand-file-name "sample.org" notes-dir)
                         "Sample\n"))
           (outside-file (cashpw-agent-notes-test--write-file
                          (expand-file-name "other.org" outside-dir)
                          "Other\n"))
           (cashpw-agent-notes-dir notes-dir))
      ;; Inside notes dir -> concise style directive returned.
      (with-temp-buffer
        (setq buffer-file-name inside-file)
        (let ((dir (cashpw-agent-notes-rewrite-directive)))
          (should (stringp dir))
          (should (string-match-p "writing_style_guide\\.org" dir))
          (should (string-match-p "bottom line up front" dir))
          (should (string-match-p "author-name lead-ins" dir))
          (should (string-match-p "plain bullets" dir))
          (should (string-match-p "/italics/" dir))
          (should (string-match-p "\\*bold\\*" dir))
          (should (string-match-p "---" dir))
          (should (string-match-p "keep spaced ASCII `---` rare" dir))
          (should (string-match-p "prefer commas, colons, semicolons, parentheses, or shorter sentences" dir))
          (should (string-match-p "--" dir))
          (should (string-match-p "raw Unicode em-dashes" dir))
          (should (string-match-p "'s" dir))
          (should (string-match-p "(s)" dir))
          (should (string-match-p "\\* Didn't work" dir))
          (should (string-match-p "\\[\\[id:" dir))
          (should (string-match-p "grammatical" dir))
          (should (string-match-p "\\[fn:N\\]" dir))
          (should (string-match-p "off-ramps" dir))
          (should (string-match-p "brief asides, caveats, and definitions" dir))
          (should (string-match-p "#\\+begin_prompt" dir))
          (should (string-match-p "#\\+end_prompt" dir))
          (should (string-match-p "#\\+begin_quote" dir))
          (should (string-match-p "as far as I can tell" dir))
          (should (string-match-p "fabricate anecdotes" dir))
          (should (string-match-p "original thesis" dir))
          (should (string-match-p "sole cause" dir))
          (should (string-match-p "active-task details" dir))
          (should (string-match-p "ONLY" dir))))
      ;; Outside notes dir -> nil.
      (with-temp-buffer
        (setq buffer-file-name outside-file)
        (should-not (cashpw-agent-notes-rewrite-directive)))
      ;; Non-file buffer -> nil.
      (with-temp-buffer
        (should-not (cashpw-agent-notes-rewrite-directive))))))

(ert-deftest cashpw-agent-notes-test-font-lock-respects-src-blocks ()
  "Verify font-lock highlights Org comment markers while skipping `src' blocks."
  (with-temp-buffer
    (org-mode)
    (cashpw-agent-notes-enable-font-lock)
    (insert "# @agent: outside\n"
            "  # [agent-added]\n"
            "#+begin_src python\n"
            "# @agent: inside python\n"
            "#+end_src\n")
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "@agent:")
    (should (eq (get-text-property (match-beginning 0) 'face)
                'cashpw-agent-notes-marker-face))
    (search-forward "[agent-added]")
    (should (eq (get-text-property (match-beginning 0) 'face)
                'cashpw-agent-notes-marker-face))
    (search-forward "@agent:")
    (should-not (eq (get-text-property (match-beginning 0) 'face)
                    'cashpw-agent-notes-marker-face))))

(provide 'cashpw-agent-notes-test)
;;; cashpw-agent-notes-test.el ends here
