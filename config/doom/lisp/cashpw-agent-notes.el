;;; cashpw-agent-notes.el --- Org agent annotation workflow -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: org, notes, convenience
;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.1.0

;;; Commentary:

;; Helpers for leaving, jumping to, and reviewing inline agent annotations
;; (`# @agent:', `@agent:' inside `#+begin_comment', `# [agent-added]' blocks,
;; and `#+agent_*:' file options) in personal Org notes, plus a
;; `gptel-rewrite-directives-hook' function enforcing the personal writing
;; style guide inside `cashpw-agent-notes-dir'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function evil-insert-state "evil-states")
(declare-function org-in-item-p "org-list")
(declare-function org-reveal "org")

(defvar evil-local-mode)

;;; Customization & Faces

(defgroup cashpw-agent-notes nil
  "Agent annotation and review workflow for personal Org notes."
  :group 'org)

(defcustom cashpw-agent-notes-dir "~/proj/notes"
  "Directory containing personal Org notes for agent annotation commands."
  :type 'directory
  :group 'cashpw-agent-notes)

(defface cashpw-agent-notes-marker-face
  '((t :inherit font-lock-warning-face :weight bold))
  "Face for `@agent:' and `[agent-added]' markers in Org comments."
  :group 'cashpw-agent-notes)

;;; Regexes & Directives

(defconst cashpw-agent-notes--block-begin-re
  "\\`[ \t]*#\\+begin_\\([a-z]+\\)\\(?:[ \t]\\|\\'\\)"
  "Regexp matching the opening line of an Org block.")

(defconst cashpw-agent-notes--block-end-re
  "\\`[ \t]*#\\+end_\\([a-z]+\\)\\(?:[ \t]\\|\\'\\)"
  "Regexp matching the closing line of an Org block.")

(defconst cashpw-agent-notes--fence-open-re
  "\\`[ \t]*#[ \t]*\\[agent-added\\][ \t]*\\'"
  "Regexp matching an opening `# [agent-added]' fence line.")

(defconst cashpw-agent-notes--fence-close-re
  "\\`[ \t]*#[ \t]*\\[/agent-added\\][ \t]*\\'"
  "Regexp matching a closing `# [/agent-added]' fence line.")

(defconst cashpw-agent-notes--agent-mention-re
  "@agent\\(?:[ \t]*\\[[^]]+\\]\\)?[ \t]*:"
  "Regexp matching `@agent:' or `@agent [STATUS]:' inside comment blocks.")

(defconst cashpw-agent-notes--agent-comment-re
  (concat "\\`[ \t]*#[ \t]*" cashpw-agent-notes--agent-mention-re)
  "Regexp matching `# @agent:' or `# @agent [STATUS]:' comment lines.")

(defconst cashpw-agent-notes--agent-keyword-re
  "\\`[ \t]*#\\+agent_[a-z0-9_-]*:"
  "Regexp matching `#+agent_*:' file-option keyword lines.")

(defconst cashpw-agent-notes--fallback-candidate-re
  (concat cashpw-agent-notes--agent-mention-re "\\|\\[agent-added\\]\\|#\\+agent_")
  "Elisp regexp prefiltering `.org' buffers for candidate agent markers.")

(defconst cashpw-agent-notes--font-lock-re
  (concat "^[ \t]*#[ \t]*\\("
          cashpw-agent-notes--agent-mention-re
          "\\|\\[/?agent-added\\]\\)")
  "Regexp matching `@agent:' and `[/?agent-added]' tokens in Org comments.")

(defconst cashpw-agent-notes--rg-candidate-re
  "^[ \t]*(#[ \t]*\\[agent-added\\][ \t]*$|#\\+agent_[a-z0-9_-]*:)|@agent([ \t]*\\[[^]]+\\])?[ \t]*:"
  "Ripgrep regex prefiltering `.org' files for any candidate agent marker.")

;; Keep in sync with canonical `~/proj/notes/writing_style_guide.org'.
(defconst cashpw-agent-notes--rewrite-directive-text
  "You are editing Cash's personal Org-mode non-fiction notes (canonical guide: ~/proj/notes/writing_style_guide.org). Follow the rewrite instructions and return clean Org prose:
- Put the bottom line up front: lead with the main claim grounded concretely rather than author-name lead-ins (put `[cite:@...]` inline after the claim).
- Prefer connected prose, plain bullets, or a compact Org table for comparisons (never `- *Bold:*` bullet walls).
- Vary sentence length (mix multi-clause arcs with crisp 2-6 word turns); keep contractions, single-clause parentheticals, semicolons, shorthand `(s)` plurals, and `'s` on singular nouns ending in `s` (\"Chris's car\"); use sentence-case headings and serial commas where clear.
- Use `/italics/` for spoken stress and sparse `*bold*` only for assertion or contrast emphasis; keep `=code=` spans sparse in prose; keep spaced ASCII `---` rare (prefer commas, colons, semicolons, parentheses, or shorter sentences), use `--` for ranges, and never write raw Unicode em-dashes; keep rare earned `!` and candid failure sections (`* Didn't work`) intact.
- Use and preserve bottom `[fn:N]` sidenotes as structural off-ramps for brief asides, caveats, and definitions (never rewrite to inline `[fn::...]`), keeping core claims inline.
- Wrap prompts addressed to non-human agents in `#+begin_prompt` ... `#+end_prompt`, reserving `#+begin_quote` for human quotes (attribution on the last line).
- Preserve existing `[[id:...]]` links (worded so stripped private links stay grammatical), `[cite:@...]` citations, and exact uncertainty bounds (`as far as I can tell`, `in my opinion`).
- Never fabricate anecdotes, drift from the original thesis, turn one illustrative example into a sole cause, generalize active-task details into timeless rules, or inject vague filler or buzzwords.
- Output ONLY the replacement Org text, with no explanation, commentary, or code fences."
  "Default `gptel-rewrite' directive used inside `cashpw-agent-notes-dir'.
Mirrors canonical voice rules in `~/proj/notes/writing_style_guide.org'.")

;;; Internal Helpers

(defun cashpw-agent-notes--block-begin-type (line &rest types)
  "Return lowercased block type when LINE opens one of TYPES, else nil."
  (let ((case-fold-search t))
    (when (string-match cashpw-agent-notes--block-begin-re line)
      (let ((kind (downcase (match-string 1 line))))
        (when (member kind types)
          kind)))))

(defun cashpw-agent-notes--block-end-p (line block-type)
  "Return non-nil when LINE closes an Org block of BLOCK-TYPE."
  (let ((case-fold-search t))
    (and (string-match cashpw-agent-notes--block-end-re line)
         (string= (downcase (match-string 1 line)) block-type))))

(defun cashpw-agent-notes--list-item-body-indent (line)
  "Return body-column whitespace string for Org plain list item LINE, or nil."
  (when (or (string-match "^\\([ \t]*\\)\\(?:[-+]\\|[0-9]+[.)]\\)\\([ \t]+\\)" line)
            (string-match "^\\([ \t]+\\)\\*\\([ \t]+\\)" line))
    (let ((leading (match-string 1 line))
          (marker-width (- (match-end 2) (match-end 1))))
      (concat leading (make-string marker-width ?\s)))))

(defun cashpw-agent-notes--target-comment-indent ()
  "Return indentation string for a `# @agent:' comment inserted below point."
  (let* ((line (buffer-substring-no-properties
                (line-beginning-position) (line-end-position)))
         (item-indent
          (if (and (derived-mode-p 'org-mode) (fboundp 'org-in-item-p))
              (when-let* ((item-beg (org-in-item-p)))
                (save-excursion
                  (goto-char item-beg)
                  (cashpw-agent-notes--list-item-body-indent
                   (buffer-substring-no-properties
                    (line-beginning-position) (line-end-position)))))
            (cashpw-agent-notes--list-item-body-indent line))))
    (or item-indent
        (and (string-match "^\\([ \t]*\\)#\\(?:[ \t]\\|$\\)" line)
             (match-string 1 line))
        "")))

(defun cashpw-agent-notes--find-enclosing-fence-pair (target-line)
  "Return `(OPEN-LINE . CLOSE-LINE)' enclosing TARGET-LINE, or nil.
Skips `src', `example', `export', and `comment' Org blocks."
  (let ((case-fold-search t)
        (in-block nil)
        (stack nil)
        (pairs nil)
        (line-no 1))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
          (cond
           (in-block
            (when (cashpw-agent-notes--block-end-p line in-block)
              (setq in-block nil)))
           ((when-let* ((btype (cashpw-agent-notes--block-begin-type
                                line "src" "example" "export" "comment")))
              (setq in-block btype)))
           ((string-match-p cashpw-agent-notes--fence-open-re line)
            (push line-no stack))
           ((string-match-p cashpw-agent-notes--fence-close-re line)
            (when stack
              (push (cons (pop stack) line-no) pairs)))))
        (cl-incf line-no)
        (forward-line 1)))
    (cl-find-if (lambda (pair)
                  (<= (car pair) target-line (cdr pair)))
                (nreverse pairs))))

(defun cashpw-agent-notes--delete-line (line-no)
  "Delete line LINE-NO cleanly, including its line break."
  (goto-char (point-min))
  (forward-line (1- line-no))
  (let ((bol (line-beginning-position))
        (eol (line-end-position))
        (next-bol (line-beginning-position 2)))
    (if (> next-bol eol)
        (delete-region bol next-bol)
      (delete-region (if (> bol (point-min)) (1- bol) bol) eol))))

(defun cashpw-agent-notes--list-org-files (root)
  "Return sorted top-level regular non-symlink `.org' truenames in ROOT."
  (let ((files nil))
    (dolist (entry (directory-files root t "\\`[^.].*\\.org\\'" t))
      (when (and (not (file-symlink-p entry))
                 (file-regular-p entry))
        (push (file-truename entry) files)))
    (sort files #'string<)))

(defun cashpw-agent-notes--candidate-files-rg (rg-exec root)
  "Return sorted candidate `.org' truenames in ROOT using RG-EXEC."
  (with-temp-buffer
    (let ((status (call-process
                   rg-exec nil t nil
                   "--files-with-matches"
                   "--ignore-case"
                   "--no-ignore"
                   "--max-depth" "1"
                   "-g" "*.org"
                   cashpw-agent-notes--rg-candidate-re
                   (directory-file-name root)))
          (files nil))
      (unless (memq status '(0 1))
        (error "ripgrep scan failed (exit %s): %s"
               status (string-trim (buffer-string))))
      (dolist (line (split-string (buffer-string) "\n" t))
        (when (and (not (string-prefix-p "." (file-name-nondirectory line)))
                   (not (file-symlink-p line))
                   (file-regular-p line))
          (push (file-truename line) files)))
      (sort (delete-dups files) #'string<))))

(defun cashpw-agent-notes--candidate-files-fallback (root)
  "Return sorted candidate `.org' truenames in ROOT using pure Elisp."
  (let ((case-fold-search t)
        (candidates nil))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dolist (file (cashpw-agent-notes--list-org-files root))
        (erase-buffer)
        (insert-file-contents-literally file)
        (goto-char (point-min))
        (when (re-search-forward cashpw-agent-notes--fallback-candidate-re nil t)
          (push file candidates))))
    (nreverse candidates)))

(defun cashpw-agent-notes--scan-file (file)
  "Scan FILE and return marker plists `(:file :line :kind :text)'.
Skips `src', `example', and `export' blocks; inspects `comment' blocks
only for `@agent:' mentions."
  (let ((case-fold-search t)
        (verbatim-block nil)
        (comment-start-line nil)
        (comment-match-text nil)
        (line-no 1)
        (markers nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
          (cond
           (verbatim-block
            (when (cashpw-agent-notes--block-end-p line verbatim-block)
              (setq verbatim-block nil)))
           (comment-start-line
            (if (cashpw-agent-notes--block-end-p line "comment")
                (progn
                  (when comment-match-text
                    (push (list :file file
                                :line comment-start-line
                                :kind 'comment-block
                                :text comment-match-text)
                          markers))
                  (setq comment-start-line nil
                        comment-match-text nil))
              (when (and (not comment-match-text)
                         (string-match-p cashpw-agent-notes--agent-mention-re line))
                (setq comment-match-text (string-trim line)))))
           ((when-let* ((btype (cashpw-agent-notes--block-begin-type
                                line "src" "example" "export")))
              (setq verbatim-block btype)))
           ((cashpw-agent-notes--block-begin-type line "comment")
            (setq comment-start-line line-no
                  comment-match-text nil))
           ((when-let* ((kind (cond
                               ((string-match-p cashpw-agent-notes--agent-comment-re line)
                                'comment)
                               ((string-match-p cashpw-agent-notes--fence-open-re line)
                                'added-block)
                               ((string-match-p cashpw-agent-notes--agent-keyword-re line)
                                'file-option))))
              (push (list :file file
                          :line line-no
                          :kind kind
                          :text (string-trim line))
                    markers)))))
        (cl-incf line-no)
        (forward-line 1))
      (when (and comment-start-line comment-match-text)
        (push (list :file file
                    :line comment-start-line
                    :kind 'comment-block
                    :text comment-match-text)
              markers)))
    (nreverse markers)))

;;; Public Commands & Hooks

;;;###autoload
(defun cashpw-agent-notes-insert-comment ()
  "Insert an `# @agent: ' comment below the current line and enter insert state.
Indents to the list body column when inside or on a plain list item, preserves
leading whitespace on existing `#' comment lines, and uses column 0 otherwise."
  (interactive)
  (let ((indent (cashpw-agent-notes--target-comment-indent)))
    (goto-char (line-end-position))
    (insert "\n" indent "# @agent: ")
    (end-of-line)
    (when (and (bound-and-true-p evil-local-mode)
               (fboundp 'evil-insert-state))
      (evil-insert-state))))

;;;###autoload
(defun cashpw-agent-notes-keep-block ()
  "Remove `# [agent-added]' and `# [/agent-added]' fences around point.
Keeps all enclosed text untouched and signals a `user-error' if point is
not inside a matching fence pair."
  (interactive)
  (let ((pair (cashpw-agent-notes--find-enclosing-fence-pair
               (line-number-at-pos))))
    (unless pair
      (user-error "Point is not inside an [agent-added] block"))
    (let ((marker (point-marker)))
      (unwind-protect
          (progn
            (cashpw-agent-notes--delete-line (cdr pair))
            (cashpw-agent-notes--delete-line (car pair))
            (goto-char marker)
            (message "Removed 2 [agent-added] fence lines"))
        (set-marker marker nil)))))

;;;###autoload
(defun cashpw-agent-notes-scan-markers (&optional dir)
  "Scan `.org' files in DIR (default `cashpw-agent-notes-dir') for agent markers.
Returns a sorted list of plists `(:file FILE :line LINE :kind KIND :text TEXT)'
where KIND is `comment', `comment-block', `added-block', or `file-option'."
  (let ((root-dir (expand-file-name (or dir cashpw-agent-notes-dir))))
    (unless (file-directory-p root-dir)
      (user-error "Notes directory does not exist: %s" root-dir))
    (let* ((root (file-truename root-dir))
           (rg-exec (executable-find "rg"))
           (files (if rg-exec
                      (cashpw-agent-notes--candidate-files-rg rg-exec root)
                    (cashpw-agent-notes--candidate-files-fallback root))))
      (mapcan #'cashpw-agent-notes--scan-file files))))

;;;###autoload
(defun cashpw-agent-notes-jump (&optional dir)
  "Prompt for an agent marker in DIR and jump to its `file:line'."
  (interactive)
  (let* ((target-dir (or dir cashpw-agent-notes-dir))
         (markers (cashpw-agent-notes-scan-markers target-dir)))
    (if (null markers)
        (progn
          (message "No @agent markers found in %s"
                   (abbreviate-file-name (expand-file-name target-dir)))
          nil)
      (let* ((candidates
              (mapcar (lambda (m)
                        (cons (format "%s:%d [%s] %s"
                                      (file-name-nondirectory (plist-get m :file))
                                      (plist-get m :line)
                                      (plist-get m :kind)
                                      (plist-get m :text))
                              m))
                      markers))
             (choice (completing-read "Jump to @agent marker: " candidates nil t))
             (selected (cdr (assoc choice candidates))))
        (when selected
          (find-file (plist-get selected :file))
          (goto-char (point-min))
          (forward-line (1- (plist-get selected :line)))
          (when (and (derived-mode-p 'org-mode) (fboundp 'org-reveal))
            (org-reveal))
          selected)))))

;;;###autoload
(defun cashpw-agent-notes-rewrite-directive ()
  "Return the personal-notes style directive for `gptel-rewrite-directives-hook'.
Returns nil when the current buffer is not visiting a file inside
`cashpw-agent-notes-dir'.  Canonical rules live in
`~/proj/notes/writing_style_guide.org'."
  (when (and buffer-file-name cashpw-agent-notes-dir)
    (let ((notes-dir (expand-file-name cashpw-agent-notes-dir)))
      (when (and (file-directory-p notes-dir)
                 (file-in-directory-p (file-truename buffer-file-name)
                                      (file-truename notes-dir)))
        cashpw-agent-notes--rewrite-directive-text))))

(defun cashpw-agent-notes--font-lock-matcher (limit)
  "Match `@agent:' and `[/?agent-added]' tokens inside Org comments up to LIMIT.
Ignores lines whose comment text does not carry pure `font-lock-comment-face'."
  (let ((case-fold-search t)
        (found nil))
    (while (and (not found)
                (re-search-forward cashpw-agent-notes--font-lock-re limit t))
      (when (eq (get-text-property (match-beginning 1) 'face)
                'font-lock-comment-face)
        (setq found t)))
    found))

;;;###autoload
(defun cashpw-agent-notes-enable-font-lock ()
  "Highlight `@agent:' and `[agent-added]' markers inside Org comments."
  (font-lock-add-keywords
   nil
   '((cashpw-agent-notes--font-lock-matcher
      (1 'cashpw-agent-notes-marker-face t)))
   'append)
  (when (and (bound-and-true-p font-lock-mode)
             (fboundp 'font-lock-flush))
    (font-lock-flush)))

(provide 'cashpw-agent-notes)
;;; cashpw-agent-notes.el ends here
