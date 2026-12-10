;;; cashpw-projectile-titles.el --- Project title cache and Marginalia annotations -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: project, convenience, matching
;; Package-Requires: ((emacs "29.1"))
;; Version: 0.1.0

;;; Commentary:

;; Generic project title cache and Marginalia annotator for Projectile's
;; `projectile-project' completion category (`SPC p p', etc.).
;;
;; - Stores cached `CANONICAL-PROJECT-PATH -> TITLE' mappings in an in-memory
;;   hash table persisted atomically to a single `.eld' file under
;;   `doom-project-cache-dir' (or `user-emacs-directory').
;; - Supports static user overrides via `cashpw-projectile-titles-overrides'.
;; - Annotates `projectile-project' candidates in Marginalia with an aligned,
;;   word-boundary-truncated title column (full title in `help-echo') without
;;   performing disk or network I/O during completion.
;; - Exposes `cashpw-projectile-titles-refresh-functions' so overlays or custom
;;   providers can refresh titles (synchronously or asynchronously) only when
;;   triggered explicitly (for example via `SPC p u').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar completion-category-overrides)
(defvar completion-lazy-hilit)
(defvar completion-lazy-hilit-fn)
(defvar completion-styles-alist)
(defvar doom-project-cache-dir)
(defvar marginalia-annotators)
(defvar marginalia-separator)
(defvar orderless-smart-case)

(declare-function orderless-compile "orderless" (pattern &optional styles dispatchers))
(declare-function orderless--highlight "orderless" (regexps ignore-case string))

;;; Customization

(defgroup cashpw-projectile-titles nil
  "Project titles and Marginalia annotations for Projectile."
  :group 'projectile)

(defcustom cashpw-projectile-titles-max-width 45
  "Maximum display width in columns for a Projectile project title annotation.
Orderless `&word' annotation matching operates on this truncated annotation."
  :type 'natnum
  :group 'cashpw-projectile-titles)

(defcustom cashpw-projectile-titles-ellipsis "…"
  "Ellipsis string appended when a project title exceeds max width."
  :type 'string
  :group 'cashpw-projectile-titles)

(defcustom cashpw-projectile-titles-cache-file nil
  "Explicit path to the persisted project title `.eld' cache file.
When nil, resolves `project-titles.eld' inside `doom-project-cache-dir'
\(falling back to `projectile/project-titles.eld' in `user-emacs-directory')."
  :type '(choice (const :tag "Default Projectile cache directory" nil) file)
  :group 'cashpw-projectile-titles)

(defcustom cashpw-projectile-titles-overrides nil
  "Static alist of `(PROJECT-PATH . TITLE)' overrides.
Overrides take precedence over cached titles and are never pruned or written
to the cache file by refresh providers."
  :type '(alist :key-type directory :value-type string)
  :group 'cashpw-projectile-titles)

(defcustom cashpw-projectile-titles-refresh-functions nil
  "Functions invoked to refresh Projectile project title metadata.
Each function is called with one argument ON-COMPLETE, a zero-argument
callback that the provider invokes (synchronously or asynchronously) after
updating project titles or project membership."
  :type 'hook
  :group 'cashpw-projectile-titles)

;;; Internal State

(defvar cashpw-projectile-titles--table (make-hash-table :test 'equal)
  "Hash table mapping canonical project root paths to sanitized title strings.")

;;; Pure Helpers

(defun cashpw-projectile-titles-normalize-path (path)
  "Return canonical abbreviated, slash-terminated directory string for PATH.
Return nil if PATH is not a non-empty string.  Binds
`file-name-handler-alist' to nil to avoid remote/FUSE overhead."
  (when (and (stringp path) (not (string-empty-p path)))
    (let (file-name-handler-alist)
      (file-name-as-directory
       (abbreviate-file-name (substring-no-properties path))))))

(defun cashpw-projectile-titles-sanitize (title)
  "Normalize whitespace and strip text properties from TITLE.
Return nil if TITLE is not a string or is blank after trimming."
  (when (stringp title)
    (let ((clean (string-trim
                  (replace-regexp-in-string
                   "[[:space:]\n\r]+" " "
                   (substring-no-properties title)))))
      (unless (string-empty-p clean)
        clean))))

(defun cashpw-projectile-titles-truncate (title &optional max-width)
  "Format TITLE to fit within MAX-WIDTH columns.
Defaults to `cashpw-projectile-titles-max-width'.  Prefers truncating on a word
boundary when at least half the width budget is preserved, appends
`cashpw-projectile-titles-ellipsis', and attaches the full sanitized title as
`help-echo' when truncated.  Return nil for blank input."
  (when-let* ((clean (cashpw-projectile-titles-sanitize title)))
    (let ((width (or max-width cashpw-projectile-titles-max-width)))
      (cond
       ((or (null width) (<= width 0))
        "")
       ((<= (string-width clean) width)
        clean)
       (t
        (let* ((ell cashpw-projectile-titles-ellipsis)
               (ell-width (string-width ell))
               (budget (- width ell-width)))
          (if (<= budget 0)
              (propertize (truncate-string-to-width ell width) 'help-echo clean)
            (let* ((cut (truncate-string-to-width clean budget))
                   (cut-len (length cut))
                   (mid-word-p (and (< cut-len (length clean))
                                    (not (eq (aref clean cut-len) ?\s))))
                   (trimmed
                    (if-let* ((_ mid-word-p)
                              (space-pos (cl-position ?\s cut :from-end t))
                              (_ (>= space-pos (/ cut-len 2))))
                        (string-trim-right (substring cut 0 space-pos))
                      (string-trim-right cut))))
              (propertize (concat trimmed ell) 'help-echo clean)))))))))

;;; Store & Disk Persistence

(defun cashpw-projectile-titles--resolve-cache-file (&optional file)
  "Return absolute path for the project title cache FILE."
  (or file
      cashpw-projectile-titles-cache-file
      (file-name-concat
       (or (bound-and-true-p doom-project-cache-dir)
           (locate-user-emacs-file "projectile/"))
       "project-titles.eld")))

(defun cashpw-projectile-titles--override-get (path)
  "Return sanitized static override title for PATH, or nil."
  (when cashpw-projectile-titles-overrides
    (let ((norm (cashpw-projectile-titles-normalize-path path)))
      (cl-loop for (k . v) in cashpw-projectile-titles-overrides
               when (and (stringp k)
                         (or (string= k path)
                             (and norm
                                  (string= (cashpw-projectile-titles-normalize-path k)
                                           norm))))
               return (cashpw-projectile-titles-sanitize v)))))

(defun cashpw-projectile-titles-get (path)
  "Return the display title for project PATH, or nil.
Checks `cashpw-projectile-titles-overrides' first, then the in-memory cache."
  (when (and (stringp path) (not (string-empty-p path)))
    (or (cashpw-projectile-titles--override-get path)
        (gethash path cashpw-projectile-titles--table)
        (when-let* ((norm (cashpw-projectile-titles-normalize-path path)))
          (unless (string= norm path)
            (gethash norm cashpw-projectile-titles--table))))))

(defun cashpw-projectile-titles-clear (&optional save)
  "Clear the in-memory project title cache.
When SAVE is non-nil, also persist the empty cache to disk."
  (interactive)
  (clrhash cashpw-projectile-titles--table)
  (when save
    (cashpw-projectile-titles-save-cache)))

(defun cashpw-projectile-titles-set (path title &optional save)
  "Set cached title for project PATH to TITLE.
When TITLE is nil or blank, remove PATH from the cache.  When SAVE is non-nil,
persist the updated cache to disk."
  (when-let* ((norm (cashpw-projectile-titles-normalize-path path)))
    (let ((clean (cashpw-projectile-titles-sanitize title)))
      (if clean
          (puthash norm clean cashpw-projectile-titles--table)
        (remhash norm cashpw-projectile-titles--table)))
    (when save
      (cashpw-projectile-titles-save-cache))))

(cl-defun cashpw-projectile-titles-update (alist &key remove-predicate (save t))
  "Batch-update cached project titles from ALIST of `(PATH . TITLE)'.
If REMOVE-PREDICATE is non-nil, first remove every existing cached key for
which `(funcall REMOVE-PREDICATE key)' returns non-nil.  When SAVE is non-nil
\(the default), persist the cache atomically to disk."
  (when remove-predicate
    (let (to-remove)
      (maphash (lambda (k _v)
                 (when (funcall remove-predicate k)
                   (push k to-remove)))
               cashpw-projectile-titles--table)
      (dolist (k to-remove)
        (remhash k cashpw-projectile-titles--table))))
  (dolist (entry alist)
    (when (consp entry)
      (when-let* ((norm (cashpw-projectile-titles-normalize-path (car entry)))
                  (clean (cashpw-projectile-titles-sanitize (cdr entry))))
        (puthash norm clean cashpw-projectile-titles--table))))
  (when save
    (cashpw-projectile-titles-save-cache)))

(defun cashpw-projectile-titles--entries-alist ()
  "Return the in-memory title cache as a deterministically sorted alist."
  (let (entries)
    (maphash (lambda (k v)
               (when (and (stringp k) (stringp v))
                 (push (cons (substring-no-properties k)
                             (substring-no-properties v))
                       entries)))
             cashpw-projectile-titles--table)
    (sort entries (lambda (a b) (string< (car a) (car b))))))

(defun cashpw-projectile-titles-save-cache (&optional file)
  "Persist the in-memory project title cache atomically to FILE."
  (let* ((target (cashpw-projectile-titles--resolve-cache-file file))
         (dir (file-name-directory target))
         (data (cashpw-projectile-titles--entries-alist))
         (tmp nil))
    (make-directory dir t)
    (unwind-protect
        (progn
          (setq tmp (make-temp-file (expand-file-name ".project-titles-" dir)))
          (let ((coding-system-for-write 'utf-8-emacs)
                (print-length nil)
                (print-level nil)
                (print-circle nil))
            (with-temp-file tmp
              (insert ";;; -*- coding: utf-8-emacs -*-\n")
              (prin1 data (current-buffer))
              (insert "\n")))
          (rename-file tmp target t)
          (setq tmp nil)
          target)
      (when (and tmp (file-exists-p tmp))
        (ignore-errors (delete-file tmp))))))

(defun cashpw-projectile-titles-load-cache (&optional file)
  "Load cached project titles from FILE into memory.
Returns the number of loaded entries, or nil if FILE does not exist or fails
to parse."
  (let ((target (cashpw-projectile-titles--resolve-cache-file file)))
    (when (file-readable-p target)
      (condition-case err
          (let ((parsed
                 (with-temp-buffer
                   (insert-file-contents target)
                   (goto-char (point-min))
                   (read (current-buffer)))))
            (if (not (listp parsed))
                (progn
                  (message "cashpw-projectile-titles: ignoring non-list cache %s"
                           target)
                  nil)
              (clrhash cashpw-projectile-titles--table)
              (let ((count 0))
                (dolist (entry parsed)
                  (when (consp entry)
                    (when-let* ((norm (cashpw-projectile-titles-normalize-path
                                       (car entry)))
                                (clean (cashpw-projectile-titles-sanitize
                                        (cdr entry))))
                      (puthash norm clean cashpw-projectile-titles--table)
                      (setq count (1+ count)))))
                count)))
        (error
         (message "cashpw-projectile-titles: failed to load %s: %s"
                  target (error-message-string err))
         nil)))))

;;; Marginalia Integration

(defun cashpw-projectile-titles-annotate (cand)
  "Return Marginalia annotation string for Projectile project candidate CAND.
Return nil when CAND has no title so untitled projects do not widen Marginalia's
column alignment."
  (when-let* ((title (cashpw-projectile-titles-get cand))
              (truncated (cashpw-projectile-titles-truncate title)))
    (let ((sep (if (boundp 'marginalia-separator) marginalia-separator "  "))
          (rendered (copy-sequence truncated)))
      (add-face-text-property 0 (length rendered)
                              'marginalia-documentation nil rendered)
      ;; Allocate a fresh string each call because `marginalia--align' mutates
      ;; the `display' property of the alignment space in-place.
      (concat (propertize " " 'marginalia--align t) sep rendered))))

(defun cashpw-projectile-titles-register-marginalia ()
  "Register `cashpw-projectile-titles-annotate' for `projectile-project'.
Replaces any existing `projectile-project' entry in `marginalia-annotators'
\(including Projectile's built-in `marginalia-annotate-file' registration) so
titles take precedence while `marginalia-cycle' can still switch to file
annotations or none."
  (when (boundp 'marginalia-annotators)
    (setq marginalia-annotators
          (cons '(projectile-project
                  cashpw-projectile-titles-annotate
                  marginalia-annotate-file
                  builtin
                  none)
                (cl-remove 'projectile-project
                           marginalia-annotators
                           :key #'car)))))

;;; Orderless Title Matching

(defun cashpw-projectile-titles--ignore-case-p (pattern)
  "Return non-nil if matching PATTERN should ignore case."
  (if (bound-and-true-p orderless-smart-case)
      (isearch-no-upper-case-p pattern t)
    completion-ignore-case))

(defun cashpw-projectile-titles--orderless-filter (string table pred)
  "Return plist `(:matches LIST :regexps LIST :ignore-case BOOL)' for STRING.
Matches candidates from TABLE satisfying PRED against both the candidate path
and its full project title from `cashpw-projectile-titles-get'."
  (when (fboundp 'orderless-compile)
    (pcase-let* ((`(,ord-pred . ,regexps) (orderless-compile string))
                 (ignore-case (cashpw-projectile-titles--ignore-case-p string))
                 (case-fold-search ignore-case)
                 (candidates (all-completions "" table pred))
                 (matches nil))
      (dolist (cand candidates)
        (when (or (null ord-pred) (funcall ord-pred cand))
          (let* ((title (cashpw-projectile-titles-get cand))
                 (haystack (if title (concat cand " " title) cand)))
            (when (cl-every (lambda (re) (string-match-p re haystack)) regexps)
              (push cand matches)))))
      (list :matches (nreverse matches)
            :regexps regexps
            :ignore-case ignore-case))))

(defun cashpw-projectile-titles-orderless-all-completions (string table pred _point)
  "Orderless `all-completions' matching Projectile project paths and titles.
Matches STRING against TABLE constrained by PRED."
  (when-let* ((res (cashpw-projectile-titles--orderless-filter string table pred))
              (matches (plist-get res :matches)))
    (let ((regexps (plist-get res :regexps))
          (ignore-case (plist-get res :ignore-case)))
      (when (and regexps (fboundp 'orderless--highlight))
        (if (bound-and-true-p completion-lazy-hilit)
            (setq completion-lazy-hilit-fn
                  (lambda (str)
                    (orderless--highlight regexps ignore-case (substring str))))
          (setq matches
                (mapcar (lambda (str)
                          (orderless--highlight regexps ignore-case (substring str)))
                        matches))))
      (nconc matches 0))))

(defun cashpw-projectile-titles-orderless-try-completion (string table pred point)
  "Orderless `try-completion' matching Projectile project paths and titles.
Matches STRING against TABLE constrained by PRED at POINT."
  (when-let* ((res (cashpw-projectile-titles--orderless-filter string table pred))
              (matches (plist-get res :matches)))
    (if (null (cdr matches))
        (let ((one (car matches)))
          (if (equal string one)
              t
            (cons one (length one))))
      (cons string point))))

(defun cashpw-projectile-titles-register-orderless ()
  "Register title-aware Orderless completion for `projectile-project'.
Configures `completion-styles-alist' and `completion-category-overrides' so
typing in `projectile-switch-project' matches both project paths and full
project titles without affecting other completion categories."
  (when (boundp 'completion-styles-alist)
    (setq completion-styles-alist
          (cons '(cashpw-projectile-titles-orderless
                  cashpw-projectile-titles-orderless-try-completion
                  cashpw-projectile-titles-orderless-all-completions
                  "Orderless completion matching Projectile project paths and titles.")
                (cl-remove 'cashpw-projectile-titles-orderless
                           completion-styles-alist
                           :key #'car))))
  (when (boundp 'completion-category-overrides)
    (setq completion-category-overrides
          (cons '(projectile-project
                  (styles cashpw-projectile-titles-orderless basic))
                (cl-remove 'projectile-project
                           completion-category-overrides
                           :key #'car)))))

;;; Refresh Dispatch

(defun cashpw-projectile-titles-refresh (&optional on-complete)
  "Run `cashpw-projectile-titles-refresh-functions' with ON-COMPLETE callback."
  (let ((cb (or on-complete #'ignore)))
    (run-hook-with-args 'cashpw-projectile-titles-refresh-functions cb)))

(provide 'cashpw-projectile-titles)
;;; cashpw-projectile-titles.el ends here
