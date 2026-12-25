;;; cashpw-blog.el --- Deterministic blog exporter and publisher -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: org, hugo, blog, publishing
;; Package-Requires: ((emacs "29.1") (org "9.6") (ox-hugo "0.12"))
;; Version: 0.1.0

;;; Commentary:

;; Self-contained, fail-closed Org-to-Hugo blog publishing pipeline.
;;
;; Architecture:
;; 1. Pure direct scanner (`cashpw-blog-build-index') builds an immutable
;;    5-slot `cashpw-blog-index' snapshot directly from `notes-dir' without
;;    touching global `org-roam' / `org-mem' / `org-id' caches.
;; 2. Derived `'cashpw-hugo' Org export backend (inheriting `'hugo') handles
;;    sidenotes, epigraphs, nested `quote2..5' blocks, fail-closed link
;;    redaction, `:DIR:' attachment resolution, AST-aware citation rewriting,
;;    empty bibliography removal, and internal tag stripping with zero
;;    monkey-patches.
;; 3. Staged export writes into a temporary staging directory, verifies zero
;;    private-ID leaks, link/asset integrity, and optional Hugo dry build
;;    before atomically syncing into `site-dir'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-attach)
(require 'org-element)
(require 'org-id)
(require 'ob-core)
(require 'ox)
(require 'oc)
(require 'oc-csl)
(require 'ox-hugo)

(declare-function citeproc-hash-itemgetter-from-any "citeproc-itemgetters")
(declare-function org-blackfriday-quote-block "ox-blackfriday")
(declare-function org-blackfriday-footnote-section "ox-blackfriday")

(defvar org-hugo--fm)
(defvar org-hugo--fm-yaml)
(defvar org-hugo--opened-buffers)
(defvar org-hugo--subtree-coord)
(defvar org-hugo-allow-spaces-in-tags)
(defvar org-hugo-auto-set-lastmod)
(defvar org-hugo-base-dir)
(defvar org-hugo-citations-plist)
(defvar org-hugo-section)
(defvar org-hugo-tag-processing-functions)
(defvar org-cite-export-processors)
(defvar org-cite-global-bibliography)
(defvar org-export-before-parsing-functions)
(defvar org-export-before-processing-functions)
(defvar org-export-headline-levels)
(defvar org-export-use-babel)
(defvar org-export-with-priority)
(defvar org-export-with-smart-quotes)
(defvar org-export-with-sub-superscripts)
(defvar org-export-with-tags)
(defvar org-export-with-toc)
(defvar org-export-with-todo-keywords)

;;; Customization

(defgroup cashpw-blog nil
  "Personal blog publishing pipeline."
  :group 'org)

(defcustom cashpw-blog-notes-dir "~/proj/notes"
  "Directory containing Org notes to scan for `:public:' posts."
  :type 'directory
  :group 'cashpw-blog)

(defcustom cashpw-blog-site-dir "~/proj/cashpw.com"
  "Root directory of the target Hugo site repository."
  :type 'directory
  :group 'cashpw-blog)

(defcustom cashpw-blog-transclude-allowlist '("~/proj/dotfiles/config/doom")
  "List of directories allowlisted as `#+transclude:' sources.
Symlinks inside these directories are always skipped."
  :type '(repeat directory)
  :group 'cashpw-blog)

(defcustom cashpw-blog-hugo-executable "hugo"
  "Path or name of the Hugo executable."
  :type 'string
  :group 'cashpw-blog)

(defcustom cashpw-blog-server-port 1313
  "Port used by `cashpw-blog-server-toggle' for `hugo server -D'."
  :type 'integer
  :group 'cashpw-blog)

;;; Constants & Internal Dynamic State

(defconst cashpw-blog--internal-tags
  '("public" "concept" "hastodo" "has_gallery" "meta")
  "Internal note tags stripped from exported Hugo front matter.")

(defconst cashpw-blog--block-begin-re
  "\\`[ \t]*#\\+begin_\\(src\\|example\\|comment\\|export\\)\\(?:[ \t]\\|\\'\\)"
  "Regexp matching start of verbatim/code/comment/export Org blocks.")

(defconst cashpw-blog--block-end-re
  "\\`[ \t]*#\\+end_\\([a-z]+\\)\\(?:[ \t]\\|\\'\\)"
  "Regexp matching end of an Org block.")

(defconst cashpw-blog--fc-algo-re
  "\\`[ \t]*:FC_ALGO:\\(?:[ \t]\\|\\'\\)"
  "Regexp matching an org-fc `:FC_ALGO:' property line.")

(defconst cashpw-blog--agent-keyword-re
  "\\`[ \t]*#\\+agent_[a-z0-9_-]*:"
  "Regexp matching `#+agent_*:' file-option keyword lines.")

(defconst cashpw-blog--bare-cite-re
  (rx "[cite:"
      (zero-or-more (any " \t"))
      (group "@" (one-or-more (any word "-.:?!`'/*@+|(){}<>&_^$#%~")))
      (zero-or-more (any " \t"))
      (opt ";")
      (zero-or-more (any " \t"))
      "]")
  "Regexp matching an unstyled single-key bare Org citation `[cite:@key]'.")

(defconst cashpw-blog--inline-verbatim-close-res
  `((?= . ,(rx (not (any " \t")) "="
               (or (any " \t" ?- ?. ?, ?\; ?: ?! ?? ?' ?\" ?\) ?\} ?\\ ?\[)
                   string-end)))
    (?~ . ,(rx (not (any " \t")) "~"
               (or (any " \t" ?- ?. ?, ?\; ?: ?! ?? ?' ?\" ?\) ?\} ?\\ ?\[)
                   string-end))))
  "Alist mapping Org inline verbatim delimiters to closing boundary regexes.")

(defconst cashpw-blog--link-abbrevs
  '(("github"        . "https://github.com/%s")
    ("amazon"        . "https://amazon.com/dp/%s")
    ("isbn"          . "https://books.google.com/books?vid=ISBN/%s")
    ("reddit"        . "https://reddit.com/%s")
    ("stackoverflow" . "https://stackoverflow.com/%s")
    ("twitter"       . "https://twitter.com/%s"))
  "Link abbreviations active during `'cashpw-hugo' export.")

(defvar cashpw-blog--server-process nil
  "Managed Hugo preview server process, or nil when stopped.")

(defvar cashpw-blog--active-index nil
  "Dynamically bound `cashpw-blog-index' during `'cashpw-hugo' export.")

(defvar cashpw-blog--active-file-id nil
  "Dynamically bound file-level `:ID:' of the note currently being exported.")

(defvar cashpw-blog--active-note-dir nil
  "Dynamically bound absolute `:DIR:' attachment directory of the active note.")

(defvar cashpw-blog--active-notes-dir nil
  "Dynamically bound canonical notes root directory during export.")

(defvar cashpw-blog--active-public-files-set nil
  "Dynamically bound hash-table set of canonical public `.org' paths.")

;;; Data Structure

(cl-defstruct (cashpw-blog-index (:copier nil))
  "Immutable snapshot of public notes and private IDs from one notes dir."
  (public-files nil :read-only t)
  (id->loc      nil :read-only t)
  (ref->target  nil :read-only t)
  (backlinks    nil :read-only t)
  (private-ids  nil :read-only t))

;;; Scanner Helpers

(defun cashpw-blog--list-org-files (directory)
  "Return sorted non-symlink regular top-level `.org' files in DIRECTORY.
Skips dotfiles/lockfiles and non-`.org' archives."
  (when (and directory (file-directory-p directory))
    (let ((root (file-truename directory))
          (result nil))
      (dolist (entry (directory-files root t "\\`[^.].*\\.org\\'" t))
        (when (and (not (file-symlink-p entry))
                   (file-regular-p entry))
          (push (file-truename entry) result)))
      (sort result #'string<))))

(defun cashpw-blog--extract-roam-refs (raw-value)
  "Extract normalized `\"@citekey\"' strings from a `:ROAM_REFS:' RAW-VALUE.
Handles standard `[cite:@key]', quoted refs, legacy stripped-bracket multi-refs,
and ignores URLs containing `@'."
  (let ((refs nil))
    (dolist (token (split-string (or raw-value "") "[ \t]+" t))
      (let ((clean (replace-regexp-in-string
                    "\\`[\"'\\[]+\\|[\"'\\]]+\\'" "" token)))
        (unless (or (string-empty-p clean)
                    (string-match-p "://" clean))
          (cond
           ((string-match "\\`cite:\\(.+\\)\\'" clean)
            (dolist (part (split-string (match-string 1 clean) ";" t))
              (let ((k (replace-regexp-in-string
                        "\\`[\"'\\[]+\\|[\"'\\]]+\\'" "" part)))
                (when (string-match "\\`@\\([^]\"[:space:];]+\\)" k)
                  (push (concat "@" (match-string 1 k)) refs)))))
           ((string-match "\\`@\\([^]\"[:space:];]+\\)" clean)
            (push (concat "@" (match-string 1 clean)) refs))))))
    (delete-dups (nreverse refs))))

(defun cashpw-blog--parse-filetags-line (raw-value)
  "Parse lowercased tag strings from a `#+filetags:' RAW-VALUE."
  (mapcar #'downcase
          (split-string (string-trim (or raw-value "")) "[: \t]+" t)))

(defun cashpw-blog--strip-org-inline-verbatim (line)
  "Return LINE with single-line Org `=verbatim=' and `~code~' spans removed."
  (let ((len (length line))
        (pos 0)
        (out nil))
    (while (< pos len)
      (let* ((ch (aref line pos))
             (close-re (alist-get ch cashpw-blog--inline-verbatim-close-res)))
        (if (and close-re
                 (or (= pos 0)
                     (memq (aref line (1- pos)) '(?\s ?\t ?- ?\( ?' ?\" ?\{)))
                 (< (1+ pos) len)
                 (not (memq (aref line (1+ pos)) '(?\s ?\t)))
                 (string-match close-re line (1+ pos)))
            ;; Advance past closing delimiter (`match-beginning' is the char before it).
            (setq pos (+ (match-beginning 0) 2))
          (let ((next (string-match "[=~]" line (1+ pos))))
            (if next
                (progn
                  (push (substring line pos next) out)
                  (setq pos next))
              (push (substring line pos) out)
              (setq pos len))))))
    (apply #'concat (nreverse out))))

(defun cashpw-blog--block-end-p (line block-type)
  "Return non-nil if LINE closes an Org block of type BLOCK-TYPE."
  (and (string-match cashpw-blog--block-end-re line)
       (string= (downcase (match-string 1 line)) block-type)))

(defun cashpw-blog--update-heading-stack (stack level heading-rest)
  "Return updated heading STACK for headline at LEVEL with HEADING-REST.
Each entry in STACK is `(LEVEL . EXCLUDED-P)', inheriting parent `:noexport:'
and `:fc:' tags."
  (let* ((tags (when (string-match ":[[:alnum:]_@#%:]+:[ \t]*\\'" heading-rest)
                 (split-string (downcase (match-string 0 heading-rest)) ":" t)))
         (has-excluded (or (member "noexport" tags)
                           (member "fc" tags))))
    (while (and stack (>= (caar stack) level))
      (pop stack))
    (let ((excluded (or (and stack (cdar stack))
                        (and has-excluded t))))
      (cons (cons level excluded) stack))))

(defun cashpw-blog--parse-public-buffer (truename)
  "Parse the current buffer (visiting TRUENAME) as a candidate `:public:' note.
Returns a plist with `:public t' and extracted metadata when `:public:' is
confirmed outside verbatim/code blocks, or `:public nil :all-ids (...)' when
rejected (transactional fail-closed behavior)."
  (let ((case-fold-search t)
        (in-block nil)
        (in-drawer nil)
        (before-first-heading t)
        (heading-stack nil)
        (file-id nil)
        (title nil)
        (filetags nil)
        (refs nil)
        (public-locs nil)
        (excluded-ids nil)
        (outgoing-ids nil)
        (outgoing-cites nil)
        (pending-pos nil)
        (pending-ids nil)
        (pending-excluded nil))
    (cl-labels
        ((flush-heading ()
           (when pending-pos
             (dolist (hid (nreverse pending-ids))
               (if pending-excluded
                   (push hid excluded-ids)
                 (push (cons hid pending-pos) public-locs)))
             (setq pending-pos nil
                   pending-ids nil
                   pending-excluded nil)))
         (collect-outgoing (text)
           (let* ((clean (cashpw-blog--strip-org-inline-verbatim text))
                  (len (length clean))
                  (start 0))
             (while (string-match "\\[\\[id:\\([^][:space:]]+\\)\\]" clean start)
               (push (match-string 1 clean) outgoing-ids)
               (setq start (match-end 0)))
             (setq start 0)
             (let ((case-fold-search nil))
               (while (string-match cashpw-blog--bare-cite-re clean start)
                 (let ((beg (match-beginning 0))
                       (end (match-end 0)))
                   ;; Exclude `[[cite:@key]]' link syntax while allowing `([[cite:@key], ...])'.
                   (unless (and (> beg 0)
                                (< end len)
                                (eq (aref clean (1- beg)) ?\[)
                                (eq (aref clean end) ?\]))
                     (push (match-string 1 clean) outgoing-cites)))
                 (setq start (match-end 0)))))))
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (let* ((bol (line-beginning-position))
                 (eol (line-end-position))
                 (line (buffer-substring-no-properties bol eol)))
            (cond
             ;; Inside src/example/comment/export block: wait for matching #+end_.
             (in-block
              (when (cashpw-blog--block-end-p line in-block)
                (setq in-block nil)))
             ;; Start of verbatim/code/comment/export block.
             ((string-match cashpw-blog--block-begin-re line)
              (setq in-block (downcase (match-string 1 line))))
             ;; Org headline.
             ((string-match "\\`\\(\\*+\\)[ \t]+\\(.*\\)\\'" line)
              (flush-heading)
              (setq in-drawer nil)
              (let ((rest (match-string 2 line)))
                (setq heading-stack
                      (cashpw-blog--update-heading-stack
                       heading-stack (length (match-string 1 line)) rest))
                (let ((excluded (cdar heading-stack)))
                  (setq before-first-heading nil
                        pending-pos bol
                        pending-ids nil
                        pending-excluded excluded)
                  (unless excluded
                    (collect-outgoing
                     (replace-regexp-in-string
                      "[ \t]+:[[:alnum:]_@#%:]+:[ \t]*\\'" "" rest))))))
             ;; Property drawer boundaries.
             ((string-match-p "\\`[ \t]*:PROPERTIES:[ \t]*\\'" line)
              (setq in-drawer t))
             ((string-match-p "\\`[ \t]*:END:[ \t]*\\'" line)
              (setq in-drawer nil))
             ;; File keywords (can appear anywhere outside blocks).
             ((string-match "\\`[ \t]*#\\+filetags:[ \t]*\\(.*\\)\\'" line)
              (setq filetags
                    (nconc filetags
                           (cashpw-blog--parse-filetags-line
                            (match-string 1 line)))))
             ((and before-first-heading
                   (not title)
                   (string-match "\\`[ \t]*#\\+title:[ \t]*\\(.*\\)\\'" line))
              (setq title (string-trim (match-string 1 line))))
             ;; Properties.
             ((string-match "\\`[ \t]*:ID:[ \t]+\\([^ \t\r\n]+\\)" line)
              (let ((id (match-string 1 line)))
                (if before-first-heading
                    (progn
                      (unless file-id
                        (setq file-id id))
                      (push (cons id 1) public-locs))
                  (push id pending-ids))))
             ((and (not before-first-heading)
                   (string-match-p cashpw-blog--fc-algo-re line))
              (setq pending-excluded t)
              (when heading-stack
                (setf (cdar heading-stack) t)))
             ((and before-first-heading
                   (string-match "\\`[ \t]*:ROAM_REFS:[ \t]+\\(.*\\)\\'" line))
              (setq refs
                    (nconc refs
                           (cashpw-blog--extract-roam-refs
                            (match-string 1 line)))))
             ;; Skip remaining property drawer lines (e.g., subheading :ROAM_REFS:).
             (in-drawer
              nil)
             ;; Skip #+transclude: and #+agent_*: lines from outgoing backlinks.
             ((or (string-match-p "\\`[ \t]*#\\+transclude:" line)
                  (string-match-p cashpw-blog--agent-keyword-re line))
              nil)
             ;; Skip Org comments (# ..., #+comment:) and fixed-width verbatim (: ...).
             ((string-match-p
               "\\`[ \t]*\\(?:#\\(?:[ \t]\\|\\+comment:\\(?:[ \t]\\|\\'\\)\\|\\'\\)\\|:\\(?:[ \t]\\|\\'\\)\\)"
               line)
              nil)
             ;; Regular line: collect outgoing [[id:...]] and bare [cite:@key] if exported.
             ((not (and heading-stack (cdar heading-stack)))
              (collect-outgoing line))))
          (forward-line 1))
        (flush-heading)))
    (if (member "public" filetags)
        (list :public t
              :file truename
              :file-id file-id
              :title (or (and title (not (string-empty-p title)) title)
                         (file-name-base truename))
              :refs (delete-dups refs)
              :public-locs (nreverse public-locs)
              :excluded-ids (delete-dups (nreverse excluded-ids))
              :outgoing-ids (nreverse outgoing-ids)
              :outgoing-cites (nreverse outgoing-cites))
      ;; Transactional reject: demote every line-anchored :ID: to private-ids.
      (let ((all-ids nil))
        (save-excursion
          (goto-char (point-min))
          (while (re-search-forward "^[ \t]*:ID:[ \t]+\\([^ \t\r\n]+\\)" nil t)
            (push (match-string-no-properties 1) all-ids)))
        (list :public nil
              :file truename
              :all-ids (delete-dups (nreverse all-ids)))))))

(defun cashpw-blog--scan-candidates-with-rg (rg-exec root)
  "Use RG-EXEC to find candidate public `.org' truenames in ROOT."
  (with-temp-buffer
    (let ((status (call-process
                   rg-exec nil t nil
                   "--files-with-matches"
                   "--ignore-case"
                   "--no-ignore"
                   "--max-depth" "1"
                   "-g" "*.org"
                   "^[ \t]*#\\+filetags:.*:public:"
                   (directory-file-name root))))
      (unless (memq status '(0 1))
        (error "ripgrep candidate scan failed (exit %s): %s"
               status (string-trim (buffer-string))))
      (let ((files nil))
        (dolist (line (split-string (buffer-string) "\n" t))
          (when (and (not (file-symlink-p line))
                     (file-regular-p line))
            (push (file-truename line) files)))
        (sort (delete-dups files) #'string<)))))

(defun cashpw-blog--scan-private-ids-with-rg (rg-exec root public-set private-ids)
  "Use RG-EXEC to populate PRIVATE-IDS from non-public `.org' files in ROOT.
Files whose truename is in PUBLIC-SET are skipped."
  (with-temp-buffer
    (let ((status (call-process
                   rg-exec nil t nil
                   "--ignore-case"
                   "--no-ignore"
                   "--max-depth" "1"
                   "-g" "*.org"
                   "--with-filename"
                   "--null"
                   "--only-matching"
                   "--replace" "$1"
                   "^[ \t]*:ID:[ \t]+([^ \t\r\n]+)"
                   (directory-file-name root))))
      (unless (memq status '(0 1))
        (error "ripgrep private ID scan failed (exit %s): %s"
               status (string-trim (buffer-string))))
      (let ((truename-cache (make-hash-table :test 'equal)))
        (goto-char (point-min))
        (while (not (eobp))
          (let* ((bol (point))
                 (eol (line-end-position))
                 (nul (save-excursion
                        (when (search-forward "\0" eol t)
                          (1- (point))))))
            (when nul
              (let* ((raw-file (buffer-substring-no-properties bol nul))
                     (id (buffer-substring-no-properties (1+ nul) eol))
                     (cached (gethash raw-file truename-cache :miss))
                     (true (if (eq cached :miss)
                               (puthash raw-file
                                        (and (not (file-symlink-p raw-file))
                                             (file-regular-p raw-file)
                                             (file-truename raw-file))
                                        truename-cache)
                             cached)))
                (when (and true
                           (not (string-empty-p id))
                           (not (gethash true public-set)))
                  (puthash id t private-ids)))))
          (forward-line 1))))))

(defun cashpw-blog--scan-a2-fallback (root private-ids)
  "Pure-Elisp raw-byte pre-scan of ROOT populating PRIVATE-IDS.
Returns sorted list of candidate `:public:' `.org' truenames."
  (let ((files (cashpw-blog--list-org-files root))
        (candidates nil)
        (case-fold-search t))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (dolist (file files)
        (erase-buffer)
        (insert-file-contents-literally file)
        (goto-char (point-min))
        (if (re-search-forward "^[ \t]*#\\+filetags:.*:public:" nil t)
            (push file candidates)
          (goto-char (point-min))
          (while (re-search-forward "^[ \t]*:ID:[ \t]+\\([^ \t\r\n]+\\)" nil t)
            (puthash (match-string-no-properties 1) t private-ids)))))
    (sort candidates #'string<)))

(defun cashpw-blog-build-index (&optional notes-dir)
  "Build and return an immutable `cashpw-blog-index' from NOTES-DIR.
Uses `rg' (Variant B) when available, falling back to pure-Elisp raw-byte
scanning (Variant A2) otherwise."
  (let* ((dir (expand-file-name (or notes-dir cashpw-blog-notes-dir)))
         (_ (unless (file-directory-p dir)
              (error "Notes directory does not exist: %s" dir)))
         (root (file-truename dir))
         (rg-exec (executable-find "rg"))
         (private-ids (make-hash-table :test 'equal))
         (candidates (if rg-exec
                         (cashpw-blog--scan-candidates-with-rg rg-exec root)
                       (cashpw-blog--scan-a2-fallback root private-ids)))
         (public-set (make-hash-table :test 'equal))
         (id->loc (make-hash-table :test 'equal))
         (id->file-id (make-hash-table :test 'equal))
         (ref->target (make-hash-table :test 'equal))
         (backlinks (make-hash-table :test 'equal))
         (records nil)
         (public-files nil))
    ;; Parse all candidate public files transactionally in UTF-8.
    (with-temp-buffer
      (dolist (file candidates)
        (erase-buffer)
        (insert-file-contents file)
        (let ((rec (cashpw-blog--parse-public-buffer file)))
          (if (plist-get rec :public)
              (progn
                (puthash file t public-set)
                (push file public-files)
                (push rec records)
                (let ((fid (plist-get rec :file-id))
                      (title (plist-get rec :title)))
                  (dolist (loc (plist-get rec :public-locs))
                    (puthash (car loc) (cons file (cdr loc)) id->loc)
                    (when fid
                      (puthash (car loc) fid id->file-id)))
                  (when fid
                    (dolist (ref (plist-get rec :refs))
                      (puthash ref (cons fid title) ref->target)))
                  (dolist (ex-id (plist-get rec :excluded-ids))
                    (puthash ex-id t private-ids))))
            (dolist (pid (plist-get rec :all-ids))
              (puthash pid t private-ids))))))
    ;; Populate private IDs from non-public files under Variant B.
    (when rg-exec
      (cashpw-blog--scan-private-ids-with-rg rg-exec root public-set private-ids))
    ;; Assemble deduplicated, deterministically sorted public backlinks.
    (dolist (rec records)
      (let ((src-id (plist-get rec :file-id))
            (src-title (plist-get rec :title)))
        (when src-id
          (cl-flet ((add-backlink (target-fid)
                      (when (and target-fid (not (string= target-fid src-id)))
                        (let ((existing (gethash target-fid backlinks)))
                          (unless (assoc src-id existing)
                            (puthash target-fid
                                     (cons (cons src-id src-title) existing)
                                     backlinks))))))
            (dolist (target-id (plist-get rec :outgoing-ids))
              (add-backlink (gethash target-id id->file-id)))
            (dolist (cite-ref (plist-get rec :outgoing-cites))
              (add-backlink (car (gethash cite-ref ref->target))))))))
    (maphash
     (lambda (target-fid edges)
       (puthash target-fid
                (sort edges
                      (lambda (a b)
                        (if (string= (cdr a) (cdr b))
                            (string< (car a) (car b))
                          (string< (cdr a) (cdr b)))))
                backlinks))
     backlinks)
    (make-cashpw-blog-index
     :public-files (sort public-files #'string<)
     :id->loc id->loc
     :ref->target ref->target
     :backlinks backlinks
     :private-ids private-ids)))

(defun cashpw-blog--build-transclude-map (allowlist)
  "Build hash-table mapping allowlisted transclusion IDs to (TRUENAME . POS).
Scans top-level regular non-symlink `.org' files in each directory of ALLOWLIST
with block-aware Elisp."
  (let ((table (make-hash-table :test 'equal))
        (case-fold-search t))
    (with-temp-buffer
      (dolist (dir allowlist)
        (let ((expanded (expand-file-name dir)))
          (when (file-directory-p expanded)
            (dolist (file (cashpw-blog--list-org-files expanded))
              (erase-buffer)
              (insert-file-contents file)
              (let ((in-block nil)
                    (current-pos 1))
                (goto-char (point-min))
                (while (not (eobp))
                  (let* ((bol (line-beginning-position))
                         (line (buffer-substring-no-properties
                                bol (line-end-position))))
                    (cond
                     (in-block
                      (when (and (string-match cashpw-blog--block-end-re line)
                                 (string= (downcase (match-string 1 line)) in-block))
                        (setq in-block nil)))
                     ((string-match cashpw-blog--block-begin-re line)
                      (setq in-block (downcase (match-string 1 line))))
                     ((string-match-p "\\`\\*+[ \t]+" line)
                      (setq current-pos bol))
                     ((string-match "\\`[ \t]*:ID:[ \t]+\\([^ \t\r\n]+\\)" line)
                      (let ((id (match-string 1 line)))
                        (unless (gethash id table)
                          (puthash id (cons file current-pos) table))))))
                  (forward-line 1))))))))
    table))

;;; Pure `#+transclude:' Expander

(defun cashpw-blog--shift-org-headings (text delta)
  "Shift Org headline levels in TEXT by DELTA, skipping code/verbatim blocks."
  (if (zerop delta)
      text
    (let ((case-fold-search t)
          (in-block nil)
          (out nil))
      (dolist (line (split-string text "\n"))
        (cond
         (in-block
          (when (and (string-match cashpw-blog--block-end-re line)
                     (string= (downcase (match-string 1 line)) in-block))
            (setq in-block nil))
          (push line out))
         ((string-match cashpw-blog--block-begin-re line)
          (setq in-block (downcase (match-string 1 line)))
          (push line out))
         ((string-match "\\`\\(\\*+\\)\\([ \t].*\\)\\'" line)
          (let* ((orig (length (match-string 1 line)))
                 (new-level (max 1 (+ orig delta))))
            (push (concat (make-string new-level ?*) (match-string 2 line))
                  out)))
         (t
          (push line out))))
      (mapconcat #'identity (nreverse out) "\n"))))

(defun cashpw-blog--extract-transclude-subtree (file pos only-contents target-level)
  "Extract subtree at POS in FILE applying ONLY-CONTENTS and TARGET-LEVEL."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (min (max 1 pos) (point-max)))
    (beginning-of-line)
    (let* ((case-fold-search t)
           (is-heading (looking-at "^\\(\\*+\\)[ \t]"))
           (orig-level (when is-heading (length (match-string 1))))
           (start (if is-heading (point) (point-min)))
           (end (if is-heading
                    (save-excursion
                      (forward-line 1)
                      (let ((in-block nil)
                            (found nil))
                        (while (and (not found) (not (eobp)))
                          (let ((line (buffer-substring-no-properties
                                       (line-beginning-position)
                                       (line-end-position))))
                            (cond
                             (in-block
                              (when (and (string-match cashpw-blog--block-end-re line)
                                         (string= (downcase (match-string 1 line))
                                                  in-block))
                                (setq in-block nil)))
                             ((string-match cashpw-blog--block-begin-re line)
                              (setq in-block (downcase (match-string 1 line))))
                             ((and (string-match "\\`\\(\\*+\\)[ \t]" line)
                                   (<= (length (match-string 1 line)) orig-level))
                              (setq found (line-beginning-position)))))
                          (unless found
                            (forward-line 1)))
                        (or found (point-max))))
                  (point-max))))
      (if only-contents
          (progn
            (goto-char start)
            (when is-heading
              (goto-char (min (1+ (line-end-position)) end)))
            (when (and (< (point) end)
                       (looking-at "^[ \t]*:PROPERTIES:[ \t]*$"))
              (when (re-search-forward "^[ \t]*:END:[ \t]*$" end t)
                (goto-char (min (1+ (line-end-position)) end))))
            (string-trim (buffer-substring-no-properties (min (point) end) end)))
        (let ((raw (buffer-substring-no-properties start end)))
          (string-trim-right
           (if (and is-heading target-level)
               (cashpw-blog--shift-org-headings raw (- target-level orig-level))
             raw)))))))

(defun cashpw-blog--expand-transclusions (index transclude-map &optional depth)
  "Expand all `#+transclude:' lines in current buffer outside code blocks.
Targets must exist in INDEX's `id->loc' or TRANSCLUDE-MAP; signals an error
on any disallowed or missing target.  DEPTH guards against cyclic includes."
  (let ((level (or depth 0))
        (case-fold-search t)
        (in-block nil)
        (expanded-any nil))
    (when (> level 8)
      (error "Transclusion nesting exceeded maximum depth (possible cycle)"))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((bol (line-beginning-position))
               (eol (line-end-position))
               (line (buffer-substring-no-properties bol eol)))
          (cond
           (in-block
            (when (and (string-match cashpw-blog--block-end-re line)
                       (string= (downcase (match-string 1 line)) in-block))
              (setq in-block nil))
            (forward-line 1))
           ((string-match cashpw-blog--block-begin-re line)
            (setq in-block (downcase (match-string 1 line)))
            (forward-line 1))
           ((string-match
             "\\`[ \t]*#\\+transclude:[ \t]+\\[\\[id:\\([^]]+\\)\\]\\(?:\\[[^]]*\\]\\)?\\][ \t]*\\(.*\\)\\'"
             line)
            (let* ((id (match-string 1 line))
                   (opts (match-string 2 line))
                   (loc (or (and index
                                 (gethash id (cashpw-blog-index-id->loc index)))
                            (and transclude-map (gethash id transclude-map)))))
              (unless loc
                (error "Transclusion target id:%s is not in allowlist" id))
              (let* ((only-contents (string-match-p ":only-contents\\b" opts))
                     (target-level
                      (when (string-match ":level[ \t]+\\([0-9]+\\)" opts)
                        (string-to-number (match-string 1 opts))))
                     (snippet (cashpw-blog--extract-transclude-subtree
                               (car loc) (cdr loc) only-contents target-level)))
                (delete-region bol eol)
                (insert snippet)
                (setq expanded-any t)
                (forward-line 1))))
           ((string-match-p "\\`[ \t]*#\\+transclude:" line)
            (error "Unsupported or disallowed transclusion directive: %s" line))
           (t
            (forward-line 1))))))
    (when expanded-any
      (cashpw-blog--expand-transclusions index transclude-map (1+ level)))))

;;; Derived `'cashpw-hugo' Backend Transcoders & Filters

(defun cashpw-blog--footnote-reference (footnote-reference contents info)
  "Transcode FOOTNOTE-REFERENCE with CONTENTS and INFO into a Hugo sidenote."
  (let* ((raw-body
          (if contents
              contents
            (org-export-data
             (org-export-get-footnote-definition footnote-reference info)
             info)))
         (clean (replace-regexp-in-string
                 "[ \t]*\n+[ \t]*" " "
                 (string-trim (or raw-body "")))))
    (format "{{< sidenote >}}%s{{< /sidenote >}}" clean)))

(defun cashpw-blog--inner-template (contents info)
  "Transcode CONTENTS with INFO via `org-hugo-inner-template', sans footnotes."
  (cl-letf (((symbol-function 'org-blackfriday-footnote-section)
             (lambda (&rest _) "")))
    (org-hugo-inner-template contents info)))

(defun cashpw-blog--special-block (special-block contents info)
  "Transcode SPECIAL-BLOCK (`epigraph', `quote2..5') with CONTENTS and INFO."
  (let ((block-type (org-element-property :type special-block)))
    (cond
     ((string= block-type "epigraph")
      (let* ((raw-params (org-element-property :parameters special-block))
             (alist (when (and raw-params
                               (not (string-empty-p (string-trim raw-params))))
                      (org-babel-parse-header-arguments raw-params)))
             (parts (cl-loop for (k . name) in '((:author . "author")
                                                 (:cite   . "cite")
                                                 (:detail . "detail"))
                             for val = (alist-get k alist)
                             when val
                             collect (format "%s=\"%s\"" name val)))
             (attrs (if parts
                        (concat " " (mapconcat #'identity parts " "))
                      "")))
        (format "{{< epigraph%s >}}%s{{< /epigraph >}}"
                attrs (string-trim (or contents "")))))
     ((member block-type '("quote2" "quote3" "quote4" "quote5"))
      (org-blackfriday-quote-block special-block contents info))
     (t
      (org-hugo-special-block special-block contents info)))))

(defun cashpw-blog--link (link desc info)
  "Fail-closed link transcoder for LINK, DESC, and INFO."
  (let ((type (org-element-property :type link))
        (raw-path (org-element-property :path link))
        (id->loc (and cashpw-blog--active-index
                      (cashpw-blog-index-id->loc cashpw-blog--active-index))))
    (cond
     ;; ID links: export only if ID is in public index.
     ((string= type "id")
      (if (and id->loc (gethash raw-path id->loc))
          (org-hugo-link link desc info)
        (or desc "")))
     ;; Roam links (registered or unregistered fuzzy fallback).
     ((or (string= type "roam")
          (and (string= type "fuzzy")
               (stringp raw-path)
               (string-prefix-p "roam:" raw-path)))
      (or desc ""))
     ;; File links: fail closed on non-public .org, resolve :DIR: attachments.
     ((string= type "file")
      (let* ((clean (replace-regexp-in-string "\\`file://" "" (or raw-path "")))
             (ext (downcase (or (file-name-extension clean) ""))))
        (if (string= ext "org")
            (let* ((abs (if (file-name-absolute-p clean)
                            clean
                          (expand-file-name clean
                                            (or cashpw-blog--active-notes-dir
                                                default-directory))))
                   (true (and (file-exists-p abs) (file-truename abs))))
              (if (and true
                       cashpw-blog--active-public-files-set
                       (gethash true cashpw-blog--active-public-files-set))
                  (org-hugo-link link desc info)
                (or desc "")))
          (let ((resolved (and (not (file-exists-p clean))
                               cashpw-blog--active-note-dir
                               (let ((cand (expand-file-name
                                            clean cashpw-blog--active-note-dir)))
                                 (and (file-exists-p cand) cand)))))
            (if (not resolved)
                (org-hugo-link link desc info)
              (let ((copy (org-element-copy link)))
                (org-element-put-property copy :path resolved)
                ;; `org-element-copy' strips `:parent'; restore it so `ox-hugo'
                ;; detects standalone images and reads #+attr_html / #+caption.
                (org-element-put-property copy :parent (org-element-parent link))
                (org-hugo-link copy desc info)))))))
     ;; All other links (http, https, mailto, abbrevs like github:, etc.).
     (t
      (org-hugo-link link desc info)))))

(defun cashpw-blog--strip-internal-tags (tag-list _info)
  "Strip internal tags from TAG-LIST without fabricating categories."
  (delete-dups
   (seq-remove
    (lambda (tag)
      (member (downcase tag) cashpw-blog--internal-tags))
    (mapcar #'downcase tag-list))))

(defun cashpw-blog--headline-empty-p (headline)
  "Return non-nil when HEADLINE contains no sub-headlines or visible content."
  (let ((contents (org-element-contents headline)))
    (cl-every
     (lambda (el)
       (and (eq (org-element-type el) 'section)
            (cl-every
             (lambda (child)
               (memq (org-element-type child) '(property-drawer comment comment-block)))
             (org-element-contents el))))
     contents)))

(defun cashpw-blog--filter-parse-tree (tree _backend info)
  "Rewrite public citations to `id:' links and prune empty bibliography.
Runs on TREE with INFO after `:noexport:' pruning and before `:id-alist' and
citation processing."
  (let ((ref->target (and cashpw-blog--active-index
                          (cashpw-blog-index-ref->target cashpw-blog--active-index))))
    (when ref->target
      (org-element-map tree 'citation
        (lambda (cit)
          (let ((refs (org-element-contents cit)))
            (when (and (null (org-element-property :style cit))
                       (null (org-element-property :prefix cit))
                       (null (org-element-property :suffix cit))
                       (= (length refs) 1)
                       (null (org-element-property :prefix (car refs)))
                       (null (org-element-property :suffix (car refs))))
              (let* ((key (org-element-property :key (car refs)))
                     (target (and key (gethash (concat "@" key) ref->target))))
                (when (and target
                           (not (equal (car target) cashpw-blog--active-file-id)))
                  (let ((link (org-element-create
                               'link
                               (list :type "id"
                                     :path (car target)
                                     :raw-link (concat "id:" (car target))
                                     :format 'bracket
                                     :post-blank (or (org-element-property :post-blank cit) 0))
                               (cdr target))))
                    (org-element-set-element cit link)))))))
        info))
    ;; Remove #+print_bibliography: and now-empty * Bibliography if no citations remain.
    (unless (org-element-map tree 'citation #'identity info 'first-match)
      (org-element-map tree 'keyword
        (lambda (kw)
          (when (string-equal-ignore-case (org-element-property :key kw)
                                          "PRINT_BIBLIOGRAPHY")
            (org-element-extract kw)))
        info)
      (org-element-map tree 'headline
        (lambda (hl)
          (when (and (string-equal-ignore-case
                      (string-trim (or (org-element-property :raw-value hl) ""))
                      "Bibliography")
                     (cashpw-blog--headline-empty-p hl))
            (org-element-extract hl)))
        info)))
  tree)

(org-export-define-derived-backend 'cashpw-hugo 'hugo
  :translate-alist '((footnote-reference . cashpw-blog--footnote-reference)
                     (inner-template     . cashpw-blog--inner-template)
                     (special-block      . cashpw-blog--special-block)
                     (link               . cashpw-blog--link))
  :filters-alist   '((:filter-parse-tree . cashpw-blog--filter-parse-tree)))

;;; Temp-Buffer Preparation & Single-File Export

(defun cashpw-blog--first-heading-pos ()
  "Return buffer position of the first Org headline, or `(point-max)'."
  (save-excursion
    (goto-char (point-min))
    (if (re-search-forward "^\\*+[ \t]" nil t)
        (line-beginning-position)
      (point-max))))

(defun cashpw-blog--read-top-properties ()
  "Return plist `(:id :last-modified :dir :drawer-end)' from top drawer."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search t)
          (first-heading (cashpw-blog--first-heading-pos))
          (id nil)
          (last-modified nil)
          (dir nil)
          (drawer-end nil))
      (when (re-search-forward "^[ \t]*:PROPERTIES:[ \t]*$" first-heading t)
        (let ((dstart (point))
              (dend (when (re-search-forward "^[ \t]*:END:[ \t]*$" first-heading t)
                      (line-end-position))))
          (when dend
            (setq drawer-end dend)
            (save-restriction
              (narrow-to-region dstart dend)
              (goto-char (point-min))
              (when (re-search-forward "^[ \t]*:ID:[ \t]+\\([^ \t\r\n]+\\)" nil t)
                (setq id (match-string-no-properties 1)))
              (goto-char (point-min))
              (when (re-search-forward "^[ \t]*:LAST_MODIFIED:[ \t]+\\(.*\\)$" nil t)
                (setq last-modified (string-trim (match-string-no-properties 1))))
              (goto-char (point-min))
              (when (re-search-forward "^[ \t]*:DIR:[ \t]+\\(.*\\)$" nil t)
                (setq dir (string-trim (match-string-no-properties 1))))))))
      (list :id id :last-modified last-modified :dir dir :drawer-end drawer-end))))

(defun cashpw-blog--prepare-export-buffer (org-file index transclude-map notes-dir)
  "Populate current temporary buffer for exporting ORG-FILE.
Returns plist `(:file-id :note-dir)'."
  (let ((case-fold-search t))
    (insert-file-contents org-file)
    (cashpw-blog--expand-transclusions index transclude-map)
    (let* ((props (cashpw-blog--read-top-properties))
           (file-id (plist-get props :id))
           (last-modified (plist-get props :last-modified))
           (raw-dir (plist-get props :dir))
           (drawer-end (plist-get props :drawer-end))
           (note-dir (when (and raw-dir (not (string-empty-p raw-dir)))
                       (if (file-name-absolute-p raw-dir)
                           raw-dir
                         (expand-file-name raw-dir notes-dir))))
           (first-heading (cashpw-blog--first-heading-pos))
           (has-lastmod (save-excursion
                          (goto-char (point-min))
                          (re-search-forward "^[ \t]*#\\+hugo_lastmod:" first-heading t)))
           (has-slug (save-excursion
                       (or (progn
                             (goto-char (point-min))
                             (re-search-forward
                              "^[ \t]*#\\+hugo_custom_front_matter:.*[ \t]+:slug[ \t]+[^ \t\n]"
                              first-heading t))
                           (progn
                             (goto-char (point-min))
                             (re-search-forward
                              "^[ \t]*#\\+hugo_slug:[ \t]*[^ \t\n]"
                              first-heading t)))))
           (insert-pos (if drawer-end
                           (min (1+ drawer-end) (point-max))
                         (point-min))))
      ;; Inject #+hugo_lastmod: from :LAST_MODIFIED: and fallback :slug from :ID:.
      (save-excursion
        (goto-char insert-pos)
        (when (and drawer-end (= insert-pos (point-max)) (not (bolp)))
          (insert "\n"))
        (when (and last-modified (not (string-empty-p last-modified)) (not has-lastmod))
          (insert (format "#+hugo_lastmod: %s\n" last-modified)))
        (when (and file-id (not (string-empty-p file-id)) (not has-slug))
          (insert (format "#+hugo_custom_front_matter: :slug \"%s\"\n" file-id))))
      ;; Append deterministic public * Backlinks section.
      (when-let* ((edges (and file-id
                              (gethash file-id (cashpw-blog-index-backlinks index)))))
        (save-excursion
          (goto-char (point-max))
          (unless (or (bobp) (eq (char-before) ?\n))
            (insert "\n"))
          (insert "\n* Backlinks\n")
          (dolist (edge edges)
            (insert (format "- %s\n"
                            (org-link-make-string (concat "id:" (car edge))
                                                  (cdr edge)))))))
      (list :file-id file-id :note-dir note-dir))))

(defun cashpw-blog--make-public-files-set (index)
  "Return hash-table set of canonical public file paths from INDEX."
  (let ((set (make-hash-table :test 'equal)))
    (dolist (f (cashpw-blog-index-public-files index))
      (puthash f t set))
    set))

(defun cashpw-blog--make-id-locations (id->loc)
  "Derive `org-id-locations' hash-table (id -> truename) from ID->LOC."
  (let ((locs (make-hash-table :test 'equal)))
    (maphash (lambda (id loc)
               (puthash id (car loc) locs))
             id->loc)
    locs))

(defun cashpw-blog--export-one-file (org-file staging-dir index transclude-map
                                              notes-dir public-files-set id-locations)
  "Export ORG-FILE into STAGING-DIR via `'cashpw-hugo' without mutating source."
  (let* ((root (file-name-as-directory (file-truename notes-dir)))
         (bib-file (expand-file-name "bibliography.bib" root))
         (id->loc (cashpw-blog-index-id->loc index))
         (cashpw-blog--active-index index)
         (cashpw-blog--active-notes-dir root)
         (cashpw-blog--active-public-files-set public-files-set))
    (with-temp-buffer
      (let ((default-directory root)
            (org-mode-hook nil)
            (text-mode-hook nil)
            (after-change-major-mode-hook nil)
            (find-file-hook nil)
            (before-save-hook nil)
            (after-save-hook nil)
            (enable-local-variables nil)
            (org-inhibit-startup t)
            (org-hugo-base-dir staging-dir)
            (org-hugo-section "posts")
            (org-hugo-auto-set-lastmod nil)
            (org-hugo-allow-spaces-in-tags nil)
            (org-hugo-citations-plist '(:bibliography-section-heading ""))
            (org-hugo-tag-processing-functions
             (list #'cashpw-blog--strip-internal-tags
                   #'org-hugo--tag-processing-fn-replace-with-spaces-maybe
                   #'org-hugo--tag-processing-fn-replace-with-hyphens-maybe))
            (org-export-exclude-tags '("noexport" "fc"))
            (org-export-with-drawers '(not "LOGBOOK" "REVIEW_DATA"))
            (org-export-with-tags nil)
            (org-export-with-priority nil)
            (org-export-with-todo-keywords nil)
            (org-export-with-smart-quotes nil)
            (org-export-with-toc nil)
            (org-export-with-sub-superscripts '{})
            (org-export-headline-levels 6)
            (org-export-use-babel nil)
            (org-export-before-processing-functions nil)
            (org-export-before-parsing-functions '(org-attach-expand-links))
            (org-attach-id-dir (expand-file-name "attachments/" root))
            (org-attach-use-inheritance t)
            (org-link-abbrev-alist (append cashpw-blog--link-abbrevs
                                           org-link-abbrev-alist))
            (org-cite-global-bibliography (when (file-exists-p bib-file)
                                            (list bib-file)))
            (org-cite-export-processors '((t csl)))
            (org-id-locations id-locations)
            (org-use-property-inheritance (org-hugo--selective-property-inheritance)))
        (unwind-protect
            (let* ((prep (cashpw-blog--prepare-export-buffer
                          org-file index transclude-map root))
                   (cashpw-blog--active-file-id (plist-get prep :file-id))
                   (cashpw-blog--active-note-dir (plist-get prep :note-dir)))
              (setq buffer-file-name (file-truename org-file))
              (delay-mode-hooks (org-mode))
              (org-set-regexps-and-options)
              (let* ((info (org-combine-plists
                            (org-export--get-export-attributes 'cashpw-hugo nil nil)
                            (org-export--get-buffer-attributes)
                            (org-export-get-environment 'cashpw-hugo nil)))
                     (pub-dir (org-hugo--get-pub-dir info))
                     (outfile (org-export-output-file-name ".md" nil pub-dir)))
                (make-directory pub-dir t)
                (make-directory (expand-file-name "static" staging-dir) t)
                (cl-letf (((symbol-function 'org-id-find)
                           (lambda (id &optional markerp)
                             (when-let* ((loc (gethash id id->loc)))
                               (if markerp
                                   (let* ((existing (get-file-buffer (car loc)))
                                          (buf (or existing
                                                   (find-file-noselect (car loc) :nowarn))))
                                     (unless existing
                                       (add-to-list 'org-hugo--opened-buffers buf))
                                     (with-current-buffer buf
                                       (copy-marker (cdr loc))))
                                 loc))))
                          ((symbol-function 'org-id-update-id-locations) #'ignore))
                  (setq org-hugo--subtree-coord nil)
                  (org-export-to-file 'cashpw-hugo outfile nil nil nil))))
          (setq buffer-file-name nil)
          (set-buffer-modified-p nil)
          (org-hugo--cleanup)
          (setq org-hugo--fm nil
                org-hugo--fm-yaml nil))))))

;;; Staging Verifier

(defun cashpw-blog--strip-front-matter (text)
  "Split leading TOML `+++' front matter from TEXT as `(FRONT-MATTER . BODY)'."
  (if (string-match "\\`\\+\\+\\+\n\\(\\(?:.\\|\n\\)*?\\)\n\\+\\+\\+\n?" text)
      (cons (match-string 1 text) (substring text (match-end 0)))
    (cons "" text)))

(defun cashpw-blog--strip-markdown-code (text)
  "Return TEXT with fenced code blocks and inline code spans removed."
  (let ((lines (split-string text "\n"))
        (fence-char nil)
        (fence-len 0)
        (kept nil))
    (dolist (line lines)
      (cond
       (fence-char
        (when (and (string-match "\\`[ \t]*\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\'" line)
                   (eq (aref (match-string 1 line) 0) fence-char)
                   (>= (length (match-string 1 line)) fence-len))
          (setq fence-char nil
                fence-len 0)))
       ((string-match "\\`[ \t]*\\(`\\{3,\\}\\|~\\{3,\\}\\)" line)
        (setq fence-char (aref (match-string 1 line) 0)
              fence-len (length (match-string 1 line))))
       (t
        (push line kept))))
    (let ((joined (mapconcat #'identity (nreverse kept) "\n")))
      ;; Remove multi-backtick then single-backtick inline code spans.
      (setq joined (replace-regexp-in-string "``[^`\n]+``" "" joined))
      (replace-regexp-in-string "`[^`\n]+`" "" joined))))

(defun cashpw-blog--check-toml-internal-tags (front-matter label)
  "Check TOML FRONT-MATTER in LABEL for leaked internal tags/categories."
  (let ((errors nil)
        (pos 0))
    (while (string-match
            "^[ \t]*\\(tags\\|categories\\)[ \t]*=[ \t]*\\[\\([^]]*\\)\\]"
            front-matter pos)
      (let ((field (match-string 1 front-matter))
            (vals (match-string 2 front-matter))
            (vpos 0))
        (setq pos (match-end 0))
        (while (string-match "\"\\([^\"]+\\)\"" vals vpos)
          (let ((tag (match-string 1 vals)))
            (when (member (downcase tag) cashpw-blog--internal-tags)
              (push (format "%s: internal tag %S leaked in TOML %s" label tag field)
                    errors)))
          (setq vpos (match-end 0)))))
    (nreverse errors)))

(defun cashpw-blog--check-relrefs (prose label known-posts)
  "Verify all `{{< relref ... >}}' links in PROSE for LABEL exist in KNOWN-POSTS."
  (let ((errors nil)
        (pos 0))
    (while (string-match
            "{{<[ \t]*relref[ \t]+\"\\([^\"#]+\\)\\(?:#[^\"]*\\)?\"[ \t]*>}}"
            prose pos)
      (let* ((target (match-string 1 prose))
             (cand (if (string-suffix-p ".md" target)
                       target
                     (concat target ".md"))))
        (unless (and (not (string-match-p "\\.\\." target))
                     (or (gethash target known-posts)
                         (gethash cand known-posts)))
          (push (format "%s: broken relref %S" label target) errors)))
      (setq pos (match-end 0)))
    (nreverse errors)))

(defun cashpw-blog--verify-staged-file (md-file staging-dir known-posts private-ids)
  "Verify a single staged Markdown file MD-FILE.
Checks private-ID leaks, Org/shortcode artifacts, internal TOML tags,
local image paths, `/ox-hugo/' asset existence, and `relref' targets.
Returns a list of error strings (nil on pass)."
  (let* ((label (file-name-nondirectory md-file))
         (raw (with-temp-buffer
                (insert-file-contents md-file)
                (buffer-string)))
         (parts (cashpw-blog--strip-front-matter raw))
         (front-matter (car parts))
         (body (cdr parts))
         (prose (cashpw-blog--strip-markdown-code body))
         (errors nil))
    ;; 1. Zero private-ids UUIDs anywhere in raw file (including code/front-matter).
    (when (and private-ids (> (hash-table-count private-ids) 0))
      (let ((seen (make-hash-table :test 'equal))
            (pos 0))
        (while (string-match "[A-Za-z0-9_-]+" raw pos)
          (let ((tok (match-string 0 raw)))
            (when (and (gethash tok private-ids)
                       (not (gethash tok seen)))
              (puthash tok t seen)
              (push (format "%s: leaked private ID %s" label tok) errors)))
          (setq pos (match-end 0)))))
    ;; 2. Internal tags in TOML front matter.
    (setq errors (nconc errors (cashpw-blog--check-toml-internal-tags front-matter label)))
    ;; 3. Raw id: links outside code spans.
    (let ((case-fold-search nil))
      (when (string-match-p "\\(\\[\\[id:\\|\\](id:\\|\\bid:[0-9a-fA-F]\\{8\\}-\\)" prose)
        (push (format "%s: leaked raw id: link in output" label) errors))
      ;; 4. Unexpanded #+transclude:.
      (let ((case-fold-search t))
        (when (string-match-p "^[ \t]*#\\+transclude:" prose)
          (push (format "%s: unexpanded #+transclude: directive" label) errors)))
      ;; 5. Broken Hugo shortcode placeholders outside code spans.
      (when (string-match-p "HAHA[ \t]?HUGOSHORTCODE" prose)
        (push (format "%s: leaked HAHA HUGOSHORTCODE artifact" label) errors))
      ;; 6. Legacy REPLACED marker outside code spans.
      (when (string-match-p "\\bREPLACED\\b" prose)
        (push (format "%s: leaked REPLACED artifact" label) errors))
      ;; 7. Empty CSL bibliography block.
      (when (string-match-p "<div[ \t]+class=\"csl-bib-body\">[ \t\r\n]*</div>" body)
        (push (format "%s: empty <div class=\"csl-bib-body\">" label) errors))
      ;; 7b. Leaked org-fc `:REVIEW_DATA:' drawer or rendered review-data table.
      (let ((case-fold-search t))
        (when (string-match-p
               "\\(?:^[ \t]*:REVIEW_DATA:[ \t]*$\\||[ \t]*position[ \t]*|[ \t]*\\(?:state[ \t]*|[ \t]*step\\|ease[ \t]*|[ \t]*box\\)[ \t]*|\\)"
               prose)
          (push (format "%s: leaked org-fc REVIEW_DATA content" label) errors))))
    ;; 8. Bare non-/ox-hugo/ local figure src= or Markdown image paths.
    (let ((pos 0))
      (while (string-match
              "{{<[ \t]*figure\\b[^>]*\\bsrc=\"\\([^\"]+\\)\""
              prose pos)
        (let ((src (match-string 1 prose)))
          (unless (string-match-p "\\`\\(/ox-hugo/\\|https?://\\|//\\)" src)
            (push (format "%s: bare local figure src=%S (expected /ox-hugo/...)" label src)
                  errors)))
        (setq pos (match-end 0))))
    (let ((pos 0))
      (while (string-match "!\\[[^]]*\\](\\([^)]+\\))" prose pos)
        (let ((src (string-trim (match-string 1 prose))))
          (unless (string-match-p "\\`\\(/ox-hugo/\\|https?://\\|//\\)" src)
            (push (format "%s: bare local markdown image %S (expected /ox-hugo/...)" label src)
                  errors)))
        (setq pos (match-end 0))))
    ;; 9. 100% /ox-hugo/ image existence in staging-dir/static/ox-hugo/.
    (let ((pos 0)
          (checked-assets (make-hash-table :test 'equal)))
      (while (string-match "/ox-hugo/\\([^\"')[:space:]>]+\\)" prose pos)
        (let ((asset (match-string 1 prose)))
          (unless (gethash asset checked-assets)
            (puthash asset t checked-assets)
            (let ((asset-path (expand-file-name (concat "static/ox-hugo/" asset)
                                                staging-dir)))
              (unless (file-exists-p asset-path)
                (push (format "%s: missing staged asset /ox-hugo/%s" label asset)
                      errors)))))
        (setq pos (match-end 0))))
    ;; 10. 100% relref resolution.
    (setq errors (nconc errors (cashpw-blog--check-relrefs prose label known-posts)))
    errors))

(defun cashpw-blog--verify-source-org-file (org-file)
  "Verify source ORG-FILE has no unreviewed agent file options.
Flags `#+agent_*:' lines outside verbatim/code/comment/export blocks and
`:noexport:'/`:FC_ALGO:' subtrees.
Returns a list of error strings (nil on pass)."
  (let ((label (file-name-nondirectory org-file))
        (case-fold-search t)
        (in-block nil)
        (before-first-heading t)
        (heading-stack nil)
        (line-no 1)
        (errors nil))
    (with-temp-buffer
      (insert-file-contents org-file)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties
                     (line-beginning-position) (line-end-position))))
          (cond
           (in-block
            (when (cashpw-blog--block-end-p line in-block)
              (setq in-block nil)))
           ((string-match cashpw-blog--block-begin-re line)
            (setq in-block (downcase (match-string 1 line))))
           ((string-match "\\`\\(\\*+\\)[ \t]+\\(.*\\)\\'" line)
            (setq heading-stack
                  (cashpw-blog--update-heading-stack
                   heading-stack
                   (length (match-string 1 line))
                   (match-string 2 line))
                  before-first-heading nil))
           ((and (not before-first-heading)
                 (string-match-p cashpw-blog--fc-algo-re line))
            (when heading-stack
              (setf (cdar heading-stack) t)))
           ((and (not (and heading-stack (cdar heading-stack)))
                 (string-match-p cashpw-blog--agent-keyword-re line))
            (push (format "%s:%d: unreviewed agent file option %S"
                          label line-no (string-trim line))
                  errors))))
        (cl-incf line-no)
        (forward-line 1)))
    (nreverse errors)))

(defun cashpw-blog--copy-dir-except (src-dir dst-dir skip-names)
  "Copy entries from SRC-DIR into DST-DIR, skipping dotfiles and SKIP-NAMES."
  (when (file-directory-p src-dir)
    (make-directory dst-dir t)
    (dolist (entry (directory-files src-dir nil "\\`[^.]" t))
      (unless (member entry skip-names)
        (let ((src (expand-file-name entry src-dir))
              (dst (expand-file-name entry dst-dir)))
          (if (file-directory-p src)
              (copy-directory src dst t t)
            (copy-file src dst t t)))))))

(defun cashpw-blog--copy-site-overlay (staging-dir site-dir build-dir)
  "Copy SITE-DIR into BUILD-DIR, overlaying staged posts and ox-hugo assets.
SITE-DIR is read-only and never modified."
  (cashpw-blog--copy-dir-except site-dir build-dir
                                '("public" "resources" "content" "static"))
  (let ((build-content (expand-file-name "content" build-dir))
        (staged-posts (expand-file-name "content/posts" staging-dir))
        (build-static (expand-file-name "static" build-dir))
        (staged-ox (expand-file-name "static/ox-hugo" staging-dir)))
    (cashpw-blog--copy-dir-except (expand-file-name "content" site-dir)
                                  build-content '("posts"))
    (when (file-directory-p staged-posts)
      (copy-directory staged-posts (expand-file-name "posts" build-content) t t))
    (cashpw-blog--copy-dir-except (expand-file-name "static" site-dir)
                                  build-static '("ox-hugo"))
    (when (file-directory-p staged-ox)
      (copy-directory staged-ox (expand-file-name "ox-hugo" build-static) t t))))

(defun cashpw-blog--verify-hugo-build (staging-dir site-dir)
  "Run `hugo --gc --minify --panicOnWarning' on an isolated overlay copy.
Returns nil on pass, or a list of error strings."
  (let ((hugo-exec (executable-find cashpw-blog-hugo-executable)))
    (if (not hugo-exec)
        (list (format "Hugo executable not found: %s" cashpw-blog-hugo-executable))
      (let ((build-dir (make-temp-file "cashpw-blog-hugo-src-" t))
            (dest-dir (make-temp-file "cashpw-blog-hugo-out-" t)))
        (unwind-protect
            (progn
              (cashpw-blog--copy-site-overlay staging-dir site-dir build-dir)
              (with-temp-buffer
                (let ((status (call-process
                               hugo-exec nil t nil
                               "-s" build-dir
                               "-d" dest-dir
                               "--gc"
                               "--minify"
                               "--panicOnWarning")))
                  (unless (eql status 0)
                    (list (format "Hugo build failed (exit %s): %s"
                                  status (string-trim (buffer-string))))))))
          (when (file-directory-p build-dir)
            (delete-directory build-dir t))
          (when (file-directory-p dest-dir)
            (delete-directory dest-dir t)))))))

(defun cashpw-blog--verify-staging (staging-dir site-dir index &optional verify-hugo)
  "Verify STAGING-DIR against SITE-DIR and INDEX.
Returns a plain list of error strings (`nil' means verification passed).
When VERIFY-HUGO is non-nil, also runs an isolated Hugo dry build."
  (let* ((posts-dir (expand-file-name "content/posts" staging-dir))
         (staged-files (if (file-directory-p posts-dir)
                           (sort (directory-files posts-dir t "\\.md\\'" t) #'string<)
                         nil))
         (expected-count (length (cashpw-blog-index-public-files index)))
         (actual-count (length staged-files))
         (known-posts (make-hash-table :test 'equal))
         (private-ids (cashpw-blog-index-private-ids index))
         (errors nil))
    (dolist (f staged-files)
      (puthash (file-name-nondirectory f) t known-posts))
    ;; 1. Count parity.
    (unless (= actual-count expected-count)
      (push (format "Post count mismatch: staged %d, expected %d"
                    actual-count expected-count)
            errors))
    ;; 2. Per-file checks.
    (dolist (md-file staged-files)
      (setq errors (nconc errors
                          (cashpw-blog--verify-staged-file
                           md-file staging-dir known-posts private-ids))))
    ;; 2b. Source checks (unreviewed agent markers/file-options in :public: notes).
    (dolist (org-file (cashpw-blog-index-public-files index))
      (when (file-exists-p org-file)
        (setq errors (nconc errors
                            (cashpw-blog--verify-source-org-file org-file)))))
    ;; 3. Site content/_index.md relref check.
    (let ((index-md (and site-dir
                         (expand-file-name "content/_index.md" site-dir))))
      (when (and index-md (file-exists-p index-md))
        (let* ((raw (with-temp-buffer
                      (insert-file-contents index-md)
                      (buffer-string)))
               (body (cdr (cashpw-blog--strip-front-matter raw)))
               (prose (cashpw-blog--strip-markdown-code body)))
          (setq errors (nconc errors
                              (cashpw-blog--check-relrefs
                               prose "content/_index.md" known-posts))))))
    ;; 4. Optional isolated Hugo dry build.
    (when (and verify-hugo (null errors))
      (setq errors (nconc errors
                          (cashpw-blog--verify-hugo-build staging-dir site-dir))))
    errors))

;;; Atomic Staging Sync

(defun cashpw-blog--files-equal-p (file-a file-b)
  "Return non-nil if FILE-A and FILE-B exist and have identical bytes."
  (let ((attr-a (file-attributes file-a))
        (attr-b (file-attributes file-b)))
    (and attr-a attr-b
         (= (file-attribute-size attr-a) (file-attribute-size attr-b))
         (let ((bytes-a (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally file-a)
                          (buffer-string)))
               (bytes-b (with-temp-buffer
                          (set-buffer-multibyte nil)
                          (insert-file-contents-literally file-b)
                          (buffer-string))))
           (string= bytes-a bytes-b)))))

(defun cashpw-blog--sync-ox-hugo-assets (staging-dir site-dir)
  "Copy new or changed `static/ox-hugo/' files from STAGING-DIR to SITE-DIR."
  (let ((staged-ox-dir (expand-file-name "static/ox-hugo" staging-dir))
        (dest-ox-dir (expand-file-name "static/ox-hugo" site-dir)))
    (when (file-directory-p staged-ox-dir)
      (let ((assets (directory-files staged-ox-dir t "\\`[^.]" t)))
        (when assets
          (make-directory dest-ox-dir t)
          (dolist (src assets)
            (when (file-regular-p src)
              (let ((dst (expand-file-name (file-name-nondirectory src) dest-ox-dir)))
                (unless (cashpw-blog--files-equal-p src dst)
                  (copy-file src dst t t))))))))))

(defun cashpw-blog--sync-staging (staging-dir site-dir)
  "Sync verified STAGING-DIR into SITE-DIR.
Copies new/changed `.md' posts and `static/ox-hugo/' assets, and deletes
obsolete `.md' files in `SITE-DIR/content/posts/'.
Returns plist `(:exported N :changed M :deleted D)'."
  (let* ((staged-posts-dir (expand-file-name "content/posts" staging-dir))
         (dest-posts-dir (expand-file-name "content/posts" site-dir))
         (staged-posts (if (file-directory-p staged-posts-dir)
                           (sort (directory-files staged-posts-dir t "\\.md\\'" t) #'string<)
                         nil))
         (staged-names (make-hash-table :test 'equal))
         (changed 0)
         (deleted 0))
    (make-directory dest-posts-dir t)
    ;; Copy new or changed posts.
    (dolist (src staged-posts)
      (let* ((base (file-name-nondirectory src))
             (dst (expand-file-name base dest-posts-dir)))
        (puthash base t staged-names)
        (unless (cashpw-blog--files-equal-p src dst)
          (copy-file src dst t t)
          (cl-incf changed))))
    ;; Delete obsolete .md posts.
    (dolist (existing (directory-files dest-posts-dir t "\\.md\\'" t))
      (let ((base (file-name-nondirectory existing)))
        (unless (gethash base staged-names)
          (delete-file existing)
          (cl-incf deleted))))
    ;; Copy new or changed static/ox-hugo/ assets.
    (cashpw-blog--sync-ox-hugo-assets staging-dir site-dir)
    (list :exported (length staged-posts)
          :changed changed
          :deleted deleted)))

;;; Core Programmatic & Interactive Entry Points

(defun cashpw-blog--format-errors (errors)
  "Format verification ERRORS list for display."
  (format "Blog export verification failed (%d error%s):\n%s"
          (length errors)
          (if (= (length errors) 1) "" "s")
          (mapconcat (lambda (e) (concat "  - " e)) errors "\n")))

;;;###autoload
(cl-defun cashpw-blog-export-all (&key notes-dir site-dir
                                       (transclude-allowlist cashpw-blog-transclude-allowlist)
                                       dry-run (verify-hugo t))
  "Export all `:public:' notes from NOTES-DIR into SITE-DIR via staging.
TRANSCLUDE-ALLOWLIST overrides `cashpw-blog-transclude-allowlist'.
When DRY-RUN is non-nil, stage and verify without modifying SITE-DIR.
When VERIFY-HUGO is non-nil, run an isolated `hugo --gc --minify
--panicOnWarning' check before syncing.
Returns plist `(:exported N :changed M :deleted D :staging-dir PATH)'."
  (interactive)
  (let* ((notes (expand-file-name (or notes-dir cashpw-blog-notes-dir)))
         (site (expand-file-name (or site-dir cashpw-blog-site-dir)))
         (index (cashpw-blog-build-index notes))
         (transclude-map (cashpw-blog--build-transclude-map transclude-allowlist))
         (public-files-set (cashpw-blog--make-public-files-set index))
         (id-locations (cashpw-blog--make-id-locations (cashpw-blog-index-id->loc index)))
         (staging-dir (make-temp-file "cashpw-blog-stage-" t))
         (citeproc-cache (make-hash-table :test 'equal)))
    (require 'citeproc nil t)
    (let ((orig-getter (and (fboundp 'citeproc-hash-itemgetter-from-any)
                            (symbol-function 'citeproc-hash-itemgetter-from-any))))
      (unwind-protect
          (cl-letf (((symbol-function 'citeproc-hash-itemgetter-from-any)
                     (if orig-getter
                         (lambda (file-or-files &optional no-sentcase-wo-langid)
                           (let ((key (cons file-or-files no-sentcase-wo-langid)))
                             (or (gethash key citeproc-cache)
                                 (puthash key
                                          (funcall orig-getter file-or-files
                                                   no-sentcase-wo-langid)
                                          citeproc-cache))))
                       (lambda (&rest _)
                         (error "citeproc is not available")))))
            (dolist (org-file (cashpw-blog-index-public-files index))
              (cashpw-blog--export-one-file
               org-file staging-dir index transclude-map
               notes public-files-set id-locations))
            (let ((errors (cashpw-blog--verify-staging
                           staging-dir site index verify-hugo)))
              (when errors
                (error "%s" (cashpw-blog--format-errors errors)))
              (if dry-run
                  (let ((res (list :exported (length (cashpw-blog-index-public-files index))
                                   :changed 0
                                   :deleted 0
                                   :staging-dir staging-dir)))
                    (message "cashpw-blog: dry-run passed (%d exported, 0 site changes)"
                             (plist-get res :exported))
                    res)
                (let* ((sync-res (cashpw-blog--sync-staging staging-dir site))
                       (res (append sync-res (list :staging-dir staging-dir))))
                  (message "cashpw-blog: exported %d posts (%d changed, %d deleted)"
                           (plist-get res :exported)
                           (plist-get res :changed)
                           (plist-get res :deleted))
                  res))))
        (clrhash citeproc-cache)
        (when (file-directory-p staging-dir)
          (delete-directory staging-dir t))))))

;;;###autoload
(defun cashpw-blog-export-dry-run (&optional no-verify-hugo)
  "Stage and verify all public notes without mutating `cashpw-blog-site-dir'.
With prefix argument NO-VERIFY-HUGO, skip the isolated Hugo build check."
  (interactive "P")
  (cashpw-blog-export-all :dry-run t :verify-hugo (not no-verify-hugo)))

;;;###autoload
(cl-defun cashpw-blog-export-file (org-file &key notes-dir site-dir
                                            (transclude-allowlist cashpw-blog-transclude-allowlist)
                                            dry-run)
  "Export a single `:public:' note ORG-FILE via `'cashpw-hugo' and verify it.
Copies only that post `.md' and its `static/ox-hugo/' assets into SITE-DIR
unless DRY-RUN is non-nil.  Signals `user-error' if ORG-FILE is not `:public:'."
  (interactive (list (read-file-name "Org note to export: " cashpw-blog-notes-dir)))
  (let* ((notes (expand-file-name (or notes-dir cashpw-blog-notes-dir)))
         (site (expand-file-name (or site-dir cashpw-blog-site-dir)))
         (true-file (file-truename (expand-file-name org-file)))
         (index (cashpw-blog-build-index notes))
         (transclude-map (cashpw-blog--build-transclude-map transclude-allowlist)))
    (unless (member true-file (cashpw-blog-index-public-files index))
      (user-error "File is not marked :public:: %s" org-file))
    (let* ((public-files-set (cashpw-blog--make-public-files-set index))
           (id-locations (cashpw-blog--make-id-locations (cashpw-blog-index-id->loc index)))
           (known-posts (make-hash-table :test 'equal))
           (staging-dir (make-temp-file "cashpw-blog-single-" t)))
      (dolist (pf (cashpw-blog-index-public-files index))
        (puthash (concat (file-name-base pf) ".md") t known-posts))
      (unwind-protect
          (let* ((staged-md (cashpw-blog--export-one-file
                             true-file staging-dir index transclude-map
                             notes public-files-set id-locations))
                 (errors (nconc
                          (cashpw-blog--verify-source-org-file true-file)
                          (cashpw-blog--verify-staged-file
                           staged-md staging-dir known-posts
                           (cashpw-blog-index-private-ids index)))))
            (when errors
              (error "%s" (cashpw-blog--format-errors errors)))
            (if dry-run
                (progn
                  (message "cashpw-blog: single-file dry-run passed (%s)"
                           (file-name-nondirectory staged-md))
                  (list :exported 1 :changed 0 :deleted 0 :outfile staged-md))
              (let* ((dest-posts-dir (expand-file-name "content/posts" site))
                     (dest-md (expand-file-name (file-name-nondirectory staged-md)
                                                dest-posts-dir))
                     (changed 0))
                (make-directory dest-posts-dir t)
                (unless (cashpw-blog--files-equal-p staged-md dest-md)
                  (copy-file staged-md dest-md t t)
                  (setq changed 1))
                (cashpw-blog--sync-ox-hugo-assets staging-dir site)
                (message "cashpw-blog: exported %s (%s)"
                         (file-name-nondirectory dest-md)
                         (if (> changed 0) "updated" "unchanged"))
                (list :exported 1 :changed changed :deleted 0 :outfile dest-md))))
        (when (file-directory-p staging-dir)
          (delete-directory staging-dir t))))))

;;;###autoload
(defun cashpw-blog-export-buffer ()
  "Export the current `:public:' Org buffer into `cashpw-blog-site-dir'."
  (interactive)
  (unless buffer-file-name
    (user-error "Current buffer is not visiting a file"))
  (when (buffer-modified-p)
    (save-buffer))
  (cashpw-blog-export-file buffer-file-name))

;;; Interactive Authoring, Preview & Publish Commands

(defun cashpw-blog--merge-filetags-in-buffer (add-tags remove-tags)
  "Consolidate all `#+filetags:' lines before first heading in current buffer.
Adds ADD-TAGS and removes REMOVE-TAGS (case-insensitive)."
  (let ((case-fold-search t)
        (first-heading (cashpw-blog--first-heading-pos))
        (drop-tags (mapcar #'downcase remove-tags))
        (tags nil)
        (insert-pos nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*#\\+filetags:[ \t]*\\(.*\\)$" first-heading t)
        (unless insert-pos
          (setq insert-pos (line-beginning-position)))
        (setq tags (nconc tags (cashpw-blog--parse-filetags-line (match-string 1))))
        (let ((del-beg (line-beginning-position))
              (del-end (min (1+ (line-end-position)) (point-max))))
          (delete-region del-beg del-end)
          (setq first-heading (- first-heading (- del-end del-beg)))))
      (dolist (tag add-tags)
        (let ((low (downcase tag)))
          (unless (member low tags)
            (setq tags (append tags (list low))))))
      (setq tags (seq-remove (lambda (tag) (member tag drop-tags))
                             (delete-dups tags)))
      (when tags
        (goto-char (or insert-pos
                       (progn
                         (goto-char (point-min))
                         (if (re-search-forward "^[ \t]*#\\+\\(title\\|date\\|author\\):.*$"
                                                first-heading t)
                             (progn
                               (while (re-search-forward
                                       "^[ \t]*#\\+\\(title\\|date\\|author\\|category\\|hugo_[^:]+\\):.*$"
                                       first-heading t))
                               (min (1+ (line-end-position)) (point-max)))
                           (let ((props (cashpw-blog--read-top-properties)))
                             (if (plist-get props :drawer-end)
                                 (min (1+ (plist-get props :drawer-end)) (point-max))
                               (point-min)))))))
        (unless (bolp)
          (insert "\n"))
        (insert (format "#+filetags: :%s:\n" (mapconcat #'identity tags ":")))))
    tags))

;;;###autoload
(defun cashpw-blog-mark-public ()
  "Mark the current Org buffer as `:public:'.
Merges duplicate `#+filetags:' lines, ensures top-level `:ID:' and `#+date:',
and warns if `:LAST_MODIFIED:' is missing."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org-mode buffer"))
  (let* ((case-fold-search t)
         (props (cashpw-blog--read-top-properties))
         (id (plist-get props :id)))
    ;; Ensure top-level :ID:.
    (unless id
      (setq id (org-id-new))
      (save-excursion
        (goto-char (point-min))
        (if (plist-get props :drawer-end)
            (progn
              (re-search-forward "^[ \t]*:PROPERTIES:[ \t]*$" nil t)
              (end-of-line)
              (insert (format "\n:ID:       %s" id)))
          (insert (format ":PROPERTIES:\n:ID:       %s\n:END:\n" id)))))
    ;; Merge duplicate #+filetags: and add :public:.
    (cashpw-blog--merge-filetags-in-buffer '("public") nil)
    ;; Ensure #+date: exists before first heading.
    (save-excursion
      (goto-char (point-min))
      (let ((first-heading (cashpw-blog--first-heading-pos)))
        (unless (re-search-forward "^[ \t]*#\\+date:" first-heading t)
          (goto-char (point-min))
          (if (re-search-forward "^[ \t]*#\\+title:.*$" first-heading t)
              (progn
                (end-of-line)
                (insert (format-time-string "\n#+date: [%Y-%m-%d %a %H:%M]")))
            (let ((cur-props (cashpw-blog--read-top-properties)))
              (goto-char (if (plist-get cur-props :drawer-end)
                             (min (1+ (plist-get cur-props :drawer-end)) (point-max))
                           (point-min)))
              (unless (bolp) (insert "\n"))
              (insert (format-time-string "#+date: [%Y-%m-%d %a %H:%M]\n")))))))
    ;; Warn if :LAST_MODIFIED: is missing.
    (unless (plist-get props :last-modified)
      (message "cashpw-blog: warning: :LAST_MODIFIED: property is missing"))
    id))

;;;###autoload
(defun cashpw-blog-unmark-public (&optional site-dir)
  "Remove `:public:' from `#+filetags:' in the current Org buffer.
Warns if `SITE-DIR/content/_index.md' still links to this note via `relref'."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an Org-mode buffer"))
  (cashpw-blog--merge-filetags-in-buffer nil '("public"))
  (let* ((site (expand-file-name (or site-dir cashpw-blog-site-dir)))
         (index-md (expand-file-name "content/_index.md" site))
         (warning-msg nil))
    (when (and buffer-file-name (file-exists-p index-md))
      (let* ((base (file-name-base buffer-file-name))
             (pattern (format "{{<[ \t]*relref[ \t]+\"%s\\(?:\\.md\\)?\\(?:#[^\"]*\\)?\"[ \t]*>}}"
                              (regexp-quote base)))
             (content (with-temp-buffer
                        (insert-file-contents index-md)
                        (buffer-string))))
        (when (string-match-p pattern content)
          (setq warning-msg
                (format "content/_index.md still links to %s.md via relref; update _index.md before exporting"
                        base))
          (display-warning 'cashpw-blog warning-msg :warning)
          (message "cashpw-blog: WARNING: %s" warning-msg))))
    warning-msg))

(defun cashpw-blog--stop-server ()
  "Stop managed Hugo preview server if running."
  (when (and cashpw-blog--server-process
             (process-live-p cashpw-blog--server-process))
    (delete-process cashpw-blog--server-process))
  (setq cashpw-blog--server-process nil))

;;;###autoload
(defun cashpw-blog-server-toggle (&optional site-dir port)
  "Toggle the managed `hugo server -D' preview server for SITE-DIR on PORT."
  (interactive)
  (if (and cashpw-blog--server-process
           (process-live-p cashpw-blog--server-process))
      (progn
        (cashpw-blog--stop-server)
        (message "cashpw-blog: stopped Hugo preview server")
        nil)
    (let* ((hugo-exec (or (executable-find cashpw-blog-hugo-executable)
                          (user-error "Hugo executable not found: %s"
                                      cashpw-blog-hugo-executable)))
           (site (expand-file-name (or site-dir cashpw-blog-site-dir)))
           (listen-port (or port cashpw-blog-server-port))
           (default-directory (file-name-as-directory site)))
      (unless (file-directory-p site)
        (user-error "Blog site directory does not exist: %s" site))
      (setq cashpw-blog--server-process
            (make-process
             :name "cashpw-blog-hugo"
             :buffer "*cashpw-blog-hugo*"
             :command (list hugo-exec "server" "-D"
                            "--port" (number-to-string listen-port))
             :noquery t))
      (add-hook 'kill-emacs-hook #'cashpw-blog--stop-server)
      (message "cashpw-blog: started Hugo server at http://localhost:%d/" listen-port)
      cashpw-blog--server-process)))

;;;###autoload
(defun cashpw-blog-preview-buffer ()
  "Start the Hugo preview server if needed and open the current post URL."
  (interactive)
  (let ((id (plist-get (cashpw-blog--read-top-properties) :id)))
    (unless id
      (user-error "Current buffer has no top-level :ID: property"))
    (unless (and cashpw-blog--server-process
                 (process-live-p cashpw-blog--server-process))
      (cashpw-blog-server-toggle))
    (let ((url (format "http://localhost:%d/posts/%s/" cashpw-blog-server-port id)))
      (browse-url url)
      url)))

(defun cashpw-blog--git (site-dir &rest args)
  "Run `git -C SITE-DIR ARGS...' and return cons `(EXIT-CODE . OUTPUT)'."
  (with-temp-buffer
    (let ((status (apply #'call-process "git" nil t nil
                         "-C" (expand-file-name site-dir) args)))
      (cons status (buffer-string)))))

;;;###autoload
(cl-defun cashpw-blog-publish (&key notes-dir site-dir
                                    (transclude-allowlist cashpw-blog-transclude-allowlist)
                                    (verify-hugo t))
  "Export all public notes, show site git diff, confirm, then commit and push."
  (interactive)
  (let* ((site (expand-file-name (or site-dir cashpw-blog-site-dir)))
         (export-res (cashpw-blog-export-all
                      :notes-dir notes-dir
                      :site-dir site
                      :transclude-allowlist transclude-allowlist
                      :verify-hugo verify-hugo))
         (status-res (cashpw-blog--git site "status" "--short"))
         (diff-res (cashpw-blog--git site "diff" "--stat")))
    (unless (eql (car status-res) 0)
      (error "git status failed in %s: %s" site (string-trim (cdr status-res))))
    (if (string-empty-p (string-trim (cdr status-res)))
        (progn
          (message "cashpw-blog: no site changes to publish")
          (append export-res '(:published nil)))
      (let ((buf (get-buffer-create "*cashpw-blog-publish*")))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (format "Repository: %s\n\n== git status --short ==\n%s\n== git diff --stat ==\n%s"
                            site (cdr status-res) (cdr diff-res)))
            (goto-char (point-min))))
        (display-buffer buf))
      (if (not (y-or-n-p (format "Commit and push blog changes in %s to origin main? " site)))
          (progn
            (message "cashpw-blog: publish aborted (changes remain staged on disk)")
            (append export-res '(:published nil)))
        (dolist (cmd '(("add" "-A")
                       ("commit" "-m" "Update blog posts")
                       ("push" "origin" "main")))
          (let ((res (apply #'cashpw-blog--git site cmd)))
            (unless (eql (car res) 0)
              (error "git %s failed in %s (exit %s): %s"
                     (car cmd) site (car res) (string-trim (cdr res))))))
        (message "cashpw-blog: published changes to origin main")
        (append export-res '(:published t))))))

;;; CLI Entry Point

;;;###autoload
(defun cashpw-blog-export-cli ()
  "Batch CLI entry point parsing `command-line-args-left'."
  (let ((args command-line-args-left)
        (notes-dir nil)
        (site-dir nil)
        (single-file nil)
        (dry-run nil)
        (verify-hugo t)
        (allowlist nil))
    (setq command-line-args-left nil)
    (condition-case err
        (progn
          (while args
            (let ((arg (pop args)))
              (cond
               ((string= arg "--"))
               ((string= arg "--notes-dir")
                (setq notes-dir (or (pop args) (error "Missing argument for --notes-dir"))))
               ((string= arg "--site-dir")
                (setq site-dir (or (pop args) (error "Missing argument for --site-dir"))))
               ((string= arg "--file")
                (setq single-file (or (pop args) (error "Missing argument for --file"))))
               ((string= arg "--dry-run")
                (setq dry-run t))
               ((string= arg "--no-verify-hugo")
                (setq verify-hugo nil))
               ((string= arg "--allow-transclude-dir")
                (push (or (pop args) (error "Missing argument for --allow-transclude-dir"))
                      allowlist))
               ((or (string= arg "--help") (string= arg "-h"))
                (princ "Usage: blog-export [--notes-dir DIR] [--site-dir DIR] [--file FILE] [--dry-run] [--no-verify-hugo] [--allow-transclude-dir DIR]\n")
                (kill-emacs 0))
               (t
                (error "Unknown argument: %s" arg)))))
          (let* ((extra-allow (when allowlist
                                (list :transclude-allowlist (nreverse allowlist))))
                 (res (if single-file
                          (apply #'cashpw-blog-export-file
                                 single-file
                                 :notes-dir notes-dir
                                 :site-dir site-dir
                                 :dry-run dry-run
                                 extra-allow)
                        (apply #'cashpw-blog-export-all
                               :notes-dir notes-dir
                               :site-dir site-dir
                               :dry-run dry-run
                               :verify-hugo verify-hugo
                               extra-allow))))
            (princ (format "OK: exported=%d changed=%d deleted=%d dry-run=%s verify-hugo=%s\n"
                           (or (plist-get res :exported) 0)
                           (or (plist-get res :changed) 0)
                           (or (plist-get res :deleted) 0)
                           (if dry-run "true" "false")
                           (if (and (not single-file) verify-hugo) "true" "false")))
            (kill-emacs 0)))
      (error
       (princ (format "ERROR: %s\n" (error-message-string err))
              #'external-debugging-output)
       (kill-emacs 1)))))

(provide 'cashpw-blog)
;;; cashpw-blog.el ends here
