;;; cashpw-browser.el --- Browser launcher and URL/query history -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: comm, convenience, hypermedia
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Unified browser launcher, search engines, and persisted MRU history:
;;
;; - `cashpw-browser-select-url' (`SPC o b') completes over configured search
;;   engine shortcuts (`@ddg', `@isbn', `@imdb', `@wikipedia', etc.) followed
;;   by recently visited URLs in MRU order, or opens a literal URL.
;; - Selecting an engine prompts for a query with per-engine MRU completion,
;;   encodes the query safely with `url-hexify-string' and `string-replace',
;;   and opens the result through `browse-url' (respecting `browse-url-handlers').
;; - `cashpw-browser-record-eww-url' hooks `eww-after-render-hook' to record
;;   visited HTTP/HTTPS URLs while excluding configured patterns and search
;;   engine result URLs.
;; - History is stored as plain strings (zero `obarray' interning) in a single
;;   atomic `0600' `.eld' file under Doom's state directory.

;;; Code:

(require 'browse-url)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(defvar doom-profile)
(defvar doom-profile-state-dir)
(defvar eww-data)

(declare-function doom-profile-state-dir "doom-lib" (&optional create-p &rest segments))

;;; Customization

(defgroup cashpw-browser nil
  "Unified browser launcher, search engines, and persisted MRU history."
  :group 'browse-url
  :prefix "cashpw-browser-")

(defcustom cashpw-browser-search-engines nil
  "List of configured search engine plists.
Each plist supports the keys `:id' (non-boolean symbol), `:name'
\(display string), `:keys' (list of selector strings such as
\"@ddg\"), and `:url' (URL template containing \"%s\")."
  :type '(repeat
          (plist :key-type (choice (const :id)
                                   (const :name)
                                   (const :keys)
                                   (const :url))
                 :value-type (choice symbol string (repeat string))))
  :group 'cashpw-browser)

(defcustom cashpw-browser-history-max-size 200
  "Maximum number of entries retained per MRU history list.
Applies independently to visited URLs and each search engine's
query history."
  :type 'natnum
  :group 'cashpw-browser)

(defcustom cashpw-browser-history-file nil
  "Explicit path to the persisted browser history `.eld' file.
When nil, resolves `browser-history.eld' inside Doom's profile
state directory (falling back to `user-emacs-directory')."
  :type '(choice (const :tag "Default Doom state directory" nil) file)
  :group 'cashpw-browser)

(defcustom cashpw-browser-url-history-exclude-patterns nil
  "List of regexps for URLs excluded from URL history recording.
Search-result URLs matching configured entries in
`cashpw-browser-search-engines' are excluded automatically."
  :type '(repeat regexp)
  :group 'cashpw-browser)

;;; Internal State

(defvar cashpw-browser--url-history nil
  "In-memory visited URL history, most recent first.")

(defvar cashpw-browser--query-history nil
  "In-memory alist mapping engine ID symbols to MRU query string lists.")

(defvar cashpw-browser--loaded-file nil
  "Canonical path of the history file currently loaded into memory.")

(defvar cashpw-browser--save-blocked nil
  "Non-nil when automatic saves are disabled to protect an unreadable target.")

;;; Pure Helpers

(defun cashpw-browser--max-size ()
  "Return the effective non-negative MRU history cap."
  (if (and (integerp cashpw-browser-history-max-size)
           (> cashpw-browser-history-max-size 0))
      cashpw-browser-history-max-size
    0))

(defun cashpw-browser--sanitize-string (value)
  "Return trimmed property-free string for VALUE, or nil if blank."
  (when (stringp value)
    (let ((clean (string-trim (substring-no-properties value))))
      (unless (string-empty-p clean)
        clean))))

(defun cashpw-browser--sanitize-list (items max-size)
  "Return up to MAX-SIZE unique non-blank strings from proper list ITEMS."
  (when (and (> max-size 0) (proper-list-p items))
    (let ((seen (make-hash-table :test #'equal))
          (count 0)
          result)
      (dolist (item items)
        (when (< count max-size)
          (when-let* ((clean (cashpw-browser--sanitize-string item)))
            (unless (gethash clean seen)
              (puthash clean t seen)
              (push clean result)
              (setq count (1+ count))))))
      (nreverse result))))

(defun cashpw-browser--mru-push (items item max-size)
  "Return new list with ITEM at front of ITEMS, capped at MAX-SIZE."
  (if-let* ((clean (cashpw-browser--sanitize-string item)))
      (cashpw-browser--sanitize-list (cons clean items) max-size)
    (cashpw-browser--sanitize-list items max-size)))

(defun cashpw-browser--parse-history (data max-size)
  "Parse serialized history DATA capped at MAX-SIZE.
Return `(:ok URLS QUERIES)' on valid data, or nil if DATA is
malformed."
  (when (and (proper-list-p data)
             (cl-every (lambda (entry)
                         (and (consp entry) (symbolp (car entry))))
                       data))
    (let ((urls-cell (assq 'urls data))
          (queries-cell (assq 'queries data)))
      (when (and (or urls-cell queries-cell)
                 (or (null urls-cell) (proper-list-p (cdr urls-cell)))
                 (or (null queries-cell) (proper-list-p (cdr queries-cell))))
        (let ((urls (cashpw-browser--sanitize-list (cdr urls-cell) max-size))
              (merged nil)
              (valid t))
          (dolist (entry (cdr queries-cell))
            (if (and (consp entry)
                     (symbolp (car entry))
                     (not (booleanp (car entry)))
                     (proper-list-p (cdr entry)))
                (let ((id (car entry)))
                  (if-let* ((cell (assq id merged)))
                      (setcdr cell (append (cdr cell) (cdr entry)))
                    (push (cons id (cdr entry)) merged)))
              (setq valid nil)))
          (when valid
            (let (queries)
              (dolist (entry merged)
                (when-let* ((clean (cashpw-browser--sanitize-list
                                    (cdr entry) max-size)))
                  (push (cons (car entry) clean) queries)))
              (list :ok urls queries))))))))

(defun cashpw-browser--normalize-url (input)
  "Normalize literal INPUT into `(URL . RECORD-P)', or nil if blank.
Adds `https://' (or `http://' for localhost) to schemeless
host-like inputs so `browse-url-handlers' matches and EWW does
not record duplicates.  Bare multi-word inputs set RECORD-P to nil."
  (when-let* ((clean (cashpw-browser--sanitize-string input)))
    (let ((case-fold-search t)
          (no-space (not (string-match-p "[[:space:]]" clean))))
      (cond
       ((and no-space
             (string-match-p "\\`localhost\\(?:[:/].*\\)?\\'" clean))
        (cons (concat "http://" clean) t))
       ((and no-space
             (string-match-p
              "\\`[^:/[:space:]]+\\.[^:/[:space:]]+:[0-9]+\\(?:/.*\\)?\\'"
              clean))
        (cons (concat "https://" clean) t))
       ((string-match-p "\\`[a-z][a-z0-9+.-]*:" clean)
        (cons clean t))
       ((and no-space (string-search "." clean))
        (cons (concat "https://" clean) t))
       (t
        (cons clean nil))))))

(defun cashpw-browser--url-excluded-p (url)
  "Return non-nil when URL matches an exclusion or search engine pattern."
  (or (cl-some (lambda (pattern)
                 (and (stringp pattern)
                      (not (string-empty-p pattern))
                      (string-match-p pattern url)))
               cashpw-browser-url-history-exclude-patterns)
      (cl-some (lambda (engine)
                 (let ((template (and (plistp engine) (plist-get engine :url))))
                   (when (and (stringp template) (string-search "%s" template))
                     (let ((parts (split-string template "%s" nil)))
                       (when (cl-some (lambda (part) (not (string-empty-p part)))
                                      parts)
                         (string-match-p
                          (concat "\\`" (mapconcat #'regexp-quote parts ".*"))
                          url))))))
               cashpw-browser-search-engines)))

(defun cashpw-browser--build-search-url (engine query)
  "Build a hex-encoded search URL for ENGINE and QUERY."
  (let ((template (and (plistp engine) (plist-get engine :url)))
        (clean-query (cashpw-browser--sanitize-string query)))
    (unless (and (stringp template) (string-search "%s" template))
      (user-error "Invalid search engine URL template: %S" template))
    (unless clean-query
      (user-error "Empty search query"))
    (string-replace "%s" (url-hexify-string clean-query) template)))

(defun cashpw-browser--ordered-collection (candidates)
  "Return a completion table for CANDIDATES preserving exact order."
  (lambda (string pred action)
    (if (eq action 'metadata)
        '(metadata (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action candidates string pred))))

;;; Persistence

(defun cashpw-browser--history-file ()
  "Return canonical absolute path for the browser history `.eld' file."
  (let* ((file-name-handler-alist nil)
         (raw (or (cashpw-browser--sanitize-string cashpw-browser-history-file)
                  (cond
                   ((and (fboundp 'doom-profile-state-dir)
                         (bound-and-true-p doom-profile))
                    (doom-profile-state-dir t "browser-history.eld"))
                   ((and (bound-and-true-p doom-profile-state-dir)
                         (stringp doom-profile-state-dir))
                    (file-name-concat doom-profile-state-dir
                                      "browser-history.eld"))
                   (t
                    (locate-user-emacs-file "browser-history.eld")))))
         (expanded (expand-file-name raw)))
    (if (file-symlink-p expanded)
        (file-truename expanded)
      expanded)))

(defun cashpw-browser--backup-corrupt-file (target)
  "Copy corrupt history file TARGET to a `.corrupt' sibling.
Return the backup path on success, or nil on failure."
  (let ((backup (concat target ".corrupt")))
    (condition-case nil
        (progn
          (copy-file target backup t)
          backup)
      (file-error nil))))

(defun cashpw-browser--load-history ()
  "Load browser history from `cashpw-browser-history-file' into memory."
  (let ((target (cashpw-browser--history-file))
        (max-size (cashpw-browser--max-size))
        file-name-handler-alist)
    (setq cashpw-browser--url-history nil
          cashpw-browser--query-history nil
          cashpw-browser--loaded-file target
          cashpw-browser--save-blocked nil)
    (cond
     ((not (file-exists-p target))
      nil)
     ((or (file-directory-p target) (not (file-readable-p target)))
      (setq cashpw-browser--save-blocked t)
      (display-warning
       'cashpw-browser
       (format "Cannot read history file %s; keeping empty history and skipping saves"
               target)
       :warning)
      nil)
     (t
      (let* ((parsed-result
              (condition-case err
                  (let ((coding-system-for-read 'utf-8-emacs)
                        (read-circle nil))
                    (with-temp-buffer
                      (insert-file-contents target)
                      (goto-char (point-min))
                      (or (cashpw-browser--parse-history
                           (read (current-buffer)) max-size)
                          (cons :error "unexpected history file schema"))))
                (error (cons :error (error-message-string err))))))
        (if (eq (car parsed-result) :ok)
            (setq cashpw-browser--url-history (nth 1 parsed-result)
                  cashpw-browser--query-history (nth 2 parsed-result))
          (let ((backup (cashpw-browser--backup-corrupt-file target)))
            (unless backup
              (setq cashpw-browser--save-blocked t))
            (display-warning
             'cashpw-browser
             (if backup
                 (format "Corrupt history file %s (%s); backed up to %s and reset"
                         target (cdr parsed-result) backup)
               (format "Corrupt history file %s (%s); backup failed, skipping saves"
                       target (cdr parsed-result)))
             :warning))
          nil))))))

(defun cashpw-browser--save-history ()
  "Persist in-memory browser history atomically to `cashpw-browser-history-file'."
  (unless cashpw-browser--save-blocked
    (let* ((file-name-handler-alist nil)
           (target (cashpw-browser--history-file))
           (dir (file-name-directory target))
           (max-size (cashpw-browser--max-size))
           (urls (cashpw-browser--sanitize-list
                  cashpw-browser--url-history max-size))
           (queries
            (sort
             (delq nil
                   (mapcar (lambda (entry)
                             (when-let* ((clean (cashpw-browser--sanitize-list
                                                 (cdr entry) max-size)))
                               (cons (car entry) clean)))
                           cashpw-browser--query-history))
             (lambda (a b) (string< (symbol-name (car a))
                                    (symbol-name (car b))))))
           (data (list (cons 'urls urls) (cons 'queries queries)))
           (tmp nil))
      (make-directory dir t)
      (unwind-protect
          (progn
            (with-file-modes #o600
              (setq tmp (make-temp-file
                         (expand-file-name ".browser-history-" dir)))
              (let ((coding-system-for-write 'utf-8-emacs)
                    (print-length nil)
                    (print-level nil)
                    (print-circle nil)
                    (print-escape-newlines t))
                (with-temp-file tmp
                  (insert ";;; -*- coding: utf-8-emacs -*-\n")
                  (prin1 data (current-buffer))
                  (insert "\n"))))
            (rename-file tmp target t)
            (setq tmp nil)
            target)
        (when (and tmp (file-exists-p tmp))
          (ignore-errors (delete-file tmp)))))))

(defun cashpw-browser--persist-history ()
  "Save browser history, warning instead of signaling on filesystem errors."
  (condition-case err
      (cashpw-browser--save-history)
    (file-error
     (display-warning
      'cashpw-browser
      (format "Failed to save history: %s" (error-message-string err))
      :warning)
     nil)))

(defun cashpw-browser--ensure-loaded ()
  "Load browser history lazily when the active history file has not been read."
  (unless (equal cashpw-browser--loaded-file (cashpw-browser--history-file))
    (cashpw-browser--load-history)))

;;; State Mutation & Interactive Flow

(defun cashpw-browser--record-url (url)
  "Record URL in MRU history unless excluded or unchanged."
  (cashpw-browser--ensure-loaded)
  (when-let* ((clean (cashpw-browser--sanitize-string url)))
    (unless (cashpw-browser--url-excluded-p clean)
      (let ((updated (cashpw-browser--mru-push
                      cashpw-browser--url-history
                      clean
                      (cashpw-browser--max-size))))
        (unless (equal updated cashpw-browser--url-history)
          (setq cashpw-browser--url-history updated)
          (cashpw-browser--persist-history))))))

(defun cashpw-browser--prompt-search (engine)
  "Prompt for a query on ENGINE, record it, and open the search URL."
  (let ((template (and (plistp engine) (plist-get engine :url))))
    (unless (and (stringp template) (string-search "%s" template))
      (user-error "Invalid search engine URL template: %S" template)))
  (cashpw-browser--ensure-loaded)
  (let* ((raw-id (plist-get engine :id))
         (id (and (symbolp raw-id) (not (booleanp raw-id)) raw-id))
         (name (or (cashpw-browser--sanitize-string (plist-get engine :name))
                   (and id (symbol-name id))
                   "Search"))
         (max-size (cashpw-browser--max-size))
         (queries (and id
                       (cashpw-browser--sanitize-list
                        (alist-get id cashpw-browser--query-history)
                        max-size)))
         (raw-query (completing-read
                     (format "Query (%s): " name)
                     (cashpw-browser--ordered-collection queries)
                     nil nil nil t))
         (query (cashpw-browser--sanitize-string raw-query)))
    (when query
      (let ((url (cashpw-browser--build-search-url engine query)))
        (when id
          (let ((updated (cashpw-browser--mru-push queries query max-size))
                (existing (alist-get id cashpw-browser--query-history)))
            (unless (equal updated existing)
              (setq cashpw-browser--query-history
                    (let ((rest (cl-remove id cashpw-browser--query-history
                                           :key #'car :test #'eq)))
                      (if updated (cons (cons id updated) rest) rest)))
              (cashpw-browser--persist-history))))
        (browse-url url)))))

;;;###autoload
(defun cashpw-browser-select-url ()
  "Select a search engine or recent URL, or enter a literal URL to open."
  (interactive)
  (cashpw-browser--ensure-loaded)
  (let (engine-alist)
    (dolist (engine cashpw-browser-search-engines)
      (when (plistp engine)
        (let ((keys (plist-get engine :keys)))
          (when (proper-list-p keys)
            (dolist (key keys)
              (when-let* ((clean-key (cashpw-browser--sanitize-string key)))
                (unless (assoc clean-key engine-alist)
                  (push (cons clean-key engine) engine-alist))))))))
    (setq engine-alist (nreverse engine-alist))
    (let* ((urls (cashpw-browser--sanitize-list
                  cashpw-browser--url-history
                  (cashpw-browser--max-size)))
           (candidates (seq-uniq (append (mapcar #'car engine-alist) urls)
                                 #'equal))
           (raw (completing-read
                 "URL/Search: "
                 (cashpw-browser--ordered-collection candidates)
                 nil nil nil t))
           (selection (cashpw-browser--sanitize-string raw)))
      (when selection
        (if-let* ((match (assoc selection engine-alist)))
            (cashpw-browser--prompt-search (cdr match))
          (pcase-let ((`(,url . ,record-p)
                       (cashpw-browser--normalize-url selection)))
            (when record-p
              (cashpw-browser--record-url url))
            (browse-url url)))))))

;;;###autoload
(defun cashpw-browser-record-eww-url ()
  "Record the current EWW buffer's HTTP/HTTPS URL into browser history."
  (when-let* ((url (and (boundp 'eww-data) (plist-get eww-data :url)))
              (clean (cashpw-browser--sanitize-string url)))
    (let ((case-fold-search t))
      (when (string-match-p "\\`https?://" clean)
        (cashpw-browser--record-url clean)))))

(provide 'cashpw-browser)
;;; cashpw-browser.el ends here
