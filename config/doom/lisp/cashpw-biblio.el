;;; cashpw-biblio.el --- Bibliography helpers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: bib, tools, convenience
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Personal bibliography ingestion and formatting helpers:
;; - BibTeX author formatting (`cashpw-biblio-format-authors')
;; - BibTeX autokey generation, missing-field prompting, and entry cleanup
;; - Zotra YouTube redirector and EWW citation import (`cashpw-isbn')
;; - Google Books search to Zotra citation import

;;; Code:

(require 'bibtex)
(require 'cashpw-isbn)
(require 'iso8601)
(require 'subr-x)
(require 'url)
(require 'url-parse)
(require 'url-util)

(defvar eww-data)
(defvar url-http-end-of-headers)
(defvar url-http-response-status)

(declare-function zotra-add-entry "zotra"
                  (&optional url-or-search-string entry-format bibfile))

(defgroup cashpw-biblio nil
  "Bibliography ingestion and formatting utilities."
  :group 'bibtex
  :prefix "cashpw-biblio-")

(defcustom cashpw-biblio-google-books-api-key nil
  "Google Books API key string, 0-arg function returning one, or nil."
  :type '(choice (const :tag "Unauthenticated" nil)
                 string
                 function)
  :group 'cashpw-biblio)

(defconst cashpw-biblio--google-books-endpoint
  "https://www.googleapis.com/books/v1/volumes"
  "Google Books Volumes API v1 endpoint URL.")

(defconst cashpw-biblio--google-books-timeout 15
  "Timeout in seconds for synchronous Google Books API requests.")

(defconst cashpw-biblio--empty-required-field-regexp
  "^[ \t]*\\(\\(?:ALT\\)?[a-z][a-zA-Z0-9_-]*\\)[ \t]*=[ \t]*\\({}\\)[ \t]*,?[ \t]*$"
  "Regexp matching empty required or ALT BibTeX fields.")

;;;; Author formatting

(defun cashpw-biblio--outer-braced-p (str)
  "Return non-nil if STR is wrapped in a single balanced outer brace pair."
  (let ((len (length str)))
    (and (>= len 2)
         (= (aref str 0) ?{)
         (= (aref str (1- len)) ?})
         (let ((depth 0)
               (ok t)
               (i 0))
           (while (and ok (< i (1- len)))
             (pcase (aref str i)
               (?{ (setq depth (1+ depth)))
               (?} (setq depth (1- depth))))
             (when (<= depth 0)
               (setq ok nil))
             (setq i (1+ i)))
           ok))))

(defun cashpw-biblio--format-single-author (raw)
  "Format one BibTeX author RAW as \"First Last\"."
  (let ((author (string-clean-whitespace raw)))
    (cond
     ((string-empty-p author) "")
     ((cashpw-biblio--outer-braced-p author)
      (string-trim (substring author 1 -1)))
     ((string-search "," author)
      (let ((parts (split-string author "," t "[ \t\r\n]+")))
        (pcase (length parts)
          (0 "")
          (1 (car parts))
          (2 (concat (nth 1 parts) " " (nth 0 parts)))
          (_ (concat (car (last parts)) " " (car parts) ", "
                     (mapconcat #'identity (butlast (cdr parts)) ", "))))))
     (t author))))

(defun cashpw-biblio-format-authors (raw-authors &optional separator)
  "Format BibTeX RAW-AUTHORS from \"Last, First\" to \"First Last\".
Multiple authors separated by \"and\" are joined with SEPARATOR
\(default \", \").  Returns \"\" for nil or blank input."
  (if (not (stringp raw-authors))
      ""
    (let* ((case-fold-search t)
           (names (delete ""
                          (mapcar #'cashpw-biblio--format-single-author
                                  (split-string (string-trim raw-authors)
                                                "[ \t\r\n]+and[ \t\r\n]+" t)))))
      (mapconcat #'identity names (or separator ", ")))))

;;;; BibTeX autokey, required-field prompter, and cleanup

(defun cashpw-biblio-bibtex-autokey-get-year ()
  "Return year string for current entry obeying `bibtex-autokey-year-length'.
Falls back from `date' and `year' to `urldate'."
  (let* ((case-fold-search nil)
         (str (bibtex-autokey-get-field '("date" "year" "urldate")))
         (year (or (and (iso8601-valid-p str)
                        (let ((y (decoded-time-year (iso8601-parse str))))
                          (and y (number-to-string y))))
                   (and (string-match "\\([0-9]\\{4\\}\\)[^[:alnum:]]*\\'" str)
                        (match-string 1 str))
                   (user-error "Year or date field `%s' invalid" str))))
    (substring year (max 0 (- (length year) bibtex-autokey-year-length)))))

(defun cashpw-biblio--bibtex-read-and-set-required-fields ()
  "Prompt for empty required or ALT fields in the BibTeX entry at point."
  (let ((win (display-buffer-in-side-window (current-buffer)
                                            '((side . bottom)))))
    (unwind-protect
        (save-excursion
          (save-restriction
            (bibtex-narrow-to-entry)
            (bibtex-beginning-of-entry)
            (when (looking-at bibtex-entry-maybe-empty-head)
              (let ((indent-tabs-mode nil)
                    (tab-width 2))
                (bibtex-entry-update)
                (goto-char (point-min))
                (let ((has-author
                       (not (string-empty-p
                             (bibtex-autokey-get-field "author"))))
                      (has-editor
                       (not (string-empty-p
                             (bibtex-autokey-get-field "editor")))))
                  (while (let ((case-fold-search nil))
                           (re-search-forward
                            cashpw-biblio--empty-required-field-regexp nil t))
                    (let ((field (match-string-no-properties 1))
                          (val-beg (match-beginning 2))
                          (val-end (match-end 2)))
                      (unless (or (and (equal field "ALTeditor") has-author)
                                  (and (equal field "ALTauthor") has-editor))
                        (let ((new-value
                               (read-string
                                (format "%s (leave empty to skip): " field))))
                          (unless (string-empty-p new-value)
                            ;; Capture bounds before `read-string' because minibuffer
                            ;; hooks clobber global match data.
                            (delete-region val-beg val-end)
                            (goto-char val-beg)
                            (insert (format "{%s}" new-value))
                            (end-of-line)
                            (when (equal field "ALTauthor")
                              (setq has-author t))
                            (when (equal field "ALTeditor")
                              (setq has-editor t))))))))
                (bibtex-format-entry)))))
      (when (window-live-p win)
        (quit-restore-window win)))))

(defun cashpw-biblio-bibtex-generate-autokey ()
  "Generate a BibTeX autokey of the form `(authors|journal)_title_year'.
Prompts for missing required fields when called interactively and
both author/journal or year are missing."
  (let ((names (bibtex-autokey-get-names))
        (journal (bibtex-autokey-get-field
                  '("journaltitle" "journal")
                  bibtex-autokey-name-change-strings))
        (year (ignore-errors (cashpw-biblio-bibtex-autokey-get-year))))
    (when (and (not noninteractive)
               (or (and (string-empty-p names)
                        (string-empty-p journal))
                   (null year)))
      (cashpw-biblio--bibtex-read-and-set-required-fields)
      (setq names (bibtex-autokey-get-names)
            journal (bibtex-autokey-get-field
                     '("journaltitle" "journal")
                     bibtex-autokey-name-change-strings)
            year (ignore-errors (cashpw-biblio-bibtex-autokey-get-year))))
    (let* ((primary (if (not (string-empty-p names))
                        names
                      (mapconcat #'capitalize
                                 (split-string journal "[^A-Za-z0-9]+" t)
                                 "")))
           (title (bibtex-autokey-get-title))
           (parts (delete "" (delq nil (list primary title year))))
           (key (mapconcat #'identity parts "_")))
      (if bibtex-autokey-before-presentation-function
          (funcall bibtex-autokey-before-presentation-function key)
        key))))

;;;###autoload
(defun cashpw-biblio-bibtex-clean-entry ()
  "Clean the current BibTeX entry, regenerate its key, and untabify it."
  (interactive)
  (let ((indent-tabs-mode nil)
        (tab-width 2))
    (bibtex-clean-entry t)
    (save-excursion
      (save-restriction
        (bibtex-narrow-to-entry)
        (untabify (point-min) (point-max))))))

;;;; Zotra redirector and EWW entrypoint

(defun cashpw-biblio--host-matches-p (url domain)
  "Return non-nil if URL has host DOMAIN or a subdomain of DOMAIN."
  (when (and (stringp url) (not (string-empty-p url)))
    (when-let* ((host (url-host (url-generic-parse-url url))))
      (let ((down (downcase host)))
        (or (string= down domain)
            (string-suffix-p (concat "." domain) down))))))

(defun cashpw-biblio-zotra-redirect-youtube (url)
  "Unwrap YouTube `supported_browsers' redirect URLs, else return URL."
  (if (not (cashpw-biblio--host-matches-p url "youtube.com"))
      url
    (let* ((parsed (url-generic-parse-url url))
           (path-and-query (url-path-and-query parsed))
           (path (car path-and-query))
           (query (cdr path-and-query)))
      (if (and (equal path "/supported_browsers")
               (stringp query))
          (let ((next (cadr (assoc "next_url" (url-parse-query-string query)))))
            (if (and (stringp next) (not (string-empty-p next)))
                (url-expand-file-name next url)
              url))
        url))))

;;;###autoload
(defun cashpw-biblio-zotra-add-entry-from-eww ()
  "Add a bibliography entry for the current EWW page via Zotra.
On `isbnsearch.org' pages, prompts to select an ISBN from the buffer."
  (interactive)
  (let ((url (plist-get (bound-and-true-p eww-data) :url)))
    (unless (and (stringp url) (not (string-empty-p url)))
      (user-error "Current buffer has no EWW URL"))
    (require 'zotra)
    (if (cashpw-biblio--host-matches-p url "isbnsearch.org")
        (zotra-add-entry (cashpw-isbn-select-from-buffer))
      (zotra-add-entry url))))

;;;; Google Books search -> Zotra importer

(defun cashpw-biblio--resolve-api-key ()
  "Resolve `cashpw-biblio-google-books-api-key' into a non-empty string or nil."
  (let ((key (if (functionp cashpw-biblio-google-books-api-key)
                 (funcall cashpw-biblio-google-books-api-key)
               cashpw-biblio-google-books-api-key)))
    (when (stringp key)
      (let ((trimmed (string-trim key)))
        (unless (string-empty-p trimmed)
          trimmed)))))

(defun cashpw-biblio--google-books-url (query)
  "Build Google Books volumes query URL for QUERY."
  (concat cashpw-biblio--google-books-endpoint
          "?q=" (url-hexify-string query)
          "&orderBy=relevance&maxResults=40"))

(defun cashpw-biblio--google-books-parse-response (buf)
  "Parse HTTP status and UTF-8 JSON response from `url-retrieve' buffer BUF."
  (with-current-buffer buf
    (let* ((status (bound-and-true-p url-http-response-status))
           (ok (and (integerp status) (<= 200 status 299)))
           (header-end (bound-and-true-p url-http-end-of-headers)))
      (unless (and (integerp header-end) (<= header-end (point-max)))
        (user-error "Google Books returned an incomplete HTTP response"))
      (let* ((body (decode-coding-string
                    (buffer-substring-no-properties header-end (point-max))
                    'utf-8))
             (data (condition-case err
                       (json-parse-string body
                                          :object-type 'alist
                                          :array-type 'list
                                          :null-object nil
                                          :false-object nil)
                     (error
                      (when ok
                        (user-error "Google Books returned invalid JSON: %s"
                                    (error-message-string err)))))))
        (unless ok
          (let ((api-msg (alist-get 'message (alist-get 'error data))))
            (user-error "Google Books HTTP %s%s"
                        (or status "error")
                        (if (stringp api-msg)
                            (format ": %s" api-msg)
                          ""))))
        data))))

(defun cashpw-biblio--google-books-fetch (query)
  "Fetch Google Books volumes JSON alist for QUERY synchronously."
  (let* ((url (cashpw-biblio--google-books-url query))
         (api-key (cashpw-biblio--resolve-api-key))
         (url-request-extra-headers
          (append url-request-extra-headers
                  (when api-key
                    (list (cons "X-Goog-Api-Key" api-key)))))
         (buf (url-retrieve-synchronously
               url t t cashpw-biblio--google-books-timeout)))
    (unless (buffer-live-p buf)
      (user-error "Google Books request timed out or failed"))
    (unwind-protect
        (cashpw-biblio--google-books-parse-response buf)
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun cashpw-biblio--google-books-extract-isbns (volume-info)
  "Extract canonical ISBNs from Google Books VOLUME-INFO, ISBN-13s first."
  (let ((seen (make-hash-table :test #'equal))
        (isbn-13s nil)
        (isbn-10s nil))
    (dolist (entry (alist-get 'industryIdentifiers volume-info))
      (let ((type (alist-get 'type entry))
            (ident (alist-get 'identifier entry)))
        (when (and (stringp type)
                   (string-prefix-p "ISBN_" type))
          (when-let* ((norm (cashpw-isbn-normalize ident)))
            (unless (gethash norm seen)
              (puthash norm t seen)
              (if (= (length norm) 13)
                  (push norm isbn-13s)
                (push norm isbn-10s)))))))
    (nconc (nreverse isbn-13s) (nreverse isbn-10s))))

(defun cashpw-biblio--fit-column (str width)
  "Normalize whitespace in STR and fit it to display WIDTH."
  (truncate-string-to-width (string-clean-whitespace (or str ""))
                            width 0 ?\s "…"))

(defun cashpw-biblio--google-books-candidates (data)
  "Build alist of `(DISPLAY . ISBNS)' candidates from Google Books DATA."
  (let ((seen-primary (make-hash-table :test #'equal))
        (candidates nil))
    (dolist (item (alist-get 'items data))
      (when-let* ((volume-info (alist-get 'volumeInfo item))
                  (isbns (cashpw-biblio--google-books-extract-isbns volume-info))
                  (primary (car isbns)))
        (unless (gethash primary seen-primary)
          (puthash primary t seen-primary)
          (let* ((title (cashpw-biblio--fit-column
                         (alist-get 'title volume-info) 60))
                 (authors (cashpw-biblio--fit-column
                           (mapconcat #'identity
                                      (alist-get 'authors volume-info)
                                      ", ")
                           28))
                 (description (cashpw-biblio--fit-column
                               (alist-get 'description volume-info) 30))
                 (display (format "%s  %s  %s  [%s]"
                                  title authors description primary)))
            (push (cons display isbns) candidates)))))
    (nreverse candidates)))

(defun cashpw-biblio--ordered-collection (candidates)
  "Return a completion table for CANDIDATES preserving their order."
  (lambda (string pred action)
    (if (eq action 'metadata)
        '(metadata (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action candidates string pred))))

;;;###autoload
(defun cashpw-biblio-google-books-add-citation (query)
  "Search Google Books for QUERY, select a volume, and import via Zotra."
  (interactive "MQuery: ")
  (let ((trimmed (string-trim (or query ""))))
    (when (string-empty-p trimmed)
      (user-error "Query must not be empty"))
    (let* ((data (cashpw-biblio--google-books-fetch trimmed))
           (candidates (cashpw-biblio--google-books-candidates data)))
      (unless candidates
        (user-error "No Google Books volumes with ISBNs found for %S" trimmed))
      (let* ((choice (completing-read
                      "Volume: "
                      (cashpw-biblio--ordered-collection candidates)
                      nil t nil t (caar candidates)))
             (isbns (cdr (assoc choice candidates)))
             (remaining isbns)
             (added-key nil)
             (last-err nil))
        (require 'zotra)
        (while (and remaining (not added-key))
          (condition-case err
              (setq added-key (zotra-add-entry (pop remaining)))
            (error
             (setq last-err (error-message-string err)))))
        (or added-key
            (user-error "Failed to add citation for ISBNs %s%s"
                        (mapconcat #'identity isbns ", ")
                        (if last-err (format " (%s)" last-err) "")))))))

(provide 'cashpw-biblio)
;;; cashpw-biblio.el ends here
