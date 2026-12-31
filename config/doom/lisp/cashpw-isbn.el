;;; cashpw-isbn.el --- ISBN validation and buffer extraction -*- lexical-binding: t; -*-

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

;; Zero-dependency ISO 2108 ISBN-10 and ISBN-13 normalization, validation,
;; single-pass buffer extraction, and order-preserving completion selection.
;;
;; Public API:
;; - `cashpw-isbn-normalize'
;; - `cashpw-isbn-10-p'
;; - `cashpw-isbn-13-p'
;; - `cashpw-isbn-p'
;; - `cashpw-isbn-in-buffer'
;; - `cashpw-isbn-select-from-buffer'

;;; Code:

;; Bare 10 chars or 4 hyphen/space-separated groups ending in a 1-char check
;; digit (G-R-P-C), rejecting 3-3-4 phone numbers such as 415-555-0199.
(defconst cashpw-isbn--10-regexp
  (concat "\\`\\(?:"
          "[0-9]\\{9\\}[0-9Xx]"
          "\\|[0-9]+-[0-9]+-[0-9]+-[0-9Xx]"
          "\\|[0-9]+ [0-9]+ [0-9]+ [0-9Xx]"
          "\\)\\'")
  "Regexp matching structural ISBN-10 forms before length and checksum checks.")

;; Bare 13 digits, 1-3 separators after an intact 978/979 prefix, or 4
;; separators with an intact prefix and 1-digit check group.
(defconst cashpw-isbn--13-regexp
  (concat "\\`97[89]\\(?:"
          "[0-9]\\{10\\}"
          "\\|\\(?:-[0-9]+\\)\\{1,3\\}"
          "\\|\\(?:-[0-9]+\\)\\{3\\}-[0-9]"
          "\\|\\(?: [0-9]+\\)\\{1,3\\}"
          "\\|\\(?: [0-9]+\\)\\{3\\} [0-9]"
          "\\)\\'")
  "Regexp matching structural ISBN-13 forms before length and checksum checks.")

(defconst cashpw-isbn--token-regexp
  "[0-9]+\\(?:-[0-9]+\\)*\\(?:-?[Xx]\\)?"
  "Regexp matching bare and hyphenated ISBN candidate tokens in buffers.")

(defun cashpw-isbn--checksum-10-p (digits)
  "Return non-nil if 10-character canonical DIGITS passes the ISBN-10 checksum."
  (let ((sum 0))
    (dotimes (i 10)
      (let* ((ch (aref digits i))
             (val (if (= ch ?X) 10 (- ch ?0))))
        (setq sum (+ sum (* (- 10 i) val)))))
    (= 0 (mod sum 11))))

(defun cashpw-isbn--checksum-13-p (digits)
  "Return non-nil if 13-character canonical DIGITS passes the ISBN-13 checksum."
  (let ((sum 0))
    (dotimes (i 13)
      (let ((val (- (aref digits i) ?0)))
        (setq sum (+ sum (if (= 0 (mod i 2)) val (* 3 val))))))
    (= 0 (mod sum 10))))

(defun cashpw-isbn--ascii-alnum-p (ch)
  "Return non-nil if character CH is an ASCII digit or letter."
  (and ch
       (or (<= ?0 ch ?9)
           (<= ?A ch ?Z)
           (<= ?a ch ?z))))

(defun cashpw-isbn--boundary-p (beg end)
  "Return non-nil if span BEG..END sits on valid non-alphanumeric boundaries.
Rejects adjacent ASCII alphanumerics or a single hyphen (not `--'),
preventing substring matches inside UUIDs, negative values, or longer
hyphenated identifiers."
  (let ((before (char-before beg))
        (after (char-after end)))
    (and (not (cashpw-isbn--ascii-alnum-p before))
         (not (and (eq before ?-)
                   (not (eq (char-before (1- beg)) ?-))))
         (not (cashpw-isbn--ascii-alnum-p after))
         (not (and (eq after ?-)
                   (not (eq (char-after (1+ end)) ?-)))))))

(defun cashpw-isbn-normalize (value)
  "Return canonical uppercase ISBN digits for VALUE, or nil if invalid.
Strips hyphens and spaces from valid ISBN-10 or ISBN-13 strings and
uppercases an ISBN-10 `x' check digit.  Returns nil for non-strings."
  (when (stringp value)
    (let ((case-fold-search nil))
      (cond
       ((string-match-p cashpw-isbn--13-regexp value)
        (let ((digits (string-replace " " "" (string-replace "-" "" value))))
          ;; ISO 2108 / ISO 10957 reserve 979-0 exclusively for ISMN.
          (when (and (= (length digits) 13)
                     (not (string-prefix-p "9790" digits))
                     (cashpw-isbn--checksum-13-p digits))
            digits)))
       ((string-match-p cashpw-isbn--10-regexp value)
        (let ((digits (upcase
                       (string-replace " " "" (string-replace "-" "" value)))))
          (when (and (= (length digits) 10)
                     (cashpw-isbn--checksum-10-p digits))
            digits)))))))

(defun cashpw-isbn-10-p (value)
  "Return non-nil if VALUE is a valid ISBN-10 string.
Returns nil for non-strings."
  (let ((norm (cashpw-isbn-normalize value)))
    (and norm (= (length norm) 10))))

(defun cashpw-isbn-13-p (value)
  "Return non-nil if VALUE is a valid ISBN-13 string.
Returns nil for non-strings."
  (let ((norm (cashpw-isbn-normalize value)))
    (and norm (= (length norm) 13))))

(defun cashpw-isbn-p (value)
  "Return non-nil if VALUE is a valid ISBN-10 or ISBN-13 string.
Returns nil for non-strings."
  (not (null (cashpw-isbn-normalize value))))

(defun cashpw-isbn-in-buffer (&optional buffer)
  "Return all valid bare or hyphenated ISBNs in BUFFER in buffer order.
Defaults to the current buffer and respects active narrowing.  Each
element is the matched text stripped of text properties."
  (with-current-buffer (or buffer (current-buffer))
    (save-match-data
      (save-excursion
        (let ((case-fold-search nil)
              (matches nil))
          (goto-char (point-min))
          (while (re-search-forward cashpw-isbn--token-regexp nil t)
            (let ((beg (match-beginning 0))
                  (end (match-end 0)))
              (when (cashpw-isbn--boundary-p beg end)
                (let ((token (match-string-no-properties 0)))
                  (when (cashpw-isbn-normalize token)
                    (push token matches))))))
          (nreverse matches))))))

(defun cashpw-isbn--prepare-candidates (raw-isbns)
  "Normalize, deduplicate, and order RAW-ISBNS with ISBN-13s ahead of ISBN-10s."
  (let ((seen (make-hash-table :test #'equal))
        (isbn-13s nil)
        (isbn-10s nil))
    (dolist (raw raw-isbns)
      (when-let* ((norm (cashpw-isbn-normalize raw)))
        (unless (gethash norm seen)
          (puthash norm t seen)
          (if (= (length norm) 13)
              (push norm isbn-13s)
            (push norm isbn-10s)))))
    (nconc (nreverse isbn-13s) (nreverse isbn-10s))))

(defun cashpw-isbn--ordered-collection (candidates)
  "Return a completion table for CANDIDATES preserving their order."
  (lambda (string pred action)
    (if (eq action 'metadata)
        '(metadata (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action candidates string pred))))

(defun cashpw-isbn-select-from-buffer (&optional buffer)
  "Prompt to select an ISBN found in BUFFER and return its canonical form.
Defaults to the current buffer.  Deduplicates candidates, presents
ISBN-13s ahead of ISBN-10s while preserving buffer order within each
group, and signals a `user-error' when no valid ISBN is present."
  (let ((candidates (cashpw-isbn--prepare-candidates
                     (cashpw-isbn-in-buffer buffer))))
    (unless candidates
      (user-error "No ISBN found in current buffer"))
    (completing-read "ISBN: "
                     (cashpw-isbn--ordered-collection candidates)
                     nil t nil t (car candidates))))

(provide 'cashpw-isbn)
;;; cashpw-isbn.el ends here
