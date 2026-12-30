;;; cashpw-org-todo-meta.el --- Transient TODO metadata checklist for Org -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: outlines, convenience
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

;; Transient checklist popup for inspecting and editing the five core
;; Org TODO metadata fields (Priority, Effort, Category, Schedule, and
;; Deadline) in one place.
;;
;; - Invoke `cashpw-org-todo-meta' interactively on any Org heading
;;   (bound to `SPC m M') or programmatically with a target marker from
;;   `org-capture' `:after-finalize'.
;; - Missing Effort and Category fields are highlighted with `warning'
;;   face so nothing is forgotten, while optional Schedule and Deadline
;;   fields stay unobtrusive until set.
;; - Edit any field with a single lowercase key (`p', `e', `c', `s', `d'),
;;   clear any field with its uppercase counterpart (`P', `E', `C', `S',
;;   `D'), press `RET' to write only modified fields back to the heading
;;   (preserving untouched repeaters, delays, and inherited categories),
;;   or press `q' / `C-g' to cancel with zero mutations.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'org)
(require 'org-duration)
(require 'subr-x)
(require 'transient)

;;; Internal state

(cl-defstruct (cashpw-org-todo-meta--state
               (:constructor cashpw-org-todo-meta--make-state)
               (:copier nil)
               (:predicate nil))
  marker
  heading
  categories
  effort-allowed
  priority
  priority-defaulted-p
  effort
  category
  scheduled
  deadline
  dirty)

;;; Pure formatting and parsing helpers

(defun cashpw-org-todo-meta--priority-range-label ()
  "Return a human-readable label for the active Org priority range."
  (format "%s-%s"
          (org-priority-to-string org-priority-highest)
          (org-priority-to-string org-priority-lowest)))

(defun cashpw-org-todo-meta--parse-priority (input)
  "Parse priority INPUT into an Org priority integer, or nil if blank.
Supports both numeric (for example 0-4) and alphabetic (for
example A-C) priority scales according to `org-priority-highest'
and `org-priority-lowest'.  Signal `user-error' on invalid input."
  (let ((trimmed (string-trim input)))
    (unless (string-empty-p trimmed)
      (let ((val (if (org-priority-number-p org-priority-highest)
                     (when (string-match-p "\\`[0-9]+\\'" trimmed)
                       (string-to-number trimmed))
                   (when (string-match-p "\\`[A-Za-z]\\'" trimmed)
                     (string-to-char (upcase trimmed))))))
        (unless (and val (org-priority-valid-value-p val))
          (user-error "Priority must be between %s"
                      (cashpw-org-todo-meta--priority-range-label)))
        val))))

(defun cashpw-org-todo-meta--format-row (label value &optional required-p suffix)
  "Format LABEL and VALUE for a transient checklist row.
When VALUE is nil, display \"(missing)\" in `warning' face if
REQUIRED-P is non-nil, otherwise \"(none)\" in `shadow' face.
Optional SUFFIX is appended in `shadow' face when VALUE is non-nil."
  (let ((rendered
         (cond
          (value
           (concat (propertize value 'face 'transient-value)
                   (if suffix (propertize suffix 'face 'shadow) "")))
          (required-p
           (propertize "(missing)" 'face 'warning))
          (t
           (propertize "(none)" 'face 'shadow)))))
    (format "%-9s %s" label rendered)))

(defun cashpw-org-todo-meta--format-priority (value &optional defaulted-p)
  "Format priority VALUE for display in the transient menu.
When DEFAULTED-P is non-nil, append a \" (default)\" hint."
  (cashpw-org-todo-meta--format-row
   "Priority"
   (when value (format "[#%s]" (org-priority-to-string value)))
   nil
   (when (and value defaulted-p) " (default)")))

(defun cashpw-org-todo-meta--format-header (heading)
  "Format Org HEADING for the transient header line."
  (format "TODO Metadata: %s"
          (truncate-string-to-width
           (org-link-display-format (or heading ""))
           60 nil nil t)))

;;; Org heading snapshot and apply core

(defun cashpw-org-todo-meta--explicit-priority ()
  "Return the explicit priority integer on the current heading, or nil.
Unlike `(org-entry-get nil \"PRIORITY\")', this does not fall
back to `org-priority-default'."
  (nth 3 (org-heading-components)))

(defun cashpw-org-todo-meta--read-heading (&optional marker)
  "Snapshot TODO metadata for the Org heading at MARKER or point."
  (when (and marker (not (and (markerp marker) (marker-buffer marker))))
    (user-error "Target Org heading marker is no longer live"))
  (org-with-point-at (or marker (point))
    (unless (derived-mode-p 'org-mode)
      (user-error "Target buffer is not in Org mode"))
    (when (org-before-first-heading-p)
      (user-error "Point is not on an Org heading"))
    (org-back-to-heading t)
    (let* ((heading (org-get-heading t t t t))
           (explicit-priority (cashpw-org-todo-meta--explicit-priority))
           (priority (or explicit-priority org-priority-default))
           (priority-defaulted-p (null explicit-priority))
           (raw-effort (org-entry-get nil org-effort-property))
           (effort (and raw-effort
                        (let ((trimmed (string-trim raw-effort)))
                          (unless (string-empty-p trimmed) trimmed))))
           (effort-allowed
            (cl-remove-if
             (lambda (val)
               (or (not (stringp val)) (string-equal val ":ETC")))
             (org-property-get-allowed-values nil org-effort-property)))
           (raw-cat (org-get-category))
           (base-file (org-with-base-buffer nil buffer-file-name))
           (category
            (when (and raw-cat
                       (not (string-empty-p raw-cat))
                       (not (member raw-cat '("???" "Uncategorized")))
                       (not (and base-file
                                 (string-equal (file-name-base base-file)
                                               raw-cat))))
              raw-cat))
           (categories (org-property-values "CATEGORY"))
           (scheduled (org-entry-get nil "SCHEDULED"))
           (deadline (org-entry-get nil "DEADLINE")))
      (cashpw-org-todo-meta--make-state
       :marker (copy-marker (point))
       :heading heading
       :categories categories
       :effort-allowed effort-allowed
       :priority priority
       :priority-defaulted-p priority-defaulted-p
       :effort effort
       :category category
       :scheduled scheduled
       :deadline deadline
       :dirty (when priority-defaulted-p (list 'priority))))))

(defun cashpw-org-todo-meta--apply-state (state)
  "Write modified metadata fields in STATE back to its Org heading."
  (let ((marker (cashpw-org-todo-meta--state-marker state))
        (dirty (cashpw-org-todo-meta--state-dirty state)))
    (unless (and (markerp marker) (marker-buffer marker))
      (user-error "Target Org heading buffer is no longer live"))
    (when dirty
      (let ((org-loop-over-headlines-in-active-region nil))
        (org-with-point-at marker
          (org-back-to-heading t)
          (when (memq 'priority dirty)
            (if-let* ((priority (cashpw-org-todo-meta--state-priority state)))
                (org-priority priority)
              (when (cashpw-org-todo-meta--explicit-priority)
                (org-priority 'remove))))
          (when (memq 'effort dirty)
            (if-let* ((effort (cashpw-org-todo-meta--state-effort state)))
                (org-set-effort nil effort)
              (org-delete-property org-effort-property)))
          (when (memq 'category dirty)
            (if-let* ((category (cashpw-org-todo-meta--state-category state)))
                (org-set-property "CATEGORY" category)
              (org-delete-property "CATEGORY")))
          (when (memq 'scheduled dirty)
            (if-let* ((scheduled (cashpw-org-todo-meta--state-scheduled state)))
                (org-schedule nil scheduled)
              (org-schedule '(4))))
          (when (memq 'deadline dirty)
            (if-let* ((deadline (cashpw-org-todo-meta--state-deadline state)))
                (org-deadline nil deadline)
              (org-deadline '(4)))))))))

;;; Interactive field readers and state mutators

(defun cashpw-org-todo-meta--mark-dirty (state field)
  "Record FIELD as modified in STATE."
  (cl-pushnew field (cashpw-org-todo-meta--state-dirty state)))

(defun cashpw-org-todo-meta--free-marker (state)
  "Release the copied marker held by STATE, if any."
  (when-let* ((marker (cashpw-org-todo-meta--state-marker state)))
    (when (markerp marker)
      (set-marker marker nil))
    (setf (cashpw-org-todo-meta--state-marker state) nil)))

(defun cashpw-org-todo-meta--read-date (prompt current)
  "Read an Org date string with PROMPT, preserving time and range.
CURRENT is an existing timestamp string used as the default date,
or nil.  Return the date string, or nil if the user quits."
  (let ((default-time (and current
                           (ignore-errors (org-time-string-to-time current)))))
    (condition-case nil
        (dlet ((org-time-was-given nil)
               (org-end-time-was-given nil))
          (let ((date (org-read-date nil nil nil prompt default-time)))
            (if org-end-time-was-given
                (concat date "-" org-end-time-was-given)
              date)))
      (quit nil))))

(defun cashpw-org-todo-meta--clear-field (field)
  "Clear FIELD in the active transient state."
  (when-let* ((state (transient-scope)))
    (pcase field
      ('priority
       (setf (cashpw-org-todo-meta--state-priority state) nil
             (cashpw-org-todo-meta--state-priority-defaulted-p state) nil))
      ('effort
       (setf (cashpw-org-todo-meta--state-effort state) nil))
      ('category
       (setf (cashpw-org-todo-meta--state-category state) nil))
      ('scheduled
       (setf (cashpw-org-todo-meta--state-scheduled state) nil))
      ('deadline
       (setf (cashpw-org-todo-meta--state-deadline state) nil)))
    (cashpw-org-todo-meta--mark-dirty state field)))

(transient-define-suffix cashpw-org-todo-meta--set-priority ()
  "Prompt for a new priority value."
  :transient t
  :description
  (lambda ()
    (let ((state (transient-scope)))
      (cashpw-org-todo-meta--format-priority
       (and state (cashpw-org-todo-meta--state-priority state))
       (and state (cashpw-org-todo-meta--state-priority-defaulted-p state)))))
  (interactive)
  (when-let* ((state (transient-scope)))
    (let* ((current (cashpw-org-todo-meta--state-priority state))
           (default-str (and current (org-priority-to-string current)))
           (range (cashpw-org-todo-meta--priority-range-label))
           (prompt (if default-str
                       (format "Priority (%s, default %s): " range default-str)
                     (format "Priority (%s): " range)))
           (input (condition-case nil
                      (read-string prompt nil nil default-str)
                    (quit nil))))
      (when input
        (let ((parsed (cashpw-org-todo-meta--parse-priority input)))
          (setf (cashpw-org-todo-meta--state-priority state) parsed
                (cashpw-org-todo-meta--state-priority-defaulted-p state) nil)
          (cashpw-org-todo-meta--mark-dirty state 'priority))))))

(transient-define-suffix cashpw-org-todo-meta--set-effort ()
  "Prompt for a new effort estimate."
  :transient t
  :description
  (lambda ()
    (let ((state (transient-scope)))
      (cashpw-org-todo-meta--format-row
       "Effort"
       (and state (cashpw-org-todo-meta--state-effort state))
       t)))
  (interactive)
  (when-let* ((state (transient-scope)))
    (let* ((current (cashpw-org-todo-meta--state-effort state))
           (allowed (cashpw-org-todo-meta--state-effort-allowed state))
           (prompt (if current
                       (format "Effort (default %s): " current)
                     "Effort (e.g. 0:15): "))
           (input (condition-case nil
                      (if allowed
                          (completing-read prompt allowed nil nil nil nil current)
                        (read-string prompt nil nil current))
                    (quit nil))))
      (when input
        (let ((trimmed (string-trim input)))
          (if (string-empty-p trimmed)
              (setf (cashpw-org-todo-meta--state-effort state) nil)
            (unless (org-duration-p trimmed)
              (user-error "Invalid Org duration: %s" trimmed))
            (setf (cashpw-org-todo-meta--state-effort state) trimmed))
          (cashpw-org-todo-meta--mark-dirty state 'effort))))))

(transient-define-suffix cashpw-org-todo-meta--set-category ()
  "Prompt for a new category."
  :transient t
  :description
  (lambda ()
    (let ((state (transient-scope)))
      (cashpw-org-todo-meta--format-row
       "Category"
       (and state (cashpw-org-todo-meta--state-category state))
       t)))
  (interactive)
  (when-let* ((state (transient-scope)))
    (let* ((current (cashpw-org-todo-meta--state-category state))
           (categories (cashpw-org-todo-meta--state-categories state))
           (prompt (if current
                       (format "Category (default %s): " current)
                     "Category: "))
           (input (condition-case nil
                      (completing-read prompt categories nil
                                       (and categories t) nil nil current)
                    (quit nil))))
      (when input
        (let ((trimmed (string-trim input)))
          (unless (string-empty-p trimmed)
            (setf (cashpw-org-todo-meta--state-category state) trimmed)
            (cashpw-org-todo-meta--mark-dirty state 'category)))))))

(transient-define-suffix cashpw-org-todo-meta--set-scheduled ()
  "Prompt for a new SCHEDULED timestamp."
  :transient t
  :description
  (lambda ()
    (let ((state (transient-scope)))
      (cashpw-org-todo-meta--format-row
       "Schedule"
       (and state (cashpw-org-todo-meta--state-scheduled state)))))
  (interactive)
  (when-let* ((state (transient-scope))
              (date (cashpw-org-todo-meta--read-date
                     "Schedule: "
                     (cashpw-org-todo-meta--state-scheduled state))))
    (setf (cashpw-org-todo-meta--state-scheduled state) date)
    (cashpw-org-todo-meta--mark-dirty state 'scheduled)))

(transient-define-suffix cashpw-org-todo-meta--set-deadline ()
  "Prompt for a new DEADLINE timestamp."
  :transient t
  :description
  (lambda ()
    (let ((state (transient-scope)))
      (cashpw-org-todo-meta--format-row
       "Deadline"
       (and state (cashpw-org-todo-meta--state-deadline state)))))
  (interactive)
  (when-let* ((state (transient-scope))
              (date (cashpw-org-todo-meta--read-date
                     "Deadline: "
                     (cashpw-org-todo-meta--state-deadline state))))
    (setf (cashpw-org-todo-meta--state-deadline state) date)
    (cashpw-org-todo-meta--mark-dirty state 'deadline)))

(transient-define-suffix cashpw-org-todo-meta--clear-priority ()
  "Clear priority."
  :transient t
  (interactive)
  (cashpw-org-todo-meta--clear-field 'priority))

(transient-define-suffix cashpw-org-todo-meta--clear-effort ()
  "Clear effort."
  :transient t
  (interactive)
  (cashpw-org-todo-meta--clear-field 'effort))

(transient-define-suffix cashpw-org-todo-meta--clear-category ()
  "Clear category."
  :transient t
  (interactive)
  (cashpw-org-todo-meta--clear-field 'category))

(transient-define-suffix cashpw-org-todo-meta--clear-scheduled ()
  "Clear schedule."
  :transient t
  (interactive)
  (cashpw-org-todo-meta--clear-field 'scheduled))

(transient-define-suffix cashpw-org-todo-meta--clear-deadline ()
  "Clear deadline."
  :transient t
  (interactive)
  (cashpw-org-todo-meta--clear-field 'deadline))

(transient-define-suffix cashpw-org-todo-meta--apply ()
  "Apply modified metadata fields to the target Org heading and exit."
  :transient nil
  (interactive)
  (when-let* ((state (transient-scope)))
    (unwind-protect
        (cashpw-org-todo-meta--apply-state state)
      (cashpw-org-todo-meta--free-marker state))))

;;; Transient menu and public entry point

(transient-define-prefix cashpw-org-todo-meta--menu ()
  "Internal transient prefix for `cashpw-org-todo-meta'."
  :refresh-suffixes t
  [:description
   (lambda ()
     (let ((state (transient-scope)))
       (cashpw-org-todo-meta--format-header
        (and state (cashpw-org-todo-meta--state-heading state)))))
   ["Fields"
    ("p" cashpw-org-todo-meta--set-priority)
    ("e" cashpw-org-todo-meta--set-effort)
    ("c" cashpw-org-todo-meta--set-category)
    ("s" cashpw-org-todo-meta--set-scheduled)
    ("d" cashpw-org-todo-meta--set-deadline)]
   ["Clear"
    ("P" "Clear priority" cashpw-org-todo-meta--clear-priority)
    ("E" "Clear effort" cashpw-org-todo-meta--clear-effort)
    ("C" "Clear category" cashpw-org-todo-meta--clear-category)
    ("S" "Clear schedule" cashpw-org-todo-meta--clear-scheduled)
    ("D" "Clear deadline" cashpw-org-todo-meta--clear-deadline)]]
  ["Actions"
   :class transient-row
   ("RET" "Apply" cashpw-org-todo-meta--apply)
   ("q" "Cancel" transient-quit-one)])

;;;###autoload
(defun cashpw-org-todo-meta (&optional marker)
  "Open a transient checklist to edit Org TODO metadata.
When MARKER is non-nil, target the Org heading at MARKER;
otherwise target the Org heading at point."
  (interactive)
  (let* ((state (cashpw-org-todo-meta--read-heading marker))
         (cleanup nil)
         (started nil))
    (setq cleanup
          (lambda ()
            (unless (or (and transient--prefix
                             (eq (oref transient--prefix scope) state))
                        (cl-some
                         (lambda (entry)
                           (eq (plist-get (nthcdr 3 entry) :scope) state))
                         transient--stack))
              (cashpw-org-todo-meta--free-marker state)
              (remove-hook 'transient-exit-hook cleanup))))
    (add-hook 'transient-exit-hook cleanup)
    (unwind-protect
        (progn
          (transient-setup 'cashpw-org-todo-meta--menu nil nil :scope state)
          (setq started t))
      (unless started
        (remove-hook 'transient-exit-hook cleanup)
        (cashpw-org-todo-meta--free-marker state)))))

(provide 'cashpw-org-todo-meta)
;;; cashpw-org-todo-meta.el ends here
