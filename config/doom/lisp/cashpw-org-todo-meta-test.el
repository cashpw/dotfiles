;;; cashpw-org-todo-meta-test.el --- Tests for cashpw-org-todo-meta -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ERT test suite for `cashpw-org-todo-meta'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'org)
(require 'transient)
(require 'cashpw-org-todo-meta)

;;; Pure formatting and parsing tests

(ert-deftest cashpw-org-todo-meta-test-parse-priority-numeric ()
  "Numeric priority scale accepts 0..4, trims whitespace, and rejects invalid."
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4))
    (should (eql (cashpw-org-todo-meta--parse-priority "0") 0))
    (should (eql (cashpw-org-todo-meta--parse-priority " 2 ") 2))
    (should (eql (cashpw-org-todo-meta--parse-priority "4") 4))
    (should-not (cashpw-org-todo-meta--parse-priority ""))
    (should-not (cashpw-org-todo-meta--parse-priority "   "))
    (should-error (cashpw-org-todo-meta--parse-priority "5") :type 'user-error)
    (should-error (cashpw-org-todo-meta--parse-priority "-1") :type 'user-error)
    (should-error (cashpw-org-todo-meta--parse-priority "1.5") :type 'user-error)
    (should-error (cashpw-org-todo-meta--parse-priority "1foo") :type 'user-error)
    (should-error (cashpw-org-todo-meta--parse-priority "A") :type 'user-error)))

(ert-deftest cashpw-org-todo-meta-test-parse-priority-alphabetic ()
  "Alphabetic priority scale accepts A..C (case-insensitive) and rejects invalid."
  (let ((org-priority-highest ?A)
        (org-priority-default ?B)
        (org-priority-lowest ?C))
    (should (eql (cashpw-org-todo-meta--parse-priority "A") ?A))
    (should (eql (cashpw-org-todo-meta--parse-priority "b") ?B))
    (should (eql (cashpw-org-todo-meta--parse-priority " c ") ?C))
    (should-not (cashpw-org-todo-meta--parse-priority ""))
    (should-error (cashpw-org-todo-meta--parse-priority "D") :type 'user-error)
    (should-error (cashpw-org-todo-meta--parse-priority "AB") :type 'user-error)
    (should-error (cashpw-org-todo-meta--parse-priority "1") :type 'user-error)))

(ert-deftest cashpw-org-todo-meta-test-format-rows-and-header ()
  "Row formatting distinguishes set, required missing, optional none, and default."
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4))
    (let ((missing (cashpw-org-todo-meta--format-row "Effort" nil t))
          (none (cashpw-org-todo-meta--format-row "Schedule" nil nil))
          (set-val (cashpw-org-todo-meta--format-row "Effort" "0:15" t))
          (default-prio (cashpw-org-todo-meta--format-priority 2 t))
          (explicit-prio (cashpw-org-todo-meta--format-priority 1 nil)))
      (should (string-match-p "(missing)" missing))
      (should (eq (get-text-property (string-match "(missing)" missing) 'face missing)
                  'warning))
      (should (string-match-p "(none)" none))
      (should (eq (get-text-property (string-match "(none)" none) 'face none)
                  'shadow))
      (should (string-match-p "0:15" set-val))
      (should (eq (get-text-property (string-match "0:15" set-val) 'face set-val)
                  'transient-value))
      (should (string-match-p "\\[#2\\] (default)" default-prio))
      (should (string-match-p "\\[#1\\]" explicit-prio))
      (should-not (string-match-p "(default)" explicit-prio)))
    (let ((hdr (cashpw-org-todo-meta--format-header
                "Read [[https://example.com/very/long/url][this long article]] about Emacs Org mode metadata workflows")))
      (should-not (string-match-p "https://" hdr))
      (should (string-match-p "this long article" hdr))
      (should (<= (string-width hdr) (+ (length "TODO Metadata: ") 60))))))

;;; Snapshot and apply tests

(ert-deftest cashpw-org-todo-meta-test-explicit-priority-ignores-title-text ()
  "Explicit priority ignores `[#1]' or lowercase `[#a]' inside heading text."
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4))
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Fix [#1] inside title\n"
              "* TODO Fix [#a] lowercase\n"
              "* TODO [#0] Urgent task\n"
              "* [#3] Plain heading\n")
      (goto-char (point-min))
      (should-not (cashpw-org-todo-meta--explicit-priority))
      (outline-next-heading)
      (should-not (cashpw-org-todo-meta--explicit-priority))
      (outline-next-heading)
      (should (eql (cashpw-org-todo-meta--explicit-priority) 0))
      (outline-next-heading)
      (should (eql (cashpw-org-todo-meta--explicit-priority) 3)))))

(ert-deftest cashpw-org-todo-meta-test-read-heading-defaults-and-categories ()
  "Fresh headings default priority and filter placeholder/file-base categories."
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4))
    (with-temp-buffer
      (org-mode)
      (setq buffer-file-name "/tmp/todos.org")
      (insert "#+CATEGORY: Uncategorized\n"
              "* TODO Buy milk\n"
              "* PROJ Project\n"
              ":PROPERTIES:\n"
              ":CATEGORY: Personal>Hobby>Emacs\n"
              ":END:\n"
              "** TODO [#1] Inherit category\n"
              "SCHEDULED: <2026-12-30 Wed ++1d>\n"
              ":PROPERTIES:\n"
              ":EFFORT: 5m\n"
              ":END:\n")
      (goto-char (point-min))
      (outline-next-heading)
      (let ((state (cashpw-org-todo-meta--read-heading)))
        (unwind-protect
            (progn
              (should (equal (cashpw-org-todo-meta--state-heading state) "Buy milk"))
              (should (eql (cashpw-org-todo-meta--state-priority state) 2))
              (should (cashpw-org-todo-meta--state-priority-defaulted-p state))
              (should (equal (cashpw-org-todo-meta--state-dirty state) '(priority)))
              (should-not (cashpw-org-todo-meta--state-effort state))
              (should-not (cashpw-org-todo-meta--state-category state))
              (should-not (cashpw-org-todo-meta--state-scheduled state))
              (should-not (cashpw-org-todo-meta--state-deadline state)))
          (cashpw-org-todo-meta--free-marker state)))
      (re-search-forward "^\\*\\* TODO")
      (let ((state (cashpw-org-todo-meta--read-heading)))
        (unwind-protect
            (progn
              (should (eql (cashpw-org-todo-meta--state-priority state) 1))
              (should-not (cashpw-org-todo-meta--state-priority-defaulted-p state))
              (should-not (cashpw-org-todo-meta--state-dirty state))
              (should (equal (cashpw-org-todo-meta--state-effort state) "5m"))
              (should (equal (cashpw-org-todo-meta--state-category state)
                             "Personal>Hobby>Emacs"))
              (should (equal (cashpw-org-todo-meta--state-scheduled state)
                             "<2026-12-30 Wed ++1d>")))
          (cashpw-org-todo-meta--free-marker state))))))

(ert-deftest cashpw-org-todo-meta-test-read-heading-file-base-and-indirect ()
  "Implicit file-name-base categories are treated as missing, even in indirect buffers."
  (let ((base (generate-new-buffer " *todo-meta-base*"))
        (indirect nil))
    (unwind-protect
        (progn
          (with-current-buffer base
            (org-mode)
            (setq buffer-file-name "/tmp/todos.org")
            (insert "* TODO Plain item\n"))
          (setq indirect (make-indirect-buffer base " *todo-meta-indirect*" t))
          (with-current-buffer indirect
            (goto-char (point-min))
            (let ((state (cashpw-org-todo-meta--read-heading)))
              (unwind-protect
                  (should-not (cashpw-org-todo-meta--state-category state))
                (cashpw-org-todo-meta--free-marker state)))))
      (when (buffer-live-p indirect) (kill-buffer indirect))
      (when (buffer-live-p base) (kill-buffer base)))))

(ert-deftest cashpw-org-todo-meta-test-read-heading-guards ()
  "Invalid targets (non-Org buffer, before first heading, dead marker) signal user-error."
  (with-temp-buffer
    (text-mode)
    (insert "Not org\n")
    (should-error (cashpw-org-todo-meta--read-heading) :type 'user-error))
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Top\n\n* TODO Heading\n")
    (goto-char (point-min))
    (should-error (cashpw-org-todo-meta--read-heading) :type 'user-error))
  (let ((dead (make-marker)))
    (should-error (cashpw-org-todo-meta--read-heading dead) :type 'user-error)))

(ert-deftest cashpw-org-todo-meta-test-apply-preserves-untouched-repeater-and-ignores-region ()
  "Applying Effort preserves untouched repeater and does not mutate other headings in region."
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4))
    (with-temp-buffer
      (org-mode)
      (insert "* TODO [#1] First task\n"
              "SCHEDULED: <2026-12-30 Wed 09:00 ++1d>\n"
              "* TODO [#2] Second task\n")
      (goto-char (point-min))
      (let ((state (cashpw-org-todo-meta--read-heading)))
        (unwind-protect
            (progn
              ;; Activate a region spanning both headings.
              (push-mark (point-max) t t)
              (setf (cashpw-org-todo-meta--state-effort state) "0:30"
                    (cashpw-org-todo-meta--state-deadline state) "2027-01-05 14:30-15:30")
              (cashpw-org-todo-meta--mark-dirty state 'effort)
              (cashpw-org-todo-meta--mark-dirty state 'deadline)
              (cashpw-org-todo-meta--apply-state state)
              (goto-char (point-min))
              (should (equal (org-entry-get nil "Effort") "0:30"))
              (should (equal (org-entry-get nil "SCHEDULED")
                             "<2026-12-30 Wed 09:00 ++1d>"))
              (should (equal (org-entry-get nil "DEADLINE")
                             "<2027-01-05 Tue 14:30-15:30>"))
              (outline-next-heading)
              (should-not (org-entry-get nil "DEADLINE"))
              (should-not (org-entry-get nil "Effort")))
          (cashpw-org-todo-meta--free-marker state))))))

(ert-deftest cashpw-org-todo-meta-test-apply-clear-fields-and-cookieless-priority ()
  "Clearing priority on a cookie-less heading does not error; clearing fields removes them."
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4))
    ;; Case 1: Fresh heading without cookie -> clear priority -> apply writes other fields cleanly.
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Fresh heading\n")
      (goto-char (point-min))
      (let ((state (cashpw-org-todo-meta--read-heading)))
        (unwind-protect
            (progn
              (setf (cashpw-org-todo-meta--state-priority state) nil
                    (cashpw-org-todo-meta--state-priority-defaulted-p state) nil
                    (cashpw-org-todo-meta--state-effort state) "0:15"
                    (cashpw-org-todo-meta--state-category state) "Personal>Errands")
              (cashpw-org-todo-meta--mark-dirty state 'effort)
              (cashpw-org-todo-meta--mark-dirty state 'category)
              (cashpw-org-todo-meta--apply-state state)
              (goto-char (point-min))
              (should-not (cashpw-org-todo-meta--explicit-priority))
              (should (equal (org-entry-get nil "Effort") "0:15"))
              (should (equal (org-entry-get nil "CATEGORY") "Personal>Errands")))
          (cashpw-org-todo-meta--free-marker state))))
    ;; Case 2: Populated heading -> clear all 5 fields -> apply removes all 5 cleanly.
    (with-temp-buffer
      (org-mode)
      (insert "* TODO [#1] Full heading\n"
              "SCHEDULED: <2026-12-30 Wed> DEADLINE: <2027-01-02 Sat>\n"
              ":PROPERTIES:\n"
              ":EFFORT: 0:30\n"
              ":CATEGORY: Work\n"
              ":END:\n")
      (goto-char (point-min))
      (let ((state (cashpw-org-todo-meta--read-heading)))
        (unwind-protect
            (progn
              (dolist (field '(priority effort category scheduled deadline))
                (cl-letf (((symbol-function 'transient-scope) (lambda () state)))
                  (cashpw-org-todo-meta--clear-field field)))
              (cashpw-org-todo-meta--apply-state state)
              (goto-char (point-min))
              (should-not (cashpw-org-todo-meta--explicit-priority))
              (should-not (org-entry-get nil "Effort"))
              (should-not (string-match-p ":CATEGORY:" (buffer-string)))
              (should-not (org-entry-get nil "SCHEDULED"))
              (should-not (org-entry-get nil "DEADLINE")))
          (cashpw-org-todo-meta--free-marker state))))))

;;; Date reader and suffix behavior tests

(ert-deftest cashpw-org-todo-meta-test-read-date-preserves-time-range-and-quit ()
  "`cashpw-org-todo-meta--read-date' preserves time, time ranges, and returns nil on quit."
  (let ((time-var 'org-time-was-given)
        (end-var 'org-end-time-was-given))
    (cl-letf (((symbol-function 'org-read-date)
               (lambda (&rest _)
                 (set time-var t)
                 (set end-var "15:30")
                 "2026-12-31 14:30")))
      (should (equal (cashpw-org-todo-meta--read-date "Schedule: " nil)
                     "2026-12-31 14:30-15:30")))
    (cl-letf (((symbol-function 'org-read-date)
               (lambda (&rest _)
                 (set time-var nil)
                 (set end-var nil)
                 "2027-01-05")))
      (should (equal (cashpw-org-todo-meta--read-date "Schedule: " nil)
                     "2027-01-05"))))
  (cl-letf (((symbol-function 'org-read-date)
             (lambda (&rest _)
               (signal 'quit nil))))
    (should-not (cashpw-org-todo-meta--read-date "Schedule: " "<2026-12-30 Wed>"))))

(ert-deftest cashpw-org-todo-meta-test-read-date-live-dlet ()
  "Live `org-read-date' under `dlet' preserves times and ranges on Org 10."
  (let ((org-read-date-prefer-future t))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "2026-12-31 14:30-15:30")))
      (should (equal (cashpw-org-todo-meta--read-date "Schedule: " nil)
                     "2026-12-31 14:30-15:30")))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "2027-01-05")))
      (should (equal (cashpw-org-todo-meta--read-date "Schedule: " nil)
                     "2027-01-05")))))

(ert-deftest cashpw-org-todo-meta-test-suffixes-validate-and-respect-quit ()
  "Suffixes use DEF (not INITIAL-INPUT), validate Effort, and ignore quit."
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4))
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Suffix test\n")
      (goto-char (point-min))
      (let ((state (cashpw-org-todo-meta--read-heading)))
        (setf (cashpw-org-todo-meta--state-categories state)
              '("Personal>Errands" "Work"))
        (unwind-protect
            (cl-letf (((symbol-function 'transient-scope) (lambda () state)))
              ;; Priority passes current as DEF (4th arg) and nil INITIAL-INPUT (2nd arg).
              (let (captured-initial captured-def)
                (cl-letf (((symbol-function 'read-string)
                           (lambda (_prompt &optional initial _hist def &rest _)
                             (setq captured-initial initial
                                   captured-def def)
                             "1")))
                  (call-interactively #'cashpw-org-todo-meta--set-priority))
                (should-not captured-initial)
                (should (equal captured-def "2"))
                (should (eql (cashpw-org-todo-meta--state-priority state) 1))
                (should-not (cashpw-org-todo-meta--state-priority-defaulted-p state)))
              ;; Invalid Effort signals user-error without mutating state.
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "not-a-duration")))
                (should-error (call-interactively #'cashpw-org-todo-meta--set-effort)
                              :type 'user-error)
                (should-not (cashpw-org-todo-meta--state-effort state)))
              ;; Valid Effort updates state; quit leaves it unchanged.
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "0:20")))
                (call-interactively #'cashpw-org-todo-meta--set-effort))
              (should (equal (cashpw-org-todo-meta--state-effort state) "0:20"))
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (signal 'quit nil))))
                (call-interactively #'cashpw-org-todo-meta--set-effort))
              (should (equal (cashpw-org-todo-meta--state-effort state) "0:20"))
              ;; Category passes nil INITIAL-INPUT and current as DEF.
              (let (cat-initial cat-def)
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt _coll &optional _pred _req initial _hist def &rest _)
                             (setq cat-initial initial
                                   cat-def def)
                             "Personal>Errands")))
                  (call-interactively #'cashpw-org-todo-meta--set-category))
                (should-not cat-initial)
                (should-not cat-def)
                (should (equal (cashpw-org-todo-meta--state-category state)
                               "Personal>Errands"))))
          (cashpw-org-todo-meta--free-marker state))))))

;;; Transient lifecycle and marker cleanup tests

(ert-deftest cashpw-org-todo-meta-test-transient-suspend-and-cancel-cleanup ()
  "Copied marker survives transient suspend, frees on cancel, and leaves caller marker intact."
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4)
        (target-buf (generate-new-buffer " *todo-meta-target*"))
        (caller-marker nil)
        (orig-hook-len (length transient-exit-hook)))
    (unwind-protect
        (progn
          (with-current-buffer target-buf
            (org-mode)
            (insert "* TODO Cancel test\n")
            (goto-char (point-min))
            (setq caller-marker (point-marker)))
          (with-temp-buffer
            ;; Open from a non-Org buffer using an explicit marker (org-capture pattern).
            (cashpw-org-todo-meta caller-marker)
            (should transient--prefix)
            (let ((state (oref transient--prefix scope)))
              (should (marker-buffer (cashpw-org-todo-meta--state-marker state)))
              (should-not (eq (cashpw-org-todo-meta--state-marker state) caller-marker))
              ;; Simulate suspend (C-z / frame switch): state sits on transient--stack.
              (let ((transient--prefix nil)
                    (transient--stack (list (list 'cashpw-org-todo-meta--menu nil nil
                                                  :scope state))))
                (run-hooks 'transient-exit-hook)
                (should (marker-buffer (cashpw-org-todo-meta--state-marker state))))
              ;; Real cancel via transient-quit-one frees copied marker and cleans hook.
              (transient--pre-exit)
              (transient--post-exit)
              (should-not (cashpw-org-todo-meta--state-marker state))
              (should (= (length transient-exit-hook) orig-hook-len))
              ;; Caller marker still live and heading untouched.
              (should (marker-buffer caller-marker))
              (with-current-buffer target-buf
                (should (equal (buffer-string) "* TODO Cancel test\n"))))))
      (when (markerp caller-marker) (set-marker caller-marker nil))
      (when (buffer-live-p target-buf) (kill-buffer target-buf)))))

(provide 'cashpw-org-todo-meta-test)
;;; cashpw-org-todo-meta-test.el ends here
