;;; cashpw-isbn-test.el --- Tests for cashpw-isbn -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ERT tests for `cashpw-isbn'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'cashpw-isbn)

(ert-deftest cashpw-isbn-test-10-validation ()
  "Validate ISBN-10 checksums, check digit X/x, structure, and rejections."
  (dolist (case-fold-search '(t nil))
    (should (cashpw-isbn-10-p "0-306-40615-2"))
    (should (cashpw-isbn-10-p "0306406152"))
    (should (cashpw-isbn-10-p "0 306 40615 2"))
    (should (cashpw-isbn-10-p "0-596-00681-0"))
    (should (cashpw-isbn-10-p "0-8044-2957-X"))
    (should (cashpw-isbn-10-p "0-8044-2957-x"))
    (should (cashpw-isbn-10-p "080442957X"))
    (should (equal (cashpw-isbn-normalize "0-8044-2957-x") "080442957X"))
    ;; Non-digits, bad checksum, malformed separators, phone numbers, non-strings
    (should-not (cashpw-isbn-10-p "abcdefghij"))
    (should-not (cashpw-isbn-10-p "0-306-40615-3"))
    (should-not (cashpw-isbn-10-p "X-8044-2957-0"))
    (should-not (cashpw-isbn-10-p "415-555-0199"))
    (should-not (cashpw-isbn-10-p "212-555-0148"))
    (should-not (cashpw-isbn-10-p "0-3-0-6406152"))
    (should-not (cashpw-isbn-10-p "0-306--40615-2"))
    (should-not (cashpw-isbn-10-p "0-306 40615-2"))
    (should-not (cashpw-isbn-10-p "-0306406152"))
    (should-not (cashpw-isbn-10-p "0306406152-"))
    (should-not (cashpw-isbn-10-p " 0306406152"))
    (should-not (cashpw-isbn-10-p "foo\n0306406152\nbar"))
    (should-not (cashpw-isbn-10-p "٠٣٠٦٤٠٦١٥٢"))
    (should-not (cashpw-isbn-10-p nil))
    (should-not (cashpw-isbn-10-p 306406152))
    (should-not (cashpw-isbn-10-p 'isbn))))

(ert-deftest cashpw-isbn-test-13-validation ()
  "Validate ISBN-13 prefixes, ISMN rejection, structure, and checksums."
  (should (cashpw-isbn-13-p "978-0-306-40615-7"))
  (should (cashpw-isbn-13-p "9780306406157"))
  (should (cashpw-isbn-13-p "978-0306406157"))
  (should (cashpw-isbn-13-p "978 0 306 40615 7"))
  (should (cashpw-isbn-13-p "978-3-16-148410-0"))
  (should (cashpw-isbn-13-p "979-10-323-0569-0"))
  (should (cashpw-isbn-13-p "979-8-6024-7742-9"))
  (should (cashpw-isbn-p "978-0-306-40615-7"))
  (should (cashpw-isbn-p "0-8044-2957-x"))
  (should (equal (cashpw-isbn-normalize "978-0-306-40615-7") "9780306406157"))
  ;; Non-digits, invalid prefixes, ISMN 979-0, bad separators, non-strings
  (should-not (cashpw-isbn-13-p "abcdefghijklm"))
  (should-not (cashpw-isbn-13-p "1234567890128"))
  (should-not (cashpw-isbn-13-p "123-456-789-012-8"))
  (should-not (cashpw-isbn-13-p "979-0-2600-0043-8"))
  (should-not (cashpw-isbn-13-p "9790260000438"))
  (should-not (cashpw-isbn-13-p "978-0-306-40615-8"))
  (should-not (cashpw-isbn-13-p "97-80306406157"))
  (should-not (cashpw-isbn-13-p "9780-306-40615-7"))
  (should-not (cashpw-isbn-13-p "978030640615-7"))
  (should-not (cashpw-isbn-13-p "978-0-3-0-6406157"))
  (should-not (cashpw-isbn-13-p "978-0-306 40615-7"))
  (should-not (cashpw-isbn-13-p "foo\n9780306406157\nbar"))
  (should-not (cashpw-isbn-13-p " 9780306406157"))
  (should-not (cashpw-isbn-13-p nil))
  (should-not (cashpw-isbn-p nil)))

(ert-deftest cashpw-isbn-test-buffer-extraction-boundaries ()
  "Extract bare and hyphenated ISBNs cleanly across modes and boundaries."
  (let ((sample
         (concat
          "978-0-306-40615-7\n"
          "ISBN-13: 978-0-13-110362-7\n"
          "ISBN-10: 0-8044-2957-X and 0-8044-2957-x\n"
          "(978-0-201-63361-0), 9780596520687 0306406152,080442957X\n"
          "ISBN 10 0306406152\n"
          "978-0-19-852663-6\n"
          "978-0-306-40615-7--note\n"
          "书号978-3-16-148410-0结束\n"
          "[[https://isbnsearch.org/isbn/9780306406157][978-0-306-40615-7]]\n"
          "Noise: 415-555-0199 UUID 550e8400-0306406152 123-X-0-306-40615-2\n"
          "More noise: 0-8044-2957-X-999 -0306406152 0-306-40615-2- 979-0-2600-0043-8")))
    (dolist (mode '(fundamental-mode emacs-lisp-mode))
      (with-temp-buffer
        (funcall mode)
        (insert (propertize sample 'face 'bold))
        (goto-char 10)
        (string-match "\\(keep\\)" "keep")
        (let ((found (cashpw-isbn-in-buffer)))
          ;; Point and caller match-data are preserved.
          (should (= (point) 10))
          (should (equal (match-string 1 "keep") "keep"))
          ;; Text properties are stripped.
          (should-not (text-properties-at 0 (car found)))
          ;; Valid ISBN-13 tail 0-19-852663-6 is NOT emitted as a bogus ISBN-10.
          (should (equal found
                         '("978-0-306-40615-7"
                           "978-0-13-110362-7"
                           "0-8044-2957-X"
                           "0-8044-2957-x"
                           "978-0-201-63361-0"
                           "9780596520687"
                           "0306406152"
                           "080442957X"
                           "0306406152"
                           "978-0-19-852663-6"
                           "978-0-306-40615-7"
                           "978-3-16-148410-0"
                           "9780306406157"
                           "978-0-306-40615-7"))))))))

(ert-deftest cashpw-isbn-test-buffer-respects-narrowing ()
  "Buffer extraction respects narrowing and accepts an explicit BUFFER arg."
  (with-temp-buffer
    (insert "978-0-306-40615-7\n")
    (let ((beg (point)))
      (insert "0-8044-2957-X\n")
      (let ((end (point)))
        (insert "978-0-13-110362-7\n")
        (narrow-to-region beg end)
        (let ((buf (current-buffer)))
          (with-temp-buffer
            (should (equal (cashpw-isbn-in-buffer buf)
                           '("0-8044-2957-X")))))))))

(ert-deftest cashpw-isbn-test-select-from-buffer ()
  "Selection deduplicates, puts ISBN-13s first, preserves order, and errors if empty."
  (with-temp-buffer
    (insert "No ISBNs here, just phone 415-555-0199.")
    (should-error (cashpw-isbn-select-from-buffer) :type 'user-error))
  (with-temp-buffer
    (insert "0-8044-2957-x\n978-0-306-40615-7\n9780306406157\n0-306-40615-2\n978-0-13-110362-7\n080442957X")
    (let (captured-candidates captured-meta captured-req captured-hist captured-def)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt collection _pred req _init hist def)
                   (setq captured-candidates (all-completions "" collection)
                         captured-meta (funcall collection "" nil 'metadata)
                         captured-req req
                         captured-hist hist
                         captured-def def)
                   def)))
        (should (equal (cashpw-isbn-select-from-buffer) "9780306406157"))
        (should (equal captured-candidates
                       '("9780306406157"
                         "9780131103627"
                         "080442957X"
                         "0306406152")))
        (should (equal captured-meta
                       '(metadata (display-sort-function . identity)
                                  (cycle-sort-function . identity))))
        (should (eq captured-req t))
        (should (eq captured-hist t))
        (should (equal captured-def "9780306406157"))))))

(provide 'cashpw-isbn-test)
;;; cashpw-isbn-test.el ends here
