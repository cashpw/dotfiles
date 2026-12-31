;;; cashpw-biblio-test.el --- Tests for cashpw-biblio -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; ERT tests for `cashpw-biblio'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'cashpw-biblio)

(defvar eww-data)
(defvar url-http-end-of-headers)
(defvar url-http-response-status)

;;;; Author formatting

(ert-deftest cashpw-biblio-test-format-authors ()
  "Format single, multi-author, 1-char, 3-part, braced, and empty names."
  (should (equal (cashpw-biblio-format-authors nil) ""))
  (should (equal (cashpw-biblio-format-authors "") ""))
  (should (equal (cashpw-biblio-format-authors "   ") ""))
  (should (equal (cashpw-biblio-format-authors "Plato") "Plato"))
  (should (equal (cashpw-biblio-format-authors "X") "X"))
  (should (equal (cashpw-biblio-format-authors "Jane Doe") "Jane Doe"))
  (should (equal (cashpw-biblio-format-authors "Doe, Jane") "Jane Doe"))
  (should (equal (cashpw-biblio-format-authors "Doe,") "Doe"))
  (should (equal (cashpw-biblio-format-authors "Doe, , Jane") "Jane Doe"))
  (should (equal (cashpw-biblio-format-authors "van Beethoven, Ludwig")
                 "Ludwig van Beethoven"))
  (should (equal (cashpw-biblio-format-authors "Smith, Jr., John")
                 "John Smith, Jr."))
  (should (equal (cashpw-biblio-format-authors "{Acme, Inc.}") "Acme, Inc."))
  (should (equal (cashpw-biblio-format-authors "{Foo} {Bar}") "{Foo} {Bar}"))
  (should (equal (cashpw-biblio-format-authors
                  "Doe, Jane and Smith, John")
                 "Jane Doe, John Smith"))
  (should (equal (cashpw-biblio-format-authors
                  "Doe, Jane\n  AND  Smith, John" " and ")
                 "Jane Doe and John Smith")))

;;;; BibTeX autokey, required-field prompter, and cleanup

(ert-deftest cashpw-biblio-test-bibtex-autokey-get-year ()
  "Extract year from `date', `year', and `urldate' obeying year length."
  (let ((bibtex-autokey-year-length 4))
    (with-temp-buffer
      (bibtex-mode)
      (bibtex-set-dialect 'biblatex t)
      (insert "@online{,\n  title = {Test},\n  urldate = {2026-05-01},\n}\n")
      (goto-char (point-min))
      (should (equal (cashpw-biblio-bibtex-autokey-get-year) "2026")))
    (with-temp-buffer
      (bibtex-mode)
      (bibtex-set-dialect 'biblatex t)
      (insert "@book{,\n  title = {Test},\n  year = {(about 1984)},\n}\n")
      (goto-char (point-min))
      (should (equal (cashpw-biblio-bibtex-autokey-get-year) "1984")))
    (with-temp-buffer
      (bibtex-mode)
      (bibtex-set-dialect 'biblatex t)
      (insert "@book{,\n  title = {Test},\n}\n")
      (goto-char (point-min))
      (should-error (cashpw-biblio-bibtex-autokey-get-year)
                    :type 'user-error))))

(ert-deftest cashpw-biblio-test-bibtex-generate-autokey ()
  "Generate sanitized keys from author, `journaltitle', or empty entries."
  (let ((bibtex-autokey-edit-before-use nil)
        (bibtex-autokey-year-length 4)
        (bibtex-autokey-name-year-separator "")
        (bibtex-autokey-year-title-separator "")
        (bibtex-autokey-titleword-separator "")
        (bibtex-autokey-titlewords 5)
        (bibtex-autokey-titlewords-stretch 1)
        (bibtex-autokey-titleword-length 'infty)
        (bibtex-autokey-titleword-ignore '("A" "An" "On" "The"))
        (bibtex-autokey-name-case-convert-function #'identity)
        (bibtex-autokey-titleword-case-convert-function #'capitalize))
    ;; Author + title + urldate
    (with-temp-buffer
      (bibtex-mode)
      (bibtex-set-dialect 'biblatex t)
      (insert "@article{,\n  author = {Doe, Jane},\n  title = {Great Ideas},\n  urldate = {2026-05-01},\n}\n")
      (goto-char (point-min))
      (should (equal (cashpw-biblio-bibtex-generate-autokey)
                     "Doe_GreatIdeas_2026")))
    ;; Sanitized journaltitle fallback when author is absent
    (with-temp-buffer
      (bibtex-mode)
      (bibtex-set-dialect 'biblatex t)
      (insert "@article{,\n  journaltitle = {The New York Times},\n  title = {Study of AI},\n  date = {2024-03-01},\n}\n")
      (goto-char (point-min))
      (should (equal (cashpw-biblio-bibtex-generate-autokey)
                     "TheNewYorkTimes_StudyOfAi_2024")))
    ;; Completely empty entry returns "" without args-out-of-range crash
    (with-temp-buffer
      (bibtex-mode)
      (bibtex-set-dialect 'biblatex t)
      (insert "@misc{,\n}\n")
      (goto-char (point-min))
      (should (equal (cashpw-biblio-bibtex-generate-autokey) "")))))

(ert-deftest cashpw-biblio-test-bibtex-clean-and-prompter ()
  "Clean entry once, prompt only for empty required fields, and keep no tabs."
  (let* ((bibtex-biblatex-entry-alist
          (append bibtex-biblatex-entry-alist
                  '(("Video" "Video" "Misc"))))
         (bibtex-autokey-edit-before-use nil)
         (bibtex-entry-format '(opts-or-alts numerical-fields))
         (bibtex-autokey-year-length 4)
         (bibtex-autokey-name-year-separator "")
         (bibtex-autokey-year-title-separator "")
         (bibtex-autokey-titleword-separator "")
         (bibtex-autokey-titlewords 5)
         (bibtex-autokey-titlewords-stretch 1)
         (bibtex-autokey-titleword-length 'infty)
         (bibtex-autokey-name-case-convert-function #'identity)
         (bibtex-autokey-titleword-case-convert-function #'capitalize)
         (keygen-calls 0)
         (prompted nil)
         (answers '(("ALTauthor" . "O'Reilly & Co")
                    ("date" . "2025-02-01"))))
    (cl-letf (((symbol-function 'bibtex-autokey-get-year)
               #'cashpw-biblio-bibtex-autokey-get-year)
              ((symbol-function 'bibtex-generate-autokey)
               (lambda ()
                 (setq keygen-calls (1+ keygen-calls))
                 (let ((noninteractive nil))
                   (cashpw-biblio-bibtex-generate-autokey))))
              ((symbol-function 'display-buffer-in-side-window)
               (lambda (&rest _) nil))
              ((symbol-function 'read-string)
               (lambda (prompt &rest _)
                 (let ((field (car (split-string prompt " "))))
                   (push field prompted)
                   (or (cdr (assoc field answers)) "")))))
      (with-temp-buffer
        (bibtex-mode)
        (bibtex-set-dialect 'biblatex t)
        (insert "@video{oldkey,\n\ttitle = {Sample Video},\n}\n")
        (goto-char (point-min))
        (cashpw-biblio-bibtex-clean-entry)
        ;; Keygen ran once (no double call) and preserved literal `&'.
        (should (= keygen-calls 1))
        ;; `title' was already filled, `ALTeditor' skipped once `ALTauthor' filled.
        (should (equal (nreverse prompted) '("ALTauthor" "date")))
        (should-not (string-search "\t" (buffer-string)))
        (should-not (string-search "OPT" (buffer-string)))
        (should-not (string-search "ALT" (buffer-string)))
        (should (string-search "@video{Co_SampleVideo_2025," (buffer-string)))
        (goto-char (point-min))
        (should (equal (bibtex-autokey-get-field "author") "O'Reilly & Co"))
        (should (equal (bibtex-autokey-get-field "date") "2025-02-01"))))))

;;;; Zotra redirector and EWW entrypoint

(ert-deftest cashpw-biblio-test-zotra-redirect-youtube ()
  "Unwrap YouTube supported_browsers redirects across query layouts."
  (should (equal (cashpw-biblio-zotra-redirect-youtube
                  "https://www.youtube.com/supported_browsers?next_url=https%3A%2F%2Fwww.youtube.com%2Fwatch%3Fv%3Dabc")
                 "https://www.youtube.com/watch?v=abc"))
  (should (equal (cashpw-biblio-zotra-redirect-youtube
                  "https://m.youtube.com/supported_browsers?hl=en&next_url=%2Fwatch%3Fv%3Dxyz&gl=US")
                 "https://m.youtube.com/watch?v=xyz"))
  (should (equal (cashpw-biblio-zotra-redirect-youtube
                  "https://example.com/supported_browsers?next_url=foo")
                 "https://example.com/supported_browsers?next_url=foo"))
  (should (equal (cashpw-biblio-zotra-redirect-youtube
                  "https://www.youtube.com/watch?v=abc")
                 "https://www.youtube.com/watch?v=abc")))

(ert-deftest cashpw-biblio-test-zotra-add-entry-from-eww ()
  "Route `isbnsearch.org' to `cashpw-isbn', other hosts to Zotra, and guard nil."
  (let (captured)
    (cl-letf (((symbol-function 'require)
               (lambda (feat &rest _)
                 (unless (eq feat 'zotra)
                   (error "Unexpected require %S" feat))))
              ((symbol-function 'zotra-add-entry)
               (lambda (arg) (setq captured arg)))
              ((symbol-function 'cashpw-isbn-select-from-buffer)
               (lambda () "9780306406157")))
      ;; Missing URL signals user-error.
      (let ((eww-data nil))
        (should-error (cashpw-biblio-zotra-add-entry-from-eww)
                      :type 'user-error))
      ;; Host matching isbnsearch.org uses ISBN picker.
      (let ((eww-data '(:url "https://ISBNSEARCH.ORG/isbn/9780306406157")))
        (cashpw-biblio-zotra-add-entry-from-eww)
        (should (equal captured "9780306406157")))
      ;; Lookalike host or query param falls through to URL directly.
      (let ((eww-data '(:url "https://evil-isbnsearch.org/page?ref=isbnsearch.org")))
        (cashpw-biblio-zotra-add-entry-from-eww)
        (should (equal captured
                       "https://evil-isbnsearch.org/page?ref=isbnsearch.org"))))))

;;;; Google Books search -> Zotra importer

(ert-deftest cashpw-biblio-test-google-books-url-and-response ()
  "Encode `+' safely, decode UTF-8 HTTP responses, and report HTTP errors."
  (should (equal (cashpw-biblio--google-books-url "C++ & Design")
                 (concat cashpw-biblio--google-books-endpoint
                         "?q=C%2B%2B%20%26%20Design&orderBy=relevance&maxResults=40")))
  ;; Valid UTF-8 unibyte response
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\n\r\n")
    (let ((url-http-response-status 200)
          (url-http-end-of-headers (point)))
      (insert (encode-coding-string
               "{\"items\":[{\"volumeInfo\":{\"title\":\"Caf\\u00e9\",\"description\":null}}]}"
               'utf-8))
      (let ((parsed (cashpw-biblio--google-books-parse-response (current-buffer))))
        (should (equal (alist-get 'title
                                  (alist-get 'volumeInfo
                                             (car (alist-get 'items parsed))))
                       "Café"))
        (should-not (alist-get 'description
                               (alist-get 'volumeInfo
                                          (car (alist-get 'items parsed))))))))
  ;; HTTP 429 surfaces API error message
  (with-temp-buffer
    (insert "HTTP/1.1 429 Too Many Requests\r\n\r\n")
    (let ((url-http-response-status 429)
          (url-http-end-of-headers (point)))
      (insert "{\"error\":{\"message\":\"Quota exceeded\"}}")
      (let ((err (should-error
                  (cashpw-biblio--google-books-parse-response (current-buffer))
                  :type 'user-error)))
        (should (string-search "429: Quota exceeded" (cadr err)))))))

(ert-deftest cashpw-biblio-test-google-books-candidates-and-fallback ()
  "Order ISBN-13 first, deduplicate volumes, preserve order, and fall back on error."
  (let* ((data
          '((items
             ((volumeInfo
               (title . "No ISBN Book")))
             ((volumeInfo
               (title . "The Art of\nComputer Programming")
               (authors "Knuth, Donald")
               (description . "Line one\n\tLine two")
               (industryIdentifiers
                ((type . "ISBN_10") (identifier . "0-8044-2957-x"))
                ((type . "ISBN_13") (identifier . "978-0-306-40615-7")))))
             ((volumeInfo
               (title . "Duplicate Primary ISBN")
               (industryIdentifiers
                ((type . "ISBN_13") (identifier . "9780306406157"))))))))
         (candidates (cashpw-biblio--google-books-candidates data))
         (attempted nil))
    (should (= (length candidates) 1))
    (should (equal (cdar candidates) '("9780306406157" "080442957X")))
    (should-not (string-search "\n" (caar candidates)))
    (should (string-search "[9780306406157]" (caar candidates)))
    ;; Fallback from failing ISBN-13 to succeeding ISBN-10
    (cl-letf (((symbol-function 'cashpw-biblio--google-books-fetch)
               (lambda (_q) data))
              ((symbol-function 'completing-read)
               (lambda (_p collection _pred _req _init _hist def)
                 (should (equal (funcall collection "" nil 'metadata)
                                '(metadata (display-sort-function . identity)
                                           (cycle-sort-function . identity))))
                 def))
              ((symbol-function 'require)
               (lambda (feat &rest _)
                 (unless (eq feat 'zotra)
                   (error "Unexpected require %S" feat))))
              ((symbol-function 'zotra-add-entry)
               (lambda (isbn)
                 (push isbn attempted)
                 (if (equal isbn "9780306406157")
                     (user-error "404 Not Found")
                   "Knuth_Art_1997"))))
      (should (equal (cashpw-biblio-google-books-add-citation "Knuth")
                     "Knuth_Art_1997"))
      (should (equal (nreverse attempted) '("9780306406157" "080442957X"))))))

(ert-deftest cashpw-biblio-test-google-books-api-key-omits-nil ()
  "Omit `X-Goog-Api-Key' header when key is nil and include it when set."
  (let (seen-headers)
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (_url &rest _)
                 (setq seen-headers url-request-extra-headers)
                 (let ((buf (generate-new-buffer " *test-gbooks*")))
                   (with-current-buffer buf
                     (insert "HTTP/1.1 200 OK\r\n\r\n")
                     (setq-local url-http-response-status 200)
                     (setq-local url-http-end-of-headers (point))
                     (insert "{\"items\":[]}"))
                   buf))))
      (let ((cashpw-biblio-google-books-api-key (lambda () nil)))
        (cashpw-biblio--google-books-fetch "test")
        (should-not (assoc "X-Goog-Api-Key" seen-headers)))
      (let ((cashpw-biblio-google-books-api-key (lambda () "secret-123")))
        (cashpw-biblio--google-books-fetch "test")
        (should (equal (cdr (assoc "X-Goog-Api-Key" seen-headers))
                       "secret-123"))))))

(provide 'cashpw-biblio-test)
;;; cashpw-biblio-test.el ends here
