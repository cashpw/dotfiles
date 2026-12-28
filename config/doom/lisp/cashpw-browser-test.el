;;; cashpw-browser-test.el --- Tests for cashpw-browser.el -*- lexical-binding: t; -*-

;;; Commentary:

;; ERT tests for `cashpw-browser'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'cashpw-browser)

(defvar eww-data)

(defconst cashpw-browser-test--engines
  '((:id duckduckgo
     :name "DuckDuckGo"
     :keys ("@ddg" "@duckduckgo")
     :url "https://html.duckduckgo.com/html/?q=%s")
    (:id wikipedia
     :name "Wikipedia"
     :keys ("@wikipedia")
     :url "https://en.wikipedia.org/w/index.php?search=%s"))
  "Sample search engine configurations for tests.")

(defmacro cashpw-browser-test--with-clean-state (&rest body)
  "Run BODY with isolated temp history storage and clean browser state."
  (declare (indent 0) (debug t))
  `(let* ((tmp-dir (make-temp-file "cashpw-browser-test-" t))
          (history-file (expand-file-name "browser-history.eld" tmp-dir))
          (cashpw-browser-history-file history-file)
          (cashpw-browser-history-max-size 200)
          (cashpw-browser-search-engines cashpw-browser-test--engines)
          (cashpw-browser-url-history-exclude-patterns '("isbnsearch\\.org"))
          (cashpw-browser--url-history nil)
          (cashpw-browser--query-history nil)
          (cashpw-browser--loaded-file nil)
          (cashpw-browser--save-blocked nil))
     (unwind-protect
         (progn ,@body)
       (when (file-exists-p tmp-dir)
         (ignore-errors (set-file-modes tmp-dir #o700))
         (ignore-errors
           (dolist (f (directory-files tmp-dir t "\\`[^.]"))
             (ignore-errors (set-file-modes f #o700))))
         (delete-directory tmp-dir t)))))

(ert-deftest cashpw-browser-test-mru-and-sanitize ()
  "MRU push preserves order, deduplicates, trims, strips properties, and caps."
  (let* ((orig (list "https://b.example" "https://a.example"))
         (prop-url (propertize "  https://a.example\n" 'face 'bold))
         (pushed (cashpw-browser--mru-push orig prop-url 3)))
    (should (equal pushed '("https://a.example" "https://b.example")))
    (should (equal orig '("https://b.example" "https://a.example")))
    (should (null (text-properties-at 0 (car pushed))))
    (should (equal (cashpw-browser--mru-push pushed "https://c.example" 2)
                   '("https://c.example" "https://a.example")))
    (should (equal (cashpw-browser--mru-push pushed "   " 3) pushed))
    (should (null (cashpw-browser--mru-push pushed "https://d.example" 0)))
    (should (null (cashpw-browser--sanitize-list '("a" . "b") 5)))))

(ert-deftest cashpw-browser-test-search-url-and-exclusions ()
  "Search URL building handles `%' and UTF-8; exclusions derive safely."
  (let ((cashpw-browser-search-engines
         (append cashpw-browser-test--engines
                 '((:id pct :name "Pct" :keys ("@pct")
                    :url "https://example.com/s?x=10%25&q=%s&lang=en")
                   (:id bad-nil :name "Nil" :keys ("@nil"))
                   (:id bad-empty :name "Empty" :keys ("@e") :url "")
                   (:id bad-wild :name "Wild" :keys ("@w") :url "%s"))))
        (cashpw-browser-url-history-exclude-patterns '("isbnsearch\\.org")))
    (should (equal (cashpw-browser--build-search-url
                    '(:url "https://example.com/s?x=10%25&q=%s&lang=en")
                    "  café 100% + a&b  ")
                   "https://example.com/s?x=10%25&q=caf%C3%A9%20100%25%20%2B%20a%26b&lang=en"))
    (should-error (cashpw-browser--build-search-url
                   '(:url "https://example.com/no-placeholder") "emacs")
                  :type 'user-error)
    (should (cashpw-browser--url-excluded-p "https://isbnsearch.org/search?s=123"))
    (should (cashpw-browser--url-excluded-p
             "https://html.duckduckgo.com/html/?q=emacs&page=2"))
    (should (cashpw-browser--url-excluded-p
             "https://example.com/s?x=10%25&q=emacs&lang=en"))
    (should-not (cashpw-browser--url-excluded-p
                 "https://web.archive.org/web/2026/https://en.wikipedia.org/w/index.php?search=emacs"))
    (should-not (cashpw-browser--url-excluded-p "https://example.com/article"))
    ;; Does not mutate `cashpw-browser-url-history-exclude-patterns'.
    (should (equal cashpw-browser-url-history-exclude-patterns
                   '("isbnsearch\\.org")))))

(ert-deftest cashpw-browser-test-normalize-url ()
  "Literal input normalization adds schemes to hosts and skips bare text."
  (should (equal (cashpw-browser--normalize-url "https://example.com/a")
                 '("https://example.com/a" . t)))
  (should (equal (cashpw-browser--normalize-url "mailto:a@b.com")
                 '("mailto:a@b.com" . t)))
  (should (equal (cashpw-browser--normalize-url "  reddit.com/r/emacs  ")
                 '("https://reddit.com/r/emacs" . t)))
  (should (equal (cashpw-browser--normalize-url "localhost:3000/docs")
                 '("http://localhost:3000/docs" . t)))
  (should (equal (cashpw-browser--normalize-url "example.com:8080/api")
                 '("https://example.com:8080/api" . t)))
  (should (equal (cashpw-browser--normalize-url "emacs lisp manual")
                 '("emacs lisp manual" . nil)))
  (should (null (cashpw-browser--normalize-url "   \t\n  "))))

(ert-deftest cashpw-browser-test-persistence-roundtrip-and-recovery ()
  "History persists atomically, resets on missing files, and backs up corrupt files."
  (cashpw-browser-test--with-clean-state
    (let ((nested-file (expand-file-name "sub/dir/history.eld" tmp-dir)))
      (setq cashpw-browser-history-file nested-file)
      (cashpw-browser--record-url "https://one.example")
      (cashpw-browser--record-url "https://two.example")
      (setq cashpw-browser--query-history '((wikipedia "lisp") (duckduckgo "emacs")))
      (cashpw-browser--save-history)
      (should (file-exists-p nested-file))
      ;; Verify no-op save is suppressed when re-recording current top URL.
      (let ((save-calls 0))
        (cl-letf (((symbol-function 'cashpw-browser--save-history)
                   (lambda () (setq save-calls (1+ save-calls)))))
          (cashpw-browser--record-url "https://two.example"))
        (should (= save-calls 0)))
      ;; Reload into fresh in-memory state.
      (setq cashpw-browser--url-history nil
            cashpw-browser--query-history nil
            cashpw-browser--loaded-file nil)
      (cashpw-browser--ensure-loaded)
      (should (equal cashpw-browser--url-history
                     '("https://two.example" "https://one.example")))
      (should (equal cashpw-browser--query-history
                     '((duckduckgo "emacs") (wikipedia "lisp"))))
      ;; Switching to a missing file resets state cleanly with zero leakage.
      (setq cashpw-browser-history-file (expand-file-name "missing.eld" tmp-dir))
      (cashpw-browser--ensure-loaded)
      (should (null cashpw-browser--url-history))
      (should (null cashpw-browser--query-history))
      ;; Runtime max-size reduction truncates on save.
      (setq cashpw-browser-history-file nested-file
            cashpw-browser--loaded-file nil)
      (cashpw-browser--ensure-loaded)
      (let ((cashpw-browser-history-max-size 1))
        (cashpw-browser--save-history)
        (setq cashpw-browser--loaded-file nil)
        (cashpw-browser--ensure-loaded)
        (should (equal cashpw-browser--url-history '("https://two.example"))))
      ;; Corrupt file is backed up to `.corrupt' instead of silently lost.
      (let ((corrupt-file (expand-file-name "corrupt.eld" tmp-dir))
            (warnings nil))
        (with-temp-file corrupt-file
          (insert "((urls . \"not-a-list\")"))
        (setq cashpw-browser-history-file corrupt-file
              cashpw-browser--loaded-file nil)
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (_type msg &rest _) (push msg warnings))))
          (cashpw-browser--ensure-loaded))
        (should (= (length warnings) 1))
        (should (file-exists-p (concat corrupt-file ".corrupt")))
        (should (null cashpw-browser--url-history))
        ;; Subsequent record succeeds without losing the `.corrupt' backup.
        (cashpw-browser--record-url "https://fresh.example")
        (should (equal cashpw-browser--url-history '("https://fresh.example")))
        (should (file-exists-p (concat corrupt-file ".corrupt")))))))

(ert-deftest cashpw-browser-test-parse-malformed-and-paths ()
  "Parser rejects malformed shapes; relative paths and symlinks work safely."
  (should (null (cashpw-browser--parse-history nil 10)))
  (should (null (cashpw-browser--parse-history '((other . 1)) 10)))
  (should (null (cashpw-browser--parse-history '((urls . ("a" . "b"))) 10)))
  (should (null (cashpw-browser--parse-history '((queries . ((nil "q")))) 10)))
  (should (equal (cashpw-browser--parse-history
                  '((urls "https://a.example")
                    (queries (ddg "one" "two") (ddg "two" "three")))
                  10)
                 '(:ok ("https://a.example")
                       ((ddg "one" "two" "three")))))
  (cashpw-browser-test--with-clean-state
    ;; Bare relative history file does not crash `make-directory'.
    (let ((default-directory tmp-dir)
          (cashpw-browser-history-file "bare-relative.eld"))
      (cashpw-browser--record-url "https://rel.example")
      (should (file-exists-p (expand-file-name "bare-relative.eld" tmp-dir))))
    ;; Symlink target is preserved across atomic renames.
    (let* ((real-target (expand-file-name "target-dir/real.eld" tmp-dir))
           (link-path (expand-file-name "link.eld" tmp-dir))
           (cashpw-browser-history-file link-path))
      (make-symbolic-link real-target link-path)
      (cashpw-browser--record-url "https://sym.example")
      (should (file-symlink-p link-path))
      (should (file-exists-p real-target)))
    ;; Directory target blocks automatic saves without crashing.
    (let ((dir-target (expand-file-name "as-dir" tmp-dir))
          (warnings nil))
      (make-directory dir-target)
      (setq cashpw-browser-history-file dir-target
            cashpw-browser--loaded-file nil)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (_type msg &rest _) (push msg warnings))))
        (cashpw-browser--record-url "https://blocked.example"))
      (should cashpw-browser--save-blocked)
      (should (file-directory-p dir-target))
      (should (= (length warnings) 1)))))

(ert-deftest cashpw-browser-test-select-url-and-search ()
  "Unified picker puts `@keys' first, preserves order, and routes via `browse-url'."
  (cashpw-browser-test--with-clean-state
    ;; Include duplicate key and nil-id engine to verify dedup/guards.
    (setq cashpw-browser-search-engines
          (append cashpw-browser-test--engines
                  '((:id dup :name "Dup" :keys ("@ddg" "  ")
                     :url "https://dup.example/?q=%s"))))
    (cashpw-browser--record-url "https://older.example")
    (cashpw-browser--record-url "https://newer.example")
    (let ((browsed nil)
          (seen-candidates nil)
          (seen-metadata nil))
      ;; 1. Verify `@keys' come first, MRU URLs follow, and metadata preserves order.
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _args)
                   (setq seen-metadata (funcall table "" nil 'metadata)
                         seen-candidates (all-completions "" table))
                   "https://older.example"))
                ((symbol-function 'browse-url)
                 (lambda (url &rest _) (push url browsed))))
        (cashpw-browser-select-url))
      (should (equal seen-candidates
                     '("@ddg" "@duckduckgo" "@wikipedia"
                       "https://newer.example" "https://older.example")))
      (should (eq (alist-get 'display-sort-function (cdr seen-metadata)) #'identity))
      (should (eq (alist-get 'cycle-sort-function (cdr seen-metadata)) #'identity))
      (should (equal browsed '("https://older.example")))
      (should (equal cashpw-browser--url-history
                     '("https://older.example" "https://newer.example")))
      ;; Zero `obarray' interning.
      (should-not (intern-soft "https://older.example"))
      ;; 2. Selecting engine `@ddg' prompts query, records query, and routes via `browse-url'.
      (let ((responses '("@ddg" "emacs lisp"))
            (prompts nil))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (prompt _table &rest _args)
                     (push prompt prompts)
                     (pop responses)))
                  ((symbol-function 'browse-url)
                   (lambda (url &rest _) (push url browsed))))
          (cashpw-browser-select-url))
        (should (equal (nreverse prompts) '("URL/Search: " "Query (DuckDuckGo): ")))
        (should (equal (car browsed)
                       "https://html.duckduckgo.com/html/?q=emacs%20lisp"))
        (should (equal (alist-get 'duckduckgo cashpw-browser--query-history)
                       '("emacs lisp")))
        (should-not (intern-soft "emacs lisp")))
      ;; 3. Bare literal host normalizes to https:// and records; bare text is unrecorded.
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "reddit.com/r/emacs"))
                ((symbol-function 'browse-url)
                 (lambda (url &rest _) (push url browsed))))
        (cashpw-browser-select-url))
      (should (equal (car browsed) "https://reddit.com/r/emacs"))
      (should (equal (car cashpw-browser--url-history) "https://reddit.com/r/emacs"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "plain words"))
                ((symbol-function 'browse-url)
                 (lambda (url &rest _) (push url browsed))))
        (cashpw-browser-select-url))
      (should (equal (car browsed) "plain words"))
      (should-not (member "plain words" cashpw-browser--url-history))
      ;; 4. Blank input and C-g abort do not mutate state or call `browse-url'.
      (let ((before-urls (copy-sequence cashpw-browser--url-history))
            (before-browsed (length browsed)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (&rest _) "   "))
                  ((symbol-function 'browse-url)
                   (lambda (url &rest _) (push url browsed))))
          (cashpw-browser-select-url))
        (should (= (length browsed) before-browsed))
        (should (equal cashpw-browser--url-history before-urls))
        (should
         (eq 'quitted
             (condition-case nil
                 (cl-letf (((symbol-function 'completing-read)
                            (lambda (&rest _) (signal 'quit nil)))
                           ((symbol-function 'browse-url)
                            (lambda (url &rest _) (push url browsed))))
                   (cashpw-browser-select-url)
                   'no-quit)
               (quit 'quitted))))
        (should (= (length browsed) before-browsed))))))

(ert-deftest cashpw-browser-test-eww-hook-and-save-resilience ()
  "EWW hook records only non-excluded HTTP/HTTPS URLs; save failures never block browsing."
  (cashpw-browser-test--with-clean-state
    (let ((eww-data '(:url "https://example.org/page")))
      (cashpw-browser-record-eww-url))
    (should (equal cashpw-browser--url-history '("https://example.org/page")))
    (dolist (bad '(nil (:url nil) (:url "") (:url "file:///tmp/a.html")
                       (:url "about:blank") (:url "data:text/html,hi")
                       (:url "https://isbnsearch.org/search?s=123")
                       (:url "https://html.duckduckgo.com/html/?q=test")))
      (let ((eww-data bad))
        (cashpw-browser-record-eww-url)))
    (should (equal cashpw-browser--url-history '("https://example.org/page")))
    ;; Unwritable save target warns instead of aborting `browse-url' or EWW hook.
    (let ((browsed nil)
          (warnings nil))
      (cl-letf (((symbol-function 'cashpw-browser--save-history)
                 (lambda () (signal 'file-error '("Read-only file system"))))
                ((symbol-function 'display-warning)
                 (lambda (_type msg &rest _) (push msg warnings)))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) "https://still-opens.example"))
                ((symbol-function 'browse-url)
                 (lambda (url &rest _) (push url browsed))))
        (cashpw-browser-select-url)
        (let ((eww-data '(:url "https://eww-still-renders.example")))
          (cashpw-browser-record-eww-url)))
      (should (equal browsed '("https://still-opens.example")))
      (should (member "https://eww-still-renders.example"
                      cashpw-browser--url-history))
      (should (= (length warnings) 2)))))

(provide 'cashpw-browser-test)
;;; cashpw-browser-test.el ends here
