;;; cashpw-projectile-titles-test.el --- Tests for cashpw-projectile-titles -*- lexical-binding: t; -*-

;;; Commentary:
;; ERT unit tests for `cashpw-projectile-titles'.

;;; Code:

(require 'ert)
(require 'cashpw-projectile-titles)

(defmacro cashpw-projectile-titles-test--with-clean-state (&rest body)
  "Run BODY with isolated project title state and no static overrides."
  (declare (indent 0))
  `(let ((cashpw-projectile-titles--table (make-hash-table :test 'equal))
         (cashpw-projectile-titles-overrides nil)
         (cashpw-projectile-titles-max-width 45)
         (cashpw-projectile-titles-ellipsis "…")
         (cashpw-projectile-titles-cache-file nil)
         (cashpw-projectile-titles-refresh-functions nil))
     ,@body))

(ert-deftest cashpw-projectile-titles-normalize-path-test ()
  "Paths are abbreviated, slash-terminated, and stripped of text properties."
  (let ((home-proj (expand-file-name "~/proj/dotfiles")))
    (should (equal (cashpw-projectile-titles-normalize-path home-proj)
                   "~/proj/dotfiles/"))
    (should (equal (cashpw-projectile-titles-normalize-path
                    (propertize "/tmp/example" 'face 'bold))
                   "/tmp/example/"))
    (should (equal (get-text-property
                    0 'face
                    (cashpw-projectile-titles-normalize-path
                     (propertize "/tmp/example" 'face 'bold)))
                   nil))
    (should-not (cashpw-projectile-titles-normalize-path ""))
    (should-not (cashpw-projectile-titles-normalize-path nil))))

(ert-deftest cashpw-projectile-titles-truncate-test ()
  "Titles truncate cleanly on word boundaries with full text in `help-echo'."
  (cashpw-projectile-titles-test--with-clean-state
    ;; Short title stays untouched with no help-echo.
    (let ((short (cashpw-projectile-titles-truncate "Short title" 45)))
      (should (equal short "Short title"))
      (should-not (get-text-property 0 'help-echo short)))
    ;; Multi-line / noisy whitespace is collapsed before width check.
    (should (equal (cashpw-projectile-titles-truncate "  Hello\n\tworld  " 45)
                   "Hello world"))
    ;; Word-boundary truncation keeps <= 45 cols and preserves full help-echo.
    (let* ((full "Phase 1) Prototype Pathfinder-client joinability")
           (out (cashpw-projectile-titles-truncate full 45)))
      (should (equal out "Phase 1) Prototype Pathfinder-client…"))
      (should (<= (string-width out) 45))
      (should (equal (get-text-property 0 'help-echo out) full)))
    ;; Single long token without a usable space falls back to hard cut.
    (let* ((full "SupercalifragilisticexpialidociousVeryLongSingleTokenTitle")
           (out (cashpw-projectile-titles-truncate full 45)))
      (should (= (string-width out) 45))
      (should (string-suffix-p "…" out))
      (should (equal (get-text-property 0 'help-echo out) full)))
    ;; Early space (< half budget) does not collapse to a tiny prefix.
    (let* ((full "A SupercalifragilisticexpialidociousVeryLongSecondToken")
           (out (cashpw-projectile-titles-truncate full 45)))
      (should (= (string-width out) 45))
      (should (string-prefix-p "A Supercalifragilistic" out)))
    ;; Blank strings return nil.
    (should-not (cashpw-projectile-titles-truncate "   \n\t " 45))))

(ert-deftest cashpw-projectile-titles-overrides-and-update-test ()
  "Static overrides take precedence and remove-predicate prunes selectively."
  (cashpw-projectile-titles-test--with-clean-state
    (cashpw-projectile-titles-update
     '(("/tmp/alpha" . "Alpha cached")
       ("/tmp/beta/" . "Beta cached")
       ("~/proj/notes" . "Personal notes"))
     :save nil)
    (should (equal (cashpw-projectile-titles-get "/tmp/alpha/") "Alpha cached"))
    (should (equal (cashpw-projectile-titles-get "/tmp/alpha") "Alpha cached"))
    ;; Static override wins regardless of trailing slash.
    (let ((cashpw-projectile-titles-overrides
           '(("/tmp/alpha" . "Alpha override"))))
      (should (equal (cashpw-projectile-titles-get "/tmp/alpha/")
                     "Alpha override")))
    ;; Selective prune removes only matching keys, keeping unrelated entries.
    (cashpw-projectile-titles-update
     '(("/tmp/gamma/" . "Gamma fresh"))
     :remove-predicate (lambda (k) (string-prefix-p "/tmp/" k))
     :save nil)
    (should-not (cashpw-projectile-titles-get "/tmp/alpha/"))
    (should-not (cashpw-projectile-titles-get "/tmp/beta/"))
    (should (equal (cashpw-projectile-titles-get "/tmp/gamma/") "Gamma fresh"))
    (should (equal (cashpw-projectile-titles-get "~/proj/notes/")
                   "Personal notes"))))

(ert-deftest cashpw-projectile-titles-disk-roundtrip-test ()
  "Cache persists atomically with full print fidelity and recovers on corrupt files."
  (let* ((dir (make-temp-file "cashpw-proj-titles-test-" t))
         (cache-file (expand-file-name "sub/project-titles.eld" dir)))
    (unwind-protect
        (cashpw-projectile-titles-test--with-clean-state
          (setq cashpw-projectile-titles-cache-file cache-file)
          ;; Force restrictive print-level/print-length to verify we override them.
          (let ((print-length 1)
                (print-level 1)
                (print-circle t))
            (cashpw-projectile-titles-update
             (list (cons (propertize "/tmp/proj-b" 'face 'bold)
                         (propertize "Title B — UTF-8 …" 'face 'italic))
                   (cons "/tmp/proj-a/" "Title A")
                   (cons "/tmp/proj-c/" "Title C"))
             :save t))
          (should (file-exists-p cache-file))
          ;; Clear memory and reload from disk.
          (cashpw-projectile-titles-clear nil)
          (should-not (cashpw-projectile-titles-get "/tmp/proj-a/"))
          (should (= (cashpw-projectile-titles-load-cache) 3))
          (should (equal (cashpw-projectile-titles-get "/tmp/proj-a/") "Title A"))
          (should (equal (cashpw-projectile-titles-get "/tmp/proj-b/")
                         "Title B — UTF-8 …"))
          (should (equal (cashpw-projectile-titles-get "/tmp/proj-c/") "Title C"))
          ;; Corrupt cache file leaves existing in-memory table intact.
          (with-temp-file cache-file
            (insert "((/broken"))
          (should-not (cashpw-projectile-titles-load-cache))
          (should (equal (cashpw-projectile-titles-get "/tmp/proj-a/") "Title A")))
      (delete-directory dir t))))

(ert-deftest cashpw-projectile-titles-annotate-and-register-test ()
  "Annotator emits fresh aligned Marginalia strings, nil for untitled, and replaces registry entry."
  (cashpw-projectile-titles-test--with-clean-state
    (cashpw-projectile-titles-set
     "/tmp/proj-long/"
     "Phase 1) Prototype Pathfinder-client joinability"
     nil)
    ;; Untitled candidates return nil so Marginalia skips alignment widening.
    (should-not (cashpw-projectile-titles-annotate "/tmp/untitled/"))
    ;; Titled candidate returns fresh aligned string with face and help-echo.
    (dlet ((marginalia-separator "  "))
      (let ((ann1 (cashpw-projectile-titles-annotate "/tmp/proj-long/"))
            (ann2 (cashpw-projectile-titles-annotate "/tmp/proj-long/")))
        (should (stringp ann1))
        (should-not (eq ann1 ann2))
        (should (eq (get-text-property 0 'marginalia--align ann1) t))
        (should (string-suffix-p "Phase 1) Prototype Pathfinder-client…" ann1))
        (should (eq (get-text-property 3 'face ann1) 'marginalia-documentation))
        (should (equal (get-text-property 3 'help-echo ann1)
                       "Phase 1) Prototype Pathfinder-client joinability"))))
    ;; Registration replaces duplicate Projectile defaults cleanly.
    (dlet ((marginalia-annotators
            (list '(projectile-project marginalia-annotate-file builtin none)
                  '(file marginalia-annotate-file builtin none)
                  '(projectile-project old-stale-entry))))
      (cashpw-projectile-titles-register-marginalia)
      (should (= (cl-count 'projectile-project marginalia-annotators :key #'car)
                 1))
      (should (equal (alist-get 'projectile-project marginalia-annotators)
                     '(cashpw-projectile-titles-annotate
                       marginalia-annotate-file
                       builtin
                       none))))))

(ert-deftest cashpw-projectile-titles-orderless-matching-test ()
  "Title-aware Orderless style matches path, full title, negation, and smart-case."
  (cashpw-projectile-titles-test--with-clean-state
    (let* ((p1 "/tmp/projects/alpha/")
           (p2 "/tmp/projects/beta/")
           (p3 "/tmp/projects/gamma/")
           (table (list p1 p2 p3)))
      (cashpw-projectile-titles-set
       p1 "Phase 1) Prototype Pathfinder-client joinability" nil)
      (cashpw-projectile-titles-set
       p2 "Update launchpad to support DAL" nil)
      ;; Exercise matching via a minimal `orderless-compile' stub so tests run
      ;; hermetically without `orderless' on `load-path'.
      (cl-letf (((symbol-function 'orderless-compile)
                 (lambda (pattern &rest _)
                   (cons nil
                         (mapcar #'regexp-quote
                                 (split-string pattern " " t))))))
        (dlet ((orderless-smart-case t)
               (completion-lazy-hilit nil))
          ;; Matches word past 45-char display truncation ("joinability").
          (let ((res (cashpw-projectile-titles-orderless-all-completions
                      "joinability" table nil 11)))
            (should (equal res (cons p1 0))))
          ;; Multi-component query spanning both path ("alpha") and title ("join").
          (let ((res (cashpw-projectile-titles-orderless-all-completions
                      "alpha join" table nil 10)))
            (should (equal res (cons p1 0))))
          ;; Smart-case: uppercase "DAL" matches p2 only.
          (let ((res (cashpw-projectile-titles-orderless-all-completions
                      "DAL" table nil 3)))
            (should (equal res (cons p2 0))))
          (should-not (cashpw-projectile-titles-orderless-all-completions
                       "JOINABILITY" table nil 11))
          ;; Untitled project still matches on path alone.
          (let ((res (cashpw-projectile-titles-orderless-all-completions
                      "gamma" table nil 5)))
            (should (equal res (cons p3 0))))
          ;; try-completion returns unique match or preserves multi-match input.
          (should (equal (cashpw-projectile-titles-orderless-try-completion
                          "joinability" table nil 11)
                         (cons p1 (length p1))))
          (should (equal (cashpw-projectile-titles-orderless-try-completion
                          "projects" table nil 8)
                         (cons "projects" 8)))
          (should-not (cashpw-projectile-titles-orderless-try-completion
                       "nonexistent" table nil 11)))))
    ;; Registration installs style and category override without duplicates.
    (dlet ((completion-styles-alist (list '(basic foo bar "doc")))
           (completion-category-overrides
            (list '(file (styles orderless partial-completion))
                  '(projectile-project (styles old)))))
      (cashpw-projectile-titles-register-orderless)
      (should (assq 'cashpw-projectile-titles-orderless completion-styles-alist))
      (should (= (cl-count 'projectile-project completion-category-overrides :key #'car)
                 1))
      (should (equal (alist-get 'projectile-project completion-category-overrides)
                     '((styles cashpw-projectile-titles-orderless basic))))
      ;; Unrelated categories stay untouched.
      (should (equal (alist-get 'file completion-category-overrides)
                     '((styles orderless partial-completion)))))))

(ert-deftest cashpw-projectile-titles-refresh-hook-test ()
  "Refresh passes completion callback to all registered providers."
  (cashpw-projectile-titles-test--with-clean-state
    (let ((calls 0)
          (completed 0))
      (add-hook 'cashpw-projectile-titles-refresh-functions
                (lambda (done)
                  (setq calls (1+ calls))
                  (funcall done)))
      (cashpw-projectile-titles-refresh
       (lambda () (setq completed (1+ completed))))
      (should (= calls 1))
      (should (= completed 1)))))

(provide 'cashpw-projectile-titles-test)
;;; cashpw-projectile-titles-test.el ends here
