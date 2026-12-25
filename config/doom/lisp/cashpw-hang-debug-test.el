;;; cashpw-hang-debug-test.el --- Tests for cashpw-hang-debug.el -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic offline ERT suite for `cashpw-hang-debug'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'cashpw-hang-debug)

(defun cashpw-hang-debug-test--make-state-dir ()
  "Create an isolated temporary state directory with mode `0700'."
  (let ((dir (make-temp-file "cashpw-hang-debug-test-" t)))
    (set-file-modes dir #o700)
    dir))

(defun cashpw-hang-debug-test--write-marker (state-dir payload)
  "Write JSON PAYLOAD (alist or raw string) to `.req-<pid>.json' in STATE-DIR."
  (let ((req (expand-file-name (format ".req-%d.json" (emacs-pid)) state-dir)))
    (with-temp-file req
      (insert (if (stringp payload) payload (json-encode payload))))
    req))

(ert-deftest cashpw-hang-debug-test-absent-marker-forwards-untouched ()
  "Absent marker forwards directly to `orig-fn' without mutating flags."
  (let* ((state-dir (cashpw-hang-debug-test--make-state-dir))
         (cashpw-hang-debug-state-dir state-dir)
         (cashpw-hang-debug--suppress-exit-until nil)
         (debug-on-quit t)
         (forwarded nil))
    (unwind-protect
        (let ((res (cashpw-hang-debug--around-debug
                    (lambda (&rest a) (setq forwarded a) :orig-result)
                    'error '(error "boom"))))
          (should (eq res :orig-result))
          (should (equal forwarded '(error (error "boom"))))
          (should (eq debug-on-quit t)))
      (delete-directory state-dir t))))

(ert-deftest cashpw-hang-debug-test-stale-and-invalid-markers-deleted-and-forwarded ()
  "Stale, malformed, unknown-mode, or out-of-tree markers are deleted and ignored."
  (let* ((state-dir (cashpw-hang-debug-test--make-state-dir))
         (outside-dir (cashpw-hang-debug-test--make-state-dir))
         (bundle-dir (expand-file-name "bundle" state-dir))
         (cashpw-hang-debug-state-dir state-dir)
         (cashpw-hang-debug--suppress-exit-until nil))
    (unwind-protect
        (progn
          (make-directory bundle-dir t)
          (dolist (payload
                   (list
                    ;; Stale timestamp
                    `((mode . "dump")
                      (out . ,(expand-file-name "stale.txt" bundle-dir))
                      (ts . ,(- (float-time) 60.0)))
                    ;; Far-future timestamp
                    `((mode . "dump")
                      (out . ,(expand-file-name "future.txt" bundle-dir))
                      (ts . ,(+ (float-time) 60.0)))
                    ;; Invalid mode
                    `((mode . "kill")
                      (out . ,(expand-file-name "badmode.txt" bundle-dir))
                      (ts . ,(float-time)))
                    ;; Path traversal outside state-dir
                    `((mode . "dump")
                      (out . ,(expand-file-name "escape.txt" outside-dir))
                      (ts . ,(float-time)))
                    ;; Malformed JSON
                    "{not valid json"))
            (let ((req (cashpw-hang-debug-test--write-marker state-dir payload))
                  (called nil))
              (should (eq (cashpw-hang-debug--around-debug
                           (lambda (&rest _) (setq called t) :orig)
                           'error '(quit))
                          :orig))
              (should called)
              (should-not (file-exists-p req)))))
      (delete-directory state-dir t)
      (delete-directory outside-dir t))))

(ert-deftest cashpw-hang-debug-test-symlink-escape-rejected ()
  "Output path traversing a symlink pointing outside STATE-DIR is rejected."
  (let* ((state-dir (cashpw-hang-debug-test--make-state-dir))
         (outside-dir (cashpw-hang-debug-test--make-state-dir))
         (link-dir (expand-file-name "link-bundle" state-dir))
         (cashpw-hang-debug-state-dir state-dir))
    (unwind-protect
        (progn
          (make-symbolic-link outside-dir link-dir)
          (should-not (cashpw-hang-debug--valid-output-path-p
                       (expand-file-name "lisp-backtrace.txt" link-dir)
                       state-dir)))
      (delete-directory state-dir t)
      (delete-directory outside-dir t))))

(ert-deftest cashpw-hang-debug-test-valid-dump-writes-0600-resets-flags-no-hooks ()
  "Valid `dump' marker writes atomic `0600' report, resets flags, skips hooks."
  (let* ((state-dir (cashpw-hang-debug-test--make-state-dir))
         (bundle-dir (expand-file-name "20261224-100000-test" state-dir))
         (out-file (expand-file-name "lisp-backtrace.txt" bundle-dir))
         (cashpw-hang-debug-state-dir state-dir)
         (cashpw-hang-debug--suppress-exit-until nil)
         (debug-on-quit t)
         (orig-called nil)
         (hook-fired nil)
         (after-change-major-mode-hook
          (cons (lambda () (setq hook-fired t)) after-change-major-mode-hook))
         (backtrace-mode-hook (list (lambda () (setq hook-fired t)))))
    (unwind-protect
        (progn
          (make-directory bundle-dir t)
          (let ((req (cashpw-hang-debug-test--write-marker
                      state-dir
                      `((mode . "dump") (out . ,out-file) (ts . ,(float-time))))))
            (cl-letf (((symbol-function 'backtrace-to-string)
                       (lambda (&rest _)
                         (error "backtrace-to-string must never be called"))))
              (let ((res (cashpw-hang-debug--around-debug
                          (lambda (&rest _) (setq orig-called t) :orig)
                          'error '(quit))))
                (should (null res))
                (should-not orig-called)
                (should-not hook-fired)
                (should-not (file-exists-p req))
                (should-not debug-on-quit)
                (should-not debug-on-next-call)
                (should (file-regular-p out-file))
                (should (= (logand (file-modes out-file) #o777) #o600))
                (let ((content (with-temp-buffer
                                 (insert-file-contents out-file)
                                 (buffer-string))))
                  (should (string-match-p "=== Emacs Lisp Hang Diagnostics ===" content))
                  (should (string-match-p "mode: dump" content))
                  (should (string-match-p "timer-event-last:" content))
                  (should (string-match-p "=== Lisp Backtrace (mapbacktrace) ===" content))
                  (should (string-match-p "=== Timers ===" content))
                  (should (string-match-p "=== Processes ===" content))
                  (should (string-match-p "=== Buffers (metadata only) ===" content))
                  (should (string-match-p "=== \\*Messages\\* Tail ===" content)))))))
      (delete-directory state-dir t))))

(ert-deftest cashpw-hang-debug-test-post-unwind-exit-suppressed-without-double-dump ()
  "Paired `(exit VALUE)' after armed `(lambda)' returns VALUE without re-entering `debug'."
  (let* ((state-dir (cashpw-hang-debug-test--make-state-dir))
         (bundle-dir (expand-file-name "bundle" state-dir))
         (out-file (expand-file-name "lisp-backtrace.txt" bundle-dir))
         (cashpw-hang-debug-state-dir state-dir)
         (cashpw-hang-debug--suppress-exit-until nil)
         (debug-on-quit t)
         (orig-calls 0))
    (unwind-protect
        (progn
          (make-directory bundle-dir t)
          (cashpw-hang-debug-test--write-marker
           state-dir
           `((mode . "dump") (out . ,out-file) (ts . ,(float-time))))
          ;; First call: armed `(lambda)' consumes marker and writes dump.
          (should (null (cashpw-hang-debug--around-debug
                         (lambda (&rest _) (setq orig-calls (1+ orig-calls)) :orig)
                         'lambda)))
          (should (= orig-calls 0))
          (should (file-regular-p out-file))
          ;; Second call: immediate `(exit VALUE)' returns VALUE without calling orig-fn.
          (should (equal (cashpw-hang-debug--around-debug
                          (lambda (&rest _) (setq orig-calls (1+ orig-calls)) :orig)
                          'exit "Quit emacsclient request")
                         "Quit emacsclient request"))
          (should (= orig-calls 0))
          ;; Third call: subsequent unrelated `debug' forwards normally to orig-fn.
          (should (eq (cashpw-hang-debug--around-debug
                       (lambda (&rest _) (setq orig-calls (1+ orig-calls)) :orig)
                       'error '(error "real"))
                      :orig))
          (should (= orig-calls 1)))
      (delete-directory state-dir t))))

(ert-deftest cashpw-hang-debug-test-unwind-mode-calls-top-level ()
  "Valid `unwind' marker writes dump and invokes `top-level'."
  (let* ((state-dir (cashpw-hang-debug-test--make-state-dir))
         (bundle-dir (expand-file-name "bundle" state-dir))
         (out-file (expand-file-name "lisp-backtrace.txt" bundle-dir))
         (cashpw-hang-debug-state-dir state-dir)
         (cashpw-hang-debug--suppress-exit-until nil)
         (top-level-called nil))
    (unwind-protect
        (progn
          (make-directory bundle-dir t)
          (cashpw-hang-debug-test--write-marker
           state-dir
           `((mode . "unwind") (out . ,out-file) (ts . ,(float-time))))
          (cl-letf (((symbol-function 'top-level)
                     (lambda () (setq top-level-called t) :unwound)))
            (should (eq (cashpw-hang-debug--around-debug
                         (lambda (&rest _) (error "orig-fn must not run"))
                         'error '(quit))
                        :unwound))
            (should top-level-called)
            (should (file-regular-p out-file))))
      (delete-directory state-dir t))))

(ert-deftest cashpw-hang-debug-test-circular-data-and-frame-and-message-caps ()
  "Circular structures, huge buffers, and long `*Messages*' remain bounded."
  (let* ((circ (list 1 2 3))
         (cashpw-hang-debug-max-frame-chars 64)
         (cashpw-hang-debug-max-messages-lines 5)
         (cashpw-hang-debug-max-messages-bytes 512)
         (secret-buf (generate-new-buffer " *hang-secret-content*"))
         (orig-msg-buf (get-buffer "*Messages*")))
    (setcdr (last circ) circ)
    (unwind-protect
        (progn
          (with-current-buffer secret-buf
            (insert "SUPER_SECRET_BUFFER_BODY_DO_NOT_DUMP"))
          (let ((print-circle t)
                (print-length 16)
                (print-level 4))
            (let ((formatted (cashpw-hang-debug--safe-prin1 circ 64)))
              (should (stringp formatted))
              (should (<= (length formatted) 64)))
            (let ((bufs-report (cashpw-hang-debug--format-buffers)))
              (should (string-match-p "\\*hang-secret-content\\*" bufs-report))
              (should-not (string-match-p "SUPER_SECRET_BUFFER_BODY" bufs-report))))
          ;; Verify `*Messages*' tail caps lines and bytes cleanly.
          (with-current-buffer (get-buffer-create "*Messages*")
            (let ((inhibit-read-only t))
              (save-excursion
                (goto-char (point-max))
                (dotimes (i 20)
                  (insert (format "msg-line-%02d\n" i))))))
          (let* ((tail (cashpw-hang-debug--format-messages-tail))
                 (lines (split-string tail "\n" t)))
            (should (<= (length lines) 6))
            (should (string-match-p "msg-line-19" tail))
            (should-not (string-match-p "msg-line-01" tail))))
      (when (buffer-live-p secret-buf)
        (kill-buffer secret-buf))
      (unless orig-msg-buf
        (when-let* ((mb (get-buffer "*Messages*")))
          (kill-buffer mb))))))

(ert-deftest cashpw-hang-debug-test-reentrancy-and-write-error-demotion ()
  "Re-entrancy guard returns nil and write failures never propagate errors."
  (let* ((state-dir (cashpw-hang-debug-test--make-state-dir))
         (bundle-dir (expand-file-name "bundle" state-dir))
         (out-file (expand-file-name "lisp-backtrace.txt" bundle-dir))
         (cashpw-hang-debug-state-dir state-dir)
         (cashpw-hang-debug--suppress-exit-until nil))
    (unwind-protect
        (progn
          (make-directory bundle-dir t)
          ;; Re-entrancy guard short-circuits immediately.
          (let ((cashpw-hang-debug--in-progress t)
                (orig-called nil))
            (should (null (cashpw-hang-debug--around-debug
                           (lambda (&rest _) (setq orig-called t))
                           'error '(quit))))
            (should-not orig-called))
          ;; Write failure is swallowed cleanly without breaking dump mode.
          (cashpw-hang-debug-test--write-marker
           state-dir
           `((mode . "dump") (out . ,out-file) (ts . ,(float-time))))
          (cl-letf (((symbol-function 'cashpw-hang-debug--write-atomic)
                     (lambda (&rest _) (error "disk full"))))
            (should (null (cashpw-hang-debug--around-debug
                           (lambda (&rest _) (error "orig-fn must not run"))
                           'error '(quit))))))
      (delete-directory state-dir t))))

(ert-deftest cashpw-hang-debug-test-real-debug-on-next-call-resumes-cleanly ()
  "Real evaluator `debug-on-next-call' dumps once, resets flags, and returns value."
  (let* ((state-dir (cashpw-hang-debug-test--make-state-dir))
         (bundle-dir (expand-file-name "bundle" state-dir))
         (out-file (expand-file-name "lisp-backtrace.txt" bundle-dir))
         (cashpw-hang-debug-state-dir state-dir)
         (cashpw-hang-debug--suppress-exit-until nil)
         (orig-event debug-on-event)
         (orig-doq debug-on-quit)
         (was-advised (advice-member-p #'cashpw-hang-debug--around-debug 'debug)))
    (unwind-protect
        (progn
          (make-directory bundle-dir t)
          (cashpw-hang-debug-setup)
          (cashpw-hang-debug-test--write-marker
           state-dir
           `((mode . "dump") (out . ,out-file) (ts . ,(float-time))))
          (setq debug-on-quit t)
          (let ((result (eval '(progn (setq debug-on-next-call t) (+ 1 2)) t)))
            (should (= result 3))
            (should-not debug-on-quit)
            (should-not debug-on-next-call)
            (should (file-regular-p out-file))
            (should (= (logand (file-modes out-file) #o777) #o600))))
      (setq debug-on-event orig-event
            debug-on-quit orig-doq
            debug-on-next-call nil)
      (unless was-advised
        (cashpw-hang-debug-teardown))
      (delete-directory state-dir t))))

(ert-deftest cashpw-hang-debug-test-setup-and-teardown ()
  "Setup sets `debug-on-event' and installs advice; teardown removes it."
  (let ((orig-event debug-on-event)
        (was-advised (advice-member-p #'cashpw-hang-debug--around-debug 'debug)))
    (unwind-protect
        (progn
          (cashpw-hang-debug-setup)
          (should (eq debug-on-event 'sigusr2))
          (should (advice-member-p #'cashpw-hang-debug--around-debug 'debug))
          (cashpw-hang-debug-teardown)
          (should-not (advice-member-p #'cashpw-hang-debug--around-debug 'debug)))
      (setq debug-on-event orig-event)
      (if was-advised
          (advice-add 'debug :around #'cashpw-hang-debug--around-debug)
        (advice-remove 'debug #'cashpw-hang-debug--around-debug)))))

(provide 'cashpw-hang-debug-test)
;;; cashpw-hang-debug-test.el ends here
