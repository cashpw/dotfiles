;;; cashpw-hang-debug.el --- Armed SIGUSR2 hang diagnostics for Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: debugging, tools
;; Package-Requires: ((emacs "29.1"))
;; Version: 0.1.0

;;; Commentary:

;; Sentinel-gated `:around' advice on `debug' that writes a hook-free Lisp
;; forensic dump when armed by an external capture tool (`emacs-hang-dump.py
;; --lisp' or `--recover') and leaves normal interactive debugging untouched.
;;
;; Design invariants:
;; 1. Never runs unless `<state-dir>/.req-<emacs-pid>.json' exists, parses as
;;    valid JSON, has a fresh timestamp within `cashpw-hang-debug-request-ttl',
;;    specifies mode `"dump"' or `"unwind"', and targets an output file inside
;;    `<state-dir>'.  Absent, stale, or invalid markers are ignored (stale or
;;    invalid markers are deleted) and `debug' forwards straight to `orig-fn',
;;    preserving `toggle-debug-on-error', `debug-on-entry', and `C-g'.
;; 2. Deletes the armed marker first and resets `debug-on-quit' and
;;    `debug-on-next-call' to nil, avoiding Emacs 31.1's permanent
;;    `debug-on-quit=t' mutation and post-unwind double dumps.  Also suppresses
;;    the paired post-unwind `(exit VALUE)' callback that Emacs emits after a
;;    `(lambda)' or `(t)' debugger entry, returning `VALUE' cleanly.
;; 3. Formats stack frames via hook-free `mapbacktrace' (never
;;    `backtrace-to-string', which invokes `backtrace-mode' and major-mode
;;    hooks and overrides `print-circle') with strict frame, line, and
;;    `*Messages*' size bounds and atomic `0600' file creation.

;;; Code:

(require 'cl-lib)
(require 'debug)
(require 'subr-x)
(require 'timer)

(defvar timer-event-last)
(defvar timer-event-last-1)
(defvar timer-event-last-2)
(defvar write-region-inhibit-fsync)

(defgroup cashpw-hang-debug nil
  "Armed `SIGUSR2' hang capture diagnostics."
  :group 'debug
  :prefix "cashpw-hang-debug-")

(defcustom cashpw-hang-debug-state-dir nil
  "Directory storing hang capture bundles and armed `.req-<pid>.json' markers.
When nil, resolves to `${XDG_STATE_HOME:-~/.local/state}/emacs-hangs'."
  :type '(choice (const :tag "Default XDG state dir" nil)
                 directory)
  :group 'cashpw-hang-debug)

(defcustom cashpw-hang-debug-request-ttl 15.0
  "Maximum age in seconds for an armed `.req-<pid>.json' request marker."
  :type 'number
  :group 'cashpw-hang-debug)

(defcustom cashpw-hang-debug-max-frames 128
  "Maximum number of Lisp backtrace frames written per hang dump."
  :type 'integer
  :group 'cashpw-hang-debug)

(defcustom cashpw-hang-debug-max-frame-chars 512
  "Maximum number of characters formatted per backtrace frame."
  :type 'integer
  :group 'cashpw-hang-debug)

(defcustom cashpw-hang-debug-max-messages-lines 200
  "Maximum number of trailing `*Messages*' lines included in a hang dump."
  :type 'integer
  :group 'cashpw-hang-debug)

(defcustom cashpw-hang-debug-max-messages-bytes 32768
  "Maximum number of trailing `*Messages*' bytes included in a hang dump."
  :type 'integer
  :group 'cashpw-hang-debug)

(defconst cashpw-hang-debug--max-future-skew 5.0
  "Allowed forward clock skew in seconds when validating marker timestamps.")

(defconst cashpw-hang-debug--max-timers 50
  "Maximum timers printed per timer list.")

(defconst cashpw-hang-debug--max-buffers 200
  "Maximum buffer metadata rows printed per hang dump.")

(defvar cashpw-hang-debug--in-progress nil
  "Non-nil while `cashpw-hang-debug' is writing a dump (re-entrancy guard).")

(defvar cashpw-hang-debug--suppress-exit-until nil
  "Epoch deadline until which a paired `(exit VALUE)' debug call is suppressed.")

(defun cashpw-hang-debug--state-dir ()
  "Return the resolved hang capture state directory."
  (if (and (stringp cashpw-hang-debug-state-dir)
           (not (string-empty-p cashpw-hang-debug-state-dir)))
      (expand-file-name cashpw-hang-debug-state-dir)
    (let ((xdg (getenv "XDG_STATE_HOME")))
      (expand-file-name
       "emacs-hangs"
       (if (and (stringp xdg) (not (string-empty-p xdg)))
           xdg
         "~/.local/state")))))

(defun cashpw-hang-debug--valid-output-path-p (out state-dir)
  "Return non-nil if OUT is an absolute non-symlink path inside STATE-DIR."
  (let ((file-name-handler-alist nil))
    (and (stringp out)
         (not (string-empty-p out))
         (file-name-absolute-p out)
         (not (directory-name-p out))
         (file-directory-p state-dir)
         (let* ((expanded (expand-file-name out))
                (base (file-name-nondirectory expanded))
                (parent (file-name-directory expanded)))
           (and (not (string-empty-p base))
                (not (member base '("." "..")))
                (not (file-symlink-p expanded))
                (stringp parent)
                (file-directory-p parent)
                (let ((root-true (file-name-as-directory (file-truename state-dir)))
                      (parent-true (file-name-as-directory (file-truename parent))))
                  (string-prefix-p root-true parent-true)))))))

(defun cashpw-hang-debug--consume-request ()
  "Atomically inspect and delete `.req-<pid>.json'.
Return a plist `(:mode MODE :out PATH :ts TS)' when valid and fresh, else nil."
  (let* ((file-name-handler-alist nil)
         (state-dir (cashpw-hang-debug--state-dir))
         (req-file (expand-file-name (format ".req-%d.json" (emacs-pid))
                                     state-dir)))
    (when (and (file-regular-p req-file)
               (not (file-symlink-p req-file)))
      (let ((raw (condition-case nil
                     (with-temp-buffer
                       (insert-file-contents-literally req-file)
                       (buffer-string))
                   (error nil))))
        ;; Delete the armed marker before any dump work or unwind so stale,
        ;; invalid, or post-unwind calls cannot re-enter the handler.
        (ignore-errors (delete-file req-file))
        (when (and (stringp raw) (not (string-empty-p raw)))
          (let ((parsed (condition-case nil
                            (json-parse-string raw :object-type 'alist)
                          (error nil))))
            (when (listp parsed)
              (let ((mode (alist-get 'mode parsed))
                    (out (alist-get 'out parsed))
                    (ts (alist-get 'ts parsed))
                    (now (float-time)))
                (when (and (member mode '("dump" "unwind"))
                           (numberp ts)
                           (<= (- now ts) cashpw-hang-debug-request-ttl)
                           (<= (- ts now) cashpw-hang-debug--max-future-skew)
                           (cashpw-hang-debug--valid-output-path-p out state-dir))
                  (list :mode mode :out (expand-file-name out) :ts ts))))))))))

(defun cashpw-hang-debug--safe-prin1 (obj &optional max-chars)
  "Format OBJ with bounded print settings and optional MAX-CHARS cap."
  (let* ((raw (condition-case err
                  (prin1-to-string obj)
                (error (format "<print-error: %S>" err))))
         (limit (or max-chars cashpw-hang-debug-max-frame-chars)))
    (if (and (integerp limit) (> limit 3) (> (length raw) limit))
        (concat (substring raw 0 (- limit 3)) "...")
      raw)))

(defun cashpw-hang-debug--format-backtrace (&optional base)
  "Format current Lisp backtrace via hook-free `mapbacktrace' starting at BASE."
  (let ((frames nil)
        (total 0)
        (limit (max 1 cashpw-hang-debug-max-frames)))
    (condition-case err
        (mapbacktrace
         (lambda (evald func args _flags)
           (setq total (1+ total))
           (when (<= total limit)
             (let* ((prefix (if evald "  " "  *"))
                    (call (if args (cons func args) (list func)))
                    (text (cashpw-hang-debug--safe-prin1
                           call cashpw-hang-debug-max-frame-chars)))
               (push (format "%s%3d: %s" prefix total text) frames))))
         base)
      (error
       (push (format "  <mapbacktrace-error: %s>"
                     (cashpw-hang-debug--safe-prin1 err 256))
             frames)))
    (let ((lines (nreverse frames)))
      (when (> total limit)
        (setq lines (append lines
                            (list (format "  ... (%d more frames omitted)"
                                          (- total limit))))))
      (if lines
          (string-join lines "\n")
        "  <no frames>"))))

(defun cashpw-hang-debug--format-timer (tm)
  "Format a single timer object TM safely."
  (if (timerp tm)
      (format "fn=%s repeat=%s idle=%s triggered=%s"
              (cashpw-hang-debug--safe-prin1 (timer--function tm) 160)
              (cashpw-hang-debug--safe-prin1 (timer--repeat-delay tm) 32)
              (cashpw-hang-debug--safe-prin1 (timer--idle-delay tm) 32)
              (cashpw-hang-debug--safe-prin1 (timer--triggered tm) 16))
    (cashpw-hang-debug--safe-prin1 tm 160)))

(defun cashpw-hang-debug--format-timer-list (label timers)
  "Format TIMERS under heading LABEL."
  (let* ((count (if (listp timers) (length timers) 0))
         (lines (list (format "%s (%d):" label count)))
         (idx 0))
    (when (listp timers)
      (dolist (tm timers)
        (setq idx (1+ idx))
        (when (<= idx cashpw-hang-debug--max-timers)
          (push (format "  %2d: %s" idx (cashpw-hang-debug--format-timer tm))
                lines)))
      (when (> count cashpw-hang-debug--max-timers)
        (push (format "  ... (%d more timers omitted)"
                      (- count cashpw-hang-debug--max-timers))
              lines)))
    (string-join (nreverse lines) "\n")))

(defun cashpw-hang-debug--format-processes ()
  "Format active Emacs subprocess/network/server process summaries."
  (let* ((procs (condition-case nil (process-list) (error nil)))
         (lines (list (format "processes (%d):" (length procs)))))
    (dolist (proc procs)
      (push (condition-case err
                (format "  name=%s status=%s type=%s pid=%s filter=%s sentinel=%s cmd=%s"
                        (cashpw-hang-debug--safe-prin1 (process-name proc) 64)
                        (process-status proc)
                        (process-type proc)
                        (or (process-id proc) "-")
                        (cashpw-hang-debug--safe-prin1 (process-filter proc) 64)
                        (cashpw-hang-debug--safe-prin1 (process-sentinel proc) 64)
                        (cashpw-hang-debug--safe-prin1 (process-command proc) 128))
              (error (format "  <process-error: %s>"
                             (cashpw-hang-debug--safe-prin1 err 128))))
            lines))
    (string-join (nreverse lines) "\n")))

(defun cashpw-hang-debug--format-buffers ()
  "Format buffer metadata table without copying buffer contents."
  (let* ((bufs (condition-case nil (buffer-list) (error nil)))
         (count (length bufs))
         (lines (list (format "buffers (%d):" count)))
         (idx 0))
    (dolist (buf bufs)
      (setq idx (1+ idx))
      (when (and (buffer-live-p buf) (<= idx cashpw-hang-debug--max-buffers))
        (push (condition-case err
                  (with-current-buffer buf
                    (format "  name=%s mode=%s size=%d mod=%s file=%s"
                            (cashpw-hang-debug--safe-prin1 (buffer-name buf) 96)
                            major-mode
                            (buffer-size)
                            (if (buffer-modified-p buf) "t" "nil")
                            (if buffer-file-name
                                (cashpw-hang-debug--safe-prin1 buffer-file-name 160)
                              "-")))
                (error (format "  <buffer-error: %s>"
                               (cashpw-hang-debug--safe-prin1 err 128))))
              lines)))
    (when (> count cashpw-hang-debug--max-buffers)
      (push (format "  ... (%d more buffers omitted)"
                    (- count cashpw-hang-debug--max-buffers))
            lines))
    (string-join (nreverse lines) "\n")))

(defun cashpw-hang-debug--format-messages-tail ()
  "Return the bounded tail of `*Messages*' capped by line and byte limits."
  (let ((buf (get-buffer "*Messages*")))
    (if (not (buffer-live-p buf))
        "<*Messages* buffer absent>"
      (condition-case err
          (with-current-buffer buf
            (save-excursion
              (let* ((end (point-max))
                     (line-start (progn
                                   (goto-char end)
                                   (forward-line (- (max 1 cashpw-hang-debug-max-messages-lines)))
                                   (point)))
                     (raw (buffer-substring-no-properties line-start end))
                     (max-bytes (max 256 cashpw-hang-debug-max-messages-bytes)))
                (if (> (string-bytes raw) max-bytes)
                    (let* ((encoded (encode-coding-string raw 'utf-8-unix))
                           (slice (substring encoded (- (length encoded) max-bytes)))
                           (decoded (decode-coding-string slice 'utf-8-unix)))
                      (concat "... [truncated to byte limit]\n" decoded))
                  raw))))
        (error (format "<messages-error: %s>"
                       (cashpw-hang-debug--safe-prin1 err 128)))))))

(defun cashpw-hang-debug--build-report (mode debug-args snapshot &optional base)
  "Build the full diagnostic report string.
MODE is \"dump\" or \"unwind\"; DEBUG-ARGS is the argument list passed to
`debug'; SNAPSHOT holds caller flags captured prior to advice bindings; BASE is
the frame base passed to `mapbacktrace'."
  (let ((inhibit-quit t)
        (inhibit-redisplay t)
        (gc-cons-threshold most-positive-fixnum)
        (print-circle t)
        (print-length 16)
        (print-level 4)
        (print-escape-newlines t)
        (print-escape-control-characters t)
        (file-name-handler-alist nil))
    (string-join
     (list
      "=== Emacs Lisp Hang Diagnostics ==="
      (format "timestamp: %s (%.3f)"
              (format-time-string "%Y-%m-%dT%H:%M:%S%z")
              (float-time))
      (format "pid: %d" (emacs-pid))
      (format "mode: %s" mode)
      (format "emacs-version: %s" (replace-regexp-in-string "\n" " " (emacs-version)))
      (format "current-buffer: %s" (cashpw-hang-debug--safe-prin1 (buffer-name) 128))
      (format "major-mode: %s" major-mode)
      (format "buffer-file-name: %s"
              (if buffer-file-name
                  (cashpw-hang-debug--safe-prin1 buffer-file-name 200)
                "-"))
      (format "this-command: %s" (cashpw-hang-debug--safe-prin1 this-command 128))
      (format "last-command: %s" (cashpw-hang-debug--safe-prin1 last-command 128))
      (format "debug-args: %s" (cashpw-hang-debug--safe-prin1 debug-args 256))
      (format "flags: inhibit-quit=%S inhibit-redisplay=%S quit-flag=%S orig-debug-on-quit=%S orig-debug-on-next-call=%S noninteractive=%S"
              (plist-get snapshot :inhibit-quit)
              (plist-get snapshot :inhibit-redisplay)
              (plist-get snapshot :quit-flag)
              (plist-get snapshot :debug-on-quit)
              (plist-get snapshot :debug-on-next-call)
              noninteractive)
      (format "gc: gcs-done=%d gc-elapsed=%.4fs" gcs-done gc-elapsed)
      (format "timer-event-last: %s"
              (cashpw-hang-debug--format-timer (bound-and-true-p timer-event-last)))
      (format "timer-event-last-1: %s"
              (cashpw-hang-debug--format-timer (bound-and-true-p timer-event-last-1)))
      (format "timer-event-last-2: %s"
              (cashpw-hang-debug--format-timer (bound-and-true-p timer-event-last-2)))
      ""
      "=== Lisp Backtrace (mapbacktrace) ==="
      (cashpw-hang-debug--format-backtrace base)
      ""
      "=== Timers ==="
      (cashpw-hang-debug--format-timer-list "timer-list" timer-list)
      (cashpw-hang-debug--format-timer-list "timer-idle-list" timer-idle-list)
      ""
      "=== Processes ==="
      (cashpw-hang-debug--format-processes)
      ""
      "=== Buffers (metadata only) ==="
      (cashpw-hang-debug--format-buffers)
      ""
      "=== *Messages* Tail ==="
      (cashpw-hang-debug--format-messages-tail)
      "")
     "\n")))

(defun cashpw-hang-debug--write-atomic (out content)
  "Atomically write CONTENT to OUT with mode `0600'."
  (let* ((file-name-handler-alist nil)
         (write-region-inhibit-fsync t)
         (coding-system-for-write 'utf-8-unix)
         (dir (file-name-directory out))
         (base (file-name-nondirectory out))
         (tmp (expand-file-name (format ".%s.%d.tmp" base (emacs-pid)) dir)))
    (unwind-protect
        (progn
          (with-file-modes #o600
            (write-region content nil tmp nil 'silent))
          (rename-file tmp out t))
      (when (file-exists-p tmp)
        (ignore-errors (delete-file tmp))))))

(cl-defun cashpw-hang-debug--around-debug (orig-fn &rest args)
  "Around advice on `debug' handling armed hang dump requests.
When no fresh `.req-<pid>.json' marker exists, forwards directly to ORIG-FN
with ARGS untouched."
  ;; Prevent recursive entry if an error occurs while dumping.
  (when cashpw-hang-debug--in-progress
    (cl-return-from cashpw-hang-debug--around-debug nil))
  ;; Suppress Emacs 31.1's paired post-unwind `(exit VALUE)' callback that
  ;; follows a handled `(lambda)' or `(t)' entry without entering `debug'.
  (when (and cashpw-hang-debug--suppress-exit-until
             (eq (car args) 'exit)
             (<= (float-time) cashpw-hang-debug--suppress-exit-until))
    (setq cashpw-hang-debug--suppress-exit-until nil)
    (cl-return-from cashpw-hang-debug--around-debug (cadr args)))
  (setq cashpw-hang-debug--suppress-exit-until nil)
  (let ((req (cashpw-hang-debug--consume-request)))
    (unless req
      (cl-return-from cashpw-hang-debug--around-debug (apply orig-fn args)))
    (let* ((mode (plist-get req :mode))
           (out (plist-get req :out))
           (snapshot (list :inhibit-quit inhibit-quit
                           :inhibit-redisplay inhibit-redisplay
                           :quit-flag quit-flag
                           :debug-on-quit debug-on-quit
                           :debug-on-next-call debug-on-next-call)))
      ;; Undo Emacs 31.1's permanent `debug-on-quit=t' SIGUSR2 side effect and
      ;; clear single-step state before running any diagnostic code.
      (setq debug-on-quit nil
            debug-on-next-call nil)
      (when (and (equal mode "dump")
                 (memq (car args) '(lambda t)))
        (setq cashpw-hang-debug--suppress-exit-until (+ (float-time) 5.0)))
      (let ((cashpw-hang-debug--in-progress t))
        (condition-case nil
            (let ((report (cashpw-hang-debug--build-report
                           mode args snapshot #'cashpw-hang-debug--around-debug)))
              (cashpw-hang-debug--write-atomic out report))
          (error nil)))
      (if (equal mode "unwind")
          (top-level)
        nil))))

;;;###autoload
(defun cashpw-hang-debug-setup ()
  "Enable `SIGUSR2' debug entry and install sentinel-gated `debug' advice."
  (interactive)
  (require 'debug)
  (setq debug-on-event 'sigusr2)
  (advice-add 'debug :around #'cashpw-hang-debug--around-debug))

;;;###autoload
(defun cashpw-hang-debug-teardown ()
  "Remove sentinel-gated `debug' advice."
  (interactive)
  (advice-remove 'debug #'cashpw-hang-debug--around-debug))

(provide 'cashpw-hang-debug)
;;; cashpw-hang-debug.el ends here
