(defgroup cashpw
  nil
  "Group for my customizations and configurations.")

(defcustom cashpw/debug nil
  "Non-nil if my personal debug mode is active.")

(define-minor-mode cashpw-debug-mode
  "Minor mode to toggle my personal debug settings."
  :global t
  :lighter nil
  (setq cashpw/debug cashpw-debug-mode))

(cl-defun
    cashpw/log--internal
    (partial-log-string type &optional buffer)
  "Log PARTIAL-LOG-STRING with TYPE to BUFFER (or message, if nil)."
  (let ((full-log-string (format
                              "[%s %s] %s"
                              type
                              (format-time-string "%F %T%Z")
                              partial-log-string)))
    (if (and buffer (bufferp buffer))
        (with-current-buffer buffer
          (insert full-log-string "\n"))
      (message full-log-string))))

(cl-defun
    cashpw/log-info
    (format-string &rest args)
  "Log formatted, with ARGS, FORMAT-STRING with state of \"INFO\"."
  (cashpw/log--internal (apply #'format format-string args) "INFO"))
(defalias 'cashpw/log 'cashpw/log-info)

(cl-defun
    cashpw/log-to-buffer-info
    (buffer format-string &rest args)
  "Log formatted, with ARGS, FORMAT-STRING with state of \"INFO\" to BUFFER."
  (cashpw/log--internal (apply #'format format-string args) "INFO" buffer))
(defalias 'cashpw/log-to-buffer 'cashpw/log-to-buffer-info)

(cl-defun
    cashpw/log-debug
    (format-string &rest args)
  "Log formatted, with ARGS, FORMAT-STRING with state of \"DEBUG\"."
  (when cashpw/debug
    (cashpw/log--internal (apply #'format format-string args) "DEBUG")))

(defun cashpw/error (error-message &rest args)
  (error
   "[cashpw %s] %s"
   (format-time-string "%F %T%Z")
   (apply
    #'format
    error-message
    args)))
(defun cashpw/load (path)
  "Return non-nil after loading PATH."
  (cashpw/log
   "Loading %s ..."
   path)
  (cashpw/log
   "Loaded %s in %.06f seconds."
   path
   (k-time
    (load path)))
  t)
(defmacro k-time (&rest body)
  "Measure and return the time it takes evaluating BODY.

https://akrl.sdf.org/#orgc15a10d"
  `(let ((time (current-time)))
     ,@body
     (float-time (time-since time))))

(defvar cashpw/path--personal-home-dir
  "/home/cashpw"
  "Path to home directory on my personal machine.")

(defvar cashpw/path--personal-phone-home-dir
  "/data/data/com.termux/files/home"
  "Path to home directory on my personal phone.")

(defvar cashpw/path--home-dir
  (expand-file-name "~")
  "Path to home directory.")

(defvar cashpw/path--config-dir
  (expand-file-name ".config" cashpw/path--home-dir)
  "Full path to configuration files.")

(defvar cashpw/path--emacs-config-dir
  (expand-file-name "doom" cashpw/path--config-dir)
  "Full path to Emacs configuration files.")

(defvar cashpw/path--emacs-local-dir
  (expand-file-name
   (or (getenv "DOOM_LOCAL_DIR")
       (expand-file-name "doom-local" cashpw/path--config-dir)))
  "Optional local overlay directory layered on top of personal Emacs config.")

(defvar cashpw/machine-predicates nil
  "Alist of (MACHINE-SYMBOL . PREDICATE-FN) registered by local overlays.")

(defun cashpw/machine-p (machine)
  "Return non-nil if running on MACHINE profile."
  (pcase machine
    ('personal-phone
     (file-directory-p cashpw/path--personal-phone-home-dir))
    ('personal
     (or (file-directory-p cashpw/path--personal-home-dir)
         (file-directory-p "/Users/cashpw")))
    ('local-overlay
     (file-directory-p cashpw/path--emacs-local-dir))
    (_
     (if-let ((pred (alist-get machine cashpw/machine-predicates)))
         (funcall pred)
       (cashpw/error
        "Unknown machine: %s"
        machine)))))

(add-to-list 'load-path (expand-file-name "lisp" cashpw/path--emacs-config-dir))

(defcustom cashpw/personal-config-loaded-p nil
  "Non-nil if my config has finished loading."
  :group 'cashpw
  :type 'boolean)
(defvar cashpw/personal-config-loaded-hooks '()
  "Hooks to run after we finish loading personal config.")
;; Always load personal config
(setq cashpw/personal-config-loaded-p
      (cashpw/load
       (expand-file-name "config-personal.el" cashpw/path--emacs-config-dir)))
(run-hooks 'cashpw/personal-config-loaded-hooks)

(defcustom cashpw/local-config-loaded-p nil
  "Non-nil if local overlay config has finished loading."
  :group 'cashpw
  :type 'boolean)
(defvar cashpw/local-config-loaded-hooks '()
  "Hooks to run after we finish loading local overlay config.")
(when (file-directory-p cashpw/path--emacs-local-dir)
  (let ((local-lisp (expand-file-name "lisp" cashpw/path--emacs-local-dir))
        (local-config (expand-file-name "config-local.el" cashpw/path--emacs-local-dir)))
    (when (file-directory-p local-lisp)
      (add-to-list 'load-path local-lisp))
    (when (file-exists-p local-config)
      (setq cashpw/local-config-loaded-p
            (cashpw/load local-config))
      (run-hooks 'cashpw/local-config-loaded-hooks))))
