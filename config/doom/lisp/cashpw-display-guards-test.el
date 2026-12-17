;;; cashpw-display-guards-test.el --- Tests for cashpw-display-guards.el -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic offline ERT suite for `cashpw-display-guards'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'flymake)
(require 'cashpw-display-guards)

(defvar emojify--user-emojis-regexp nil)
(defvar emojify-composed-text-p nil)
(defvar emojify-display-style 'image)
(defvar emojify-emoji-styles nil)
(defvar emojify-inhibit-functions nil)
(defvar emojify-regexps nil)
(defvar flymake-popon--popup nil)
(defvar flymake-popon--timer nil)
(defvar flymake-popon-delay 0.2)
(defvar flymake-popon-method 'popon)
(defvar flymake-popon-mode nil)
(defvar flymake-popon-width 65)
(defvar popon--line-beginnings nil)

;;; Popon Tests

(ert-deftest cashpw-display-guards-test-popon-framebuffer-window-end-invisible ()
  "Verify `popon--make-framebuffer' terminates when `(window-end)' is invisible."
  (dolist (trunc '(nil t))
    (with-temp-buffer
      (dotimes (i 20)
        (insert (format "line-%02d visible text here\n" i)))
      (let* ((inv-start (save-excursion (goto-char (point-min)) (forward-line 4) (point)))
             (inv-end (save-excursion (goto-char (point-min)) (forward-line 9) (point)))
             (win-end (+ inv-start 12))
             (popon--line-beginnings '((1 . 10)))
             (truncate-lines trunc)
             (buffer-invisibility-spec '((org-link . t) hidden)))
        (put-text-property inv-start inv-end 'invisible 'hidden)
        (cl-letf (((symbol-function 'window-start) (lambda (&optional _) (point-min)))
                  ((symbol-function 'window-end) (lambda (&optional _ _) win-end))
                  ((symbol-function 'window-screen-lines) (lambda (&optional _) 12))
                  ((symbol-function 'popon--buffer-visible-substring)
                   #'cashpw-display-guards--popon-buffer-visible-substring))
          (let ((fb (cashpw-display-guards--popon-make-framebuffer)))
            (should (= (length fb) 12))
            (should (null popon--line-beginnings))
            (should (cl-every (lambda (row) (= (length row) 6)) fb))))))))

(ert-deftest cashpw-display-guards-test-popon-framebuffer-nil-win-end-and-unhidden-markup ()
  "Verify nil `(window-end)' works and unhidden `markdown-markup' stays visible."
  (with-temp-buffer
    (insert "See [link](https://example.com) and **bold** text.\nNext line.\n")
    (let ((url-beg (save-excursion (goto-char (point-min)) (search-forward "(") (1- (point))))
          (url-end (save-excursion (goto-char (point-min)) (search-forward ")") (point)))
          (popon--line-beginnings nil)
          (truncate-lines t)
          (buffer-invisibility-spec nil))
      (put-text-property url-beg url-end 'invisible 'markdown-markup)
      (cl-letf (((symbol-function 'window-start) (lambda (&optional _) (point-min)))
                ((symbol-function 'window-end) (lambda (&optional _ _) nil))
                ((symbol-function 'window-screen-lines) (lambda (&optional _) 4))
                ((symbol-function 'popon--buffer-visible-substring)
                 #'cashpw-display-guards--popon-buffer-visible-substring))
        (let ((fb (cashpw-display-guards--popon-make-framebuffer)))
          (should (= (length fb) 4))
          (should (string-match-p "https://example\\.com" (car (nth 0 fb))))
          (should (equal (car (nth 1 fb)) "Next line.")))))))

(ert-deftest cashpw-display-guards-test-popon-framebuffer-wrap-prefix-preserves-last-char ()
  "Verify `wrap-prefix' does not truncate the last character of soft-wrapped lines."
  (with-temp-buffer
    (insert "abcdefghij\n")
    (let ((popon--line-beginnings nil)
          (truncate-lines nil)
          (wrap-prefix "  "))
      (cl-letf (((symbol-function 'window-start) (lambda (&optional _) (point-min)))
                ((symbol-function 'window-end) (lambda (&optional _ _) (point-max)))
                ((symbol-function 'window-screen-lines) (lambda (&optional _) 2))
                ((symbol-function 'vertical-motion)
                 (lambda (_lines &optional _win)
                   (if (= (point) 1) (goto-char 6) (goto-char (point-max)))
                   1))
                ((symbol-function 'popon--buffer-visible-substring)
                 #'cashpw-display-guards--popon-buffer-visible-substring))
        (let ((fb (cashpw-display-guards--popon-make-framebuffer)))
          ;; Line 0 (`1..6', no trailing newline) keeps `end = 6', not `5'.
          (should (equal (nth 4 (nth 0 fb)) 1))
          (should (equal (nth 5 (nth 0 fb)) 6))
          (should (equal (car (nth 0 fb)) "  abcde")))))))

(ert-deftest cashpw-display-guards-test-popon-buffer-visible-substring-bounds-and-spec ()
  "Verify `popon--buffer-visible-substring' clamps bounds and obeys invisibility spec."
  (with-temp-buffer
    (insert "aa[bb]cc{dd}ee")
    (let ((buffer-invisibility-spec '((ellip . t) hide)))
      (put-text-property 3 7 'invisible 'ellip)
      (put-text-property 9 13 'invisible 'hide)
      (put-text-property 13 15 'invisible 'visible-prop)
      (should (equal (cashpw-display-guards--popon-buffer-visible-substring 999 -5)
                     "aa...ccee")))))

(ert-deftest cashpw-display-guards-test-popon-render-lines-ignores-negative-y ()
  "Verify negative Y does not overwrite row 0 via `(nth -1 ...)'."
  (let ((fb1 (list (list "row0" nil nil) (list "row1" nil nil))))
    (cashpw-display-guards--popon-render-lines fb1 0 -1 '("top") 3)
    (should (equal (car (nth 0 fb1)) "row0"))
    (should (equal (car (nth 1 fb1)) "row1")))
  (let ((fb2 (list (list "row0" nil nil) (list "row1" nil nil))))
    (cashpw-display-guards--popon-render-lines fb2 0 -1 '("top" "bot") 3)
    (should (equal (car (nth 0 fb2)) "bot0"))
    (should (equal (car (nth 1 fb2)) "row1"))))

(ert-deftest cashpw-display-guards-test-popon-make-overlays-empty-buffer ()
  "Verify `popon--make-overlays' succeeds on an empty buffer without range error."
  (with-temp-buffer
    (let ((fb (list (list "popup" t nil 0 1 1)))
          (created nil))
      (cl-letf (((symbol-function 'window-parameter)
                 (lambda (_win _param) created))
                ((symbol-function 'set-window-parameter)
                 (lambda (_win _param val) (setq created val))))
        (cashpw-display-guards--popon-make-overlays fb)
        (should (= (length (overlays-in (point-min) (point-max))) 1))))))

(ert-deftest cashpw-display-guards-test-popon-x-y-at-posn-nil-window-start ()
  "Verify `popon-x-y-at-posn' wrapper returns nil when `(window-start)' posn is nil."
  (let ((called nil))
    (cl-letf (((symbol-function 'posn-at-point) (lambda (&rest _) nil)))
      (should-not (cashpw-display-guards--popon-x-y-at-posn
                   (lambda (_) (setq called t) '(0 . 0))
                   '(fake-window 1 (0 . 0) 0)))
      (should-not called))))

;;; Emojify Tests

(ert-deftest cashpw-display-guards-test-emojify-inhibit-on-non-image-display ()
  "Verify `emojify' is inhibited only for `image' style on non-image displays."
  (let ((emojify-display-style 'image))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&optional _) nil)))
      (should (cashpw-display-guards--emojify-inhibit-p (current-buffer)))
      (should-not (cashpw-display-guards--emojify-images-available-p)))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&optional _) t)))
      (should-not (cashpw-display-guards--emojify-inhibit-p (current-buffer)))
      (should (cashpw-display-guards--emojify-images-available-p))))
  (let ((emojify-display-style 'unicode))
    (cl-letf (((symbol-function 'display-images-p) (lambda (&optional _) nil)))
      (should-not (cashpw-display-guards--emojify-inhibit-p (current-buffer))))))

(ert-deftest cashpw-display-guards-test-emojify-display-no-sit-for-and-timeout ()
  "Verify `emojify-display-emojis-in-region' never calls `sit-for' and respects deadline."
  (with-temp-buffer
    (insert "hello :smile: world\n")
    (let ((emojify--user-emojis-regexp nil)
          (emojify-regexps '(":smile:"))
          (emojify-emoji-styles '(github))
          (emojify-composed-text-p nil)
          (emojify-inhibit-functions nil)
          (propped 0)
          (emoji-tbl (let ((h (make-hash-table :test #'equal)))
                       (puthash "style" "github" h)
                       h)))
      (cl-letf (((symbol-function 'sit-for)
                 (lambda (&rest _) (error "sit-for must not be called")))
                ((symbol-function 'ht-get)
                 (lambda (tbl key &optional default) (gethash key tbl default)))
                ((symbol-function 'emojify-get-emoji)
                 (lambda (m) (when (equal m ":smile:") emoji-tbl)))
                ((symbol-function 'emojify-provided-mode-derived-p)
                 (lambda (&rest _) nil))
                ((symbol-function 'emojify-looking-at-end-of-list-maybe)
                 (lambda (&rest _) nil))
                ((symbol-function 'emojify--propertize-text-for-emoji)
                 (lambda (&rest _) (setq propped (1+ propped))))
                ((symbol-function 'emojify-message) #'ignore))
        (cashpw-display-guards--emojify-display-emojis-in-region
         (point-min) (point-max))
        (should (= propped 1))
        ;; Expired deadline stops before propertizing without creating timers.
        (let ((cashpw-display-guards--emojify-timeout-secs -1.0))
          (setq propped 0)
          (cashpw-display-guards--emojify-display-emojis-in-region
           (point-min) (point-max))
          (should (= propped 0)))))))

;;; Flymake-popon Tests

(ert-deftest cashpw-display-guards-test-flymake-popon-format-long-token ()
  "Verify long unspaced diagnostic tokens wrap cleanly without blank lines."
  (let* ((flymake-popon-width 20)
         (long-url (concat "https://example.com/" (make-string 80 ?a)))
         (diag (flymake-make-diagnostic (current-buffer) 1 1 :warning long-url))
         (formatted (cashpw-display-guards--flymake-popon-format-diagnostic diag))
         (lines (split-string formatted "\n")))
    (should (<= (length lines) 8))
    (should (cl-every (lambda (l) (not (string-blank-p l))) lines))))

(ert-deftest cashpw-display-guards-test-flymake-popon-format-small-width-terminates ()
  "Verify `flymake-popon-format-diagnostic' terminates even if width <= 2."
  (let* ((flymake-popon-width 1)
         (diag (flymake-make-diagnostic (current-buffer) 1 1 :note "abcde"))
         (formatted (cashpw-display-guards--flymake-popon-format-diagnostic diag)))
    (should (stringp formatted))))

(ert-deftest cashpw-display-guards-test-flymake-popon-idle-timer-and-guards ()
  "Verify `flymake-popon' uses an idle timer and hides in invalid contexts."
  (with-temp-buffer
    (let ((flymake-popon--timer nil)
          (flymake-popon-delay 0.25)
          (flymake-popon-mode t)
          (flymake-mode t)
          (flymake-popon-method 'popon)
          (flymake-popon--popup nil)
          (shown 0)
          (hidden 0))
      (unwind-protect
          (progn
            (cashpw-display-guards--flymake-popon-post-command)
            (should (timerp flymake-popon--timer))
            (should (memq flymake-popon--timer timer-idle-list))
            (should-not (memq flymake-popon--timer timer-list))
            (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil))
                      ((symbol-function 'popon-x-y-at-pos) (lambda (_) nil))
                      ((symbol-function 'flymake-popon--hide)
                       (lambda () (setq hidden (1+ hidden)))))
              (cashpw-display-guards--flymake-popon-show
               (lambda () (setq shown (1+ shown))))
              (should (= shown 0))
              (should (= hidden 1))))
        (when (timerp flymake-popon--timer)
          (cancel-timer flymake-popon--timer)
          (setq flymake-popon--timer nil))))))

(ert-deftest cashpw-display-guards-test-flymake-popon-mode-cleanup ()
  "Verify disabling `flymake-popon-mode' cancels timer and removes kill hook."
  (with-temp-buffer
    (let ((flymake-popon-mode t)
          (flymake-popon--timer (run-with-idle-timer 60 nil #'ignore))
          (hidden 0))
      (cl-letf (((symbol-function 'flymake-popon--hide)
                 (lambda () (setq hidden (1+ hidden)))))
        (cashpw-display-guards--flymake-popon-mode-after)
        (should (memq #'cashpw-display-guards--flymake-popon-cleanup kill-buffer-hook))
        (setq flymake-popon-mode nil)
        (cashpw-display-guards--flymake-popon-mode-after)
        (should-not flymake-popon--timer)
        (should (= hidden 1))
        (should-not (memq #'cashpw-display-guards--flymake-popon-cleanup
                          kill-buffer-hook))))))

(ert-deftest cashpw-display-guards-test-popon-redisplay-1-uses-iterated-window-and-frame ()
  "Verify `popon--redisplay-1' checks the iterated window's buffer and frame."
  (save-window-excursion
    (let* ((target-buf (generate-new-buffer " *popon-target*"))
           (other-buf (generate-new-buffer " *popon-other*"))
           (win1 (selected-window))
           (win2 (split-window win1))
           (rendered 0))
      (unwind-protect
          (progn
            (set-window-buffer win1 target-buf)
            (set-window-buffer win2 other-buf)
            (select-window win2)
            (let ((popon (list 'popon :live t :x 1 :y 1 :lines '("x") :width 1
                               :window win1 :buffer target-buf :priority 0
                               :plist nil)))
              (set-window-parameter win1 'popon-list (list popon))
              (cl-letf (((symbol-function 'popon-live-p)
                         (lambda (o) (plist-get (cdr o) :live)))
                        ((symbol-function 'popon-buffer)
                         (lambda (o) (plist-get (cdr o) :buffer)))
                        ((symbol-function 'popon-position)
                         (lambda (o) (cons (plist-get (cdr o) :x)
                                           (plist-get (cdr o) :y))))
                        ((symbol-function 'popon-priority)
                         (lambda (o) (plist-get (cdr o) :priority)))
                        ((symbol-function 'popon--pre-redisplay) #'ignore)
                        ((symbol-function 'popon-update) #'ignore)
                        ((symbol-function 'popon--make-framebuffer)
                         (lambda () (list (list "" nil nil 0 1 1))))
                        ((symbol-function 'popon--render)
                         (lambda (&rest _) (setq rendered (1+ rendered))))
                        ((symbol-function 'popon--make-overlays) #'ignore))
                (cashpw-display-guards--popon-redisplay-1 t)
                (should (= rendered 1))
                (should (equal (window-parameter win1 'popon-visible-popons)
                               (list popon))))))
        (set-window-parameter win1 'popon-list nil)
        (set-window-parameter win1 'popon-visible-popons nil)
        (when (window-live-p win2) (delete-window win2))
        (when (buffer-live-p target-buf) (kill-buffer target-buf))
        (when (buffer-live-p other-buf) (kill-buffer other-buf))))))

(ert-deftest cashpw-display-guards-test-flymake-popon-update-if-shown-skips-dead-popon ()
  "Verify `flymake-popon--update-if-shown' skips dead or other-window popons."
  (with-temp-buffer
    (let ((flymake-popon-mode t)
          (flymake-mode t)
          (flymake-popon-method 'popon)
          (flymake-popon--popup (list 'popon :live nil :window (selected-window)))
          (called 0))
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) nil))
                ((symbol-function 'popon-x-y-at-pos) (lambda (_) '(0 . 0)))
                ((symbol-function 'poponp)
                 (lambda (o) (and (listp o) (eq (car-safe o) 'popon))))
                ((symbol-function 'popon-live-p)
                 (lambda (o) (plist-get (cdr o) :live)))
                ((symbol-function 'popon-window)
                 (lambda (o) (plist-get (cdr o) :window))))
        (cashpw-display-guards--flymake-popon-update-if-shown
         (lambda () (setq called (1+ called))))
        (should (= called 0))))))

(provide 'cashpw-display-guards-test)
;;; cashpw-display-guards-test.el ends here
