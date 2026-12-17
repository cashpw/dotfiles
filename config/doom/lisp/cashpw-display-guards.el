;;; cashpw-display-guards.el --- Display and timer guards for popon, flymake-popon, and emojify -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: convenience, frames, faces
;; Package-Requires: ((emacs "29.1"))
;; Version: 0.1.0

;;; Commentary:

;; Local hardening for three interacting packages that can freeze or error in
;; terminal and daemon Emacs sessions without requiring upstream patches:
;;
;; 1. `popon': prevents infinite loops in `popon--make-framebuffer' and
;;    `popon--buffer-visible-substring' when `(window-end)' or `end' sits on
;;    an `'invisible' property/overlay, uses `invisible-p' so unhidden markup
;;    (e.g. `markdown-markup') is not treated as invisible, drops the stale
;;    `popon--line-beginnings' cache, preserves wrapped line endings, and guards
;;    empty-buffer overlays, negative row offsets, multi-window checks, and nil
;;    `posn-at-point'.
;; 2. `emojify': inhibits `emojify-mode' when `emojify-display-style' is
;;    `image' on non-image displays (such as `emacs-nox'), skips background
;;    update scans there, and replaces `(with-timeout ... (sit-for 0 t))' inside
;;    `emojify-display-emojis-in-region' with a pure `float-time' deadline so
;;    `jit-lock' never yields to wall-clock timers mid-fontification.
;; 3. `flymake-popon': switches `flymake-popon--post-command' to an idle timer
;;    bound to buffer/window, guards offscreen/minibuffer/stale contexts, wraps
;;    long unspaced diagnostic tokens without generating blank lines, and
;;    cleans up timers/popups on mode disable or buffer kill.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function emojify--get-composed-text "emojify" (pos))
(declare-function emojify-get-emoji "emojify" (emoji))
(declare-function emojify-looking-at-end-of-list-maybe "emojify" (end))
(declare-function emojify-message "emojify" (format-string &rest args))
(declare-function emojify-org-src-lang-at-point "emojify" (pos))
(declare-function emojify-provided-mode-derived-p "emojify" (mode &rest modes))
(declare-function emojify--propertize-text-for-emoji "emojify" (emoji match buffer start end &optional target))
(declare-function emojify-valid-ascii-emoji-context-p "emojify" (beg end))
(declare-function emojify-valid-program-context-p "emojify" (emoji beg end &optional org-src-block-p))
(declare-function flymake--lookup-type-property "flymake" (type prop &optional default))
(declare-function flymake-diagnostic-text "flymake" (diag))
(declare-function flymake-diagnostic-type "flymake" (diag))
(declare-function flymake-popon--hide "flymake-popon" ())
(declare-function flymake-popon--show "flymake-popon" ())
(declare-function ht-get "ht" (table key &optional default))
(declare-function popon--buffer-visible-substring "popon" (start end))
(declare-function popon--make-framebuffer "popon" ())
(declare-function popon--make-overlays "popon" (framebuffer))
(declare-function popon--render "popon" (popon framebuffer offset))
(declare-function popon-buffer "popon" (popon))
(declare-function popon-live-p "popon" (object))
(declare-function popon-position "popon" (popon))
(declare-function popon--pre-redisplay "popon" (_))
(declare-function popon-priority "popon" (popon))
(declare-function popon-update "popon" ())
(declare-function popon-window "popon" (popon))
(declare-function popon-x-y-at-pos "popon" (pos))
(declare-function poponp "popon" (object))

(defvar emojify--user-emojis-regexp)
(defvar emojify-composed-text-p)
(defvar emojify-current-point)
(defvar emojify-display-style)
(defvar emojify-emoji-styles)
(defvar emojify-inhibit-functions)
(defvar emojify-inhibit-in-buffer-functions)
(defvar emojify-regexps)
(defvar emojify-region-beg)
(defvar emojify-region-end)
(defvar flymake-mode)
(defvar flymake-popon--popup)
(defvar flymake-popon--timer)
(defvar flymake-popon-delay)
(defvar flymake-popon-method)
(defvar flymake-popon-mode)
(defvar flymake-popon-width)
(defvar popon--line-beginnings)

(defconst cashpw-display-guards--emojify-timeout-secs 1.0
  "Wall-clock deadline in seconds for `emojify-display-emojis-in-region'.")

(defconst cashpw-display-guards--scan-chunk 8192
  "Fallback forward scan bound when `(window-end)' is nil or stale.")

;;; Popon Guards

(defun cashpw-display-guards--popon-step-line (max-pt)
  "Move down one visual or logical line, enforcing progress up to MAX-PT."
  (let ((prev (point)))
    (if truncate-lines
        (forward-line 1)
      (vertical-motion 1))
    (when (and (< prev max-pt) (<= (point) prev))
      (goto-char max-pt))))

(defun cashpw-display-guards--popon-advance-past-invisible (pos max-pt)
  "Advance POS past contiguous actually-invisible text up to MAX-PT."
  (while (and (< pos max-pt) (invisible-p pos))
    (let ((next (next-single-char-property-change pos 'invisible nil max-pt)))
      (setq pos (if (and (integerp next) (> next pos)) next max-pt))))
  pos)

(defun cashpw-display-guards--popon-scan-limit (pos max-pt win-end)
  "Return scan limit past POS bounded by WIN-END hint or chunked MAX-PT."
  (if (and (integerp win-end) (> win-end pos))
      (min max-pt win-end)
    (min max-pt (+ pos cashpw-display-guards--scan-chunk))))

(defun cashpw-display-guards--popon-find-next-invisible (pos max-pt win-end)
  "Return first actually-invisible position >= POS within the scan limit."
  (let ((limit (cashpw-display-guards--popon-scan-limit pos max-pt win-end)))
    (cond
     ((>= pos limit) limit)
     ((invisible-p pos) pos)
     (t
      (let ((cand (next-single-char-property-change pos 'invisible nil limit)))
        ;; Skip unhidden `'invisible' properties (e.g., `markdown-markup' when
        ;; `markdown-hide-markup' is nil) so visible markup is not skipped.
        (while (and (< cand limit) (not (invisible-p cand)))
          (let ((next (next-single-char-property-change
                       cand 'invisible nil limit)))
            (setq cand (if (and (integerp next) (> next cand)) next limit))))
        cand)))))

(defun cashpw-display-guards--popon-skip-invisible-lines (next-inv max-pt win-end)
  "Skip invisible spans before point, returning the updated NEXT-INV position."
  (while (and (< next-inv (point)) (< next-inv max-pt))
    (let ((next-visible (cashpw-display-guards--popon-advance-past-invisible
                         next-inv max-pt)))
      (setq next-inv (cashpw-display-guards--popon-find-next-invisible
                      next-visible max-pt win-end))
      (while (and (> next-visible (point)) (< (point) max-pt))
        (cashpw-display-guards--popon-step-line max-pt))))
  next-inv)

(defun cashpw-display-guards--popon-buffer-visible-substring (start end)
  "Return visible contents between START and END, respecting `invisible-p'."
  (when (> start end)
    (let ((tmp end))
      (setq end start
            start tmp)))
  (let ((min-pt (point-min))
        (max-pt (point-max)))
    (setq start (max min-pt (min start max-pt))
          end (max min-pt (min end max-pt))))
  (let ((str ""))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (let* ((pt (point))
               (inv (invisible-p pt))
               (next-change (next-single-char-property-change
                             pt 'invisible nil end))
               (next (if (and (integerp next-change) (> next-change pt))
                         next-change
                       end)))
          (cond
           ((not inv)
            (setq str (concat str (buffer-substring pt next))))
           ((not (eq inv t))
            (setq str (concat str (apply #'propertize "..." 'invisible nil
                                         (text-properties-at pt))))))
          (goto-char next))))
    str))

(defun cashpw-display-guards--popon-apply-line-prefix (mark disp-str)
  "Prepend `line-prefix' or `wrap-prefix' onto DISP-STR for line at MARK."
  (if (string-empty-p disp-str)
      disp-str
    (let ((prefix (if (and (> mark (point-min))
                           (= (char-before mark) ?\n))
                      (or (get-text-property 0 'line-prefix disp-str)
                          line-prefix)
                    (or (get-text-property 0 'wrap-prefix disp-str)
                        wrap-prefix))))
      (if (stringp prefix)
          (propertize (concat prefix disp-str)
                      'line-prefix ""
                      'wrap-prefix "")
        disp-str))))

(defun cashpw-display-guards--popon-make-framebuffer ()
  "Create a framebuffer for the current window without `(window-end)' hangs."
  (let ((framebuffer nil)
        (max-pt (point-max))
        (win-end (window-end)))
    (save-excursion
      (goto-char (window-start))
      (let* ((mark (point))
             (point-to-line nil)
             (next-inv (cashpw-display-guards--popon-find-next-invisible
                        mark max-pt win-end)))
        (dotimes (i (max 0 (floor (window-screen-lines))))
          (cashpw-display-guards--popon-step-line max-pt)
          (setq next-inv (cashpw-display-guards--popon-skip-invisible-lines
                          next-inv max-pt win-end))
          (let ((line (alist-get mark point-to-line))
                (cur-end (point)))
            (unless line
              (setq line i)
              (setf (alist-get mark point-to-line) line))
            (let* ((str (popon--buffer-visible-substring mark cur-end))
                   (disp-str (string-trim-right str "\n"))
                   ;; Check newline trimming before prepending prefixes so
                   ;; `adaptive-wrap-prefix-mode' does not clip the last char.
                   (line-end (if (and (not (equal str disp-str))
                                      (> cur-end mark))
                                 (1- cur-end)
                               cur-end)))
              (setq disp-str (cashpw-display-guards--popon-apply-line-prefix
                              mark disp-str))
              (push (list disp-str nil nil line mark line-end) framebuffer)))
          (setq mark (point)))))
    (setq popon--line-beginnings nil)
    (nreverse framebuffer)))

(defun cashpw-display-guards--popon-render-lines (framebuffer x y lines width)
  "Place LINES on FRAMEBUFFER at X, Y with WIDTH, ignoring out-of-range rows."
  (let ((tab-size tab-width)
        (inhibit-read-only t)
        (fb-len (length framebuffer)))
    (with-temp-buffer
      (setq-local tab-width tab-size)
      (dotimes (i (length lines))
        (let ((row (+ y i)))
          (when (and (<= 0 row) (< row fb-len))
            (erase-buffer)
            (insert (car (nth row framebuffer)))
            (goto-char (point-min))
            (let ((end (line-end-position)))
              (move-to-column x t)
              (let ((mark (point)))
                (move-to-column (+ x width) t)
                (setf (car (nth row framebuffer))
                      (concat (buffer-substring (point-min) mark)
                              (nth i lines)
                              (buffer-substring (point) (point-max))))
                (setf (cadr (nth row framebuffer)) t)
                (when (< end (point-max))
                  (setf (cadr (cdr (nth row framebuffer))) t)))))))))
  framebuffer)

(defun cashpw-display-guards--popon-overlay-before-string (block)
  "Build the `before-string' overlay payload for popon BLOCK."
  (let ((text "")
        (current-offset 0)
        (beg (caar block))
        (end (cdar block)))
    (when (and (= beg end (point-max))
               (> beg (point-min))
               (not (equal (buffer-substring-no-properties (1- beg) beg) "\n")))
      (setq text "\n"))
    (dolist (line (sort (cadr (cdr block)) #'car-less-than-car))
      (setq text (concat text
                         (make-string (- (car line) current-offset) ?\n)
                         (cdr line))
            current-offset (car line)))
    (add-face-text-property 0 (length text) 'default 'append text)
    (when font-lock-mode
      (let ((pos 0))
        (while (< pos (length text))
          (let ((next-pos (or (next-single-property-change
                               pos 'font-lock-face text)
                              (length text))))
            (when-let ((face (get-pos-property pos 'font-lock-face text)))
              (add-face-text-property pos next-pos face nil text))
            (setq pos next-pos)))))
    text))

(defun cashpw-display-guards--popon-face-extends-p (pos)
  "Return non-nil if face at POS sets `:extend'."
  (let* ((extend-attr
          (lambda (face)
            (if (facep face)
                (when (>= emacs-major-version 27)
                  (face-attribute face :extend))
              (if-let ((val (plist-member face :extend)))
                  (cadr val)
                'unspecified))))
         (faceprop (get-char-property pos 'face))
         (extend 'unspecified))
    (catch 'done
      (if (face-list-p faceprop)
          (dolist (face faceprop)
            (setq extend (funcall extend-attr face))
            (when (booleanp extend)
              (throw 'done extend)))
        (setq extend (funcall extend-attr faceprop))
        (when (booleanp extend)
          (throw 'done extend)))
      (funcall extend-attr 'default))))

(defun cashpw-display-guards--popon-make-overlays (framebuffer)
  "Make overlays to display FRAMEBUFFER without crashing on empty buffers."
  (let ((line-map nil)
        (i 0)
        (lines-left framebuffer))
    (while lines-left
      (let ((line (pop lines-left)))
        (when (nth 1 line)
          (when (and (< (point-min) (nth 4 line) (point-max))
                     (not (eq (char-before (nth 4 line)) ?\n)))
            (let ((ov (make-overlay (1- (nth 4 line)) (nth 4 line))))
              (push ov (window-parameter nil 'popon-overlays))
              (overlay-put ov 'window (selected-window))
              (overlay-put ov 'display (copy-sequence '(space :width (0))))
              (overlay-put ov 'after-string
                           (propertize "\n" 'line-prefix "" 'wrap-prefix ""))))
          (let* ((key (cons (nth 4 line) (nth 5 line)))
                 (pair (assoc key line-map)))
            (unless pair
              (setq pair (list key nil nil))
              (push pair line-map))
            (setf (cadr pair) (or (cadr pair) (nth 2 line)))
            (push (cons (- i (nth 3 line)) (car line))
                  (cadr (cdr pair))))))
      (setq i (1+ i)))
    (dolist (block line-map)
      (let ((ov (make-overlay (caar block) (cdar block))))
        (push ov (window-parameter nil 'popon-overlays))
        (overlay-put ov 'window (selected-window))
        (overlay-put ov 'line-prefix "")
        (overlay-put ov 'wrap-prefix "")
        (overlay-put ov 'display (copy-sequence '(space :width (0))))
        (overlay-put ov 'before-string
                     (cashpw-display-guards--popon-overlay-before-string block)))
      (when (and (cadr block)
                 (< (cdar block) (point-max))
                 (not (cashpw-display-guards--popon-face-extends-p (cdar block))))
        (let ((ov (make-overlay (cdar block) (1+ (cdar block)))))
          (push ov (window-parameter nil 'popon-overlays))
          (overlay-put ov 'window (selected-window))
          (overlay-put ov 'face 'default))))))

(defun cashpw-display-guards--popon-window-visible-popons (window frame)
  "Return live popons visible in WINDOW of FRAME."
  (let* ((win-buf (window-buffer window))
         (win-lines (with-selected-window window
                      (floor (window-screen-lines))))
         (win-width (- (window-width window)
                       (if (fboundp 'line-number-display-width)
                           (with-selected-window window
                             (line-number-display-width))
                         0)
                       (if (display-graphic-p frame)
                           (let ((fringes (window-fringes window)))
                             (/ (+ (car fringes) (cadr fringes))
                                (frame-char-width frame)))
                         (if (zerop (window-hscroll window)) 0 1)))))
    (cl-remove-if-not
     (lambda (popon)
       (and (or (null (popon-buffer popon))
                (eq (popon-buffer popon) win-buf))
            (< (cdr (popon-position popon)) win-lines)
            (< (car (popon-position popon)) win-width)))
     (copy-sequence (window-parameter window 'popon-list)))))

(defun cashpw-display-guards--popon-redisplay-1 (force)
  "Redisplay popon overlays across frames using each window's own state.
When FORCE is non-nil, update all overlays."
  (let ((popon-available-p nil)
        (any-popon-visible-p nil))
    (dolist (frame (frame-list))
      (dolist (window (window-list frame))
        (set-window-parameter
         window 'popon-list
         (cl-remove-if-not #'popon-live-p
                           (window-parameter window 'popon-list)))
        (when (window-parameter window 'popon-list)
          (setq popon-available-p t))
        (let ((popons (cashpw-display-guards--popon-window-visible-popons
                       window frame)))
          (when (or force
                    (not
                     (and (eq (window-parameter window 'popon-window-start)
                              (window-start window))
                          (eq (window-parameter window 'popon-window-hscroll)
                              (window-hscroll window))
                          (eq (window-parameter window 'popon-window-buffer)
                              (window-buffer window))
                          (null (cl-set-exclusive-or
                                 popons
                                 (window-parameter
                                  window 'popon-visible-popons))))))
            (while (window-parameter window 'popon-overlays)
              (delete-overlay (pop (window-parameter window 'popon-overlays))))
            (when popons
              (setq popons (sort popons (lambda (a b)
                                          (< (popon-priority a)
                                             (popon-priority b)))))
              (with-selected-window window
                (let* ((framebuffer (popon--make-framebuffer)))
                  (dolist (popon popons)
                    (popon--render popon framebuffer (window-hscroll window)))
                  (popon--make-overlays framebuffer))))
            (set-window-parameter window 'popon-visible-popons popons)
            (set-window-parameter window 'popon-window-start
                                  (window-start window))
            (set-window-parameter window 'popon-window-hscroll
                                  (window-hscroll window))
            (set-window-parameter window 'popon-window-buffer
                                  (window-buffer window))))
        (when (window-parameter window 'popon-visible-popons)
          (setq any-popon-visible-p t))))
    (if any-popon-visible-p
        (add-hook 'pre-redisplay-functions #'popon--pre-redisplay)
      (remove-hook 'pre-redisplay-functions #'popon--pre-redisplay))
    (if popon-available-p
        (add-hook 'window-configuration-change-hook #'popon-update)
      (remove-hook 'window-configuration-change-hook #'popon-update))))

(defun cashpw-display-guards--popon-x-y-at-posn (orig-fn posn)
  "Return nil if `(window-start)' has no posn when calling ORIG-FN on POSN."
  (when-let ((ws-posn (posn-at-point (window-start))))
    (let ((ws-xy (if (>= emacs-major-version 29)
                     (posn-col-row ws-posn 'use-window)
                   (posn-col-row ws-posn))))
      (when ws-xy
        (funcall orig-fn posn)))))

;;; Emojify Guards

(defun cashpw-display-guards--emojify-inhibit-p (_buffer)
  "Inhibit `emojify-mode' when `emojify-display-style' is `image' without images."
  (and (eq emojify-display-style 'image)
       (not (display-images-p))))

(defun cashpw-display-guards--emojify-images-available-p (&rest _)
  "Return non-nil when Emacs can render images."
  (display-images-p))

(defun cashpw-display-guards--emojify-display-text-emojis (beg end deadline target)
  "Display text emojis in BEG..END for TARGET, stopping at DEADLINE."
  (dolist (regexp (apply #'append
                         (when emojify--user-emojis-regexp
                           (list emojify--user-emojis-regexp))
                         (list emojify-regexps)))
    (let (case-fold-search)
      (goto-char beg)
      (while (and (> end (point))
                  (search-forward-regexp regexp end t))
        (when (>= (float-time) deadline)
          (emojify-message "Failed to display emojis under 1 second")
          (throw 'cashpw-display-guards--emojify-timeout nil))
        (let* ((match-beg (match-beginning 0))
               (match-end (match-end 0))
               (match (match-string-no-properties 0))
               (buffer (current-buffer))
               (emoji (emojify-get-emoji match))
               (force-display (get-text-property match-beg 'emojify-force-display))
               (major-mode-at-point (if (eq major-mode 'org-mode)
                                        (or (emojify-org-src-lang-at-point match-beg)
                                            'org-mode)
                                      major-mode)))
          (when (and emoji
                     (not (or (get-text-property match-beg 'emojify-inhibit)
                              (get-text-property match-end 'emojify-inhibit)))
                     (memql (intern (ht-get emoji "style")) emojify-emoji-styles)
                     (not (or (get-text-property match-beg 'emojified)
                              (get-text-property (1- match-end) 'emojified)))
                     (or (not (emojify-provided-mode-derived-p
                               major-mode-at-point
                               'prog-mode 'tuareg--prog-mode 'comint-mode
                               'smalltalk-mode))
                         (emojify-valid-program-context-p
                          emoji match-beg match-end
                          (not (eq major-mode-at-point major-mode))))
                     (or (not (string= (ht-get emoji "style") "ascii"))
                         force-display
                         (emojify-valid-ascii-emoji-context-p match-beg match-end))
                     (or force-display
                         (not (and (eq (char-syntax (char-before match-end)) ?\))
                                   (emojify-looking-at-end-of-list-maybe match-end))))
                     (not (run-hook-with-args-until-success
                           'emojify-inhibit-functions match match-beg match-end)))
            (emojify--propertize-text-for-emoji
             emoji match buffer match-beg match-end target)))))))

(defun cashpw-display-guards--emojify-display-composed-emojis (beg end deadline target)
  "Display composed Unicode emojis in BEG..END for TARGET, stopping at DEADLINE."
  (when (and emojify-composed-text-p
             (memql 'unicode emojify-emoji-styles))
    (goto-char beg)
    (let ((compose-start
           (if (get-text-property beg 'composition)
               beg
             (next-single-property-change beg 'composition nil end))))
      (while (and compose-start
                  (> end (point))
                  (> end compose-start))
        (when (>= (float-time) deadline)
          (emojify-message "Failed to display emojis under 1 second")
          (throw 'cashpw-display-guards--emojify-timeout nil))
        (let* ((match (emojify--get-composed-text compose-start))
               (emoji (emojify-get-emoji match))
               (compose-end (next-single-property-change
                             compose-start 'composition nil end))
               (next-pt (if (and (integerp compose-end) (> compose-end compose-start))
                            compose-end
                          end)))
          (when (and emoji (string= (ht-get emoji "style") "unicode"))
            (emojify--propertize-text-for-emoji
             emoji match (current-buffer) compose-start next-pt target))
          (setq compose-start
                (and (< next-pt end)
                     (next-single-property-change next-pt 'composition nil end)))
          (goto-char next-pt))))))

(defun cashpw-display-guards--emojify-display-emojis-in-region (beg end &optional target)
  "Display emojis in BEG..END for TARGET without `(sit-for 0 t)' re-entrancy."
  (let ((emojify-current-point (point))
        (emojify-region-beg (when (region-active-p) (region-beginning)))
        (emojify-region-end (when (region-active-p) (region-end)))
        (deadline (+ (float-time) cashpw-display-guards--emojify-timeout-secs)))
    (with-no-warnings
      (let ((inhibit-point-motion-hooks t))
        (with-silent-modifications
          (save-match-data
            (save-excursion
              (save-restriction
                (widen)
                (setq beg (max (point-min) (min beg (point-max)))
                      end (max (point-min) (min end (point-max))))
                (catch 'cashpw-display-guards--emojify-timeout
                  (cashpw-display-guards--emojify-display-text-emojis
                   beg end deadline target)
                  (cashpw-display-guards--emojify-display-composed-emojis
                   beg end deadline target))))))))))

;;; Flymake-popon Guards

(defun cashpw-display-guards--flymake-popon-format-diagnostic (diagnostic)
  "Format DIAGNOSTIC for `flymake-popon', resetting wrap state on line breaks."
  (with-temp-buffer
    (insert
     "* "
     (propertize
      (car (split-string (flymake-diagnostic-text diagnostic) "[\n\r]"))
      'face (flymake--lookup-type-property
             (flymake-diagnostic-type diagnostic) 'mode-line-face)))
    (goto-char (point-min))
    (let ((last-whitespace nil)
          (last-char-whitespace-p nil)
          (line-start (point-min))
          (max-col (max 3 flymake-popon-width)))
      (while (not (eobp))
        (if (not (member (buffer-substring-no-properties (point) (1+ (point)))
                         '(" " "\t")))
            (setq last-char-whitespace-p nil)
          (unless last-char-whitespace-p
            (setq last-whitespace (point)
                  last-char-whitespace-p t)))
        (if (< (current-column) max-col)
            (forward-char 1)
          (when (and last-whitespace (> last-whitespace (+ line-start 2)))
            (goto-char last-whitespace))
          (insert "\n  ")
          (setq line-start (- (point) 2)
                last-whitespace nil
                last-char-whitespace-p nil)
          (while (and (not (eobp))
                      (member (buffer-substring-no-properties
                               (point) (1+ (point)))
                              '(" " "\t")))
            (delete-char 1))
          (when (and (not (eobp)) (>= (current-column) max-col))
            (forward-char 1)))))
    (buffer-string)))

(defun cashpw-display-guards--flymake-popon-can-show-p ()
  "Return non-nil when `flymake-popon--show' is safe in the current context."
  (and (bound-and-true-p flymake-popon-mode)
       (bound-and-true-p flymake-mode)
       (not (minibufferp))
       (zerop (minibuffer-depth))
       (eq (current-buffer) (window-buffer (selected-window)))
       (or (and (display-graphic-p)
                (not (eq flymake-popon-method 'popon)))
           (popon-x-y-at-pos (point)))))

(defun cashpw-display-guards--flymake-popon-idle-show (buf win)
  "Show diagnostic popup only if BUF and WIN are still current and visible."
  (when (and (buffer-live-p buf)
             (window-live-p win)
             (eq buf (current-buffer))
             (eq win (selected-window))
             (eq (window-buffer win) buf))
    (flymake-popon--show)))

(defun cashpw-display-guards--flymake-popon-post-command ()
  "Schedule `flymake-popon--show' via an idle timer scoped to buffer/window."
  (when (timerp flymake-popon--timer)
    (cancel-timer flymake-popon--timer))
  (setq flymake-popon--timer
        (run-with-idle-timer flymake-popon-delay nil
                             #'cashpw-display-guards--flymake-popon-idle-show
                             (current-buffer)
                             (selected-window))))

(defun cashpw-display-guards--flymake-popon-show (orig-fn)
  "Hide any stale popup and call ORIG-FN only when context and posn are valid."
  (if (cashpw-display-guards--flymake-popon-can-show-p)
      (funcall orig-fn)
    (flymake-popon--hide)))

(defun cashpw-display-guards--flymake-popon-update-if-shown (orig-fn &rest args)
  "Safely refresh active popup via ORIG-FN and ARGS from async Flymake reports."
  (with-demoted-errors "flymake-popon: %S"
    (when (and flymake-popon--popup
               (cashpw-display-guards--flymake-popon-can-show-p)
               (or (not (and (fboundp 'poponp) (poponp flymake-popon--popup)))
                   (and (popon-live-p flymake-popon--popup)
                        (eq (popon-window flymake-popon--popup)
                            (selected-window)))))
      (apply orig-fn args))))

(defun cashpw-display-guards--flymake-popon-cleanup ()
  "Cancel pending `flymake-popon' timer and hide its popup."
  (when (timerp flymake-popon--timer)
    (cancel-timer flymake-popon--timer)
    (setq flymake-popon--timer nil))
  (when (fboundp 'flymake-popon--hide)
    (flymake-popon--hide)))

(defun cashpw-display-guards--flymake-popon-mode-after (&rest _)
  "Install or clean up `flymake-popon' buffer-kill hook based on mode state."
  (if (bound-and-true-p flymake-popon-mode)
      (add-hook 'kill-buffer-hook
                #'cashpw-display-guards--flymake-popon-cleanup nil t)
    (remove-hook 'kill-buffer-hook
                 #'cashpw-display-guards--flymake-popon-cleanup t)
    (cashpw-display-guards--flymake-popon-cleanup)))

;;; Wiring

(defun cashpw-display-guards--install-popon ()
  "Install defensive advice on `popon' functions."
  (advice-add 'popon--buffer-visible-substring :override
              #'cashpw-display-guards--popon-buffer-visible-substring)
  (advice-add 'popon--make-framebuffer :override
              #'cashpw-display-guards--popon-make-framebuffer)
  (advice-add 'popon--render-lines :override
              #'cashpw-display-guards--popon-render-lines)
  (advice-add 'popon--make-overlays :override
              #'cashpw-display-guards--popon-make-overlays)
  (advice-add 'popon--redisplay-1 :override
              #'cashpw-display-guards--popon-redisplay-1)
  (advice-add 'popon-x-y-at-posn :around
              #'cashpw-display-guards--popon-x-y-at-posn))

(defun cashpw-display-guards--install-emojify ()
  "Install non-blocking and non-image-display guards on `emojify'."
  (add-to-list 'emojify-inhibit-in-buffer-functions
               #'cashpw-display-guards--emojify-inhibit-p)
  (advice-add 'emojify--update-emojis-background-in-region :before-while
              #'cashpw-display-guards--emojify-images-available-p)
  (advice-add 'emojify-display-emojis-in-region :override
              #'cashpw-display-guards--emojify-display-emojis-in-region))

(defun cashpw-display-guards--install-flymake-popon ()
  "Install idle-timer, wrapping, and lifecycle guards on `flymake-popon'."
  (advice-add 'flymake-popon-format-diagnostic :override
              #'cashpw-display-guards--flymake-popon-format-diagnostic)
  (advice-add 'flymake-popon--post-command :override
              #'cashpw-display-guards--flymake-popon-post-command)
  (advice-add 'flymake-popon--show :around
              #'cashpw-display-guards--flymake-popon-show)
  (advice-add 'flymake-popon--update-if-shown :around
              #'cashpw-display-guards--flymake-popon-update-if-shown)
  (advice-add 'flymake-popon-mode :after
              #'cashpw-display-guards--flymake-popon-mode-after))

;;;###autoload
(defun cashpw-display-guards-setup ()
  "Register defensive guards on `popon', `emojify', and `flymake-popon'."
  (with-eval-after-load 'popon
    (cashpw-display-guards--install-popon))
  (with-eval-after-load 'emojify
    (cashpw-display-guards--install-emojify))
  (with-eval-after-load 'flymake-popon
    (cashpw-display-guards--install-flymake-popon)))

(provide 'cashpw-display-guards)
;;; cashpw-display-guards.el ends here
