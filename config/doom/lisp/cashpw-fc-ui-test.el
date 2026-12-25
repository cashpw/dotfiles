;;; cashpw-fc-ui-test.el --- Tests for cashpw-fc-ui.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: outlines, faces, convenience
;; Version: 0.1.0

;;; Commentary:

;; Deterministic offline ERT test suite for `cashpw-fc-ui'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hl-line)
(require 'org)
(require 'org-indent)
(require 'org-fc)
(require 'org-fc-review)
(require 'org-fc-type-normal)
(require 'org-fc-type-double)
(require 'org-fc-type-cloze)
(require 'org-fc-type-vocab)
(require 'pcase)
(require 'cashpw-fc)
(require 'cashpw-fc-ui)
(require 'visual-fill-column nil t)

(declare-function visual-fill-column--adjust-window "visual-fill-column")
(declare-function visual-fill-column-mode "visual-fill-column")
(defvar visual-fill-column-mode)
(defvar visual-fill-column-width)

;;; Test Fixtures

(defun cashpw-fc-ui-test--make-position (&rest plist)
  "Create a synthetic `org-fc-position' from keyword PLIST."
  (let* ((id (or (plist-get plist :id) "id-ui-1"))
         (path (or (plist-get plist :path) "/tmp/ui-card.org"))
         (type (or (plist-get plist :type) 'normal))
         (cloze-type (plist-get plist :cloze-type))
         (tags (or (plist-get plist :tags) '("fc")))
         (pos-name (or (plist-get plist :name) "front"))
         (diff (plist-get plist :difficulty))
         (stab (plist-get plist :stability))
         (file (org-fc-file :path path :title "Test File"))
         (card (org-fc-card :file file
                            :id id
                            :title "Card"
                            :algo (org-fc-algo-fsrs6)
                            :type type
                            :cloze-type cloze-type
                            :tags tags))
         (pos (org-fc-position
               :card card
               :name pos-name
               :data (list :position pos-name
                           :difficulty diff
                           :stability stab))))
    (oset card positions (list pos))
    pos))

(defun cashpw-fc-ui-test--flatten-mode-line (fmt)
  "Concatenate all string elements in mode or header-line list FMT."
  (cond
   ((stringp fmt) fmt)
   ((listp fmt) (mapconcat #'cashpw-fc-ui-test--flatten-mode-line fmt ""))
   (t "")))

(defun cashpw-fc-ui-test--ui-overlays ()
  "Return all `cashpw-fc-ui' overlays in the current buffer."
  (cl-remove-if-not
   (lambda (ov) (overlay-get ov 'cashpw-fc-ui))
   (overlays-in (point-min) (point-max))))

(defun cashpw-fc-ui-test--overlay-for-text (text prop)
  "Return first `cashpw-fc-ui' overlay covering TEXT with PROP."
  (save-excursion
    (goto-char (point-min))
    (when (search-forward text nil t)
      (let ((beg (match-beginning 0))
            (end (match-end 0)))
        (cl-find-if
         (lambda (ov)
           (and (<= (overlay-start ov) beg)
                (>= (overlay-end ov) end)
                (overlay-get ov prop)))
         (cashpw-fc-ui-test--ui-overlays))))))

(defun cashpw-fc-ui-test--divider-overlay ()
  "Return first `cashpw-fc-ui' divider rule overlay in current buffer."
  (cl-find-if
   (lambda (ov)
     (let ((disp (overlay-get ov 'display)))
       (and (stringp disp) (string-prefix-p "─" disp))))
   (cashpw-fc-ui-test--ui-overlays)))

(defun cashpw-fc-ui-test--call-with-card-buffer (content heading-re pos-plist fn)
  "Run FN in a temp Org card buffer for CONTENT, HEADING-RE, and POS-PLIST."
  (with-temp-buffer
    (org-mode)
    (insert content)
    (goto-char (point-min))
    (when heading-re
      (re-search-forward heading-re)
      (beginning-of-line))
    (let* ((pos (apply #'cashpw-fc-ui-test--make-position pos-plist))
           (session (org-fc-make-review-session (org-fc-scheduler)))
           (org-fc-review--session session)
           (inhibit-message t))
      (setf (oref session current-item) pos)
      (unwind-protect
          (cl-letf (((symbol-function 'org-fc-show-latex) #'ignore))
            (funcall fn))
        (when cashpw-fc-ui-mode
          (cashpw-fc-ui-mode -1))))))

(defmacro cashpw-fc-ui-test--with-card-buffer (content heading-re pos-plist &rest body)
  "Evaluate BODY in a temp Org card buffer for CONTENT, HEADING-RE, POS-PLIST."
  (declare (indent 3))
  `(cashpw-fc-ui-test--call-with-card-buffer
    ,content ,heading-re ,pos-plist (lambda () ,@body)))

(defun cashpw-fc-ui-test--call-with-review-file (content fn)
  "Visit a temp Org file with CONTENT under `cashpw-fc-ui-review-mode'.
Invoke FN with the temp file path and buffer, then clean up on exit."
  (let* ((tmp (make-temp-file "cashpw-fc-ui-test-" nil ".org"))
         (buf (find-file-noselect tmp))
         (was-enabled cashpw-fc-ui-review-mode)
         (inhibit-message t))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (org-mode)
            (insert content)
            (save-buffer))
          (cashpw-fc-ui-review-mode 1)
          (cl-letf (((symbol-function 'org-fc-show-latex) #'ignore)
                    ((symbol-function 'org-fc-audio-play) #'ignore))
            (funcall fn tmp buf)))
      (unless was-enabled
        (cashpw-fc-ui-review-mode -1))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when cashpw-fc-ui-mode
            (cashpw-fc-ui-mode -1))
          (set-buffer-modified-p nil))
        (kill-buffer buf))
      (when (file-exists-p tmp)
        (delete-file tmp)))))

(defmacro cashpw-fc-ui-test--with-review-file (bindings content &rest body)
  "Evaluate BODY with BINDINGS for a temp Org review file containing CONTENT."
  (declare (indent 2))
  `(cashpw-fc-ui-test--call-with-review-file
    ,content (lambda ,bindings ,@body)))

(defmacro cashpw-fc-ui-test--with-captured-timers (scheduled-var cancelled-var &rest body)
  "Run BODY capturing timers in SCHEDULED-VAR and optional CANCELLED-VAR."
  (declare (indent 2))
  `(let ((,scheduled-var nil)
         ,@(when cancelled-var `((,cancelled-var nil))))
     (cl-letf (((symbol-function 'run-with-timer)
                (lambda (secs repeat callback &rest args)
                  (let ((tmr (timer-create)))
                    (push (list :timer tmr :secs secs :repeat repeat
                                :fire (lambda () (apply callback args)))
                          ,scheduled-var)
                    tmr)))
               ((symbol-function 'cancel-timer)
                (lambda (tmr)
                  ,(if cancelled-var `(push tmr ,cancelled-var) '(ignore tmr))
                  nil)))
       ,@body)))

;;; 1. Pure Core Tests

(ert-deftest cashpw-fc-ui-test-timer-duration-and-latex ()
  "Verify recall timer overrides, LaTeX minimum, and LaTeX markup detector."
  (let ((cashpw-fc-ui-timer-seconds 10)
        (cashpw-fc-ui-timer-tag-overrides
         '(("implement" . nil) ("asl" . 20) ("proof" . 35)))
        (cashpw-fc-ui-timer-latex-seconds 20))
    (should (= (cashpw-fc-ui--timer-duration '("fc") nil) 10))
    (should (= (cashpw-fc-ui--timer-duration '("fc" "asl") nil) 20))
    (should (= (cashpw-fc-ui--timer-duration '("fc") t) 20))
    ;; Multi-tag takes maximum; tag override higher than LaTeX floor wins.
    (should (= (cashpw-fc-ui--timer-duration '("fc" "asl" "proof") nil) 35))
    (should (= (cashpw-fc-ui--timer-duration '("fc" "proof") t) 35))
    ;; Nil tag override disables timer even alongside numeric tags or LaTeX.
    (should-not (cashpw-fc-ui--timer-duration '("fc" "implement") nil))
    (should-not (cashpw-fc-ui--timer-duration '("fc" "implement") t))
    (should-not (cashpw-fc-ui--timer-duration '("fc" "proof" "implement") t))
    ;; Global nil or non-positive seconds disables timer; nil LaTeX skips floor.
    (let ((cashpw-fc-ui-timer-seconds nil))
      (should-not (cashpw-fc-ui--timer-duration '("fc" "asl") t)))
    (let ((cashpw-fc-ui-timer-seconds 0))
      (should-not (cashpw-fc-ui--timer-duration '("fc" "asl") t)))
    (let ((cashpw-fc-ui-timer-latex-seconds nil))
      (should (= (cashpw-fc-ui--timer-duration '("fc") t) 10))))

  (dolist (snippet '("\\(x^2\\)" "\\[a+b\\]" "\\begin{align}x\\end{align}" "$E=mc^2$"))
    (with-temp-buffer
      (org-mode)
      (insert (format "** Math :fc:\n%s\n" snippet))
      (goto-char (point-min))
      (should (cashpw-fc-ui--card-has-latex-p))))
  ;; Currency prose and LaTeX inside a sibling heading do not trigger.
  (with-temp-buffer
    (org-mode)
    (insert (concat "* Flashcards :noexport:\n"
                    "** Plain :fc:\n"
                    "Costs $5 today.\n"
                    "** Sibling Math :fc:\n"
                    "\\(x^2 + y^2\\)\n"))
    (goto-char (point-min))
    (re-search-forward "^\\*\\* Plain")
    (beginning-of-line)
    (should-not (cashpw-fc-ui--card-has-latex-p))))

(ert-deftest cashpw-fc-ui-test-session-progress ()
  "Verify derived queue progress across review, relearn, suspend, and nil."
  (should (equal (cashpw-fc-ui--session-progress 45 44 0)
                 '(:current 1 :total 45 :relearn 0)))
  (should (equal (cashpw-fc-ui--session-progress 45 20 2)
                 '(:current 23 :total 45 :relearn 2)))
  (should (equal (cashpw-fc-ui--session-progress 45 0 0)
                 '(:current 45 :total 45 :relearn 0)))
  (should (equal (cashpw-fc-ui--session-progress 1 0 0)
                 '(:current 1 :total 1 :relearn 0)))
  ;; Suspending a multi-hole sibling card drops remaining smoothly.
  (should (equal (cashpw-fc-ui--session-progress 45 36 0)
                 '(:current 9 :total 45 :relearn 0)))
  ;; Nil or zero total clamps cleanly to (1+ remaining).
  (should (equal (cashpw-fc-ui--session-progress nil 4 1)
                 '(:current 1 :total 6 :relearn 1)))
  (should (equal (cashpw-fc-ui--session-progress 0 0 0)
                 '(:current 1 :total 1 :relearn 0))))

(ert-deftest cashpw-fc-ui-test-pure-helpers ()
  "Verify back-hide range, heading faces, key hints, and bar alignment."
  ;; `--back-hide-range' policy and point-min/point-max clamping.
  (let ((explicit (cashpw-fc-ui--make-card-regions
                   :layout-kind 'explicit-back
                   :back-beg 20 :back-eol 28 :back-end 45))
        (at-min (cashpw-fc-ui--make-card-regions
                 :layout-kind 'explicit-back
                 :back-beg 1 :back-eol 9 :back-end 20))
        (compact (cashpw-fc-ui--make-card-regions :layout-kind 'compact)))
    (should (equal (cashpw-fc-ui--back-hide-range 'normal "front" explicit 1 60)
                   '(19 . 45)))
    (should (equal (cashpw-fc-ui--back-hide-range 'double "front" explicit 1 60)
                   '(19 . 45)))
    (should (equal (cashpw-fc-ui--back-hide-range 'double "back" explicit 1 60)
                   '(20 . 29)))
    (should (equal (cashpw-fc-ui--back-hide-range 'double "back" explicit 1 28)
                   '(20 . 28)))
    (should-not (cashpw-fc-ui--back-hide-range 'vocab "back" explicit 1 60))
    (should (equal (cashpw-fc-ui--back-hide-range 'normal "front" at-min 1 20)
                   '(1 . 20)))
    (should-not (cashpw-fc-ui--back-hide-range 'normal "front" compact 1 60)))

  ;; `--heading-level-faces' modulo wrap and invalid inputs.
  (should (equal (cashpw-fc-ui--heading-level-faces 1 '(f1 f2 f3)) '(f1 . f2)))
  (should (equal (cashpw-fc-ui--heading-level-faces 2 '(f1 f2 f3)) '(f2 . f3)))
  (should (equal (cashpw-fc-ui--heading-level-faces 3 '(f1 f2 f3)) '(f3 . f1)))
  (should (equal (cashpw-fc-ui--heading-level-faces 4 '(f1 f2 f3)) '(f1 . f2)))
  (should-not (cashpw-fc-ui--heading-level-faces 0 '(f1 f2)))
  (should-not (cashpw-fc-ui--heading-level-faces -1 '(f1 f2)))
  (should-not (cashpw-fc-ui--heading-level-faces nil '(f1 f2)))
  (should-not (cashpw-fc-ui--heading-level-faces 1 nil))

  ;; `--format-key-hint' properties.
  (let ((hint (cashpw-fc-ui--format-key-hint "n" 'cashpw-fc-ui-easy "show")))
    (should (string= hint "n show"))
    (should (eq (get-text-property 0 'face hint) 'cashpw-fc-ui-easy))
    (should (eq (get-text-property 2 'face hint) 'cashpw-fc-ui-muted)))

  ;; `--align-bar' across empty right, empty left, nil col-width, wide, narrow.
  (let ((no-right (cashpw-fc-ui--align-bar "LEFT" nil 66))
        (empty-right (cashpw-fc-ui--align-bar "LEFT" "" 66))
        (nil-width (cashpw-fc-ui--align-bar "LEFT" "RIGHT"))
        (wide (cashpw-fc-ui--align-bar "LEFT" "RIGHT" 11))
        (narrow-eq (cashpw-fc-ui--align-bar "LEFT" "RIGHT" 10))
        (narrow-lt (cashpw-fc-ui--align-bar "LEFT" "RIGHT" 8)))
    (should (= (length no-right) 2))
    (should (equal (get-text-property 0 'display (car no-right))
                   '(space :align-to left)))
    (should (= (length empty-right) 2))
    (should (equal (get-text-property 0 'display (nth 2 nil-width))
                   '(space :align-to (- right 5))))
    (should (equal (get-text-property 0 'display (nth 2 wide))
                   '(space :align-to (- right 5))))
    (should (equal (nth 2 narrow-eq) " "))
    (should-not (get-text-property 0 'display (nth 2 narrow-eq)))
    (should (equal (nth 2 narrow-lt) " ")))
  ;; Empty or nil left never emits a stray space across wide or narrow widths.
  (dolist (left '("" nil))
    (dolist (width '(80 10 6 5 nil))
      (let ((bar (cashpw-fc-ui--align-bar left "3 / 45" width)))
        (should (= (length bar) 2))
        (should (equal (get-text-property 0 'display (car bar))
                       '(space :align-to (- right 6))))
        (should (equal (nth 1 bar) "3 / 45"))))))

(ert-deftest cashpw-fc-ui-test-keymap-hint-keys ()
  "Verify live key extraction via `where-is-internal' and unbound fallbacks."
  (let ((flip-map (make-sparse-keymap))
        (rate-map (make-sparse-keymap)))
    (define-key flip-map (kbd "SPC") #'org-fc-review-flip)
    (define-key flip-map (kbd "x") #'org-fc-review-skip-card)
    (define-key flip-map (kbd "q") #'org-fc-review-quit)
    (define-key rate-map (kbd "a") #'org-fc-review-rate-again)
    (define-key rate-map (kbd "h") #'org-fc-review-rate-hard)
    (define-key rate-map (kbd "g") #'org-fc-review-rate-good)
    (define-key rate-map (kbd "f") #'org-fc-review-rate-easy)
    (let ((keys (cashpw-fc-ui--keymap-hint-keys flip-map rate-map)))
      (should (string= (alist-get 'flip keys) "SPC"))
      (should (string= (alist-get 'again keys) "a"))
      (should (string= (alist-get 'hard keys) "h"))
      (should (string= (alist-get 'good keys) "g"))
      (should (string= (alist-get 'easy keys) "f"))
      (should (string= (alist-get 'skip keys) "x"))
      ;; Unbound commands fall back cleanly.
      (should (string= (alist-get 'suspend keys) "S"))
      (should (string= (alist-get 'edit keys) "e"))
      (should (string= (alist-get 'quit keys) "q"))))
  (let ((fallback-keys (cashpw-fc-ui--keymap-hint-keys nil nil)))
    (should (string= (alist-get 'flip fallback-keys) "n"))
    (should (string= (alist-get 'again fallback-keys) "0"))))

(ert-deftest cashpw-fc-ui-test-format-header-line ()
  "Verify column-aligned header line formatting and narrow/empty branches."
  (let* ((prog '(:current 3 :total 45 :relearn 2))
         (normal (cashpw-fc-ui--format-header-line 66 nil prog 10 nil))
         (expired (cashpw-fc-ui--format-header-line 66 t prog 10 t))
         (empty-right (cashpw-fc-ui--format-header-line 66 t nil 10 nil))
         (narrow-leech (cashpw-fc-ui--format-header-line 12 t prog 10 nil))
         (narrow-plain (cashpw-fc-ui--format-header-line
                        5 nil '(:current 3 :total 45 :relearn 0) 10 nil))
         (normal-txt (cashpw-fc-ui-test--flatten-mode-line normal))
         (expired-txt (cashpw-fc-ui-test--flatten-mode-line expired)))
    ;; Empty left omits lead spacer and aligns right directly without padding.
    (should (= (length normal) 2))
    (should (equal (car (get-text-property 0 'display (car normal))) 'space))
    (should (= (length narrow-plain) 2))
    (should (equal (get-text-property 0 'display (car narrow-plain))
                   '(space :align-to (- right 6))))
    ;; Leech left uses native left and (- right N) spacers when wide.
    (should (= (length expired) 4))
    (should (equal (get-text-property 0 'display (car expired))
                   '(space :align-to left)))
    (should (equal (car (get-text-property 0 'display (nth 2 expired)))
                   'space))
    ;; Empty right returns 2-element list; narrow leech uses single space.
    (should (= (length empty-right) 2))
    (should (equal (nth 2 narrow-leech) " "))
    ;; Normal state is quiet about timer, includes progress and relearn count.
    (should (string-match-p "3 / 45" normal-txt))
    (should (string-match-p "\\+2" normal-txt))
    (should-not (string-match-p "10s\\+" normal-txt))
    (should-not (string-match-p "LEECH" normal-txt))
    ;; Expired + leech shows both with warning face.
    (should (string-match-p "● LEECH" expired-txt))
    (should (string-match-p "10s\\+" expired-txt))
    (let ((leech-pos (string-match "● LEECH" expired-txt))
          (timer-pos (string-match "10s\\+" expired-txt)))
      (should (eq (get-text-property leech-pos 'face expired-txt)
                  'cashpw-fc-ui-warning))
      (should (eq (get-text-property timer-pos 'face expired-txt)
                  'cashpw-fc-ui-warning)))))

(ert-deftest cashpw-fc-ui-test-format-inline-input ()
  "Verify inline vocab cursor rendering, Unicode slicing, and clamping."
  (let ((empty (cashpw-fc-ui--format-inline-input "" 0))
        (empty-oob (cashpw-fc-ui--format-inline-input "" 5))
        (at-end (cashpw-fc-ui--format-inline-input "bonjour" 7))
        (mid (cashpw-fc-ui--format-inline-input "bonjour" 3))
        (start (cashpw-fc-ui--format-inline-input "bonjour" 0))
        (neg (cashpw-fc-ui--format-inline-input "bonjour" -4))
        (over (cashpw-fc-ui--format-inline-input "bonjour" 99))
        (accent-mid (cashpw-fc-ui--format-inline-input "café" 3))
        (accent-end (cashpw-fc-ui--format-inline-input "café" 4))
        (cjk-mid (cashpw-fc-ui--format-inline-input "日本語" 1))
        (cjk-end (cashpw-fc-ui--format-inline-input "日本語" 3)))
    ;; Empty input renders inverse-video cursor space + muted hint glyph.
    (should (string= empty (concat " " cashpw-fc-ui-cloze-hint-prefix)))
    (should (equal (get-text-property 0 'face empty) '(:inverse-video t)))
    (should (eq (get-text-property 1 'face empty) 'cashpw-fc-ui-muted))
    (should (equal-including-properties empty empty-oob))
    ;; Cursor at end appends inverse-video space and leaves text unpropertized.
    (should (string= at-end "bonjour "))
    (should-not (get-text-property 0 'face at-end))
    (should-not (get-text-property 6 'face at-end))
    (should (equal (get-text-property 7 'face at-end) '(:inverse-video t)))
    ;; Mid-word and start cursors highlight the exact character at offset.
    (should (string= mid "bonjour"))
    (should-not (get-text-property 2 'face mid))
    (should (equal (get-text-property 3 'face mid) '(:inverse-video t)))
    (should-not (get-text-property 4 'face mid))
    (should (equal (get-text-property 0 'face start) '(:inverse-video t)))
    (should-not (get-text-property 1 'face start))
    ;; Out-of-bounds offsets clamp to [0, len].
    (should (equal-including-properties neg start))
    (should (equal-including-properties over at-end))
    ;; Accented NFC and CJK codepoints slice cleanly.
    (should (string= accent-mid "café"))
    (should (equal (get-text-property 3 'face accent-mid) '(:inverse-video t)))
    (should (string= accent-end "café "))
    (should (equal (get-text-property 4 'face accent-end) '(:inverse-video t)))
    (should (string= cjk-mid "日本語"))
    (should-not (get-text-property 0 'face cjk-mid))
    (should (equal (get-text-property 1 'face cjk-mid) '(:inverse-video t)))
    (should-not (get-text-property 2 'face cjk-mid))
    (should (string= cjk-end "日本語 "))
    (should (equal (get-text-property 3 'face cjk-end) '(:inverse-video t)))))

(ert-deftest cashpw-fc-ui-test-format-mode-line-and-divider ()
  "Verify mode line formatting, narrow key drop, and divider faces."
  (let* ((keys (cashpw-fc-ui--keymap-hint-keys nil nil))
         (flip-wide (cashpw-fc-ui--format-mode-line 'flip keys nil t))
         (rate-wide (cashpw-fc-ui--format-mode-line 'rate keys nil t))
         (rate-narrow (cashpw-fc-ui--format-mode-line 'rate keys t t))
         (rate-nosec (cashpw-fc-ui--format-mode-line 'rate keys nil nil))
         (setup-bar (cashpw-fc-ui--format-mode-line 'setup keys nil t)))
    (should (string-match-p "n show answer" (cashpw-fc-ui-test--flatten-mode-line flip-wide)))
    (should (string-match-p "s skip" (cashpw-fc-ui-test--flatten-mode-line flip-wide)))
    (should (string-match-p "0 Again  1 Hard  2 Good  3 Easy"
                            (cashpw-fc-ui-test--flatten-mode-line rate-wide)))
    (should (string-match-p "S suspend" (cashpw-fc-ui-test--flatten-mode-line rate-wide)))
    ;; Narrow window (<56) drops secondary keys so rating keys never truncate.
    (should (string-match-p "0 Again  1 Hard  2 Good  3 Easy"
                            (cashpw-fc-ui-test--flatten-mode-line rate-narrow)))
    (should-not (string-match-p "skip" (cashpw-fc-ui-test--flatten-mode-line rate-narrow)))
    (should-not (string-match-p "skip" (cashpw-fc-ui-test--flatten-mode-line rate-nosec)))
    (should (string= setup-bar "")))

  (let ((normal-rule (cashpw-fc-ui--divider-string 20 nil))
        (warn-rule (cashpw-fc-ui--divider-string 20 t))
        (clamped-rule (cashpw-fc-ui--divider-string 0 nil)))
    (should (= (length normal-rule) 20))
    (should (eq (get-text-property 0 'face normal-rule) 'cashpw-fc-ui-muted))
    (should (eq (get-text-property 0 'face warn-rule) 'cashpw-fc-ui-warning))
    (should (= (length clamped-rule) 1))))

;;; 2. Region Parser, Card Types, and Presentation Chrome

(ert-deftest cashpw-fc-ui-test-parse-card-regions ()
  "Verify structural offset parsing for explicit-Back, compact, and cloze."
  (with-temp-buffer
    (org-mode)
    (insert (concat "** Front Question :fc:asl:\n"
                    "Front body.\n"
                    "*** Back\n"
                    "Answer body.\n"
                    "*** Extra\n"
                    "Extra notes.\n"))
    (let ((r (cashpw-fc-ui--parse-card-regions 'double)))
      (should (eq (cashpw-fc-ui--card-regions-layout-kind r) 'explicit-back))
      (should (= (cashpw-fc-ui--card-regions-heading-level r) 2))
      (goto-char (cashpw-fc-ui--card-regions-title-beg r))
      (should (looking-at-p "Front Question"))
      (should (string= (buffer-substring-no-properties
                        (cashpw-fc-ui--card-regions-tags-beg r)
                        (cashpw-fc-ui--card-regions-heading-eol r))
                       ":fc:asl:"))
      (should (cashpw-fc-ui--card-regions-back-beg r))
      (should (cashpw-fc-ui--card-regions-extra-beg r))))

  (with-temp-buffer
    (org-mode)
    (insert "** Compact Title :fc:\nBody answer.\n")
    (let ((r (cashpw-fc-ui--parse-card-regions 'normal)))
      (should (eq (cashpw-fc-ui--card-regions-layout-kind r) 'compact))
      (should (= (cashpw-fc-ui--card-regions-heading-level r) 2))
      (should-not (cashpw-fc-ui--card-regions-back-beg r))))

  (with-temp-buffer
    (org-mode)
    (insert "** Cloze {{ans}@0} :fc:\n*** Extra\nDetails.\n")
    (let ((r (cashpw-fc-ui--parse-card-regions 'cloze)))
      (should (eq (cashpw-fc-ui--card-regions-layout-kind r) 'cloze))
      (should (cashpw-fc-ui--card-regions-extra-beg r)))))

(ert-deftest cashpw-fc-ui-test-explicit-back-and-double-back ()
  "Verify explicit `*** Back' hiding, hairline divider, and Extra unfold."
  (let ((content (concat "* Flashcards :noexport:\n"
                         "** Explicit Card :fc:\n"
                         ":PROPERTIES:\n:ID: exp-1\n:FC_TYPE: double\n:END:\n"
                         "Front prompt.\n"
                         "*** Back\n"
                         "Back answer.\n"
                         "*** Extra\n"
                         "Extra note.\n")))
    ;; Case 1: explicit-Back front hides Back and Extra; flip adds divider.
    (cashpw-fc-ui-test--with-card-buffer
        content "^\\*\\* Explicit Card" '(:id "exp-1" :type double :name "front")
      (cashpw-fc-ui--on-before-setup)
      (should cashpw-fc-ui-mode)
      (should (buffer-narrowed-p))
      (should (string-prefix-p "** Explicit Card" (buffer-string)))
      (should (equal (aref buffer-display-table
                           (char-from-name "HORIZONTAL ELLIPSIS"))
                     nil))
      (should (equal (display-table-slot buffer-display-table 'selective-display)
                     []))
      ;; Leading stars and trailing tags use `display ""', never `invisible t'.
      (let ((star-ov (cashpw-fc-ui-test--overlay-for-text "** " 'display))
            (tag-ov (cashpw-fc-ui-test--overlay-for-text ":fc:" 'display)))
        (should (equal (overlay-get star-ov 'display) ""))
        (should-not (overlay-get star-ov 'invisible))
        (should (equal (overlay-get tag-ov 'display) ""))
        (should-not (overlay-get tag-ov 'invisible)))
      (org-fc-type-double-setup "front")
      (cashpw-fc-ui--on-after-setup)
      ;; Both *** Back and *** Extra bodies are hidden pre-flip.
      (should (equal (overlay-get
                      (cashpw-fc-ui-test--overlay-for-text "Back answer." 'display)
                      'display)
                     ""))
      (should (equal (overlay-get
                      (cashpw-fc-ui-test--overlay-for-text "Extra note." 'display)
                      'display)
                     ""))
      ;; Flip removes hide overlays, adds hairline divider, and unfolds Extra.
      (org-fc-type-double-flip)
      (cashpw-fc-ui--on-after-flip)
      (should-not (cashpw-fc-ui-test--overlay-for-text "Back answer." 'display))
      (should-not (cashpw-fc-ui-test--overlay-for-text "Extra note." 'display))
      (let ((div (cashpw-fc-ui-test--overlay-for-text "*** Back" 'display)))
        (should (overlayp div))
        (should (string-prefix-p "─" (overlay-get div 'display)))
        (should (eq (get-text-property 0 'face (overlay-get div 'display))
                    'cashpw-fc-ui-muted)))
      (goto-char (point-min))
      (re-search-forward "^\\*\\*\\* Extra")
      (forward-line 1)
      (should-not (org-fold-folded-p (point))))

    ;; Case 2: explicit-Back `double:back' hides only the `*** Back' heading.
    (cashpw-fc-ui-test--with-card-buffer
        content "^\\*\\* Explicit Card" '(:id "exp-1" :type double :name "back")
      (cashpw-fc-ui--on-before-setup)
      (org-fc-type-double-setup "back")
      (cashpw-fc-ui--on-after-setup)
      (let ((head-ov (cashpw-fc-ui-test--overlay-for-text "*** Back\n" 'display)))
        (should head-ov)
        (should (equal (overlay-get head-ov 'display) "")))
      (should-not (cashpw-fc-ui-test--overlay-for-text "Back answer." 'display)))))

(ert-deftest cashpw-fc-ui-test-compact-normal-and-double-back ()
  "Verify compact `double:back' restyle and compact `normal' flip divider."
  ;; Compact `double:back' replaces placeholder and omits divider on flip.
  (cashpw-fc-ui-test--with-card-buffer
      (concat "* Flashcards :noexport:\n"
              "** Compact Title :fc:\n"
              ":PROPERTIES:\n:ID: cmp-1\n:FC_TYPE: double\n:END:\n"
              "Compact body prompt.\n")
      "^\\*\\* Compact Title" '(:id "cmp-1" :type double :name "back")
    (cashpw-fc-ui--on-before-setup)
    (org-fc-type-double-setup "back")
    (cashpw-fc-ui--on-after-setup)
    (should (overlayp org-fc-type-double--overlay))
    (let ((disp (overlay-get org-fc-type-double--overlay 'display)))
      (should (string= disp cashpw-fc-ui-cloze-hint-prefix))
      (should (eq (get-text-property 0 'face disp) 'cashpw-fc-ui-cloze-blank)))
    (org-fc-type-double-flip)
    (cashpw-fc-ui--on-after-flip)
    (should-not (overlay-buffer org-fc-type-double--overlay))
    (should-not (cashpw-fc-ui-test--divider-overlay)))

  ;; Compact `normal' card creates no divider overlay on flip.
  (cashpw-fc-ui-test--with-card-buffer
      (concat "* Flashcards :noexport:\n"
              "** Compact Normal :fc:\n"
              ":PROPERTIES:\n:ID: norm-1\n:FC_TYPE: normal\n:END:\n"
              "Compact answer body.\n")
      "^\\*\\* Compact Normal" '(:id "norm-1" :type normal :name "front")
    (cashpw-fc-ui--on-before-setup)
    (org-fc-type-normal-setup "front")
    (cashpw-fc-ui--on-after-setup)
    (org-fc-type-normal-flip)
    (cashpw-fc-ui--on-after-flip)
    (should-not (cashpw-fc-ui-test--divider-overlay))))

(ert-deftest cashpw-fc-ui-test-cloze-title-body-and-empty-hint ()
  "Verify title-cloze survives `remove-overlays' and empty hint uses `⋯'."
  (cashpw-fc-ui-test--with-card-buffer
      (concat "* Flashcards :noexport:\n"
              "** Command {{git status}{inspect}@0} now :fc:\n"
              ":PROPERTIES:\n:ID: clz-1\n:FC_TYPE: cloze\n:FC_CLOZE_TYPE: deletion\n:END:\n"
              "Body {{bare}@1} text.\n")
      "^\\*\\* Command" '(:id "clz-1" :type cloze :cloze-type deletion :name "0")
    (cashpw-fc-ui--on-before-setup)
    (org-fc-type-cloze-setup "0")
    (cashpw-fc-ui--on-after-setup)
    ;; Heading level face remap and cloze blank remap are active.
    (should (assq 'org-level-2 face-remapping-alist))
    (should (member 'cashpw-fc-ui-cloze-blank
                    (cdr (assq 'org-fc-type-cloze-hole-face face-remapping-alist))))
    ;; Leading stars and trailing tags survived `remove-overlays'.
    (should (cashpw-fc-ui-test--overlay-for-text "** " 'display))
    (should (cashpw-fc-ui-test--overlay-for-text ":fc:" 'display))
    ;; Flip swaps cloze face remap from blank to reveal, keeping org-level-2.
    (org-fc-type-cloze-flip)
    (cashpw-fc-ui--on-after-flip)
    (should (assq 'org-level-2 face-remapping-alist))
    (should (member 'cashpw-fc-ui-cloze-reveal
                    (cdr (assq 'org-fc-type-cloze-hole-face face-remapping-alist))))
    (should-not (member 'cashpw-fc-ui-cloze-blank
                        (cdr (assq 'org-fc-type-cloze-hole-face face-remapping-alist)))))

  ;; Empty hint produces "[⋯" before-string with no trailing whitespace.
  (cashpw-fc-ui-test--with-card-buffer
      (concat "* Flashcards :noexport:\n"
              "** Bare Cloze :fc:\n"
              ":PROPERTIES:\n:ID: clz-2\n:FC_TYPE: cloze\n:FC_CLOZE_TYPE: deletion\n:END:\n"
              "Answer is {{42}@0}.\n")
      "^\\*\\* Bare Cloze" '(:id "clz-2" :type cloze :cloze-type deletion :name "0")
    (cashpw-fc-ui--on-before-setup)
    (org-fc-type-cloze-setup "0")
    (should (string= (overlay-get org-fc-type-cloze--hint 'before-string)
                     (concat "[" cashpw-fc-ui-cloze-hint-prefix)))
    (should (string= (overlay-get org-fc-type-cloze--hint 'after-string) "]"))))

(ert-deftest cashpw-fc-ui-test-vocab-back-diff-extra-and-abort ()
  "Verify `vocab:back' diff anchor, Extra hide/reveal, and `C-g' cleanup."
  (let ((caller-buf (generate-new-buffer " *vocab-caller*")))
    (unwind-protect
        (cashpw-fc-ui-test--with-review-file (tmp buf)
            (concat "* Flashcards :noexport:\n"
                    "** bonjour :fc:french:\n"
                    ":PROPERTIES:\n:ID: voc-1\n:FC_TYPE: vocab\n:END:\n"
                    "hello\n"
                    "*** Extra\n"
                    "Used during the day.\n")
          (with-current-buffer buf
            (setq-local header-line-format "VOCAB-ORIG-HDR"))
          (let* ((pos (cashpw-fc-ui-test--make-position
                       :id "voc-1" :path tmp :type 'vocab :name "back"
                       :tags '("fc" "french")))
                 (session (org-fc-make-review-session (org-fc-scheduler)))
                 (org-fc-review--session session)
                 (extra-hidden-during-prompt nil))
            (setf (oref session current-item) pos)
            ;; Subcase A: mistyped answer keeps diff anchor and reveals Extra.
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _)
                         (let ((ov (cashpw-fc-ui-test--overlay-for-text
                                    "Used during the day." 'display)))
                           (setq extra-hidden-during-prompt
                                 (and ov (equal (overlay-get ov 'display) ""))))
                         "bonjur")))
              (with-current-buffer caller-buf
                (org-fc-review-item pos nil))
              (should extra-hidden-during-prompt)
              (with-current-buffer buf
                (should org-fc-review-rate-mode)
                (should cashpw-fc-ui-mode)
                (should-not (cashpw-fc-ui-test--overlay-for-text
                             "Used during the day." 'display))
                ;; Diff overlay after "bonjour" precedes the ":fc:french:" tag.
                (save-excursion
                  (goto-char (point-min))
                  (search-forward "bonjour")
                  (let* ((title-end (match-end 0))
                         (tag-ov (cashpw-fc-ui-test--overlay-for-text
                                  ":fc:french:" 'display))
                         (diff-ov (cl-find-if
                                   (lambda (ov)
                                     (and (eq (overlay-get ov 'category) 'org-fc)
                                          (= (overlay-start ov) title-end)
                                          (stringp (overlay-get ov 'display))
                                          (string-match-p
                                           "bonjour" (overlay-get ov 'display))))
                                   (overlays-in title-end (1+ title-end)))))
                    (should tag-ov)
                    (should diff-ov)
                    (should (< (overlay-start diff-ov) (overlay-start tag-ov)))))
                (org-fc-review-reset)
                (should-not cashpw-fc-ui-mode)
                (should (equal header-line-format "VOCAB-ORIG-HDR"))))

            ;; Subcase B: C-g during read-string cleans card buffer from caller.
            (setq org-fc-review--session
                  (org-fc-make-review-session (org-fc-scheduler)))
            (setf (oref org-fc-review--session current-item) pos)
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) (signal 'quit nil))))
              (let ((caught-quit nil))
                (condition-case nil
                    (with-current-buffer caller-buf
                      (org-fc-review-item pos nil))
                  (quit (setq caught-quit t)))
                (should caught-quit)
                (should-not org-fc-review--session)
                (with-current-buffer buf
                  (should-not cashpw-fc-ui-mode)
                  (should-not (buffer-narrowed-p))
                  (should (equal header-line-format "VOCAB-ORIG-HDR"))
                  (should (null (cashpw-fc-ui-test--ui-overlays))))))))
      (when (buffer-live-p caller-buf) (kill-buffer caller-buf)))))

(ert-deftest cashpw-fc-ui-test-vocab-typing-around ()
  "Verify inline vocab typing overlay, live hooks, guards, and cleanup."
  (let ((content (concat "* Flashcards :noexport:\n"
                         "** bonjour :fc:french:\n"
                         ":PROPERTIES:\n:ID: voc-2\n:FC_TYPE: vocab\n:END:\n"
                         "hello\n")))
    ;; Subcase A: no-op when `cashpw-fc-ui-mode' is inactive.
    (cashpw-fc-ui-test--with-card-buffer
        content "^\\*\\* bonjour" '(:id "voc-2" :type vocab :name "back")
      (let ((orig-called nil)
            (before-hooks (copy-sequence minibuffer-setup-hook)))
        (cashpw-fc-ui--vocab-typing-around
         (lambda ()
           (setq orig-called t)
           (should (null (cashpw-fc-ui-test--ui-overlays)))
           (should (equal minibuffer-setup-hook before-hooks))))
        (should orig-called)))

    ;; Subcases B & C share a fake minibuffer with a non-trivial prompt offset.
    (cl-flet ((with-fake-mb
               (fn)
               (cashpw-fc-ui-test--with-card-buffer
                   content "^\\*\\* bonjour"
                   '(:id "voc-2" :type vocab :name "back")
                 (cashpw-fc-ui-mode 1)
                 (let ((card-buf (current-buffer)))
                   (with-temp-buffer
                     (let ((mb-buf (current-buffer)))
                       (cl-letf (((symbol-function 'minibuffer-prompt-end)
                                  (lambda ()
                                    (if (eq (current-buffer) mb-buf)
                                        9
                                      (point-min))))
                                 ((symbol-function
                                   'minibuffer-contents-no-properties)
                                  (lambda ()
                                    (buffer-substring-no-properties
                                     (minibuffer-prompt-end) (point-max)))))
                         (with-current-buffer card-buf
                           (funcall fn mb-buf)))))))))
      ;; Subcase B: priority-70 overlay, hook sync, buffer guard, RET cleanup.
      (with-fake-mb
       (lambda (mb-buf)
         (let ((before-hooks (copy-sequence minibuffer-setup-hook))
               (captured-ov nil))
           (cashpw-fc-ui--vocab-typing-around
            (lambda ()
              (setq captured-ov
                    (cashpw-fc-ui-test--overlay-for-text "bonjour" 'priority))
              (should captured-ov)
              (should (= (overlay-get captured-ov 'priority) 70))
              (with-current-buffer mb-buf
                (insert "Answer: ")
                (goto-char (point-max))
                (run-hooks 'minibuffer-setup-hook)
                ;; Prompt and default remapped to muted; cursor hidden.
                (should-not cursor-type)
                (should (member 'cashpw-fc-ui-muted
                                (cdr (assq 'minibuffer-prompt
                                           face-remapping-alist))))
                (should (member 'cashpw-fc-ui-muted
                                (cdr (assq 'default face-remapping-alist))))
                ;; Initial sync renders empty-input cue before first input.
                (should (equal-including-properties
                         (overlay-get captured-ov 'display)
                         (cashpw-fc-ui--format-inline-input "" 0)))
                ;; `after-change-functions' mirrors provisional/typed input.
                (insert "café")
                (should (equal-including-properties
                         (overlay-get captured-ov 'display)
                         (cashpw-fc-ui--format-inline-input "café" 4)))
                ;; `post-command-hook' mirrors cursor motion.
                (backward-char 1)
                (run-hooks 'post-command-hook)
                (should (equal-including-properties
                         (overlay-get captured-ov 'display)
                         (cashpw-fc-ui--format-inline-input "café" 3)))
                ;; Nested/other buffer hooks cannot overwrite mirror overlay.
                (let ((mb-pch (copy-sequence post-command-hook))
                      (mb-ac (copy-sequence after-change-functions)))
                  (with-temp-buffer
                    (insert "NOPE")
                    (run-hooks 'minibuffer-setup-hook)
                    (dolist (fn mb-pch)
                      (when (functionp fn) (funcall fn)))
                    (dolist (fn mb-ac)
                      (when (functionp fn) (funcall fn 1 1 0))))
                  (should (equal-including-properties
                           (overlay-get captured-ov 'display)
                           (cashpw-fc-ui--format-inline-input "café" 3)))))))
           ;; Deleted cleanly on normal RET exit.
           (should-not (overlay-buffer captured-ov))
           (should (equal minibuffer-setup-hook before-hooks)))))

      ;; Subcase C: `C-g' abort deletes mirror overlay and cleans setup hook.
      (with-fake-mb
       (lambda (mb-buf)
         (let ((before-hooks (copy-sequence minibuffer-setup-hook))
               (captured-ov nil)
               (caught-quit nil))
           (condition-case nil
               (cashpw-fc-ui--vocab-typing-around
                (lambda ()
                  (setq captured-ov
                        (cashpw-fc-ui-test--overlay-for-text
                         "bonjour" 'priority))
                  (with-current-buffer mb-buf
                    (insert "Answer: ")
                    (goto-char (point-max))
                    (run-hooks 'minibuffer-setup-hook)
                    (insert "bon")
                    (should (string= (overlay-get captured-ov 'display)
                                     "bon ")))
                  (signal 'quit nil)))
             (quit (setq caught-quit t)))
           (should caught-quit)
           (should captured-ov)
           (should-not (overlay-buffer captured-ov))
           (should (equal minibuffer-setup-hook before-hooks))))))

    ;; Subcase D: nil `org-fc-vocab-content' falls back cleanly without error.
    (cashpw-fc-ui-test--with-card-buffer
        content "^\\*\\* bonjour" '(:id "voc-2" :type vocab :name "back")
      (cashpw-fc-ui-mode 1)
      (let ((orig-called nil))
        (cl-letf (((symbol-function 'org-fc-vocab-content) (lambda () nil)))
          (cashpw-fc-ui--vocab-typing-around
           (lambda ()
             (setq orig-called t)
             (should-not (cashpw-fc-ui-test--overlay-for-text
                          "bonjour" 'priority)))))
        (should orig-called)))))

(ert-deftest cashpw-fc-ui-test-reveal-extra-latex ()
  "Verify `*** Extra' reveal calls `org-fc-show-latex' only on GUI frames."
  (let ((content (concat "* Flashcards :noexport:\n"
                         "** Math Card :fc:\n"
                         ":PROPERTIES:\n:ID: math-1\n:FC_TYPE: normal\n:END:\n"
                         "Front.\n"
                         "*** Back\n"
                         "Back \\(x^2\\).\n"
                         "*** Extra\n"
                         "Extra \\(y^2\\).\n")))
    ;; GUI previews `*** Extra' at `extra-beg'; TTY unfolds without previewing.
    (dolist (graphic-p '(t nil))
      (with-temp-buffer
        (org-mode)
        (insert content)
        (goto-char (point-min))
        (re-search-forward "^\\*\\* Math Card")
        (beginning-of-line)
        (org-narrow-to-subtree)
        (let* ((regions (cashpw-fc-ui--parse-card-regions 'normal))
               (extra-beg (cashpw-fc-ui--card-regions-extra-beg regions))
               (latex-points nil))
          (goto-char extra-beg)
          (org-fold-hide-subtree)
          (cl-letf (((symbol-function 'display-graphic-p)
                     (lambda (&optional _) graphic-p))
                    ((symbol-function 'org-fc-show-latex)
                     (lambda () (push (point) latex-points))))
            (cashpw-fc-ui--reveal-extra-if-present regions))
          (should (equal latex-points (when graphic-p (list extra-beg))))
          (goto-char extra-beg)
          (forward-line 1)
          (should-not (org-fold-folded-p (point))))))

    ;; Rate presentation skips `org-fc-show-latex' when `*** Extra' is absent.
    (cashpw-fc-ui-test--with-card-buffer
        (concat "* Flashcards :noexport:\n"
                "** No Extra :fc:\n"
                ":PROPERTIES:\n:ID: math-2\n:FC_TYPE: normal\n:END:\n"
                "Front.\n*** Back\nAnswer \\(x^2\\).\n")
        "^\\*\\* No Extra" '(:id "math-2" :type normal :name "front")
      (cashpw-fc-ui--on-before-setup)
      (org-fc-type-normal-setup "front")
      (cashpw-fc-ui--on-after-setup)
      (let ((latex-calls 0))
        (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                  ((symbol-function 'org-fc-show-latex)
                   (lambda () (cl-incf latex-calls))))
          (cashpw-fc-ui--apply-rate-presentation cashpw-fc-ui--state))
        (should (= latex-calls 0))))))

(ert-deftest cashpw-fc-ui-test-hl-line-buffers-and-redisplay ()
  "Verify `global-hl-line-buffers' save/restore and immediate redisplay."
  (save-window-excursion
    (let* ((orig-pred (lambda (_buf) t))
           (global-hl-line-buffers orig-pred)
           (redisplay-events nil))
      (cashpw-fc-ui-test--with-card-buffer
          "** HL Line Card :fc:\nBody.\n" nil '(:id "hl-1")
        (set-window-buffer (selected-window) (current-buffer))
        (cl-letf (((symbol-function 'global-hl-line-window-redisplay)
                   (lambda (win)
                     (push (list win global-hl-line-buffers)
                           redisplay-events))))
          (cashpw-fc-ui-mode 1)
          (should (local-variable-p 'global-hl-line-buffers))
          (should-not global-hl-line-buffers)
          (should (equal redisplay-events (list (list (selected-window) nil))))
          (cashpw-fc-ui-mode -1)
          (should-not (local-variable-p 'global-hl-line-buffers))
          (should (eq global-hl-line-buffers orig-pred)))))))

(ert-deftest cashpw-fc-ui-test-top-padding-and-edge-buffers ()
  "Verify top padding, edge headings, non-org buffers, and mode preservation."
  ;; Top padding default (3) vs 0.
  (cashpw-fc-ui-test--with-card-buffer
      "** Pad Card :fc:\nBody.\n" nil '(:id "pad-1")
    (let ((cashpw-fc-ui-top-padding 3))
      (cashpw-fc-ui-mode 1)
      (let ((pad-ov (cashpw-fc-ui-test--overlay-for-text "" 'before-string)))
        (should pad-ov)
        (should (string= (overlay-get pad-ov 'before-string) "\n\n\n"))
        (should (eq (get-text-property
                     0 'face (overlay-get pad-ov 'before-string))
                    'default)))
      (cashpw-fc-ui-mode -1))
    (let ((cashpw-fc-ui-top-padding 0))
      (cashpw-fc-ui-mode 1)
      (should-not (cashpw-fc-ui-test--overlay-for-text "" 'before-string))
      (cashpw-fc-ui-mode -1)))

  ;; Empty heading `** :fc:' and tagless heading enable and disable cleanly.
  (with-temp-buffer
    (org-mode)
    (insert "** :fc:\nBody.\n")
    (goto-char (point-min))
    (cashpw-fc-ui-mode 1)
    (should (equal (overlay-get
                    (cashpw-fc-ui-test--overlay-for-text ":fc:" 'display)
                    'display)
                   ""))
    (cashpw-fc-ui-mode -1)
    (should (null (cashpw-fc-ui-test--ui-overlays))))

  (with-temp-buffer
    (org-mode)
    (insert "** Tagless Heading\nBody.\n")
    (goto-char (point-min))
    (cashpw-fc-ui-mode 1)
    (should (equal (overlay-get
                    (cashpw-fc-ui-test--overlay-for-text "** " 'display)
                    'display)
                   ""))
    (cashpw-fc-ui-mode -1)
    (should (null (cashpw-fc-ui-test--ui-overlays))))

  ;; Non-org `fundamental-mode' buffer enables and restores cleanly.
  (with-temp-buffer
    (fundamental-mode)
    (insert "Plain text buffer.\n")
    (goto-char (point-min))
    (cashpw-fc-ui-mode 1)
    (should cashpw-fc-ui-mode)
    (should-not (buffer-narrowed-p))
    (cashpw-fc-ui-mode -1)
    (should-not cashpw-fc-ui-mode)
    (should (null (cashpw-fc-ui-test--ui-overlays))))

  ;; Unavailable `visual-fill-column-mode' degrades cleanly.
  (with-temp-buffer
    (org-mode)
    (insert "** No VFC :fc:\nBody.\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'visual-fill-column-mode) nil))
      (cashpw-fc-ui-mode 1)
      (should cashpw-fc-ui-mode)
      (cashpw-fc-ui-mode -1)
      (should-not cashpw-fc-ui-mode)
      (should (null (cashpw-fc-ui-test--ui-overlays)))))

  ;; Pre-existing VFC + `visual-line-mode' persist; suspended modes re-enable.
  (when (fboundp 'visual-fill-column-mode)
    (with-temp-buffer
      (org-mode)
      (insert "** Preexisting :fc:\nBody.\n")
      (goto-char (point-min))
      (let ((indent-reenabled nil))
        (visual-line-mode 1)
        (setq-local visual-fill-column-width 88)
        (visual-fill-column-mode 1)
        (hl-line-mode 1)
        (setq-local org-indent-mode t)
        (cl-letf (((symbol-function 'org-indent-mode)
                   (lambda (&optional arg)
                     (if (and (numberp arg) (> arg 0))
                         (setq indent-reenabled t
                               org-indent-mode t)
                       (setq org-indent-mode nil)))))
          (cashpw-fc-ui-mode 1)
          (should-not hl-line-mode)
          (should-not org-indent-mode)
          (should (= visual-fill-column-width cashpw-fc-ui-column-width))
          (cashpw-fc-ui-mode -1)
          (should visual-line-mode)
          (should visual-fill-column-mode)
          (should (= visual-fill-column-width 88))
          (should hl-line-mode)
          (should indent-reenabled))))))

;;; 3. Live Bar Rendering, Window Resize, and Mid-Review Toggle

(ert-deftest cashpw-fc-ui-test-live-render-mode-line ()
  "Verify live `--render-mode-line' across phases, widths, and options."
  ;; Nil state returns empty string.
  (with-temp-buffer
    (should (string= (cashpw-fc-ui--render-mode-line) "")))

  (cashpw-fc-ui-test--with-card-buffer
      "** Mode Line Card :fc:\nBody.\n" nil '(:id "ml-1")
    (cashpw-fc-ui-mode 1)
    ;; Setup phase (neither flip nor rate active) returns empty string.
    (let ((org-fc-review-flip-mode nil)
          (org-fc-review-rate-mode nil))
      (should (string= (cashpw-fc-ui--render-mode-line) "")))
    ;; Flip phase wide includes primary and secondary keys.
    (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 80)))
      (let ((org-fc-review-flip-mode t)
            (org-fc-review-rate-mode nil)
            (cashpw-fc-ui-show-secondary-keys t))
        (let ((txt (cashpw-fc-ui-test--flatten-mode-line
                    (cashpw-fc-ui--render-mode-line))))
          (should (string-match-p "show answer" txt))
          (should (string-match-p "skip" txt))))
      ;; Rate phase with secondary keys disabled omits secondary hints.
      (let ((org-fc-review-flip-mode nil)
            (org-fc-review-rate-mode t)
            (cashpw-fc-ui-show-secondary-keys nil))
        (let ((txt (cashpw-fc-ui-test--flatten-mode-line
                    (cashpw-fc-ui--render-mode-line))))
          (should (string-match-p "Again" txt))
          (should-not (string-match-p "skip" txt)))))
    ;; Rate phase narrow (< 56) drops secondary keys; >= 56 keeps them.
    (let ((org-fc-review-flip-mode nil)
          (org-fc-review-rate-mode t)
          (cashpw-fc-ui-show-secondary-keys t))
      (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 55)))
        (let ((txt (cashpw-fc-ui-test--flatten-mode-line
                    (cashpw-fc-ui--render-mode-line))))
          (should (string-match-p "Again" txt))
          (should-not (string-match-p "skip" txt))))
      (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 56)))
        (let ((txt (cashpw-fc-ui-test--flatten-mode-line
                    (cashpw-fc-ui--render-mode-line))))
          (should (string-match-p "Again" txt))
          (should (string-match-p "skip" txt)))))))

(ert-deftest cashpw-fc-ui-test-live-render-header-line ()
  "Verify live `--render-header-line' leech, intraday, narrow, and nil state."
  (with-temp-buffer
    (should (string= (cashpw-fc-ui--render-header-line) "")))

  (cashpw-fc-ui-test--with-card-buffer
      "** Leech Card :fc:\nBody.\n" nil
      '(:id "lh-1" :type double :name "front" :difficulty 9.5 :stability 5.0)
    (let ((cashpw-fc-ui--session-total 10)
          (cashpw-fc--intraday-queue '(q1 q2)))
      (oset (oref org-fc-review--session scheduler) positions '(p1 p2 p3))
      (cashpw-fc-ui-mode 1)
      ;; Wide window renders live leech flag, progress, and intraday count.
      (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 80)))
        (let* ((bar (cashpw-fc-ui--render-header-line))
               (txt (cashpw-fc-ui-test--flatten-mode-line bar)))
          (should-not (string-match-p "DOUBLE" txt))
          (should (string-match-p "● LEECH" txt))
          (should (string-match-p "5 / 10" txt))
          (should (string-match-p "\\+2" txt))
          (should (eq (get-text-property (string-match "● LEECH" txt) 'face txt)
                      'cashpw-fc-ui-warning))
          (should (eq (get-text-property (string-match "\\+2" txt) 'face txt)
                      'cashpw-fc-ui-relearn))))
      ;; Narrow window falls back to single space instead of right alignment.
      (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 18)))
        (let ((bar (cashpw-fc-ui--render-header-line)))
          (should (equal (nth 2 bar) " "))))
      ;; Nil session yields empty right side (2-element list).
      (let ((org-fc-review--session nil))
        (should (= (length (cashpw-fc-ui--render-header-line)) 2))))))

(ert-deftest cashpw-fc-ui-test-window-size-change-divider ()
  "Verify `window-size-change-functions' resizes divider and keeps face."
  (let ((content (concat "* Flashcards :noexport:\n"
                         "** Resize Card :fc:\n"
                         ":PROPERTIES:\n:ID: rsz-1\n:FC_TYPE: normal\n:END:\n"
                         "Front.\n*** Back\nAnswer.\n")))
    ;; Non-expired divider resizes on window and frame args with muted face.
    (save-window-excursion
      (cashpw-fc-ui-test--with-card-buffer
          content "^\\*\\* Resize Card" '(:id "rsz-1" :type normal :name "front")
        (set-window-buffer (selected-window) (current-buffer))
        (cashpw-fc-ui--on-before-setup)
        (org-fc-type-normal-setup "front")
        (cashpw-fc-ui--on-after-setup)
        (org-fc-type-normal-flip)
        (cashpw-fc-ui--on-after-flip)
        (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 30)))
          (cashpw-fc-ui--on-window-size-change (selected-window))
          (let ((disp (overlay-get (cashpw-fc-ui-test--divider-overlay) 'display)))
            (should (= (length disp) 29))
            (should (eq (get-text-property 0 'face disp) 'cashpw-fc-ui-muted))))
        (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 100)))
          (cashpw-fc-ui--on-window-size-change (selected-frame))
          (let ((disp (overlay-get (cashpw-fc-ui-test--divider-overlay) 'display)))
            (should (= (length disp) (1- cashpw-fc-ui-column-width)))
            (should (eq (get-text-property 0 'face disp) 'cashpw-fc-ui-muted))))))

    ;; Expired divider preserves warning face across narrow and wide resizes.
    (save-window-excursion
      (cashpw-fc-ui-test--with-captured-timers scheduled nil
        (cashpw-fc-ui-test--with-card-buffer
            content "^\\*\\* Resize Card" '(:id "rsz-2" :type normal :name "front")
          (set-window-buffer (selected-window) (current-buffer))
          (cashpw-fc-ui--on-before-setup)
          (org-fc-type-normal-setup "front")
          (cashpw-fc-ui--on-after-setup)
          (let ((org-fc-review-flip-mode t))
            (cashpw-fc-ui--on-review-mode-change)
            (funcall (plist-get (car scheduled) :fire)))
          (org-fc-type-normal-flip)
          (cashpw-fc-ui--on-after-flip)
          (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 24)))
            (cashpw-fc-ui--on-window-size-change (selected-window))
            (let ((disp (overlay-get (cashpw-fc-ui-test--divider-overlay) 'display)))
              (should (= (length disp) 23))
              (should (eq (get-text-property 0 'face disp) 'cashpw-fc-ui-warning))))
          (cl-letf (((symbol-function 'window-body-width) (lambda (&optional _) 90)))
            (cashpw-fc-ui--on-window-size-change (selected-frame))
            (let ((disp (overlay-get (cashpw-fc-ui-test--divider-overlay) 'display)))
              (should (= (length disp) (1- cashpw-fc-ui-column-width)))
              (should (eq (get-text-property 0 'face disp)
                          'cashpw-fc-ui-warning)))))))))

(ert-deftest cashpw-fc-ui-test-mid-review-toggle-flip-and-rate ()
  "Verify toggling `cashpw-fc-ui-mode' off and on recovers flip and rate UI."
  (let ((content (concat "* Flashcards :noexport:\n"
                         "** Toggle Card :fc:\n"
                         ":PROPERTIES:\n:ID: tog-1\n:FC_TYPE: double\n:END:\n"
                         "Front prompt.\n"
                         "*** Back\n"
                         "Back answer.\n"
                         "*** Extra\n"
                         "Extra details.\n")))
    ;; Flip phase: toggle off->on re-hides Back/Extra and restarts timer.
    (cashpw-fc-ui-test--with-captured-timers scheduled cancelled
      (cashpw-fc-ui-test--with-card-buffer
          content "^\\*\\* Toggle Card" '(:id "tog-1" :type double :name "front")
        (cashpw-fc-ui--on-before-setup)
        (org-fc-type-double-setup "front")
        (cashpw-fc-ui--on-after-setup)
        (org-fc-review-flip-mode 1)
        (cashpw-fc-ui--on-review-mode-change)
        (should (= (length scheduled) 1))
        (let ((tmr1 (plist-get (car scheduled) :timer)))
          (cashpw-fc-ui-mode -1)
          (should (null (cashpw-fc-ui-test--ui-overlays)))
          (should (memq tmr1 cancelled))
          ;; Re-enabling mid-flip restores hide overlays and starts a new timer.
          (cashpw-fc-ui-mode 1)
          (should (= (length scheduled) 2))
          (should (equal (overlay-get
                          (cashpw-fc-ui-test--overlay-for-text
                           "Back answer." 'display)
                          'display)
                         ""))
          (should (equal (overlay-get
                          (cashpw-fc-ui-test--overlay-for-text
                           "Extra details." 'display)
                          'display)
                         "")))))

    ;; Rate phase: toggle off->on keeps Extra visible, divider, cloze-reveal.
    (cashpw-fc-ui-test--with-captured-timers scheduled nil
      (cashpw-fc-ui-test--with-card-buffer
          content "^\\*\\* Toggle Card" '(:id "tog-1" :type double :name "front")
        (cashpw-fc-ui--on-before-setup)
        (org-fc-type-double-setup "front")
        (cashpw-fc-ui--on-after-setup)
        (org-fc-type-double-flip)
        (cashpw-fc-ui--on-after-flip)
        (org-fc-review-rate-mode 1)
        (cashpw-fc-ui-mode -1)
        (should (null (cashpw-fc-ui-test--ui-overlays)))
        (cashpw-fc-ui-mode 1)
        (should (null scheduled))
        (should-not (cashpw-fc-ui-test--overlay-for-text "Extra details." 'display))
        (let ((div (cashpw-fc-ui-test--overlay-for-text "*** Back" 'display)))
          (should (overlayp div))
          (should (string-prefix-p "─" (overlay-get div 'display))))
        (goto-char (point-min))
        (re-search-forward "^\\*\\*\\* Extra")
        (forward-line 1)
        (should-not (org-fold-folded-p (point)))
        (should (member 'cashpw-fc-ui-cloze-reveal
                        (cdr (assq 'org-fc-type-cloze-hole-face
                                   face-remapping-alist))))
        (should-not (member 'cashpw-fc-ui-cloze-blank
                            (cdr (assq 'org-fc-type-cloze-hole-face
                                       face-remapping-alist))))))))

;;; 4. Lifecycle, Timers, Window Guards, and Symmetry

(ert-deftest cashpw-fc-ui-test-reset-edit-resume-and-cross-buffer-quit ()
  "Verify reset header restore, edit->resume cycle, and cross-buffer quit."
  (let ((other-buf (generate-new-buffer " *other-quit*")))
    (unwind-protect
        (cashpw-fc-ui-test--with-review-file (tmp buf)
            (concat "* Flashcards :noexport:\n"
                    "** Lifecycle Card :fc:\n"
                    ":PROPERTIES:\n:ID: life-1\n:FC_TYPE: normal\n:END:\n"
                    "Question.\n*** Back\nAnswer.\n")
          (with-current-buffer buf
            (setq-local header-line-format "ORIG-HDR")
            (setq-local mode-line-format "ORIG-MODE"))
          (let* ((pos (cashpw-fc-ui-test--make-position
                       :id "life-1" :path tmp :type 'normal :name "front"))
                 (sched (org-fc-scheduler))
                 (session (org-fc-make-review-session sched))
                 (org-fc-review--session session))
            (oset sched positions (list pos))
            (run-hooks 'org-fc-before-review-hook)
            (should (= cashpw-fc-ui--session-total 1))
            (setf (oref session current-item)
                  (org-fc-scheduler-next-position sched))
            (org-fc-review-item pos nil)
            (with-current-buffer buf
              (should cashpw-fc-ui-mode)
              (should org-fc-review-flip-mode)
              ;; Edit disables Zen UI and restores org-fc's Edit header-line.
              (org-fc-review-edit)
              (should-not cashpw-fc-ui-mode)
              (should org-fc-review-edit-mode)
              (should (listp header-line-format))
              (should (equal mode-line-format "ORIG-MODE"))
              ;; Resume re-enables Zen UI cleanly.
              (org-fc-review-resume)
              (should cashpw-fc-ui-mode)
              (should org-fc-review-flip-mode)
              ;; Reset restores pre-review header-line and clears all overlays.
              (org-fc-review-reset)
              (should-not cashpw-fc-ui-mode)
              (should (equal header-line-format "ORIG-HDR"))
              (should (equal mode-line-format "ORIG-MODE"))
              (should (null face-remapping-alist))
              (should (null (cashpw-fc-ui-test--ui-overlays))))

            ;; Cross-buffer quit sweeps active Zen buffers cleanly.
            (oset sched positions (list pos))
            (setf (oref session current-item)
                  (org-fc-scheduler-next-position sched))
            (org-fc-review-item pos nil)
            (with-current-buffer buf
              (should cashpw-fc-ui-mode))
            (with-current-buffer other-buf
              (org-fc-review-quit))
            (should (null cashpw-fc-ui--session-total))
            (should (null cashpw-fc-ui--active-buffers))
            (with-current-buffer buf
              (should-not cashpw-fc-ui-mode)
              (should (equal mode-line-format "ORIG-MODE")))))
      (when (buffer-live-p other-buf) (kill-buffer other-buf)))))

(ert-deftest cashpw-fc-ui-test-skip-suspend-and-same-buffer-transition ()
  "Verify skip, suspend, and same-buffer 2-card transition leave no debris."
  (cashpw-fc-ui-test--with-captured-timers scheduled cancelled
    (cashpw-fc-ui-test--with-review-file (tmp buf)
        (concat "* Flashcards :noexport:\n"
                "** Card One :fc:\n"
                ":PROPERTIES:\n:ID: card-1\n:FC_TYPE: normal\n:END:\n"
                "First prompt.\n*** Back\nFirst answer.\n"
                "** Card Two :fc:\n"
                ":PROPERTIES:\n:ID: card-2\n:FC_TYPE: normal\n:END:\n"
                "Second prompt.\n*** Back\nSecond answer.\n")
      (with-current-buffer buf
        (setq-local header-line-format "TWO-ORIG-HDR")
        (setq-local mode-line-format "TWO-ORIG-MODE"))
      (let* ((pos1 (cashpw-fc-ui-test--make-position
                    :id "card-1" :path tmp :type 'normal :name "front"))
             (pos2 (cashpw-fc-ui-test--make-position
                    :id "card-2" :path tmp :type 'normal :name "front"))
             (sched (org-fc-scheduler))
             (session (org-fc-make-review-session sched))
             (org-fc-review--session session))
        (oset sched positions (list pos1 pos2))
        (run-hooks 'org-fc-before-review-hook)
        (should (= cashpw-fc-ui--session-total 2))
        (org-fc-review-next-card)
        (with-current-buffer buf
          (should cashpw-fc-ui-mode)
          (should org-fc-review-flip-mode)
          (should (string-prefix-p "** Card One" (buffer-string)))
          (should (equal (overlay-get
                          (cashpw-fc-ui-test--overlay-for-text
                           "First answer." 'display)
                          'display)
                         ""))
          (should (= (length scheduled) 1))
          (let ((tmr1 (plist-get (car scheduled) :timer)))
            ;; Skipping card 1 cancels timer 1 and transitions cleanly to card 2.
            (org-fc-review-skip-card)
            (should (memq tmr1 cancelled))
            (should (= (length scheduled) 2))
            (should cashpw-fc-ui-mode)
            (should org-fc-review-flip-mode)
            (should (string-prefix-p "** Card Two" (buffer-string)))
            (should (equal (overlay-get
                            (cashpw-fc-ui-test--overlay-for-text
                             "Second answer." 'display)
                            'display)
                           ""))
            ;; Zero stray `cashpw-fc-ui' overlays exist outside Card Two.
            (let ((beg (point-min))
                  (end (point-max)))
              (save-restriction
                (widen)
                (dolist (ov (cashpw-fc-ui-test--ui-overlays))
                  (should (>= (overlay-start ov) beg))
                  (should (<= (overlay-end ov) end)))))
            ;; Suspending card 2 cancels timer 2, quits session, and restores UI.
            (let ((tmr2 (plist-get (car scheduled) :timer)))
              (org-fc-review-suspend-card)
              (should (memq tmr2 cancelled))
              (should-not org-fc-review--session)
              (should-not cashpw-fc-ui-mode)
              (should-not (buffer-narrowed-p))
              (should (null (cashpw-fc-ui-test--ui-overlays)))
              (should (null cashpw-fc-ui--active-buffers))
              (should (null face-remapping-alist))
              (should (equal header-line-format "TWO-ORIG-HDR"))
              (should (equal mode-line-format "TWO-ORIG-MODE")))))))))

(ert-deftest cashpw-fc-ui-test-kill-major-mode-and-clone-indirect ()
  "Verify `kill-buffer', `change-major-mode-hook', and buffer cloning."
  ;; Subcase A: `kill-buffer' skips restoring `org-indent-mode' and cancels timer.
  (cashpw-fc-ui-test--with-captured-timers scheduled cancelled
    (let ((buf (generate-new-buffer " *kill-zen*"))
          (indent-restore-calls 0))
      (unwind-protect
          (with-current-buffer buf
            (org-mode)
            (insert "** Kill Card :fc:\nBody.\n")
            (goto-char (point-min))
            (setq-local org-indent-mode t)
            (let* ((pos (cashpw-fc-ui-test--make-position :id "kill-1"))
                   (session (org-fc-make-review-session (org-fc-scheduler)))
                   (org-fc-review--session session))
              (setf (oref session current-item) pos)
              (cl-letf (((symbol-function 'org-indent-mode)
                         (lambda (&optional arg)
                           (if (and (numberp arg) (> arg 0))
                               (cl-incf indent-restore-calls)
                             (setq-local org-indent-mode nil)))))
                (cashpw-fc-ui-mode 1)
                (let ((org-fc-review-flip-mode t))
                  (cashpw-fc-ui--on-review-mode-change))
                (should (= (length scheduled) 1))
                (should (memq buf cashpw-fc-ui--active-buffers))
                (let ((tmr (plist-get (car scheduled) :timer)))
                  (kill-buffer buf)
                  (should (= indent-restore-calls 0))
                  (should-not (memq buf cashpw-fc-ui--active-buffers))
                  (should (memq tmr cancelled))))))
        (when (buffer-live-p buf) (kill-buffer buf)))))

  ;; Subcase B: `change-major-mode-hook' tears down state, overlays, and timer.
  (cashpw-fc-ui-test--with-captured-timers scheduled cancelled
    (cashpw-fc-ui-test--with-card-buffer
        "** Major Mode Card :fc:\nBody.\n" nil '(:id "mm-1")
      (cashpw-fc-ui-mode 1)
      (let ((org-fc-review-flip-mode t))
        (cashpw-fc-ui--on-review-mode-change))
      (should (= (length scheduled) 1))
      (should (memq (current-buffer) cashpw-fc-ui--active-buffers))
      (let ((tmr (plist-get (car scheduled) :timer)))
        (fundamental-mode)
        (should-not cashpw-fc-ui-mode)
        (should-not cashpw-fc-ui--state)
        (should (memq tmr cancelled))
        (should (null (cashpw-fc-ui-test--ui-overlays)))
        (should (null face-remapping-alist))
        (should-not (memq (current-buffer) cashpw-fc-ui--active-buffers)))))

  ;; Subcase C: `clone-indirect-buffer' detaches without mutating base buffer.
  (let ((base (generate-new-buffer " *base-zen*"))
        (clone nil))
    (unwind-protect
        (with-current-buffer base
          (org-mode)
          (insert "** Base Card :fc:\nBody.\n")
          (goto-char (point-min))
          (cashpw-fc-ui-mode 1)
          (let ((base-st cashpw-fc-ui--state)
                (base-ov-count (length (cashpw-fc-ui-test--ui-overlays))))
            (setq clone (clone-indirect-buffer " *clone-zen*" nil))
            (with-current-buffer clone
              (should-not cashpw-fc-ui-mode)
              (should-not cashpw-fc-ui--state))
            ;; Killing the clone leaves base state and overlays intact.
            (kill-buffer clone)
            (setq clone nil)
            (should cashpw-fc-ui-mode)
            (should (eq cashpw-fc-ui--state base-st))
            (should (= (length (cashpw-fc-ui-test--ui-overlays))
                       base-ov-count))
            (cashpw-fc-ui-mode -1)))
      (when (buffer-live-p clone) (kill-buffer clone))
      (when (buffer-live-p base) (kill-buffer base)))))

(ert-deftest cashpw-fc-ui-test-vfc-disable-guard ()
  "Verify VFC disable guard protects hidden and split windows."
  (skip-unless (fboundp 'visual-fill-column-mode))
  (save-window-excursion
    (delete-other-windows)
    (let ((b1 (generate-new-buffer " *vfc-zen*"))
          (b2 (generate-new-buffer " *vfc-other*")))
      (unwind-protect
          (progn
            ;; Case 1: hidden-buffer disable keeps `selected-window' margins.
            (with-current-buffer b1
              (org-mode)
              (insert "** VFC Card :fc:\nBody.\n")
              (goto-char (point-min))
              (set-window-buffer (selected-window) b1)
              (cashpw-fc-ui-mode 1)
              (should visual-fill-column-mode))
            (set-window-buffer (selected-window) b2)
            (set-window-margins (selected-window) 5 6)
            (set-window-parameter (selected-window) 'min-margins '(2 . 2))
            (with-current-buffer b1
              (cashpw-fc-ui-mode -1))
            (should (equal (window-margins (selected-window)) '(5 . 6)))
            (should (equal (window-parameter (selected-window) 'min-margins)
                           '(2 . 2)))
            (set-window-margins (selected-window) nil nil)
            (set-window-parameter (selected-window) 'min-margins nil)

            ;; Case 2: multi-window split resets margins on both windows.
            (let* ((w1 (selected-window))
                   (w2 (split-window-below)))
              (set-window-buffer w1 b1)
              (set-window-buffer w2 b1)
              (with-current-buffer b1
                (cashpw-fc-ui-mode 1)
                (visual-fill-column--adjust-window w1)
                (visual-fill-column--adjust-window w2)
                (should (window-margins w1))
                (should (window-margins w2))
                (cashpw-fc-ui-mode -1))
              (should-not (car (window-margins w1)))
              (should-not (car (window-margins w2)))
              (should-not (window-parameter w1 'min-margins))
              (should-not (window-parameter w2 'min-margins))))
        (when (buffer-live-p b1) (kill-buffer b1))
        (when (buffer-live-p b2) (kill-buffer b2))))))

(ert-deftest cashpw-fc-ui-test-timer-lifecycle-and-guards ()
  "Verify timer start, freeze, expiry retention, and callback guards."
  (let ((content (concat "* Flashcards :noexport:\n"
                         "** Timer Card :fc:\n"
                         ":PROPERTIES:\n:ID: tmr-1\n:FC_TYPE: normal\n:END:\n"
                         "Prompt.\n*** Back\nAnswer.\n")))
    ;; Subcase A: start idempotence, nil-limit skip, and freeze before expiry.
    (cashpw-fc-ui-test--with-captured-timers scheduled cancelled
      (cashpw-fc-ui-test--with-card-buffer
          content "^\\*\\* Timer Card" '(:id "tmr-1" :type normal :name "front")
        (cashpw-fc-ui--on-before-setup)
        (org-fc-type-normal-setup "front")
        (cashpw-fc-ui--on-after-setup)
        (let ((org-fc-review-flip-mode t))
          (cashpw-fc-ui--on-review-mode-change)
          ;; Second entry while flip mode stays active is idempotent.
          (cashpw-fc-ui--on-review-mode-change))
        (should (= (length scheduled) 1))
        (should (= (plist-get (car scheduled) :secs) cashpw-fc-ui-timer-seconds))
        (should-not (plist-get (car scheduled) :repeat))
        ;; Flipping before expiry cancels timer and uses muted divider.
        (let ((entry (car scheduled)))
          (org-fc-type-normal-flip)
          (cashpw-fc-ui--on-after-flip)
          (should (memq (plist-get entry :timer) cancelled))
          ;; Firing the cancelled callback afterwards is ignored.
          (let ((org-fc-review-flip-mode t))
            (funcall (plist-get entry :fire)))
          (should-not (string-match-p
                       "10s\\+"
                       (cashpw-fc-ui-test--flatten-mode-line
                        (cashpw-fc-ui--render-header-line))))
          (let ((div (cashpw-fc-ui-test--divider-overlay)))
            (should (overlayp div))
            (should (eq (get-text-property 0 'face (overlay-get div 'display))
                        'cashpw-fc-ui-muted))))))

    ;; Nil timer-limit (e.g. `implement' tag) skips scheduling.
    (cashpw-fc-ui-test--with-captured-timers scheduled nil
      (cashpw-fc-ui-test--with-card-buffer
          content "^\\*\\* Timer Card"
          '(:id "tmr-nil" :type normal :name "front" :tags ("fc" "implement"))
        (cashpw-fc-ui-mode 1)
        (let ((org-fc-review-flip-mode t))
          (cashpw-fc-ui--on-review-mode-change))
        (should (null scheduled))))

    ;; Subcase B: stale generation, non-flip, nil session, and preserve expiry.
    (cashpw-fc-ui-test--with-captured-timers scheduled nil
      (cashpw-fc-ui-test--with-card-buffer
          content "^\\*\\* Timer Card" '(:id "tmr-2" :type normal :name "front")
        (cashpw-fc-ui--on-before-setup)
        (let ((org-fc-review-flip-mode t))
          (cashpw-fc-ui--on-review-mode-change))
        (let ((cb1 (plist-get (car scheduled) :fire)))
          ;; Re-enabling bumps generation and schedules a fresh timer.
          (cashpw-fc-ui-mode -1)
          (cashpw-fc-ui--on-before-setup)
          (org-fc-type-normal-setup "front")
          (cashpw-fc-ui--on-after-setup)
          (let ((org-fc-review-flip-mode t))
            (cashpw-fc-ui--on-review-mode-change))
          (let ((cb2 (plist-get (car scheduled) :fire)))
            ;; Stale generation callback is ignored.
            (let ((org-fc-review-flip-mode t))
              (funcall cb1))
            (should-not (string-match-p
                         "10s\\+"
                         (cashpw-fc-ui-test--flatten-mode-line
                          (cashpw-fc-ui--render-header-line))))
            ;; Non-flip callback is ignored.
            (let ((org-fc-review-flip-mode nil))
              (funcall cb2))
            (should-not (string-match-p
                         "10s\\+"
                         (cashpw-fc-ui-test--flatten-mode-line
                          (cashpw-fc-ui--render-header-line))))
            ;; Nil session callback is ignored.
            (let ((org-fc-review-flip-mode t)
                  (org-fc-review--session nil))
              (funcall cb2))
            (should-not (string-match-p
                         "10s\\+"
                         (cashpw-fc-ui-test--flatten-mode-line
                          (cashpw-fc-ui--render-header-line))))
            ;; Valid expiry marks header `10s+' and tints divider on flip.
            (let ((org-fc-review-flip-mode t))
              (funcall cb2)
              ;; Re-entering flip after expiry does not schedule another timer.
              (cashpw-fc-ui--on-review-mode-change))
            (should (= (length scheduled) 2))
            (should (string-match-p
                     "10s\\+"
                     (cashpw-fc-ui-test--flatten-mode-line
                      (cashpw-fc-ui--render-header-line))))
            (org-fc-type-normal-flip)
            (cashpw-fc-ui--on-after-flip)
            (let ((org-fc-review-rate-mode t))
              (cashpw-fc-ui--on-review-mode-change)
              (should (string-match-p
                       "10s\\+"
                       (cashpw-fc-ui-test--flatten-mode-line
                        (cashpw-fc-ui--render-header-line)))))
            (let ((div (cashpw-fc-ui-test--divider-overlay)))
              (should (overlayp div))
              (should (eq (get-text-property 0 'face (overlay-get div 'display))
                          'cashpw-fc-ui-warning)))))))

    ;; Subcase C: dead buffer callback is a clean no-op.
    (cashpw-fc-ui-test--with-captured-timers scheduled nil
      (let* ((buf (generate-new-buffer " *dead-timer*"))
             (pos (cashpw-fc-ui-test--make-position :id "tmr-dead"))
             (session (org-fc-make-review-session (org-fc-scheduler)))
             (org-fc-review--session session))
        (setf (oref session current-item) pos)
        (unwind-protect
            (progn
              (with-current-buffer buf
                (org-mode)
                (insert "** Dead Card :fc:\nBody.\n")
                (goto-char (point-min))
                (cashpw-fc-ui-mode 1)
                (let ((org-fc-review-flip-mode t))
                  (cashpw-fc-ui--on-review-mode-change)))
              (let ((cb (plist-get (car scheduled) :fire)))
                (kill-buffer buf)
                (should-not (buffer-live-p buf))
                (funcall cb)))
          (when (buffer-live-p buf) (kill-buffer buf)))))))

(ert-deftest cashpw-fc-ui-test-global-review-mode-symmetry ()
  "Verify `cashpw-fc-ui-review-mode' hook, advice, and buffer symmetry."
  (let ((was-enabled cashpw-fc-ui-review-mode)
        (buf (generate-new-buffer " *sym-zen*")))
    (unwind-protect
        (progn
          (cashpw-fc-ui-review-mode -1)
          (cashpw-fc-ui-review-mode 1)
          (pcase-dolist (`(,hook . ,fn) cashpw-fc-ui--review-hooks)
            (should (memq fn (symbol-value hook))))
          (should (advice-member-p #'cashpw-fc-ui--review-item-around
                                   'org-fc-review-item))
          (should (advice-member-p #'cashpw-fc-ui--vocab-typing-around
                                   'org-fc-type-vocab-typing-setup))
          (with-current-buffer buf
            (org-mode)
            (insert "** Symmetry :fc:\nBody.\n")
            (goto-char (point-min))
            (cashpw-fc-ui-mode 1)
            (should cashpw-fc-ui-mode))
          (cashpw-fc-ui-review-mode -1)
          (pcase-dolist (`(,hook . ,fn) cashpw-fc-ui--review-hooks)
            (should-not (memq fn (symbol-value hook))))
          (should-not (advice-member-p #'cashpw-fc-ui--review-item-around
                                       'org-fc-review-item))
          (should-not (advice-member-p #'cashpw-fc-ui--vocab-typing-around
                                       'org-fc-type-vocab-typing-setup))
          (with-current-buffer buf
            (should-not cashpw-fc-ui-mode)))
      (when (buffer-live-p buf) (kill-buffer buf))
      (cashpw-fc-ui-review-mode (if was-enabled 1 -1)))))

(provide 'cashpw-fc-ui-test)
;;; cashpw-fc-ui-test.el ends here
