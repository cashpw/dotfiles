;;; cashpw-fc-ui.el --- Centered Zen review UI for org-fc -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: outlines, faces, convenience
;; Package-Requires: ((emacs "29.1") (org "9.6") (cashpw-fc "0.1.0"))
;; Version: 0.1.0

;;; Commentary:

;; Centered Zen review UI layered on top of `cashpw-fc' without modifying
;; upstream `org-fc'.
;;
;; `cashpw-fc-ui-mode' (buffer-local) centers the narrowed card with
;; `visual-fill-column-mode', blends header and mode lines into the canvas,
;; styles headings and clozes via `face-remap', hides Org chrome, and replaces
;; explicit `*** Back' headings with a hairline divider on flip.
;; `cashpw-fc-ui-review-mode' (global) wires `org-fc' review hooks, a quiet
;; single-shot recall timer, and abort/quit cleanup:
;;
;;   (cashpw-fc-ui-review-mode 1)

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'face-remap)
(require 'org)
(require 'org-faces)
(require 'org-fold)
(require 'org-fc)
(require 'org-fc-review)
(require 'org-fc-type-cloze)
(require 'cashpw-fc)
(require 'pcase)
(require 'subr-x)
(require 'visual-fill-column nil t)

(declare-function global-hl-line-unhighlight "hl-line")
(declare-function global-hl-line-window-redisplay "hl-line")
(declare-function org-fc-vocab-content "org-fc-type-vocab")
(declare-function visual-fill-column--adjust-window "visual-fill-column")
(declare-function visual-fill-column--reset-window "visual-fill-column")
(declare-function visual-fill-column-mode "visual-fill-column")

(defvar cashpw-fc-ui-mode)
(defvar flymake-autoresize-margins)
(defvar global-hl-line-buffers)
(defvar global-hl-line-mode)
(defvar org-fc-type-double--overlay)
(defvar visual-fill-column-adjust-for-text-scale)
(defvar visual-fill-column-center-text)
(defvar visual-fill-column-fringes-outside-margins)
(defvar visual-fill-column-mode)
(defvar visual-fill-column-width)

;;; Customization and Faces

(defgroup cashpw-fc-ui nil
  "Centered Zen review UI for `org-fc'."
  :group 'cashpw-fc
  :prefix "cashpw-fc-ui-")

(defcustom cashpw-fc-ui-column-width 66
  "Target width in columns for the centered flashcard column."
  :type 'natnum
  :group 'cashpw-fc-ui)

(defcustom cashpw-fc-ui-top-padding 3
  "Number of blank lines inserted above the flashcard heading."
  :type 'natnum
  :group 'cashpw-fc-ui)

(defcustom cashpw-fc-ui-line-spacing 0.25
  "Buffer-local `line-spacing' applied during flashcard review, or nil."
  :type '(choice (const nil) number)
  :group 'cashpw-fc-ui)

(defcustom cashpw-fc-ui-show-secondary-keys t
  "When non-nil, show secondary action keys (skip, suspend, edit, quit)."
  :type 'boolean
  :group 'cashpw-fc-ui)

(defcustom cashpw-fc-ui-cloze-hint-prefix "⋯"
  "Hint prefix bound to `org-fc-type-cloze-hint-prefix' during review.
Also used as the placeholder glyph on compact `double:back' cards."
  :type 'string
  :group 'cashpw-fc-ui)

(defcustom cashpw-fc-ui-timer-seconds 10
  "Default per-card recall timer limit in seconds.
Values that are nil or non-positive disable the timer."
  :type '(choice (const :tag "Disabled" nil) number)
  :group 'cashpw-fc-ui)

(defcustom cashpw-fc-ui-timer-tag-overrides
  '(("implement" . nil)
    ("asl" . 20))
  "Alist mapping card tags to recall timer durations in seconds.
A value of nil disables the timer for cards carrying that tag."
  :type '(alist :key-type string
                :value-type (choice (const :tag "Disable timer" nil) number))
  :group 'cashpw-fc-ui)

(defcustom cashpw-fc-ui-timer-latex-seconds 20
  "Minimum recall timer duration in seconds for cards containing LaTeX.
A value of nil disables the LaTeX floor."
  :type '(choice (const :tag "No LaTeX override" nil) number)
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-bar
  '((t :inherit default :box nil :overline nil :underline nil))
  "Borderless base face blending review header and mode lines into the canvas."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-title
  '((t :inherit (bold default)))
  "Face for the flashcard heading title."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-muted
  '((t :inherit shadow))
  "Face for quiet metadata, secondary labels, dividers, and Extra headings."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-warning
  '((t :inherit (warning bold)))
  "Face for leech indicators and expired timer cues."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-relearn
  '((t :inherit font-lock-constant-face))
  "Face for the intra-day relearn queue count."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-again
  '((t :inherit (error bold)))
  "Face for the Again rating key."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-hard
  '((t :inherit (warning bold)))
  "Face for the Hard rating key."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-good
  '((t :inherit (success bold)))
  "Face for the Good rating key."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-easy
  '((t :inherit (mode-line-emphasis bold)))
  "Face for the Easy rating key and Flip primary key."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-cloze-blank
  '((t :inherit (font-lock-builtin-face bold) :underline t))
  "Face for unrevealed cloze blanks and compact double-back placeholders."
  :group 'cashpw-fc-ui)

(defface cashpw-fc-ui-cloze-reveal
  '((t :inherit (success bold)))
  "Face for revealed cloze answers after flipping."
  :group 'cashpw-fc-ui)

;;; Data Structures and State

(cl-defstruct (cashpw-fc-ui--card-regions
               (:constructor cashpw-fc-ui--make-card-regions)
               (:copier nil))
  "Validated buffer offsets parsed once per narrowed flashcard subtree.
LAYOUT-KIND is one of `explicit-back', `compact', or `cloze'."
  layout-kind
  heading-level
  heading-beg
  heading-eol
  title-beg
  tags-beg
  back-beg
  back-eol
  back-end
  extra-beg
  extra-end)

(cl-defstruct (cashpw-fc-ui--buffer-state
               (:constructor cashpw-fc-ui--make-buffer-state)
               (:copier nil))
  "Single owner for all buffer-local Zen review UI state."
  saved-vars
  suspended-modes
  enabled-visual-line
  enabled-vfc
  face-cookies
  cloze-cookie
  generation
  card-type
  position-name
  leech-p
  regions
  timer-limit
  timer-expired-p
  timer-handle
  divider-ov
  back-hide-ovs)

(defvar-local cashpw-fc-ui--state nil
  "Active `cashpw-fc-ui--buffer-state' while `cashpw-fc-ui-mode' is enabled.")

(defvar cashpw-fc-ui--session-total nil
  "Total due positions captured once in `org-fc-before-review-hook'.")

(defvar cashpw-fc-ui--active-buffers nil
  "Live buffers currently owning a non-nil `cashpw-fc-ui--state'.")

(defvar cashpw-fc-ui--generation-counter 0
  "Monotonic card-setup counter guarding single-shot timer callbacks.")

(defconst cashpw-fc-ui--bar-faces
  '(header-line mode-line mode-line-active mode-line-inactive)
  "Standard bar faces remapped to `cashpw-fc-ui-bar' during review.")

(defconst cashpw-fc-ui--conflicting-modes
  '(writeroom-mode org-tufte-mode org-indent-mode hl-line-mode)
  "Minor modes suspended before snapshotting review layout state.")

(defconst cashpw-fc-ui--secondary-keys-min-width 56
  "Minimum window body width in columns to display secondary mode-line keys.
Rate-mode primary and secondary hints collide below 56 columns.")

(defconst cashpw-fc-ui--local-hooks
  '((kill-buffer-hook . cashpw-fc-ui--on-kill-buffer)
    (change-major-mode-hook . cashpw-fc-ui--on-change-major-mode)
    (clone-indirect-buffer-hook . cashpw-fc-ui--on-clone-indirect-buffer)
    (window-size-change-functions . cashpw-fc-ui--on-window-size-change))
  "Buffer-local lifecycle hooks installed while `cashpw-fc-ui-mode' is active.")

(defconst cashpw-fc-ui--review-hooks
  '((org-fc-before-review-hook . cashpw-fc-ui--on-before-review)
    (org-fc-after-review-hook . cashpw-fc-ui--on-after-review)
    (org-fc-before-setup-hook . cashpw-fc-ui--on-before-setup)
    (org-fc-after-setup-hook . cashpw-fc-ui--on-after-setup)
    (org-fc-after-flip-hook . cashpw-fc-ui--on-after-flip)
    (org-fc-review-flip-mode-hook . cashpw-fc-ui--on-review-mode-change)
    (org-fc-review-rate-mode-hook . cashpw-fc-ui--on-review-mode-change))
  "Global `org-fc' hooks managed by `cashpw-fc-ui-review-mode'.")

;;; Pure Core Helpers

(defconst cashpw-fc-ui--latex-regexp
  "\\\\(\\|\\\\\\[\\|\\\\begin{\\|\\$[^$\n]+\\$"
  "Regexp matching inline or display LaTeX markup inside a flashcard.")

(defconst cashpw-fc-ui--hint-key-specs
  '((flip    org-fc-review-flip         flip "n")
    (again   org-fc-review-rate-again   rate "0")
    (hard    org-fc-review-rate-hard    rate "1")
    (good    org-fc-review-rate-good    rate "2")
    (easy    org-fc-review-rate-easy    rate "3")
    (skip    org-fc-review-skip-card    both "s")
    (suspend org-fc-review-suspend-card both "S")
    (edit    org-fc-review-edit         both "e")
    (quit    org-fc-review-quit         both "q"))
  "Table of `(ID COMMAND SCOPE FALLBACK)' for review mode-line key hints.")

(defun cashpw-fc-ui--timer-duration (tags has-latex-p)
  "Compute recall timer seconds for a card with TAGS and HAS-LATEX-P.
Return nil when the timer is disabled globally or by a matching tag override."
  (when (and (numberp cashpw-fc-ui-timer-seconds)
             (> cashpw-fc-ui-timer-seconds 0))
    (cl-loop for (tag . limit) in cashpw-fc-ui-timer-tag-overrides
             when (member tag tags)
             if (null limit) return nil
             else collect limit into overrides
             finally
             (let ((secs (if overrides
                             (apply #'max overrides)
                           cashpw-fc-ui-timer-seconds)))
               (cl-return
                (if (and has-latex-p
                         (numberp cashpw-fc-ui-timer-latex-seconds))
                    (max secs cashpw-fc-ui-timer-latex-seconds)
                  secs))))))

(defun cashpw-fc-ui--session-progress (session-total main-remaining intraday-count)
  "Derive progress plist from SESSION-TOTAL, MAIN-REMAINING, and INTRADAY-COUNT.
Return `(:current C :total T :relearn R)'."
  (let* ((main (max 0 (or main-remaining 0)))
         (relearn (max 0 (or intraday-count 0)))
         (remaining (+ main relearn))
         (total (if (and (integerp session-total) (> session-total 0))
                    (max session-total (1+ remaining))
                  (1+ remaining)))
         (current (max 1 (min total (- total remaining)))))
    (list :current current :total total :relearn relearn)))

(defun cashpw-fc-ui--back-hide-range (card-type position-name regions
                                                point-min point-max)
  "Return `(beg . end)' to hide on front phase, or nil if Back stays visible.
CARD-TYPE and POSITION-NAME select the hide policy for REGIONS clamped to
POINT-MIN and POINT-MAX."
  (when-let* ((back-beg (cashpw-fc-ui--card-regions-back-beg regions))
              (back-eol (cashpw-fc-ui--card-regions-back-eol regions))
              (back-end (cashpw-fc-ui--card-regions-back-end regions)))
    ;; `double:back' shows the Back body as the front prompt, so hide only its
    ;; heading line; `vocab:back' prompts in the minibuffer and transitions
    ;; straight to the answer/diff, so leave Back visible; other explicit-Back
    ;; cards start one char early to consume the preceding newline.
    (cond
     ((and (eq card-type 'double) (equal position-name "back"))
      (cons back-beg (min point-max (1+ back-eol))))
     ((and (eq card-type 'vocab) (equal position-name "back"))
      nil)
     (t
      (cons (max point-min (1- back-beg)) back-end)))))

(defun cashpw-fc-ui--heading-level-faces (level level-faces)
  "Return `(title-face . extra-face)' for heading LEVEL from LEVEL-FACES.
Return nil when LEVEL is not a positive integer or LEVEL-FACES is empty."
  (when (and (integerp level) (> level 0) level-faces)
    (let ((count (length level-faces)))
      (cons (nth (mod (1- level) count) level-faces)
            (nth (mod level count) level-faces)))))

(defun cashpw-fc-ui--key-for (command maps fallback)
  "Return key description for COMMAND in keymap list MAPS, or FALLBACK."
  (or (cl-some (lambda (map)
                 (when-let* ((key (and (keymapp map)
                                       (where-is-internal command (list map) t))))
                   (key-description key)))
               maps)
      fallback))

(defun cashpw-fc-ui--default-hint-key (id)
  "Return default fallback key string for hint action ID."
  (nth 3 (assq id cashpw-fc-ui--hint-key-specs)))

(defun cashpw-fc-ui--keymap-hint-keys (flip-map rate-map)
  "Extract live review key descriptions from FLIP-MAP and RATE-MAP."
  (let ((flip-maps (list flip-map))
        (rate-maps (list rate-map))
        (both-maps (list flip-map rate-map)))
    (mapcar
     (pcase-lambda (`(,id ,command ,scope ,fallback))
       (let ((maps (pcase scope
                     ('flip flip-maps)
                     ('rate rate-maps)
                     (_ both-maps))))
         (cons id (cashpw-fc-ui--key-for command maps fallback))))
     cashpw-fc-ui--hint-key-specs)))

(defun cashpw-fc-ui--format-key-hint (key face label)
  "Format KEY in FACE followed by LABEL in `cashpw-fc-ui-muted'."
  (concat (propertize key 'face face)
          " "
          (propertize label 'face 'cashpw-fc-ui-muted)))

(defun cashpw-fc-ui--align-bar (left right &optional col-width)
  "Assemble a header or mode line list from LEFT and optional RIGHT.
When COL-WIDTH is a number too narrow for LEFT and RIGHT with a gap, join
them with a single space instead of right-aligning RIGHT."
  ;; `(space :align-to left)' and `(space :align-to (- right N))' align to the
  ;; text area inside `visual-fill-column' margins without manual margin math.
  (let ((lead (propertize " " 'display '(space :align-to left)))
        (left (or left "")))
    (if (or (null right) (string-empty-p right))
        (list lead left)
      (let* ((left-w (string-width left))
             (right-w (string-width right))
             (align-right
              (propertize " "
                          'display `(space :align-to (- right ,right-w)))))
        (cond
         ((string-empty-p left)
          (list align-right right))
         ((and (numberp col-width)
               (<= col-width (+ left-w right-w 1)))
          (list lead left " " right))
         (t
          (list lead left align-right right)))))))

(defun cashpw-fc-ui--format-header-line (col-width leech-p progress
                                                   timer-limit expired-p)
  "Build `header-line-format' list aligned to COL-WIDTH.
Include LEECH-P flag, PROGRESS plist, and expired TIMER-LIMIT when EXPIRED-P
is non-nil."
  (let* ((left (if leech-p
                   (propertize "● LEECH" 'face 'cashpw-fc-ui-warning)
                 ""))
         (relearn (and progress (plist-get progress :relearn)))
         (right-parts
          (delq nil
                (list (when progress
                        (propertize
                         (format "%d / %d"
                                 (plist-get progress :current)
                                 (plist-get progress :total))
                         'face 'cashpw-fc-ui-muted))
                      (when (and (integerp relearn) (> relearn 0))
                        (propertize (format "+%d" relearn)
                                    'face 'cashpw-fc-ui-relearn))
                      (when (and expired-p (numberp timer-limit))
                        (propertize (format "%ds+" (round timer-limit))
                                    'face 'cashpw-fc-ui-warning)))))
         (right (mapconcat #'identity right-parts "  ")))
    (cashpw-fc-ui--align-bar left right col-width)))

(defun cashpw-fc-ui--format-mode-line (phase keys narrow-p show-secondary-p)
  "Build `mode-line-format' list for PHASE using KEYS alist.
Drop secondary keys when NARROW-P is non-nil or SHOW-SECONDARY-P is nil."
  (let* ((primary
          (pcase phase
            ('flip
             (cashpw-fc-ui--format-key-hint
              (alist-get 'flip keys (cashpw-fc-ui--default-hint-key 'flip))
              'cashpw-fc-ui-easy "show answer"))
            ('rate
             (mapconcat
              (pcase-lambda (`(,id ,face ,label))
                (cashpw-fc-ui--format-key-hint
                 (alist-get id keys (cashpw-fc-ui--default-hint-key id))
                 face label))
              '((again cashpw-fc-ui-again "Again")
                (hard  cashpw-fc-ui-hard  "Hard")
                (good  cashpw-fc-ui-good  "Good")
                (easy  cashpw-fc-ui-easy  "Easy"))
              "  "))
            (_ "")))
         (secondary
          (when (and show-secondary-p (not narrow-p) (memq phase '(flip rate)))
            (mapconcat
             (pcase-lambda (`(,id ,label))
               (cashpw-fc-ui--format-key-hint
                (alist-get id keys (cashpw-fc-ui--default-hint-key id))
                'cashpw-fc-ui-bar label))
             '((skip    "skip")
               (suspend "suspend")
               (edit    "edit")
               (quit    "quit"))
             " "))))
    (if (string-empty-p primary)
        ""
      (cashpw-fc-ui--align-bar primary secondary))))

(defun cashpw-fc-ui--divider-string (width expired-p)
  "Return a propertized hairline rule of WIDTH columns.
Highlight with `cashpw-fc-ui-warning' when EXPIRED-P is non-nil,
otherwise `cashpw-fc-ui-muted'."
  (propertize (make-string (max 1 width) ?─)
              'face (if expired-p 'cashpw-fc-ui-warning 'cashpw-fc-ui-muted)))

(defun cashpw-fc-ui--format-inline-input (text offset)
  "Format inline vocab input TEXT with a cursor at character OFFSET."
  (let* ((str (or text ""))
         (len (length str))
         (idx (max 0 (min len (or offset len)))))
    (if (= len 0)
        (concat (propertize " " 'face '(:inverse-video t))
                (propertize cashpw-fc-ui-cloze-hint-prefix
                            'face 'cashpw-fc-ui-muted))
      (concat (substring str 0 idx)
              (propertize (if (< idx len)
                              (substring str idx (1+ idx))
                            " ")
                          'face '(:inverse-video t))
              (if (< idx len)
                  (substring str (1+ idx))
                "")))))

;;; Buffer Parsing and Overlay Shell

(defun cashpw-fc-ui--card-has-latex-p ()
  "Return non-nil if the current flashcard subtree contains LaTeX markup."
  (save-excursion
    (let ((end (point-max)))
      (when (derived-mode-p 'org-mode)
        (unless (org-before-first-heading-p)
          (org-back-to-heading t)
          (setq end (save-excursion (org-end-of-subtree t t) (point)))))
      (and (re-search-forward cashpw-fc-ui--latex-regexp end t) t))))

(defun cashpw-fc-ui--parse-card-regions (card-type)
  "Parse structural offsets of the narrowed flashcard for CARD-TYPE."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil)
          (heading-beg (line-beginning-position))
          (heading-eol (line-end-position))
          (level (if (and (derived-mode-p 'org-mode) (org-at-heading-p))
                     (org-outline-level)
                   0))
          title-beg tags-beg
          back-beg back-eol back-end
          extra-beg extra-end)
      (when (and (> level 0) (looking-at org-complex-heading-regexp))
        (setq title-beg (match-beginning 4)
              tags-beg (match-beginning 5)))
      (when (> level 0)
        (forward-line 1)
        (let ((child-re (format "^\\*\\{%d\\}[ \t]+" (1+ level))))
          (while (re-search-forward child-re nil t)
            (beginning-of-line)
            (let ((title (nth 4 (org-heading-components))))
              (cond
               ((and (null back-beg) (member title org-fc-back-heading-titles))
                (setq back-beg (line-beginning-position)
                      back-eol (line-end-position)
                      back-end (save-excursion (org-end-of-subtree t t) (point))))
               ((and (null extra-beg) (equal title "Extra"))
                (setq extra-beg (line-beginning-position)
                      extra-end (save-excursion (org-end-of-subtree t t) (point))))))
            (forward-line 1))))
      (cashpw-fc-ui--make-card-regions
       :layout-kind (cond
                     ((eq card-type 'cloze) 'cloze)
                     (back-beg 'explicit-back)
                     (t 'compact))
       :heading-level (and (> level 0) level)
       :heading-beg heading-beg
       :heading-eol heading-eol
       :title-beg title-beg
       :tags-beg tags-beg
       :back-beg back-beg
       :back-eol back-eol
       :back-end back-end
       :extra-beg extra-beg
       :extra-end extra-end))))

(defun cashpw-fc-ui--make-overlay (beg end &rest props)
  "Create an overlay from BEG to END tagged with `cashpw-fc-ui' and PROPS."
  (let ((overlay (make-overlay beg end)))
    (overlay-put overlay 'cashpw-fc-ui t)
    (while props
      (overlay-put overlay (pop props) (pop props)))
    overlay))

(defun cashpw-fc-ui--effective-width (&optional window)
  "Return WINDOW width clamped to `cashpw-fc-ui-column-width'."
  (let ((body-w (if (window-live-p window)
                    (window-body-width window)
                  cashpw-fc-ui-column-width)))
    (max 1 (min cashpw-fc-ui-column-width body-w))))

(defun cashpw-fc-ui--divider-width (&optional window)
  "Return safe hairline divider width for WINDOW without wrapping in TTY."
  (max 1 (1- (cashpw-fc-ui--effective-width window))))

(defun cashpw-fc-ui--refresh-divider (state &optional window)
  "Update divider overlay face and width in STATE for WINDOW."
  (when-let* ((overlay (cashpw-fc-ui--buffer-state-divider-ov state)))
    (when (and (overlayp overlay) (overlay-buffer overlay))
      (let* ((target-window (or (and (window-live-p window) window)
                                (get-buffer-window (current-buffer))))
             (rule (cashpw-fc-ui--divider-string
                    (cashpw-fc-ui--divider-width target-window)
                    (cashpw-fc-ui--buffer-state-timer-expired-p state))))
        ;; Guard with `equal-including-properties' to avoid overlay writes and
        ;; redisplay churn in `window-size-change-functions' on unchanged width.
        (unless (equal-including-properties (overlay-get overlay 'display) rule)
          (overlay-put overlay 'display rule))))))

(defun cashpw-fc-ui--clear-back-hide-overlays (state)
  "Delete front-phase hide overlays tracked in STATE."
  (dolist (overlay (cashpw-fc-ui--buffer-state-back-hide-ovs state))
    (when (overlayp overlay)
      (delete-overlay overlay)))
  (setf (cashpw-fc-ui--buffer-state-back-hide-ovs state) nil))

(defun cashpw-fc-ui--reveal-extra-if-present (regions)
  "Expand the `*** Extra' subtree in REGIONS when present.
Preview LaTeX fragments inside `*** Extra' on GUI frames."
  (when-let* ((extra-beg (cashpw-fc-ui--card-regions-extra-beg regions)))
    (save-excursion
      (goto-char extra-beg)
      (org-fold-show-subtree)
      ;; Upstream `org-fc' flip functions preview only the entry and `*** Back';
      ;; preview `*** Extra' in GUI frames once expanded.
      (when (display-graphic-p)
        (org-fc-show-latex)))))

(defun cashpw-fc-ui--apply-front-hide-overlays (state)
  "Hide Back content and restyle compact `double:back' placeholders in STATE."
  (let* ((regions (cashpw-fc-ui--buffer-state-regions state))
         (card-type (cashpw-fc-ui--buffer-state-card-type state))
         (position-name (cashpw-fc-ui--buffer-state-position-name state)))
    (when-let* ((range (cashpw-fc-ui--back-hide-range
                        card-type position-name regions
                        (point-min) (point-max))))
      (push (cashpw-fc-ui--make-overlay
             (car range) (cdr range) 'display "" 'priority 60)
            (cashpw-fc-ui--buffer-state-back-hide-ovs state)))
    ;; Compact `double:back' has no `*** Back' heading; replace upstream's
    ;; raw "..." placeholder overlay in place with our styled glyph.
    (when (and (eq card-type 'double)
               (equal position-name "back")
               (eq (cashpw-fc-ui--card-regions-layout-kind regions) 'compact)
               (boundp 'org-fc-type-double--overlay)
               (overlayp org-fc-type-double--overlay))
      (overlay-put org-fc-type-double--overlay 'display
                   (propertize cashpw-fc-ui-cloze-hint-prefix
                               'face 'cashpw-fc-ui-cloze-blank)))))

(defun cashpw-fc-ui--apply-rate-presentation (state)
  "Apply post-flip divider, Extra reveal, and cloze-reveal styling in STATE."
  (cashpw-fc-ui--clear-back-hide-overlays state)
  (let ((regions (cashpw-fc-ui--buffer-state-regions state)))
    (pcase-let (((cl-struct cashpw-fc-ui--card-regions back-beg back-eol)
                 regions))
      (when (and back-beg back-eol (< back-beg back-eol))
        (when-let* ((old-overlay (cashpw-fc-ui--buffer-state-divider-ov state)))
          (when (overlayp old-overlay)
            (delete-overlay old-overlay)))
        (let ((window (get-buffer-window (current-buffer))))
          (setf (cashpw-fc-ui--buffer-state-divider-ov state)
                (cashpw-fc-ui--make-overlay
                 back-beg back-eol
                 'display (cashpw-fc-ui--divider-string
                           (cashpw-fc-ui--divider-width window)
                           (cashpw-fc-ui--buffer-state-timer-expired-p state))
                 'priority 60)))))
    (cashpw-fc-ui--reveal-extra-if-present regions))
  (when-let* ((cloze-cookie (cashpw-fc-ui--buffer-state-cloze-cookie state)))
    (face-remap-remove-relative cloze-cookie))
  (setf (cashpw-fc-ui--buffer-state-cloze-cookie state)
        (face-remap-add-relative 'org-fc-type-cloze-hole-face
                                 'cashpw-fc-ui-cloze-reveal)))

(defun cashpw-fc-ui--render-header-line ()
  "Render the live column-aligned header line for the current buffer."
  (if-let* ((state cashpw-fc-ui--state))
      (let* ((col-width (cashpw-fc-ui--effective-width (selected-window)))
             (session (bound-and-true-p org-fc-review--session))
             (progress
              (when session
                (let* ((scheduler (oref session scheduler))
                       (main-rem (length (oref scheduler positions)))
                       (relearn (cashpw-fc-intraday-queue-count)))
                  (cashpw-fc-ui--session-progress
                   cashpw-fc-ui--session-total main-rem relearn)))))
        (cashpw-fc-ui--format-header-line
         col-width
         (cashpw-fc-ui--buffer-state-leech-p state)
         progress
         (cashpw-fc-ui--buffer-state-timer-limit state)
         (cashpw-fc-ui--buffer-state-timer-expired-p state)))
    ""))

(defun cashpw-fc-ui--render-mode-line ()
  "Render the live column-aligned mode line for the current buffer."
  (if cashpw-fc-ui--state
      (let* ((phase (cond
                     ((bound-and-true-p org-fc-review-rate-mode) 'rate)
                     ((bound-and-true-p org-fc-review-flip-mode) 'flip)
                     (t 'setup)))
             (keys (cashpw-fc-ui--keymap-hint-keys
                    (and (boundp 'org-fc-review-flip-mode-map)
                         org-fc-review-flip-mode-map)
                    (and (boundp 'org-fc-review-rate-mode-map)
                         org-fc-review-rate-mode-map)))
             (narrow-p (< (window-body-width)
                          cashpw-fc-ui--secondary-keys-min-width)))
        (cashpw-fc-ui--format-mode-line
         phase keys narrow-p cashpw-fc-ui-show-secondary-keys))
    ""))

;;; Single-Shot Recall Timer

(defun cashpw-fc-ui--stop-timer (state)
  "Cancel any pending single-shot expiry timer tracked in STATE."
  (when-let* ((timer (cashpw-fc-ui--buffer-state-timer-handle state)))
    (when (timerp timer)
      (cancel-timer timer))
    (setf (cashpw-fc-ui--buffer-state-timer-handle state) nil)))

(defun cashpw-fc-ui--on-timer-expired (buffer generation cell)
  "Mark recall timer expired in BUFFER when GENERATION and CELL still match."
  (when (and (buffer-live-p buffer)
             (bound-and-true-p org-fc-review--session))
    (with-current-buffer buffer
      (let ((state cashpw-fc-ui--state))
        (when (and state
                   (eql (cashpw-fc-ui--buffer-state-generation state) generation)
                   (eq (cashpw-fc-ui--buffer-state-timer-handle state) (car cell))
                   (bound-and-true-p org-fc-review-flip-mode))
          (setf (cashpw-fc-ui--buffer-state-timer-handle state) nil
                (cashpw-fc-ui--buffer-state-timer-expired-p state) t)
          (force-mode-line-update))))))

(defun cashpw-fc-ui--start-timer (state)
  "Start the single-shot expiry timer for STATE if configured and idle."
  (let ((limit (cashpw-fc-ui--buffer-state-timer-limit state)))
    (when (and (null (cashpw-fc-ui--buffer-state-timer-handle state))
               (not (cashpw-fc-ui--buffer-state-timer-expired-p state))
               (numberp limit)
               (> limit 0))
      ;; `run-with-timer' evaluates callback args before returning the timer,
      ;; so a shared cons cell lets the callback verify timer identity if
      ;; cancellation races expiry.
      (let* ((buffer (current-buffer))
             (generation (cashpw-fc-ui--buffer-state-generation state))
             (cell (cons nil nil))
             (timer (run-with-timer limit nil #'cashpw-fc-ui--on-timer-expired
                                    buffer generation cell)))
        (setcar cell timer)
        (setf (cashpw-fc-ui--buffer-state-timer-handle state) timer)))))

;;; Buffer-Local Presentation Minor Mode

(defun cashpw-fc-ui--set-hooks (hooks enable &optional local)
  "Add alist HOOKS when ENABLE is non-nil, else remove them.
Modify hooks buffer-locally when LOCAL is non-nil."
  (pcase-dolist (`(,hook . ,fn) hooks)
    (if enable
        (add-hook hook fn nil local)
      (remove-hook hook fn local))))

(defun cashpw-fc-ui--adjust-vfc-windows ()
  "Re-adjust `visual-fill-column' margins on windows showing current buffer."
  (when (fboundp 'visual-fill-column--adjust-window)
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (visual-fill-column--adjust-window window))))

(defun cashpw-fc-ui--disable-vfc-safely ()
  "Disable `visual-fill-column-mode' without clobbering other windows."
  ;; Guard two upstream `visual-fill-column-mode--disable' bugs: a hidden buffer
  ;; passes nil window (clobbering `selected-window'), and multi-window splits
  ;; only reset the first window returned by `get-buffer-window'.
  (let ((windows (get-buffer-window-list (current-buffer) nil t)))
    (if windows
        (progn
          (visual-fill-column-mode -1)
          (dolist (window (cdr windows))
            (when (fboundp 'visual-fill-column--reset-window)
              (visual-fill-column--reset-window window))))
      (let* ((selected (selected-window))
             (margins (window-margins selected))
             (fringes (window-fringes selected))
             (min-margins (window-parameter selected 'min-margins)))
        (visual-fill-column-mode -1)
        (set-window-parameter selected 'min-margins min-margins)
        (set-window-margins selected (car margins) (cdr margins))
        (pcase-let ((`(,left ,right ,outside . ,_) fringes))
          (set-window-fringes selected left right outside))))))

(defun cashpw-fc-ui--on-window-size-change (frame-or-window)
  "Resize active divider rule when FRAME-OR-WINDOW changes width."
  (when-let* ((state cashpw-fc-ui--state))
    (let ((window (if (windowp frame-or-window)
                      frame-or-window
                    (get-buffer-window (current-buffer) frame-or-window))))
      (cashpw-fc-ui--refresh-divider state window))))

(defun cashpw-fc-ui--on-kill-buffer ()
  "Tear down Zen UI when the review buffer is killed."
  (cashpw-fc-ui--disable t))

(defun cashpw-fc-ui--on-change-major-mode ()
  "Tear down Zen UI before switching major mode."
  (cashpw-fc-ui--disable))

(defun cashpw-fc-ui--on-clone-indirect-buffer ()
  "Detach Zen UI ownership in a clone without mutating the base buffer."
  ;; Indirect buffers share overlays and text with the base buffer, so detach
  ;; ownership locally instead of running `cashpw-fc-ui--disable'.
  (setq-local cashpw-fc-ui--state nil)
  (setq-local cashpw-fc-ui-mode nil)
  (cashpw-fc-ui--set-hooks cashpw-fc-ui--local-hooks nil t)
  (kill-local-variable 'header-line-format)
  (kill-local-variable 'mode-line-format))

(defun cashpw-fc-ui--suspend-conflicting-modes ()
  "Disable active modes in `cashpw-fc-ui--conflicting-modes' and return them."
  ;; Disable conflicting modes before `buffer-local-set-state' so their
  ;; altered margins or header lines are not snapshotted as the baseline.
  (let ((suspended nil))
    (dolist (mode cashpw-fc-ui--conflicting-modes)
      (when (and (boundp mode) (symbol-value mode) (fboundp mode))
        (funcall mode -1)
        (push mode suspended)))
    suspended))

(defun cashpw-fc-ui--read-card-context ()
  "Read active `org-fc' card metadata, regions, and timer limit as a plist."
  (let* ((session (bound-and-true-p org-fc-review--session))
         (position (and session (oref session current-item)))
         (card (and position (oref position card)))
         (card-type (and card (oref card type)))
         (position-name (and position (oref position name)))
         (tags (and card (oref card tags))))
    (list :card-type card-type
          :position-name position-name
          :leech-p (and position (cashpw-fc-leech-p position))
          :regions (cashpw-fc-ui--parse-card-regions card-type)
          :timer-limit (when card
                         (cashpw-fc-ui--timer-duration
                          tags (cashpw-fc-ui--card-has-latex-p))))))

(defun cashpw-fc-ui--apply-buffer-vars ()
  "Apply buffer-local review chrome and VFC settings; return saved state."
  (let ((display-table (copy-sequence (or buffer-display-table
                                          standard-display-table
                                          (make-display-table)))))
    ;; Clearing `selective-display' hides folded-card trailing `…' glyphs
    ;; while leaving `org-fc' fold state intact.
    (set-display-table-slot display-table 'selective-display [])
    (prog1
        ;; `flymake-autoresize-margins nil' keeps Flymake from clobbering VFC
        ;; margins; `global-hl-line-buffers nil' suppresses Emacs 31.1
        ;; `global-hl-line-sticky-flag' `'window' highlights while
        ;; `global-hl-line-mode nil' covers Emacs 29/30.
        (buffer-local-set-state
         header-line-format '(:eval (cashpw-fc-ui--render-header-line))
         mode-line-format '(:eval (cashpw-fc-ui--render-mode-line))
         display-line-numbers nil
         flymake-autoresize-margins nil
         global-hl-line-buffers nil
         global-hl-line-mode nil
         line-spacing cashpw-fc-ui-line-spacing
         org-fc-type-cloze-hint-prefix cashpw-fc-ui-cloze-hint-prefix
         buffer-display-table display-table
         visual-fill-column-width cashpw-fc-ui-column-width
         visual-fill-column-center-text t
         visual-fill-column-fringes-outside-margins t
         visual-fill-column-adjust-for-text-scale t)
      (when (fboundp 'global-hl-line-unhighlight)
        (global-hl-line-unhighlight))
      ;; Emacs 31.1 `global-hl-line-sticky-flag' `'window' keeps a per-window
      ;; overlay until redisplay; detach it immediately across live windows.
      (when (fboundp 'global-hl-line-window-redisplay)
        (dolist (window (get-buffer-window-list (current-buffer) nil t))
          (global-hl-line-window-redisplay window))))))

(defun cashpw-fc-ui--apply-face-remaps (heading-level)
  "Remap bar, heading, and cloze faces for HEADING-LEVEL.
Return `(face-cookies . cloze-cookie)'."
  ;; `face-remap-set-base' strips theme boxes, overlines, and backgrounds from
  ;; bar faces instead of layering on top of them like `add-relative'.
  (dolist (face cashpw-fc-ui--bar-faces)
    (face-remap-set-base face 'cashpw-fc-ui-bar))
  ;; Remap Org heading faces instead of using title overlays so
  ;; `org-fc-type-cloze' unfiltered `remove-overlays' cannot strip or split
  ;; them.
  (let ((face-cookies nil))
    (when-let* ((faces (cashpw-fc-ui--heading-level-faces
                        heading-level org-level-faces)))
      (push (face-remap-add-relative (car faces) 'cashpw-fc-ui-title)
            face-cookies)
      (push (face-remap-add-relative (cdr faces) 'cashpw-fc-ui-muted)
            face-cookies))
    (cons face-cookies
          (face-remap-add-relative 'org-fc-type-cloze-hole-face
                                   'cashpw-fc-ui-cloze-blank))))

(defun cashpw-fc-ui--enable-layout-modes ()
  "Enable `visual-line-mode' and `visual-fill-column-mode' if inactive.
Return `(enabled-visual-line . enabled-vfc)'."
  (let ((enabled-visual-line nil)
        (enabled-vfc nil))
    (unless visual-line-mode
      (visual-line-mode 1)
      (setq enabled-visual-line t))
    (when (fboundp 'visual-fill-column-mode)
      (if (bound-and-true-p visual-fill-column-mode)
          (cashpw-fc-ui--adjust-vfc-windows)
        (visual-fill-column-mode 1)
        (setq enabled-vfc t)))
    (cons enabled-visual-line enabled-vfc)))

(defun cashpw-fc-ui--apply-chrome-overlays (regions hide-extra-p)
  "Install heading, tag, top-padding, and optional Extra overlays for REGIONS.
Hide `*** Extra' eagerly when HIDE-EXTRA-P is non-nil; return front hide list."
  ;; Use `display ""' (not `invisible t') so `(point-min)' top padding stays
  ;; visible and `org-modern' tag pills cannot leak through.
  (let ((back-hide-ovs nil))
    (pcase-let (((cl-struct cashpw-fc-ui--card-regions
                            heading-beg heading-eol title-beg tags-beg
                            extra-beg extra-end)
                 regions))
      (when (and heading-beg title-beg (< heading-beg title-beg))
        (cashpw-fc-ui--make-overlay heading-beg title-beg
                                    'display "" 'priority 60))
      ;; Anchor strictly at `tags-beg' (never the end of the title) so
      ;; `org-fc-type-vocab-typing-setup' keeps its diff space intact.
      (when (and tags-beg heading-eol (< tags-beg heading-eol))
        (cashpw-fc-ui--make-overlay tags-beg heading-eol
                                    'display "" 'priority 60))
      (when (> cashpw-fc-ui-top-padding 0)
        (cashpw-fc-ui--make-overlay
         (point-min) (point-min)
         'before-string
         (propertize (make-string cashpw-fc-ui-top-padding ?\n) 'face 'default)
         'priority 50))
      ;; Hide `*** Extra' immediately before `org-fc-after-setup-hook' so
      ;; `vocab:back' does not leak it during minibuffer prompting; start one
      ;; char early to consume the preceding newline.
      (when (and hide-extra-p extra-beg extra-end (< extra-beg extra-end))
        (push (cashpw-fc-ui--make-overlay
               (max (point-min) (1- extra-beg)) extra-end
               'display "" 'priority 60)
              back-hide-ovs)))
    back-hide-ovs))

(defun cashpw-fc-ui--enable ()
  "Activate centered Zen presentation in the current buffer."
  (when cashpw-fc-ui--state
    (cashpw-fc-ui--disable))
  (setq cashpw-fc-ui-mode t)
  (let ((suspended (cashpw-fc-ui--suspend-conflicting-modes))
        (rate-p (bound-and-true-p org-fc-review-rate-mode)))
    (when (and (derived-mode-p 'org-mode)
               (org-at-heading-p)
               (org-fc-entry-p))
      (org-narrow-to-subtree))
    (pcase-let* ((ctx (cashpw-fc-ui--read-card-context))
                 (regions (plist-get ctx :regions))
                 (saved-vars (cashpw-fc-ui--apply-buffer-vars))
                 (`(,face-cookies . ,cloze-cookie)
                  (cashpw-fc-ui--apply-face-remaps
                   (cashpw-fc-ui--card-regions-heading-level regions)))
                 (`(,enabled-visual-line . ,enabled-vfc)
                  (cashpw-fc-ui--enable-layout-modes))
                 (back-hide-ovs
                  (cashpw-fc-ui--apply-chrome-overlays regions (not rate-p)))
                 (state
                  (cashpw-fc-ui--make-buffer-state
                   :saved-vars saved-vars
                   :suspended-modes suspended
                   :enabled-visual-line enabled-visual-line
                   :enabled-vfc enabled-vfc
                   :face-cookies face-cookies
                   :cloze-cookie cloze-cookie
                   :generation (cl-incf cashpw-fc-ui--generation-counter)
                   :card-type (plist-get ctx :card-type)
                   :position-name (plist-get ctx :position-name)
                   :leech-p (plist-get ctx :leech-p)
                   :regions regions
                   :timer-limit (plist-get ctx :timer-limit)
                   :back-hide-ovs back-hide-ovs)))
      (setq cashpw-fc-ui--state state)
      (cashpw-fc-ui--set-hooks cashpw-fc-ui--local-hooks t t)
      (cl-pushnew (current-buffer) cashpw-fc-ui--active-buffers :test #'eq)
      (cond
       (rate-p
        (cashpw-fc-ui--apply-rate-presentation state))
       ((bound-and-true-p org-fc-review-flip-mode)
        (cashpw-fc-ui--apply-front-hide-overlays state)
        (cashpw-fc-ui--start-timer state)))
      (force-mode-line-update))))

(defun cashpw-fc-ui--restore-face-remaps (state)
  "Remove face remappings recorded in STATE and reset bar base faces."
  (dolist (cookie (cashpw-fc-ui--buffer-state-face-cookies state))
    (face-remap-remove-relative cookie))
  (when-let* ((cloze-cookie (cashpw-fc-ui--buffer-state-cloze-cookie state)))
    (face-remap-remove-relative cloze-cookie))
  (dolist (face cashpw-fc-ui--bar-faces)
    (face-remap-reset-base face)))

(defun cashpw-fc-ui--restore-buffer (state)
  "Restore overlays, faces, local vars, VFC, and suspended modes for STATE."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'cashpw-fc-ui t))
  (cashpw-fc-ui--restore-face-remaps state)
  (when (and (cashpw-fc-ui--buffer-state-enabled-visual-line state)
             visual-line-mode)
    (visual-line-mode -1))
  (when-let* ((saved (cashpw-fc-ui--buffer-state-saved-vars state)))
    (buffer-local-restore-state saved))
  ;; When VFC was active before review, re-adjust after restoring original
  ;; `visual-fill-column-width' so margins return to the user's baseline.
  (when (and (not (cashpw-fc-ui--buffer-state-enabled-vfc state))
             (bound-and-true-p visual-fill-column-mode))
    (cashpw-fc-ui--adjust-vfc-windows))
  (dolist (mode (cashpw-fc-ui--buffer-state-suspended-modes state))
    (when (fboundp mode)
      (funcall mode 1)))
  (force-mode-line-update))

(defun cashpw-fc-ui--disable (&optional killing-p)
  "Restore pre-review buffer chrome, modes, faces, and overlays.
When KILLING-P is non-nil, skip overlay, face, and local-variable restores on
the dying buffer."
  (let ((state cashpw-fc-ui--state))
    (setq cashpw-fc-ui--state nil
          cashpw-fc-ui-mode nil
          cashpw-fc-ui--active-buffers
          (cl-remove-if (lambda (buffer) (or (eq buffer (current-buffer))
                                             (not (buffer-live-p buffer))))
                        cashpw-fc-ui--active-buffers))
    (cashpw-fc-ui--set-hooks cashpw-fc-ui--local-hooks nil t)
    (when state
      (cashpw-fc-ui--stop-timer state)
      ;; Disable VFC even when KILLING-P is non-nil so visible windows hosting
      ;; the dying buffer do not retain review margins or fringes.
      (when (and (cashpw-fc-ui--buffer-state-enabled-vfc state)
                 (fboundp 'visual-fill-column-mode)
                 (bound-and-true-p visual-fill-column-mode))
        (cashpw-fc-ui--disable-vfc-safely))
      (unless killing-p
        (cashpw-fc-ui--restore-buffer state)))))

;;;###autoload
(define-minor-mode cashpw-fc-ui-mode
  "Toggle centered Zen presentation in the current flashcard buffer.
Centers the narrowed card via `visual-fill-column-mode', blends
column-aligned header and mode lines into the canvas background, strips Org
chrome, and restores all prior modes and overlays cleanly on disable."
  :init-value nil
  :lighter ""
  :group 'cashpw-fc-ui
  (if cashpw-fc-ui-mode
      (cashpw-fc-ui--enable)
    (cashpw-fc-ui--disable)))

;;; Global Review Lifecycle Minor Mode

(defun cashpw-fc-ui--on-before-review ()
  "Capture total session card count before review starts."
  (when-let* ((session (bound-and-true-p org-fc-review--session))
              (scheduler (oref session scheduler)))
    (setq cashpw-fc-ui--session-total (length (oref scheduler positions)))))

(defun cashpw-fc-ui--on-after-review ()
  "Clear session total and disable Zen UI in any remaining active buffers."
  (setq cashpw-fc-ui--session-total nil)
  (dolist (buffer (copy-sequence cashpw-fc-ui--active-buffers))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when cashpw-fc-ui-mode
          (cashpw-fc-ui-mode -1)))))
  (setq cashpw-fc-ui--active-buffers nil))

(defun cashpw-fc-ui--on-before-setup ()
  "Enable `cashpw-fc-ui-mode' before card-type setup runs."
  (cashpw-fc-ui-mode 1))

(defun cashpw-fc-ui--on-after-setup ()
  "Apply front-phase Back hiding and compact `double:back' restyling."
  (when-let* ((state cashpw-fc-ui--state))
    (cashpw-fc-ui--apply-front-hide-overlays state)
    (force-mode-line-update)))

(defun cashpw-fc-ui--on-after-flip ()
  "Stop timer, reveal Back/Extra with a divider, and style cloze answers."
  (when-let* ((state cashpw-fc-ui--state))
    (cashpw-fc-ui--stop-timer state)
    (cashpw-fc-ui--apply-rate-presentation state)
    (force-mode-line-update)))

(defun cashpw-fc-ui--on-review-mode-change ()
  "Synchronize timer, Extra visibility, and teardown with review minor modes."
  (when-let* ((state cashpw-fc-ui--state))
    (cond
     ((bound-and-true-p org-fc-review-flip-mode)
      (cashpw-fc-ui--start-timer state)
      (force-mode-line-update))
     ((bound-and-true-p org-fc-review-rate-mode)
      (cashpw-fc-ui--stop-timer state)
      ;; Card types such as `vocab:back' enter rate mode without running
      ;; `org-fc-after-flip-hook', so clear front hide overlays here.
      (when (cashpw-fc-ui--buffer-state-back-hide-ovs state)
        (cashpw-fc-ui--clear-back-hide-overlays state)
        (cashpw-fc-ui--reveal-extra-if-present
         (cashpw-fc-ui--buffer-state-regions state)))
      (force-mode-line-update))
     (t
      ;; Tear down here so pre-review `header-line-format' is restored before
      ;; `org-fc-reset-header-line' runs and Zen chrome clears on
      ;; `org-fc-review-edit' (which skips `org-fc-after-review-hook').
      (cashpw-fc-ui-mode -1)))))

(defun cashpw-fc-ui--review-item-around (orig-fn position resuming)
  "Clean up card buffer and review session on `C-g' during setup.
ORIG-FN is `org-fc-review-item', invoked with POSITION and RESUMING."
  ;; `org-fc-review-item' uses `with-current-buffer', so `quit' during
  ;; `vocab:back' `read-string' unwinds back to the caller's buffer before this
  ;; handler runs; re-enter the card buffer explicitly before quitting.
  (condition-case nil
      (funcall orig-fn position resuming)
    (quit
     (let* ((path (ignore-errors
                    (oref (oref (oref position card) file) path)))
            (buffer (or (and (stringp path) (find-buffer-visiting path))
                        (current-buffer))))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (org-fc-review-quit))))
     (signal 'quit nil))))

(defun cashpw-fc-ui--vocab-typing-around (orig-fn)
  "Mirror `vocab:back' minibuffer typing inline over the card heading.
ORIG-FN is `org-fc-type-vocab-typing-setup'."
  (let ((pos-content (and cashpw-fc-ui-mode
                          cashpw-fc-ui--state
                          (fboundp 'org-fc-vocab-content)
                          (org-fc-vocab-content))))
    (if-let* ((start (car-safe pos-content))
              (content (cdr-safe pos-content))
              ((> (length content) 0)))
        (let* ((card-buf (current-buffer))
               (mirror-ov (cashpw-fc-ui--make-overlay
                           start (+ start (length content))
                           'priority 70))
               (setup-fn
                (lambda ()
                  (let* ((target-mb (current-buffer))
                         (sync
                          (lambda (&rest _)
                            (when (and (eq (current-buffer) target-mb)
                                       (buffer-live-p card-buf)
                                       (overlay-buffer mirror-ov))
                              (let* ((text (minibuffer-contents-no-properties))
                                     (offset (- (point)
                                                (minibuffer-prompt-end))))
                                (overlay-put
                                 mirror-ov 'display
                                 (cashpw-fc-ui--format-inline-input
                                  text offset)))))))
                    (face-remap-add-relative 'minibuffer-prompt
                                             'cashpw-fc-ui-muted)
                    (face-remap-add-relative 'default 'cashpw-fc-ui-muted)
                    ;; Hides the minibuffer cursor in GUI frames; TTY frames
                    ;; still show the terminal hardware cursor at the bottom.
                    (setq-local cursor-type nil)
                    (funcall sync)
                    (add-hook 'post-command-hook sync nil t)
                    (add-hook 'after-change-functions sync nil t)))))
          (unwind-protect
              (minibuffer-with-setup-hook (:append setup-fn)
                (funcall orig-fn))
            (delete-overlay mirror-ov)))
      (funcall orig-fn))))

;;;###autoload
(define-minor-mode cashpw-fc-ui-review-mode
  "Toggle the centered Zen review UI integration for `org-fc'.
When enabled, flashcard reviews display inside a centered column with blended
header and mode lines, stripped Org chrome, quiet single-shot recall expiry
cues, styled cloze blanks and reveals, and explicit Back hairline dividers.

Customize layout, timer overrides, and faces in the `cashpw-fc-ui' group."
  :global t
  :init-value nil
  :lighter ""
  :group 'cashpw-fc-ui
  (cashpw-fc-ui--set-hooks cashpw-fc-ui--review-hooks cashpw-fc-ui-review-mode)
  (if cashpw-fc-ui-review-mode
      (progn
        (advice-add 'org-fc-review-item
                    :around #'cashpw-fc-ui--review-item-around)
        (advice-add 'org-fc-type-vocab-typing-setup
                    :around #'cashpw-fc-ui--vocab-typing-around))
    (advice-remove 'org-fc-review-item #'cashpw-fc-ui--review-item-around)
    (advice-remove 'org-fc-type-vocab-typing-setup
                   #'cashpw-fc-ui--vocab-typing-around)
    (cashpw-fc-ui--on-after-review)))

(provide 'cashpw-fc-ui)
;;; cashpw-fc-ui.el ends here
