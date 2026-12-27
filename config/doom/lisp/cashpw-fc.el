;;; cashpw-fc.el --- Personal org-fc indexing, scheduling, and review UX -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Keywords: org, flashcards, outlines
;; Package-Requires: ((emacs "29.1") (org "9.6"))
;; Version: 0.1.0

;;; Commentary:

;; Standalone library extending `org-fc' without forking upstream:
;;
;; 1. Runtime & indexing: incremental Python 3.10+ indexer plugged into
;;    `org-fc-index-function', pure-Elisp TSV stats/history readers replacing
;;    the remaining `gawk' calls, `PYTHONDONTWRITEBYTECODE=1' guard on FSRS-6
;;    CLI calls, and phantom-log ordering fix in `org-fc-algo-update-review-data'.
;; 2. Scheduling & FSRS-6: ordered pass-through filter pipeline with
;;    highest-retrievability sibling selection, descending retrievability sort,
;;    soft per-file cap across all files, data-driven tag caps, persisted
;;    rate-time deduped daily new-card cap, hard session cap, and a step-aware
;;    intra-day waiting queue with 20-minute learn-ahead.
;; 3. Review UX & hygiene: FSRS-6 leech classification, front-only media link
;;    opener bounded before the first subheading, Org 10 LaTeX preview options
;;    save/restore, pre-review clean buffer revert, in-place keymap
;;    synchronization, and a capture target helper creating
;;    `* Flashcards :noexport:' when missing.  Visual review presentation lives
;;    in `cashpw-fc-ui'.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'org)
(require 'org-element)
(require 'org-fc)
(require 'org-fc-algo-fsrs)
(require 'org-fc-algo-sm2)
(require 'org-fc-awk)
(require 'org-fc-review)
(require 'org-fc-review-data)
(require 'org-fc-scheduler)
(require 'org-fc-type-cloze)
(require 'persist)
(require 'seq)
(require 'subr-x)

(declare-function doom/increase-font-size "core-ui")
(declare-function doom/reset-font-size "core-ui")
(declare-function evil-define-minor-mode-key "evil-core")
(declare-function evil-open-fold-rec "evil-commands")

(defvar doom-cache-dir)
(defvar org-format-latex-options)
(defvar org-latex-preview-appearance-options)

;;; Constants, Customization, and Faces

(defgroup cashpw-fc nil
  "Personal org-fc indexing, FSRS-6 scheduling, and review UX."
  :group 'org-fc)

(defconst cashpw-fc-fsrs6-parameters
  '(0.212 1.2931 2.3065 8.2956 6.4133 0.8334 3.0194 0.001
    1.8722 0.1666 0.796 1.4835 0.0614 0.2629 1.6483 0.6014
    1.8729 0.5425 0.0912 0.0658 0.1542)
  "Official py-fsrs 6.2+ default 21-parameter FSRS-6 weight vector.")

(defcustom cashpw-fc-python-executable "python3"
  "Python 3.10+ executable used to run `cashpw-fc-index-script'."
  :type 'string
  :group 'cashpw-fc)

(defcustom cashpw-fc-index-script
  (expand-file-name
   "cashpw-fc-index.py"
   (file-name-directory
    (file-truename (or load-file-name buffer-file-name default-directory))))
  "Absolute path to the incremental Python indexer script."
  :type 'file
  :group 'cashpw-fc)

(defcustom cashpw-fc-index-cache-file
  (expand-file-name
   "org-fc-index-cache.json"
   (if (bound-and-true-p doom-cache-dir)
       doom-cache-dir
     user-emacs-directory))
  "JSON cache path for `cashpw-fc-index', or nil to disable caching."
  :type '(choice (const :tag "Disable cache" nil) file)
  :group 'cashpw-fc)

(defcustom cashpw-fc-max-per-file 4
  "Maximum number of cards included from any single file per session.
Negative values disable the per-file cap."
  :type 'integer
  :group 'cashpw-fc)

(defcustom cashpw-fc-tag-limits
  '(("implement" . 1)
    ("asl" . 10)
    ("photo" . 5))
  "Alist of (TAG . MAX-COUNT) limits applied per review session."
  :type '(alist :key-type string :value-type integer)
  :group 'cashpw-fc)

(defcustom cashpw-fc-review-new-limit 0
  "Maximum number of new cards per `cashpw-fc-review-new-limit-schedule'.
Negative values (such as -1) mean unlimited."
  :type 'integer
  :group 'cashpw-fc)

(defcustom cashpw-fc-review-new-limit-schedule 'day
  "Schedule over which `cashpw-fc-review-new-limit' applies.
`day' persists across sessions and resets each calendar day;
`session' caps each session independently."
  :type '(choice (const day) (const session))
  :group 'cashpw-fc)

(defcustom cashpw-fc-session-cap 45
  "Hard maximum number of cards included in a single review session.
Negative values (such as -1) mean unlimited."
  :type 'integer
  :group 'cashpw-fc)

(defcustom cashpw-fc-learn-ahead-seconds 1200
  "Learn-ahead window in seconds when the main review queue is empty."
  :type 'integer
  :group 'cashpw-fc)

(defcustom cashpw-fc-review-position-interval 7
  "Days between initial due dates of successive positions on a new card."
  :type 'integer
  :group 'cashpw-fc)

(defcustom cashpw-fc-leech-difficulty-threshold 9.0
  "Minimum FSRS-6 difficulty at which a position is marked as a leech."
  :type 'float
  :group 'cashpw-fc)

(defcustom cashpw-fc-leech-stability-threshold 30.0
  "Maximum FSRS-6 stability (days) below which a high-D position is a leech."
  :type 'float
  :group 'cashpw-fc)

(defcustom cashpw-fc-review-latex-scale 2.0
  "LaTeX preview `:scale' pixel-density factor used during flashcard reviews."
  :type 'float
  :group 'cashpw-fc)

(defcustom cashpw-fc-review-latex-zoom 1.6
  "LaTeX preview `:zoom' display multiplier used during flashcard reviews."
  :type 'float
  :group 'cashpw-fc)

;;; Persistent and Session State

(persist-defvar cashpw-fc--new-seen-keys nil
  "List of \"CARD-ID:POSITION\" strings for new positions rated today.")

(persist-defvar cashpw-fc--new-reset-day nil
  "Day number (from `time-to-days') when `cashpw-fc--new-seen-keys' resets.")

(defvar cashpw-fc--intraday-queue nil
  "Waiting queue of `org-fc-position' objects in Learning or Relearning state.")

(defvar cashpw-fc--saved-latex-options nil
  "Saved `(SYMBOL . PLIST)' of LaTeX preview options before entering a review.")

;;; Time & FSRS-6 Pure Helpers

(defun cashpw-fc--parse-iso8601 (str)
  "Parse UTC ISO-8601 timestamp STR (`YYYY-MM-DDTHH:MM:SSZ') to Emacs time.
Returns nil when STR is nil, \"nil\", or does not match ISO-8601 UTC format."
  (when (and (stringp str)
             (string-match
              "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)T\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\):\\([0-9]\\{2\\}\\)Z\\'"
              str))
    (time-convert
     (encode-time
      (list (string-to-number (match-string 6 str))
            (string-to-number (match-string 5 str))
            (string-to-number (match-string 4 str))
            (string-to-number (match-string 3 str))
            (string-to-number (match-string 2 str))
            (string-to-number (match-string 1 str))
            nil -1 0))
     'list)))

(defun cashpw-fc-retrievability (elapsed-days stability &optional w20)
  "Compute FSRS-6 retrievability for ELAPSED-DAYS and STABILITY.
Optional W20 overrides the 21st weight of `org-fc-algo-fsrs6-parameters'
(defaulting to 0.1542).  Returns nil when STABILITY is nil or non-positive."
  (when (and (numberp elapsed-days)
             (numberp stability)
             (> stability 0.0))
    (let* ((w (float (or w20
                         (and (boundp 'org-fc-algo-fsrs6-parameters)
                              (nth 20 org-fc-algo-fsrs6-parameters))
                         0.1542)))
           (decay (- w))
           (factor (- (expt 0.9 (/ 1.0 decay)) 1.0))
           (t-days (max 0.0 (float elapsed-days))))
      (expt (+ 1.0 (/ (* factor t-days) (float stability))) decay))))

(defun cashpw-fc-position-new-p (obj)
  "Return non-nil if OBJ (`org-fc-position' or `org-fc-card') is unreviewed."
  (cond
   ((cl-typep obj 'org-fc-position)
    (let ((data (oref obj data)))
      (if (plist-member data :last-review)
          (null (plist-get data :last-review))
        (<= (or (plist-get data :box) 0) 0))))
   ((cl-typep obj 'org-fc-card)
    (let ((positions (oref obj positions)))
      (and positions
           (cl-every #'cashpw-fc-position-new-p positions))))
   (t nil)))

(defun cashpw-fc-position-retrievability (position &optional now w20)
  "Return FSRS-6 retrievability for `org-fc-position' POSITION at NOW, or nil."
  (let* ((data (oref position data))
         (last-review (plist-get data :last-review))
         (stability (plist-get data :stability)))
    (when (and last-review (numberp stability) (> stability 0.0))
      (let* ((ref-time (or now (current-time)))
             (elapsed-days
              (max 0.0 (/ (float-time (time-subtract ref-time last-review))
                          86400.0))))
        (cashpw-fc-retrievability elapsed-days stability w20)))))

(defun cashpw-fc--position-key (position)
  "Return canonical \"CARD-ID:POSITION-NAME\" string key for POSITION."
  (format "%s:%s"
          (oref (oref position card) id)
          (oref position name)))

;;; Fork 1: Incremental Python Indexer & Pure-Elisp TSV Readers

(defun cashpw-fc-index (paths &optional filter)
  "Index flashcards in PATHS using `cashpw-fc-index-script'.
Optional FILTER is a predicate over `org-fc-card' objects, matching
`org-fc-awk-index'."
  (let ((gc-cons-threshold (max gc-cons-threshold (* 64 1024 1024)))
        (args (append
               (list "-B" "-S" cashpw-fc-index-script)
               (when cashpw-fc-index-cache-file
                 (list "--cache" (expand-file-name cashpw-fc-index-cache-file)))
               (list "--fc-tag" org-fc-flashcard-tag
                     "--suspended-tag" org-fc-suspended-tag
                     "--algo-property" org-fc-algo-property
                     "--type-property" org-fc-type-property
                     "--cloze-type-property" org-fc-type-cloze-type-property
                     "--created-property" org-fc-created-property
                     "--review-data-drawer" org-fc-review-data-drawer)
               (mapcar #'expand-file-name paths)))
        (pfiles nil))
    (with-temp-buffer
      (let ((exit-code
             (apply #'call-process
                    cashpw-fc-python-executable nil (list t t) nil args)))
        (unless (eql exit-code 0)
          (error "Org-fc Python indexer failed (exit %s): %s"
                 exit-code (string-trim (buffer-string))))
        (goto-char (point-min))
        (setq pfiles (read (current-buffer)))))
    (let ((files nil)
          (tag-cache (make-hash-table :test 'equal)))
      (dolist (pfile pfiles)
        (let* ((ofile (org-fc-file
                       :path (plist-get pfile :path)
                       :title (plist-get pfile :title)))
               (ocards
                (mapcar
                 (lambda (pcard)
                   (let* ((itags (plist-get pcard :inherited-tags))
                          (ltags (plist-get pcard :local-tags))
                          (tkey (cons itags ltags))
                          (tags (or (gethash tkey tag-cache)
                                    (puthash tkey
                                             (org-fc-awk-combine-tags itags ltags)
                                             tag-cache))))
                     (org-fc-card-from-plist
                      (plist-put pcard :tags tags)
                      ofile)))
                 (plist-get pfile :cards)))
               (fcards (if filter (cl-remove-if-not filter ocards) ocards)))
          (when fcards
            (oset ofile cards fcards)
            (push ofile files))))
      (nreverse files))))

(defun cashpw-fc--parse-review-stats-buffer (algo-kind &optional min-box now)
  "Parse TSV review stats in current buffer for ALGO-KIND (`fsrs6' or `sm2').
MIN-BOX applies when ALGO-KIND is `sm2'.  NOW defaults to `current-time'."
  (let* ((ref-time (or now (current-time)))
         ;; Ordered widest-to-narrowest so each row short-circuits on first miss.
         (buckets
          (mapcar (lambda (spec)
                    (list (car spec)
                          (and (cdr spec)
                               (format-time-string
                                "%FT%TZ"
                                (time-subtract ref-time (* (cdr spec) 86400))
                                "UTC0"))
                          (vector 0 0 0 0 0)))
                  '((:all . nil) (:month . 30) (:week . 7) (:day . 1))))
         (min-b (or min-box 0))
         (case-fold-search nil)
         (re (if (eq algo-kind 'fsrs6)
                 "^\\([^\t\r\n]+\\)\t[^\t\r\n]*\t[^\t\r\n]*\t[^\t\r\n]*\t[^\t\r\n]*\t[^\t\r\n]*\t[^\t\r\n]*\t\\([^\t\r\n]+\\)\t[^\t\r\n]*\tfsrs6[^\t\r\n]*\r?$"
               "^\\([^\t\r\n]+\\)\t[^\t\r\n]*\t[^\t\r\n]*\t[^\t\r\n]*\t[^\t\r\n]*\t\\([^\t\r\n]*\\)\t[^\t\r\n]*\t\\([^\t\r\n]+\\)\t[^\t\r\n]*\\(?:\tsm2[^\t\r\n]*\\)?\r?$")))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward re nil t)
        (let* ((date (match-string-no-properties 1))
               (rating (match-string-no-properties (if (eq algo-kind 'fsrs6) 2 3)))
               (include-p
                (if (eq algo-kind 'fsrs6)
                    t
                  (let ((box-str (match-string-no-properties 2)))
                    (and (not (string-empty-p box-str))
                         (>= (string-to-number box-str) min-b))))))
          (when include-p
            (let ((idx (pcase rating
                         ("again" 1) ("hard" 2) ("good" 3) ("easy" 4))))
              (cl-loop for (nil cutoff vec) in buckets
                       while (or (null cutoff) (string> date cutoff))
                       do (cl-incf (aref vec 0))
                       when idx do (cl-incf (aref vec idx))))))))
    (cl-mapcan (lambda (bucket)
                 (let ((v (nth 2 bucket)))
                   (list (nth 0 bucket)
                         (list :total (aref v 0)
                               :again (aref v 1)
                               :hard  (aref v 2)
                               :good  (aref v 3)
                               :easy  (aref v 4)))))
               buckets)))

(defun cashpw-fc-algo-fsrs6-review-stats (&optional now)
  "Pure-Elisp replacement for `org-fc-algo-fsrs6-review-stats'."
  (when (and org-fc-review-history-file
             (file-exists-p org-fc-review-history-file))
    (with-temp-buffer
      (insert-file-contents org-fc-review-history-file)
      (cashpw-fc--parse-review-stats-buffer 'fsrs6 nil now))))

(defun cashpw-fc-algo-sm2-review-stats (&optional now)
  "Pure-Elisp replacement for `org-fc-algo-sm2-review-stats'."
  (when (and org-fc-review-history-file
             (file-exists-p org-fc-review-history-file))
    (with-temp-buffer
      (insert-file-contents org-fc-review-history-file)
      (cashpw-fc--parse-review-stats-buffer 'sm2 org-fc-stats-review-min-box now))))

(defun cashpw-fc--parse-review-history-buffer (card-id position-name)
  "Parse TSV review history matching CARD-ID and POSITION-NAME in current buffer.
Nil or \"any\" acts as a wildcard, matching `awk/review_history_sm2.awk'."
  (let* ((want-card (and card-id (not (string= card-id "any")) card-id))
         (want-pos  (and position-name (not (string= position-name "any")) position-name))
         (case-fold-search nil)
         (card-re (if want-card (regexp-quote want-card) "[^\t\r\n]*"))
         (pos-re  (if want-pos  (regexp-quote want-pos)  "[^\t\r\n]*"))
         (re (concat "^\\([^\t\r\n]*\\)\t[^\t\r\n]*\t\\("
                     card-re "\\)\t\\(" pos-re
                     "\\)\t[^\t\r\n]*\t[^\t\r\n]*\t[^\t\r\n]*\t\\([^\t\r\n]*\\)\\(?:\t.*\\)?\r?$"))
         (rows nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward re nil t)
        (push (list :date (match-string-no-properties 1)
                    :card_id (match-string-no-properties 2)
                    :position_name (match-string-no-properties 3)
                    :rating (match-string-no-properties 4))
              rows)))
    (nreverse rows)))

(defun cashpw-fc-algo-review-history (_algo card-id position-name)
  "Pure-Elisp replacement for `org-fc-algo-review-history'."
  (when (and org-fc-review-history-file
             (file-exists-p org-fc-review-history-file))
    (with-temp-buffer
      (insert-file-contents org-fc-review-history-file)
      (cashpw-fc--parse-review-history-buffer card-id position-name))))

(defun cashpw-fc--cli-wrap-json-no-bytecode (orig-fn &rest args)
  "Run `org-fc-algo-fsrs6--cli-wrap-json' without writing `__pycache__'."
  (let ((process-environment
         (cons "PYTHONDONTWRITEBYTECODE=1" process-environment)))
    (apply orig-fn args)))

(defun cashpw-fc--strip-obsolete-algo-nil-arg (ctor)
  "Wrap algo constructor CTOR so a lone nil argument stays silent on Emacs 30+.
Upstream `org-fc-card-from-plist' and `org-fc-review-data-update' call
`(funcall (org-fc-algo-constructor ...) ())', which triggers Emacs 30+ EIEIO's
obsolete name-argument message for every indexed card."
  (lambda (&rest args)
    (apply ctor (if (equal args '(nil)) nil args))))

;;; Fork 2: Persisted Daily New-Card Limit

(defun cashpw-fc--save-new-persist-state ()
  "Persist new-card tracking variables immediately when `persist' is active."
  (when (and (boundp 'persist--directory-location)
             persist--directory-location)
    (make-directory persist--directory-location t))
  (dolist (sym '(cashpw-fc--new-seen-keys cashpw-fc--new-reset-day))
    (when (get sym 'persist)
      (persist-save sym))))

(defun cashpw-fc--update-new-reset-day (current-day)
  "Reset daily new-card seen keys when CURRENT-DAY reaches or passes reset day."
  (when (or (null cashpw-fc--new-reset-day)
            (>= current-day cashpw-fc--new-reset-day))
    (setq cashpw-fc--new-reset-day (1+ current-day)
          cashpw-fc--new-seen-keys nil)
    (cashpw-fc--save-new-persist-state)))

(defun cashpw-fc-remaining-new-cards (&optional now)
  "Return remaining new cards allowed at NOW, or -1 when unlimited."
  (cond
   ((< cashpw-fc-review-new-limit 0) -1)
   ((eq cashpw-fc-review-new-limit-schedule 'session)
    cashpw-fc-review-new-limit)
   (t
    (let ((current-day (time-to-days (or now (current-time)))))
      (cashpw-fc--update-new-reset-day current-day)
      (max 0 (- cashpw-fc-review-new-limit
                (length cashpw-fc--new-seen-keys)))))))

(defun cashpw-fc--record-new-position-rated (position &optional now)
  "Record POSITION once in `cashpw-fc--new-seen-keys' for today's new-card quota."
  (let ((current-day (time-to-days (or now (current-time))))
        (key (cashpw-fc--position-key position)))
    (cashpw-fc--update-new-reset-day current-day)
    (unless (member key cashpw-fc--new-seen-keys)
      (push key cashpw-fc--new-seen-keys)
      (cashpw-fc--save-new-persist-state))))

;;; Fork 2: Comeback Scheduling Filter Pipeline

(defun cashpw-fc--position-score (position &optional now)
  "Return numeric priority score for POSITION at NOW.
FSRS-6 retrievability in [0.0, 1.0] ranks highest, followed by
non-FSRS reviewed positions (-0.5), then unreviewed positions (-1.0)."
  (cond
   ((cashpw-fc-position-new-p position) -1.0)
   ((cashpw-fc-position-retrievability position now))
   (t -0.5)))

(defun cashpw-fc--rank-gt (a b)
  "Return non-nil if scored entry A `(OBJ SCORE . RND)' outranks B."
  (let ((sa (cadr a))
        (sb (cadr b)))
    (or (> sa sb)
        (and (= sa sb) (> (cddr a) (cddr b))))))

(defun cashpw-fc-filter-bury-siblings-best-r (cards &optional now)
  "Bury sibling positions on CARDS when `org-fc-bury-siblings' is non-nil.
Exempts `single' and `enumeration' cloze cards; for all other multi-position
cards, keeps the highest-retrievability due position (reviewed before
unreviewed, random tie-break)."
  (if (not org-fc-bury-siblings)
      cards
    (mapcar
     (lambda (card)
       (let ((positions (oref card positions)))
         (when (and (cdr positions)
                    (not (and (eq (oref card type) 'cloze)
                              (memq (oref card cloze-type) '(single enumeration)))))
           (let* ((scored (mapcar (lambda (pos)
                                    (cons pos (cons (cashpw-fc--position-score pos now)
                                                    (cl-random 1.0))))
                                  positions))
                  (best (cl-reduce (lambda (a b)
                                     (if (cashpw-fc--rank-gt b a) b a))
                                   scored)))
             (oset card positions (list (car best))))))
       card)
     cards)))

(defun cashpw-fc-filter-sort-desc-r (cards &optional now)
  "Sort CARDS by descending retrievability of their active position(s).
Reviewed cards precede unreviewed new cards; ties break randomly."
  (let ((scored
         (mapcar
          (lambda (card)
            (let* ((positions (oref card positions))
                   (max-score
                    (if positions
                        (cl-loop for pos in positions
                                 maximize (cashpw-fc--position-score pos now))
                      -1.0)))
              (cons card (cons max-score (cl-random 1.0)))))
          cards)))
    (mapcar #'car (sort scored #'cashpw-fc--rank-gt))))

(defun cashpw-fc-filter-per-file-cap (cards)
  "Keep at most `cashpw-fc-max-per-file' CARDS from any single file."
  (if (< cashpw-fc-max-per-file 0)
      cards
    (let ((counts (make-hash-table :test 'equal))
          (kept nil))
      (dolist (card cards)
        (let* ((path (expand-file-name (oref (oref card file) path)))
               (n (gethash path counts 0)))
          (when (< n cashpw-fc-max-per-file)
            (puthash path (1+ n) counts)
            (push card kept))))
      (nreverse kept))))

(defun cashpw-fc-filter-tag-limits (cards)
  "Enforce `cashpw-fc-tag-limits' across CARDS in order.
Multi-tagged cards must satisfy every matching tag limit before incrementing
any counter."
  (if (null cashpw-fc-tag-limits)
      cards
    (let ((counts (make-hash-table :test 'equal))
          (kept nil))
      (dolist (card cards)
        (let* ((tags (oref card tags))
               (matched (cl-remove-if-not
                         (lambda (pair) (member (car pair) tags))
                         cashpw-fc-tag-limits)))
          (when (cl-every
                 (lambda (pair)
                   (< (gethash (car pair) counts 0) (cdr pair)))
                 matched)
            (dolist (pair matched)
              (puthash (car pair) (1+ (gethash (car pair) counts 0)) counts))
            (push card kept))))
      (nreverse kept))))

(defun cashpw-fc-filter-limit-new (cards &optional now)
  "Limit new CARDS using `cashpw-fc-remaining-new-cards'."
  (let ((remaining (cashpw-fc-remaining-new-cards now)))
    (if (< remaining 0)
        cards
      (let ((kept nil))
        (dolist (card cards)
          (if (not (cashpw-fc-position-new-p card))
              (push card kept)
            (when (> remaining 0)
              (setq remaining (1- remaining))
              (push card kept))))
        (nreverse kept)))))

(defun cashpw-fc-filter-session-cap (cards)
  "Cap total CARDS in the review session to `cashpw-fc-session-cap'."
  (if (< cashpw-fc-session-cap 0)
      cards
    (seq-take cards cashpw-fc-session-cap)))

;;; Fork 1 & 2: Phantom-Log Fix, In-Memory Update, and Step-Aware Intra-Day Queue

(defun cashpw-fc--update-position-from-fsrs-plist (position next-plist)
  "Update in-memory POSITION `:due' and `:data' slots from formatted NEXT-PLIST."
  (let* ((state-str (plist-get next-plist 'state))
         (due-time (cashpw-fc--parse-iso8601 (plist-get next-plist 'due))))
    (oset position due due-time)
    (oset position data
          (list :position (oref position name)
                :state (when (stringp state-str) (string-to-number state-str))
                :step (org-fc-algo-fsrs--parse-optional-number (plist-get next-plist 'step))
                :stability (org-fc-algo-fsrs--parse-optional-number (plist-get next-plist 'stability))
                :difficulty (org-fc-algo-fsrs--parse-optional-number (plist-get next-plist 'difficulty))
                :due due-time
                :last-review (cashpw-fc--parse-iso8601 (plist-get next-plist 'last-review))))
    position))

(defun cashpw-fc-intraday-queue-count ()
  "Return the number of positions waiting in the intra-day queue."
  (length cashpw-fc--intraday-queue))

(defun cashpw-fc--intraday-enqueue (position)
  "Enqueue POSITION in `cashpw-fc--intraday-queue', deduplicating by card+pos."
  (let ((key (cashpw-fc--position-key position)))
    (setq cashpw-fc--intraday-queue
          (append
           (cl-remove-if
            (lambda (other) (string= (cashpw-fc--position-key other) key))
            cashpw-fc--intraday-queue)
           (list position)))))

(defun cashpw-fc--intraday-pick-earliest (queue cutoff)
  "Return (PICKED . REMAINING) from QUEUE for items with `:due' <= CUTOFF.
Returns (nil . QUEUE) when no waiting position qualifies."
  (let ((best nil))
    (dolist (pos queue)
      (let ((due (oref pos due)))
        (when (and due
                   (not (time-less-p cutoff due))
                   (or (null best)
                       (time-less-p due (oref best due))))
          (setq best pos))))
    (if best
        (cons best (delq best (copy-sequence queue)))
      (cons nil queue))))

(defun cashpw-fc--intraday-dequeue (next-main-fn queue now learn-ahead-seconds)
  "Pick next position using NEXT-MAIN-FN, QUEUE, NOW, and LEARN-AHEAD-SECONDS.
Returns (POSITION . NEW-QUEUE):
1. Serve earliest item in QUEUE whose `:due' <= NOW.
2. Else call NEXT-MAIN-FN; if non-nil, return it leaving QUEUE intact.
3. Else serve earliest item in QUEUE whose `:due' <= NOW + LEARN-AHEAD-SECONDS.
4. Else return (nil . QUEUE)."
  (let ((due-now (cashpw-fc--intraday-pick-earliest queue now)))
    (if (car due-now)
        due-now
      (let ((main-pos (funcall next-main-fn)))
        (if main-pos
            (cons main-pos queue)
          (if (and queue (> learn-ahead-seconds 0))
              (cashpw-fc--intraday-pick-earliest
               queue (time-add now learn-ahead-seconds))
            (cons nil queue)))))))

(defun cashpw-fc--scheduler-next-position-around (orig-fn scheduler)
  "Integrate `cashpw-fc--intraday-queue' with `org-fc-scheduler-next-position'."
  (if (not (bound-and-true-p org-fc-review--session))
      (funcall orig-fn scheduler)
    (let ((res (cashpw-fc--intraday-dequeue
                (lambda () (funcall orig-fn scheduler))
                cashpw-fc--intraday-queue
                (current-time)
                cashpw-fc-learn-ahead-seconds)))
      (setq cashpw-fc--intraday-queue (cdr res))
      (car res))))

(defun cashpw-fc--scheduler-remove-siblings-after (_scheduler position)
  "Remove siblings of POSITION from `cashpw-fc--intraday-queue' on suspend."
  (when cashpw-fc--intraday-queue
    (let ((id (oref (oref position card) id)))
      (setq cashpw-fc--intraday-queue
            (cl-remove-if
             (lambda (other) (string= (oref (oref other card) id) id))
             cashpw-fc--intraday-queue)))))

(defun cashpw-fc--update-review-data-around (orig-fn algo position rating delta)
  "Fix FSRS-6 phantom logging, refresh POSITION, and queue intra-day steps."
  (if (not (cl-typep algo 'org-fc-algo-fsrs6))
      (funcall orig-fn algo position rating delta)
    (let* ((name (oref position name))
           (review-data (org-fc-review-data-parse (org-fc-algo-headers algo)))
           (current (org-fc-review-data-get-row review-data name)))
      (unless current
        (error "No review data row found for this position"))
      (let* ((was-new (or (cashpw-fc-position-new-p position)
                          (member (plist-get current 'last-review) '(nil "nil" ""))))
             ;; Compute next state BEFORE writing to buffer or appending TSV row
             ;; so Python CLI errors never leave phantom rows in org-fc-reviews.tsv.
             (next (org-fc-algo-next-review-data algo current rating)))
        (org-fc-review-data-update-row review-data name next)
        (org-fc-review-data-write review-data)
        (org-fc-algo-log-review algo position current rating delta)
        (cashpw-fc--update-position-from-fsrs-plist position next)
        (when was-new
          (cashpw-fc--record-new-position-rated position))
        (when (memq (plist-get (oref position data) :state) '(1 3))
          (cashpw-fc--intraday-enqueue position))))))

;;; Staggered Initial FSRS-6 Position Due Dates

(defun cashpw-fc--initial-review-data-around (orig-fn algo name)
  "Stagger initial FSRS-6 due dates using `cashpw-fc-review-position-interval'."
  (if (not (cl-typep algo 'org-fc-algo-fsrs6))
      (funcall orig-fn algo name)
    (let ((offset (cond
                   ((string= name "back") cashpw-fc-review-position-interval)
                   ((string-match-p "\\`[0-9]+\\'" name)
                    (* (string-to-number name) cashpw-fc-review-position-interval))
                   (t 0))))
      (cl-list* 'position name
                (org-fc-algo-fsrs6--cli-wrap-json
                 nil
                 (list "initial" "--now" (org-fc-timestamp-in offset)))))))

;;; Fork 3 & Review UX: Leech Classification, Front Link, LaTeX, Sync

(defun cashpw-fc-leech-p (position)
  "Return non-nil if POSITION meets the FSRS-6 leech thresholds."
  (let* ((data (oref position data))
         (diff (plist-get data :difficulty))
         (stab (plist-get data :stability)))
    (and (numberp diff)
         (numberp stab)
         (>= diff cashpw-fc-leech-difficulty-threshold)
         (< stab cashpw-fc-leech-stability-threshold))))

(defun cashpw-fc--find-front-media-link (&optional extensions)
  "Find first front `file:' or `attachment:' link matching EXTENSIONS.
Searches strictly before any subheading; EXTENSIONS defaults to
`(\"mp4\" \"mkv\")'.  Returns link start point or nil."
  (let ((exts (or extensions '("mp4" "mkv")))
        (found nil))
    (save-excursion
      (org-fc-goto-entry-heading)
      (let* ((subtree-end (save-excursion (org-end-of-subtree t t) (point)))
             (bound (save-excursion
                      (forward-line 1)
                      (if (re-search-forward org-heading-regexp subtree-end t)
                          (line-beginning-position)
                        subtree-end))))
        (while (and (not found)
                    (re-search-forward "\\[\\[\\(?:file\\|attachment\\):" bound t))
          (let* ((link-pos (match-beginning 0))
                 (el (save-excursion
                       (goto-char link-pos)
                       (org-element-context)))
                 (path (and (eq (org-element-type el) 'link)
                            (org-element-property :path el)))
                 (ext (and (stringp path)
                           (downcase (or (file-name-extension path) "")))))
            (when (member ext exts)
              (setq found link-pos))))))
    found))

(defun cashpw-fc-open-front-link ()
  "Open the first video link in the front body (strictly before `*** Back')."
  (when-let* ((session (bound-and-true-p org-fc-review--session))
              (pos (oref session current-item))
              (card (oref pos card)))
    (when (and (eq (oref card type) 'double)
               (stringp (oref pos name))
               (string= "front" (oref pos name)))
      (when-let* ((link-pos (cashpw-fc--find-front-media-link)))
        (save-excursion
          (goto-char link-pos)
          (org-open-at-point))))))

(defun cashpw-fc--save-latex-options ()
  "Save Org LaTeX preview options and apply review `:scale' and `:zoom'."
  (when-let* ((var (cond
                    ((boundp 'org-latex-preview-appearance-options)
                     'org-latex-preview-appearance-options)
                    ((boundp 'org-format-latex-options)
                     'org-format-latex-options))))
    (unless cashpw-fc--saved-latex-options
      (setq cashpw-fc--saved-latex-options
            (cons var (copy-sequence (symbol-value var)))))
    (let ((opts (plist-put (copy-sequence (symbol-value var))
                           :scale cashpw-fc-review-latex-scale)))
      (when (eq var 'org-latex-preview-appearance-options)
        (setq opts (plist-put opts :zoom cashpw-fc-review-latex-zoom)))
      (set var opts))))

(defun cashpw-fc--restore-latex-options ()
  "Restore Org LaTeX preview options saved by `cashpw-fc--save-latex-options'."
  (when cashpw-fc--saved-latex-options
    (set (car cashpw-fc--saved-latex-options)
         (cdr cashpw-fc--saved-latex-options))
    (setq cashpw-fc--saved-latex-options nil)))

(defun cashpw-fc-revert-unmodified-note-buffers ()
  "Revert unmodified note buffers under `org-fc-directories' changed on disk.
Skips modified buffers, buffers without files, and missing files.
Returns the list of reverted buffers."
  (let ((fc-dirs (delq nil
                       (mapcar (lambda (dir)
                                 (when (and (stringp dir) (file-directory-p dir))
                                   (file-name-as-directory (file-truename dir))))
                               org-fc-directories)))
        (reverted nil))
    (when fc-dirs
      (dolist (buf (buffer-list))
        (when (buffer-live-p buf)
          (let ((file (buffer-file-name buf)))
            (when (and file
                       (equal (file-name-extension file) "org")
                       (not (buffer-modified-p buf))
                       (file-exists-p file)
                       (not (verify-visited-file-modtime buf))
                       (let ((true-file (file-truename file)))
                         (cl-some (lambda (dir) (string-prefix-p dir true-file))
                                  fc-dirs)))
              (with-current-buffer buf
                (revert-buffer :ignore-auto :noconfirm :preserve-modes))
              (push buf reverted))))))
    (nreverse reverted)))

(defun cashpw-fc-capture-goto-flashcards-heading ()
  "Jump to top-level `Flashcards' heading, creating it with `:noexport:'."
  (goto-char (point-min))
  (let ((re (concat "^\\*[ \t]+"
                    "\\(?:" org-todo-regexp "[ \t]+\\)?"
                    "\\(?:\\[#[A-Z0-9]\\][ \t]+\\)?"
                    "Flashcards"
                    "\\(?:[ \t]+:[[:alnum:]_@#%:]+:\\)?[ \t]*$")))
    (if (re-search-forward re nil t)
        (beginning-of-line)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert "* Flashcards :noexport:\n")
      (forward-line -1))))

;;; Review Hooks & Keymaps

(defun cashpw-fc--before-review ()
  "Prepare environment and state before starting an `org-fc' review session."
  (setq cashpw-fc--intraday-queue nil)
  (cashpw-fc-revert-unmodified-note-buffers)
  (cashpw-fc--save-latex-options)
  (ignore-errors
    (when (fboundp 'doom/reset-font-size)
      (doom/reset-font-size)))
  (ignore-errors
    (when (fboundp 'doom/increase-font-size)
      (doom/increase-font-size 2))))

(defun cashpw-fc--after-review ()
  "Restore environment and clear session state after an `org-fc' review session."
  (setq cashpw-fc--intraday-queue nil)
  (cashpw-fc--restore-latex-options)
  (ignore-errors
    (when (fboundp 'doom/reset-font-size)
      (doom/reset-font-size))))

(defun cashpw-fc--after-flip ()
  "Open folds recursively when flipping a flashcard under Evil."
  (when (fboundp 'evil-open-fold-rec)
    (evil-open-fold-rec)))

(defun cashpw-fc-setup-review-keymaps ()
  "Mutate `org-fc-review-{flip,rate}-mode-map' in place and sync Evil bindings."
  (let ((common '(("s" . org-fc-review-skip-card)
                  ("S" . org-fc-review-suspend-card)
                  ("e" . org-fc-review-edit)
                  ("q" . org-fc-review-quit))))
    (dolist (spec `((org-fc-review-flip-mode
                     ,org-fc-review-flip-mode-map
                     (("n" . org-fc-review-flip) ,@common))
                    (org-fc-review-rate-mode
                     ,org-fc-review-rate-mode-map
                     (("0" . org-fc-review-rate-again)
                      ("1" . org-fc-review-rate-hard)
                      ("2" . org-fc-review-rate-good)
                      ("3" . org-fc-review-rate-easy)
                      ,@common))))
      (pcase-let ((`(,mode ,keymap ,bindings) spec))
        (setcdr keymap nil)
        (dolist (pair bindings)
          (define-key keymap (kbd (car pair)) (cdr pair)))
        (when (fboundp 'evil-define-minor-mode-key)
          (apply #'evil-define-minor-mode-key
                 '(normal insert emacs) mode
                 (cl-mapcan (lambda (pair)
                              (list (kbd (car pair)) (cdr pair)))
                            bindings)))))))

;;; Entry Point

(defun cashpw-fc-setup ()
  "Install all `cashpw-fc' indexing, FSRS-6 scheduling, keymap, and UX wiring."
  ;; Fork 1: incremental Python indexer, pure-Elisp TSV stats/history, no bytecode.
  (setq org-fc-index-function #'cashpw-fc-index)
  (advice-add 'org-fc-algo-constructor :filter-return #'cashpw-fc--strip-obsolete-algo-nil-arg)
  (advice-add 'org-fc-algo-fsrs6--cli-wrap-json :around #'cashpw-fc--cli-wrap-json-no-bytecode)
  (advice-add 'org-fc-algo-fsrs6-review-stats :override #'cashpw-fc-algo-fsrs6-review-stats)
  (advice-add 'org-fc-algo-sm2-review-stats :override #'cashpw-fc-algo-sm2-review-stats)
  (advice-add 'org-fc-algo-review-history :override #'cashpw-fc-algo-review-history)
  (advice-add 'org-fc-algo-update-review-data :around #'cashpw-fc--update-review-data-around)
  (advice-add 'org-fc-algo-initial-review-data :around #'cashpw-fc--initial-review-data-around)

  ;; Fork 2: FSRS-6 defaults, ordered filter pipeline, and intra-day waiting queue.
  (setq org-fc-default-algo 'fsrs6
        org-fc-bury-siblings t
        org-fc-shuffle-positions nil
        org-fc-append-failed-cards nil
        org-fc-algo-fsrs6-desired-retention 0.85
        org-fc-algo-fsrs6-learning-steps '(600)
        org-fc-algo-fsrs6-relearning-steps '(600)
        org-fc-algo-fsrs6-parameters cashpw-fc-fsrs6-parameters
        org-fc-review-card-filters
        (list #'org-fc-index-filter-due
              #'cashpw-fc-filter-bury-siblings-best-r
              #'cashpw-fc-filter-sort-desc-r
              #'cashpw-fc-filter-per-file-cap
              #'cashpw-fc-filter-tag-limits
              #'cashpw-fc-filter-limit-new
              #'cashpw-fc-filter-session-cap))

  (advice-add 'org-fc-scheduler-next-position :around #'cashpw-fc--scheduler-next-position-around)
  (advice-add 'org-fc-scheduler-remove-siblings :after #'cashpw-fc--scheduler-remove-siblings-after)

  ;; Fork 3 & UX: keymaps, hooks, and front-only video opener.
  (cashpw-fc-setup-review-keymaps)
  (add-hook 'org-fc-before-review-hook #'cashpw-fc--before-review)
  (add-hook 'org-fc-after-review-hook #'cashpw-fc--after-review)
  (add-hook 'org-fc-after-setup-hook #'cashpw-fc-open-front-link)
  (add-hook 'org-fc-after-flip-hook #'cashpw-fc--after-flip))

(provide 'cashpw-fc)
;;; cashpw-fc.el ends here
