;;; cashpw-fc-test.el --- Tests for cashpw-fc.el -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic offline ERT suite for `cashpw-fc' and `cashpw-fc-index.py'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-fc-keymap-hint)
(require 'cashpw-fc)

;;; Fixture Helpers

(defmacro cashpw-fc-test--with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory and delete it after BODY."
  (declare (indent 1))
  `(let ((,var (make-temp-file "cashpw-fc-test-" t)))
     (unwind-protect
         (progn ,@body)
       (when (file-directory-p ,var)
         (delete-directory ,var t)))))

(defun cashpw-fc-test--write-file (path content)
  "Write CONTENT to PATH, creating parent directories as needed."
  (make-directory (file-name-directory path) t)
  (with-temp-file path
    (insert content))
  path)

(defun cashpw-fc-test--make-position (card name &rest plist)
  "Create an `org-fc-position' on CARD with NAME and FSRS/SM2 data PLIST."
  (let ((data (append (list :position name) plist)))
    (org-fc-position
     :card card
     :name name
     :due (plist-get plist :due)
     :data data)))

(cl-defun cashpw-fc-test--make-card (&key (id "id-1")
                                          (title "Card")
                                          (path "/tmp/notes/a.org")
                                          (type 'double)
                                          (cloze-type nil)
                                          (suspended nil)
                                          (tags '("fc"))
                                          (positions-spec nil))
  "Create a synthetic `org-fc-card' with POSITIONS-SPEC list of (NAME . PLIST)."
  (let* ((file (org-fc-file :path path :title "File"))
         (card (org-fc-card
                :file file
                :id id
                :title title
                :algo (org-fc-algo-fsrs6)
                :type type
                :cloze-type cloze-type
                :created (cashpw-fc--parse-iso8601 "2025-01-01T00:00:00Z")
                :suspended suspended
                :tags tags)))
    (oset card positions
          (mapcar (lambda (spec)
                    (apply #'cashpw-fc-test--make-position
                           card (car spec) (cdr spec)))
                  positions-spec))
    card))

(defun cashpw-fc-test--python3 ()
  "Resolve Python 3 executable for indexer tests."
  (or (getenv "CASHPW_FC_PYTHON")
      (executable-find "python3")
      "python3"))

;;; 1. Fork 1: Python Incremental Indexer

(ert-deftest cashpw-fc-test-indexer-parity-and-cache ()
  "Verify Python indexer parses Org cards, skips dotfiles, follows symlinks, and caches incrementally."
  (cashpw-fc-test--with-temp-dir root
    (let* ((notes (expand-file-name "notes" root))
           (outside (expand-file-name "outside" root))
           (cache-file (expand-file-name "cache.json" root))
           (cashpw-fc-python-executable (cashpw-fc-test--python3))
           (cashpw-fc-index-cache-file cache-file)
           (f1 (expand-file-name "alpha.org" notes))
           (f2 (expand-file-name "beta.org" notes))
           (f-empty (expand-file-name "plain.org" notes))
           (f-hidden (expand-file-name ".hidden.org" notes))
           (f-hdir (expand-file-name ".secret/card.org" notes))
           (f-sym-target (expand-file-name "linked.org" outside))
           (f-sym (expand-file-name "linked.org" notes)))
      (cashpw-fc-test--write-file
       f1
       (concat "#+title: Alpha Note\n"
               "#+filetags: :concept:\n"
               "#+FILETAGS: :math:\n\n"
               "* Flashcards :noexport:\n"
               "** Card One :fc:asl:\n"
               ":PROPERTIES:\n"
               ":ID: c1\n"
               ":FC_CREATED: 2025-01-01T00:00:00Z\n"
               ":FC_TYPE: double\n"
               ":FC_ALGO: fsrs6\n"
               ":END:\n"
               ":REVIEW_DATA:\n"
               "| position | state | step | stability | difficulty | due | last-review |\n"
               "|----------+-------+------+-----------+------------+-----+-------------|\n"
               "| front | 2 | nil | 10.500000 | 5.250000 | 2026-01-10T00:00:00Z | 2026-01-01T00:00:00Z |\n"
               "| back | 1 | 0 | nil | nil | 2026-01-02T00:00:00Z | nil |\n"
               ":END:\n\n"
               "** Cloze Suspended :fc:suspended:\n"
               ":PROPERTIES:\n"
               ":ID: c2\n"
               ":FC_CREATED: 2025-02-01T00:00:00Z\n"
               ":FC_TYPE: cloze\n"
               ":FC_CLOZE_TYPE: enumeration\n"
               ":FC_ALGO: fsrs6\n"
               ":END:\n"
               ":REVIEW_DATA:\n"
               "| position | state | step | stability | difficulty | due | last-review |\n"
               "|----------+-------+------+-----------+------------+-----+-------------|\n"
               "| 0 | 2 | nil | 50.000000 | 4.000000 | 2027-01-01T00:00:00Z | 2026-01-01T00:00:00Z |\n"
               ":END:\n"))
      (cashpw-fc-test--write-file
       f2
       (concat "#+title: Beta SM2\n\n"
               "* Legacy :fc:\n"
               ":PROPERTIES:\n"
               ":ID: c3\n"
               ":FC_CREATED: 2022-05-01T00:00:00Z\n"
               ":FC_TYPE: normal\n"
               ":END:\n"
               ":REVIEW_DATA:\n"
               "| position | ease | box | interval | due |\n"
               "|----------+------+-----+----------+-----|\n"
               "| front | 2.50 | 2 | 6.00 | 2026-01-05T00:00:00Z |\n"
               ":END:\n"))
      (cashpw-fc-test--write-file f-empty "#+title: Plain note\nNo flashcards here.\n")
      (cashpw-fc-test--write-file
       f-hidden
       "* Hidden :fc:\n:PROPERTIES:\n:ID: hid1\n:FC_CREATED: 2025-01-01T00:00:00Z\n:FC_TYPE: normal\n:END:\n:REVIEW_DATA:\n| position | due |\n|---+---|\n| front | 2026-01-01T00:00:00Z |\n:END:\n")
      (cashpw-fc-test--write-file
       f-hdir
       "* Hidden Dir :fc:\n:PROPERTIES:\n:ID: hid2\n:FC_CREATED: 2025-01-01T00:00:00Z\n:FC_TYPE: normal\n:END:\n:REVIEW_DATA:\n| position | due |\n|---+---|\n| front | 2026-01-01T00:00:00Z |\n:END:\n")
      (cashpw-fc-test--write-file
       f-sym-target
       "* Linked :fc:\n:PROPERTIES:\n:ID: c4\n:FC_CREATED: 2025-03-01T00:00:00Z\n:FC_TYPE: normal\n:FC_ALGO: fsrs6\n:END:\n:REVIEW_DATA:\n| position | state | step | stability | difficulty | due | last-review |\n|----------+-------+------+-----------+------------+-----+-------------|\n| front | 2 | nil | 20.0 | 5.0 | 2026-01-03T00:00:00Z | 2025-12-20T00:00:00Z |\n:END:\n")
      (make-symbolic-link f-sym-target f-sym)

      ;; Cold index.
      (let* ((files (cashpw-fc-index (list notes)))
             (cards (org-fc-index-flatten-file files))
             (ids (sort (mapcar (lambda (c) (oref c id)) cards) #'string<)))
        (should (file-exists-p cache-file))
        (should (= (length files) 3))
        (should (equal ids '("c1" "c2" "c3" "c4")))
        (let ((c1 (cl-find "c1" cards :key (lambda (c) (oref c id)) :test #'string=))
              (c2 (cl-find "c2" cards :key (lambda (c) (oref c id)) :test #'string=))
              (c3 (cl-find "c3" cards :key (lambda (c) (oref c id)) :test #'string=)))
          (should (string= (oref (oref c1 file) title) "Alpha Note"))
          (should (eq (oref c1 type) 'double))
          (should (cl-typep (oref c1 algo) 'org-fc-algo-fsrs6))
          (should (member "concept" (oref c1 tags)))
          (should (member "math" (oref c1 tags)))
          (should (member "noexport" (oref c1 tags)))
          (should (member "asl" (oref c1 tags)))
          (should (= (length (oref c1 positions)) 2))
          (should (eq (oref c2 cloze-type) 'enumeration))
          (should (oref c2 suspended))
          (should (cl-typep (oref c3 algo) 'org-fc-algo-sm2))))

      ;; Warm cache hit with filter predicate.
      (let* ((files (cashpw-fc-index
                     (list notes)
                     (lambda (c) (member "asl" (oref c tags)))))
             (cards (org-fc-index-flatten-file files)))
        (should (= (length cards) 1))
        (should (string= (oref (car cards) id) "c1")))

      ;; Single-file ('buffer) index must not evict directory cache entries.
      (let ((buf-files (cashpw-fc-index (list f2))))
        (should (= (length buf-files) 1)))
      (let ((after-buf (org-fc-index-flatten-file (cashpw-fc-index (list notes)))))
        (should (= (length after-buf) 4)))

      ;; Deleting a file prunes it cleanly on next directory scan.
      (delete-file f-sym)
      (let* ((cards (org-fc-index-flatten-file (cashpw-fc-index (list notes))))
             (ids (sort (mapcar (lambda (c) (oref c id)) cards) #'string<)))
        (should (equal ids '("c1" "c2" "c3"))))

      ;; Empty directory returns nil cleanly (no error).
      (let ((empty-dir (expand-file-name "empty" root)))
        (make-directory empty-dir t)
        (should (null (cashpw-fc-index (list empty-dir))))))))

;;; 2. Fork 1: Pure-Elisp TSV Stats & History

(ert-deftest cashpw-fc-test-tsv-stats-and-history ()
  "Verify pure-Elisp TSV stats (FSRS-6 and SM-2) and review history match AWK semantics."
  (let ((now (cashpw-fc--parse-iso8601 "2026-12-24T12:00:00Z"))
        (tsv (concat
              ;; SM-2 box=-1 (excluded when min-box=0)
              "2022-10-03T16:18:37Z\t/a.org\tu1\tfront\t2.50\t-1\t0.00\teasy\t1.50\tsm2-v1\n"
              ;; SM-2 legacy 9-column row (included)
              "2023-05-01T10:00:00Z\t/a.org\tu1\tfront\t2.50\t2\t6.00\tgood\t3.00\n"
              ;; SM-2 recent day row
              "2026-12-24T10:00:00Z\t/a.org\tu2\tback\t2.40\t1\t1.00\thard\t4.00\tsm2-v1\n"
              ;; FSRS-6 older than 30d
              "2026-01-01T10:00:00Z\t/b.org\tu3\t0\t\t\t\tagain\t5.00\tfsrs6\n"
              ;; FSRS-6 within 30d (month)
              "2026-12-01T10:00:00Z\t/b.org\tu3\t0\t\t\t\thard\t6.00\tfsrs6\n"
              ;; FSRS-6 within 7d (week)
              "2026-12-20T10:00:00Z\t/b.org\tu3\t1\t\t\t\tgood\t7.00\tfsrs6\n"
              ;; FSRS-6 within 1d (day)
              "2026-12-24T11:00:00Z\t/b.org\tu3\t0\t\t\t\teasy\t2.00\tfsrs6\n")))
    (with-temp-buffer
      (insert tsv)
      (let ((fsrs (cashpw-fc--parse-review-stats-buffer 'fsrs6 nil now))
            (sm2  (cashpw-fc--parse-review-stats-buffer 'sm2 0 now)))
        (should (equal (plist-get fsrs :all)   '(:total 4 :again 1 :hard 1 :good 1 :easy 1)))
        (should (equal (plist-get fsrs :month) '(:total 3 :again 0 :hard 1 :good 1 :easy 1)))
        (should (equal (plist-get fsrs :week)  '(:total 2 :again 0 :hard 0 :good 1 :easy 1)))
        (should (equal (plist-get fsrs :day)   '(:total 1 :again 0 :hard 0 :good 0 :easy 1)))
        (should (equal (plist-get sm2 :all)    '(:total 2 :again 0 :hard 1 :good 1 :easy 0)))
        (should (equal (plist-get sm2 :day)    '(:total 1 :again 0 :hard 1 :good 0 :easy 0))))
      ;; History filtering: exact card + pos, and wildcard "any".
      (let ((h-pos (cashpw-fc--parse-review-history-buffer "u3" "0"))
            (h-card (cashpw-fc--parse-review-history-buffer "u3" "any"))
            (h-all (cashpw-fc--parse-review-history-buffer nil nil)))
        (should (= (length h-pos) 3))
        (should (equal (car h-pos)
                       '(:date "2026-01-01T10:00:00Z" :card_id "u3"
                         :position_name "0" :rating "again")))
        (should (= (length h-card) 4))
        (should (= (length h-all) 7))))))

;;; 3. Fork 1 & 2: Phantom-Log Fix, In-Memory Refresh, and Intra-Day Enqueue

(ert-deftest cashpw-fc-test-phantom-log-order-and-refresh ()
  "Verify next-review-data runs before TSV logging, refreshes position, and queues steps."
  (let* ((algo (org-fc-algo-fsrs6))
         (card (cashpw-fc-test--make-card
                :id "card-p"
                :positions-spec
                `(("front" :state 1 :step 0 :stability nil :difficulty nil
                           :due ,(cashpw-fc--parse-iso8601 "2026-12-24T08:00:00Z")
                           :last-review nil))))
         (pos (car (oref card positions)))
         (events nil)
         (cashpw-fc--intraday-queue nil)
         (cashpw-fc--new-seen-keys nil)
         (cashpw-fc--new-reset-day (1+ (time-to-days (current-time)))))
    (with-temp-buffer
      (org-mode)
      (insert (concat "* Card :fc:\n"
                      ":PROPERTIES:\n:ID: card-p\n:FC_ALGO: fsrs6\n:END:\n"
                      ":REVIEW_DATA:\n"
                      "| position | state | step | stability | difficulty | due | last-review |\n"
                      "|----------+-------+------+-----------+------------+-----+-------------|\n"
                      "| front | 1 | 0 | nil | nil | 2026-12-24T08:00:00Z | nil |\n"
                      ":END:\n"))
      (goto-char (point-min))
      ;; Case 1: CLI error aborts BEFORE logging or mutating state.
      (cl-letf (((symbol-function 'org-fc-algo-next-review-data)
                 (lambda (&rest _) (error "simulated python failure")))
                ((symbol-function 'org-fc-algo-log-review)
                 (lambda (&rest _) (push 'logged events)))
                ((symbol-function 'cashpw-fc--save-new-persist-state) #'ignore))
        (should-error
         (cashpw-fc--update-review-data-around #'ignore algo pos 'good 3.5))
        (should (null events))
        (should (null cashpw-fc--new-seen-keys))
        (should (null cashpw-fc--intraday-queue)))

      ;; Case 2: Success writes drawer before logging, refreshes position, records new once,
      ;; and enqueues state=1 (Learning).
      (cl-letf (((symbol-function 'org-fc-algo-next-review-data)
                 (lambda (&rest _)
                   (push 'computed events)
                   (list 'state "1" 'step "0" 'stability "0.212000" 'difficulty "6.413300"
                         'due "2026-12-24T08:15:00Z" 'last-review "2026-12-24T08:00:00Z")))
                ((symbol-function 'org-fc-algo-log-review)
                 (lambda (&rest _) (push 'logged events)))
                ((symbol-function 'cashpw-fc--save-new-persist-state) #'ignore))
        (cashpw-fc--update-review-data-around #'ignore algo pos 'hard 4.0)
        (should (equal (nreverse events) '(computed logged)))
        (should (equal (plist-get (oref pos data) :state) 1))
        (should (= (plist-get (oref pos data) :stability) 0.212))
        (should (equal (oref pos due) (cashpw-fc--parse-iso8601 "2026-12-24T08:15:00Z")))
        (should (equal cashpw-fc--new-seen-keys '("card-p:front")))
        (should (equal cashpw-fc--intraday-queue (list pos)))))))

;;; 4. Fork 2: Retrievability & Scheduling Filter Pipeline

(ert-deftest cashpw-fc-test-retrievability ()
  "Verify FSRS-6 retrievability formula boundaries and precision."
  (should (< (abs (- (cashpw-fc-retrievability 0.0 10.0 0.1542) 1.0)) 1e-12))
  (should (< (abs (- (cashpw-fc-retrievability 10.0 10.0 0.1542) 0.9)) 1e-12))
  (should (< (abs (- (cashpw-fc-retrievability 25.0 25.0 0.2) 0.9)) 1e-12))
  (should-not (cashpw-fc-retrievability 10.0 nil 0.1542))
  (should-not (cashpw-fc-retrievability 10.0 0.0 0.1542))
  ;; Cross-check against py-fsrs: (1 + (0.9^(-1/0.1542)-1) * 30 / 10)^(-0.1542)
  (let* ((factor (- (expt 0.9 (/ -1.0 0.1542)) 1.0))
         (expected (expt (+ 1.0 (* factor 3.0)) -0.1542)))
    (should (< (abs (- (cashpw-fc-retrievability 30.0 10.0 0.1542) expected)) 1e-12))))

(ert-deftest cashpw-fc-test-bury-siblings-best-r ()
  "Verify highest-R sibling burying and single/enumeration cloze exemption."
  (let* ((now (cashpw-fc--parse-iso8601 "2026-12-24T00:00:00Z"))
         (t-10d (cashpw-fc--parse-iso8601 "2026-12-14T00:00:00Z"))
         (org-fc-algo-fsrs6-parameters cashpw-fc-fsrs6-parameters)
         (c-double (cashpw-fc-test--make-card
                    :id "d1" :type 'double
                    :positions-spec
                    `(("front" :stability 5.0 :due ,t-10d :last-review ,t-10d)
                      ("back"  :stability 50.0 :due ,t-10d :last-review ,t-10d))))
         (c-new-vs-rev (cashpw-fc-test--make-card
                        :id "d2" :type 'double
                        :positions-spec
                        `(("front" :stability nil :due ,t-10d :last-review nil)
                          ("back"  :stability 2.0 :due ,t-10d :last-review ,t-10d))))
         (c-enum (cashpw-fc-test--make-card
                  :id "e1" :type 'cloze :cloze-type 'enumeration
                  :positions-spec
                  `(("0" :stability 10.0 :due ,t-10d :last-review ,t-10d)
                    ("1" :stability 20.0 :due ,t-10d :last-review ,t-10d))))
         (c-del (cashpw-fc-test--make-card
                 :id "cl1" :type 'cloze :cloze-type 'deletion
                 :positions-spec
                 `(("0" :stability 4.0 :due ,t-10d :last-review ,t-10d)
                   ("1" :stability 40.0 :due ,t-10d :last-review ,t-10d)))))
    (let ((org-fc-bury-siblings t))
      (cashpw-fc-filter-bury-siblings-best-r
       (list c-double c-new-vs-rev c-enum c-del) now)
      (should (equal (mapcar (lambda (p) (oref p name)) (oref c-double positions)) '("back")))
      (should (equal (mapcar (lambda (p) (oref p name)) (oref c-new-vs-rev positions)) '("back")))
      (should (equal (mapcar (lambda (p) (oref p name)) (oref c-enum positions)) '("0" "1")))
      (should (equal (mapcar (lambda (p) (oref p name)) (oref c-del positions)) '("1"))))
    ;; When `org-fc-bury-siblings' is nil, keep all siblings.
    (let* ((org-fc-bury-siblings nil)
           (c-unburied (cashpw-fc-test--make-card
                        :id "u1" :type 'double
                        :positions-spec
                        `(("front" :stability 5.0 :due ,t-10d :last-review ,t-10d)
                          ("back"  :stability 50.0 :due ,t-10d :last-review ,t-10d)))))
      (cashpw-fc-filter-bury-siblings-best-r (list c-unburied) now)
      (should (= (length (oref c-unburied positions)) 2)))))

(ert-deftest cashpw-fc-test-sort-desc-r-caps-and-tags ()
  "Verify desc_R sort, per-file cap (incl. vocabulary.org), tag caps, and session cap."
  (let* ((now (cashpw-fc--parse-iso8601 "2026-12-24T00:00:00Z"))
         (t-10d (cashpw-fc--parse-iso8601 "2026-12-14T00:00:00Z"))
         (org-fc-algo-fsrs6-parameters cashpw-fc-fsrs6-parameters)
         (c-low (cashpw-fc-test--make-card
                 :id "low" :path "/tmp/notes/a.org"
                 :positions-spec `(("front" :stability 2.0 :due ,t-10d :last-review ,t-10d))))
         (c-high (cashpw-fc-test--make-card
                  :id "high" :path "/tmp/notes/b.org"
                  :positions-spec `(("front" :stability 100.0 :due ,t-10d :last-review ,t-10d))))
         (c-mid (cashpw-fc-test--make-card
                 :id "mid" :path "/tmp/notes/c.org"
                 :positions-spec `(("front" :stability 20.0 :due ,t-10d :last-review ,t-10d))))
         (c-new (cashpw-fc-test--make-card
                 :id "new" :path "/tmp/notes/d.org"
                 :positions-spec `(("front" :stability nil :due ,t-10d :last-review nil)))))
    ;; Descending R with new cards last.
    (let ((sorted (cashpw-fc-filter-sort-desc-r (list c-new c-low c-mid c-high) now)))
      (should (equal (mapcar (lambda (c) (oref c id)) sorted)
                     '("high" "mid" "low" "new"))))

    ;; Per-file cap applies uniformly to vocabulary.org (no unlimited exception).
    (let* ((cashpw-fc-max-per-file 4)
           (vocab-cards
            (cl-loop for i from 1 to 7
                     collect (cashpw-fc-test--make-card
                              :id (format "v%d" i)
                              :path "/tmp/notes/vocabulary.org"
                              :positions-spec `(("front" :stability 10.0 :due ,t-10d :last-review ,t-10d))))))
      (should (= (length (cashpw-fc-filter-per-file-cap vocab-cards)) 4)))

    ;; Tag limits: multi-tagged card rejected by `implement' does not consume `asl' slot.
    (let* ((cashpw-fc-tag-limits '(("implement" . 1) ("asl" . 1)))
           (t1 (cashpw-fc-test--make-card :id "t1" :tags '("fc" "implement")))
           (t2 (cashpw-fc-test--make-card :id "t2" :tags '("fc" "implement" "asl")))
           (t3 (cashpw-fc-test--make-card :id "t3" :tags '("fc" "asl")))
           (kept (cashpw-fc-filter-tag-limits (list t1 t2 t3))))
      (should (equal (mapcar (lambda (c) (oref c id)) kept) '("t1" "t3"))))

    ;; Session cap: hard cap and -1 unlimited.
    (let ((cards (list c-high c-mid c-low c-new)))
      (let ((cashpw-fc-session-cap 2))
        (should (equal (mapcar (lambda (c) (oref c id))
                               (cashpw-fc-filter-session-cap cards))
                       '("high" "mid"))))
      (let ((cashpw-fc-session-cap -1))
        (should (= (length (cashpw-fc-filter-session-cap cards)) 4))))))

(ert-deftest cashpw-fc-test-limit-new-fixes ()
  "Verify skipped-day reset, zero clamping, explicit -1 unlimited, and deduped rate counting."
  (let* ((day1 (cashpw-fc--parse-iso8601 "2026-12-20T12:00:00Z"))
         (day6 (cashpw-fc--parse-iso8601 "2026-12-25T12:00:00Z"))
         (c-rev (cashpw-fc-test--make-card
                 :id "r1"
                 :positions-spec `(("front" :stability 10.0 :due ,day1 :last-review ,day1))))
         (c-n1 (cashpw-fc-test--make-card :id "n1" :positions-spec `(("front" :last-review nil))))
         (c-n2 (cashpw-fc-test--make-card :id "n2" :positions-spec `(("front" :last-review nil))))
         (c-n3 (cashpw-fc-test--make-card :id "n3" :positions-spec `(("front" :last-review nil))))
         (cashpw-fc--new-seen-keys nil)
         (cashpw-fc--new-reset-day nil)
         (cashpw-fc-review-new-limit-schedule 'day))
    (cl-letf (((symbol-function 'cashpw-fc--save-new-persist-state) #'ignore))
      ;; Default comeback limit 0 drops all new cards while keeping reviewed cards.
      (let ((cashpw-fc-review-new-limit 0))
        (should (equal (mapcar (lambda (c) (oref c id))
                               (cashpw-fc-filter-limit-new (list c-rev c-n1 c-n2) day1))
                       '("r1"))))
      ;; Recording same position twice dedupes and never double-counts.
      (let ((cashpw-fc-review-new-limit 2))
        (cashpw-fc--record-new-position-rated (car (oref c-n1 positions)) day1)
        (cashpw-fc--record-new-position-rated (car (oref c-n1 positions)) day1)
        (should (= (length cashpw-fc--new-seen-keys) 1))
        (should (= (cashpw-fc-remaining-new-cards day1) 1))
        ;; Even if seen exceeds limit (e.g. user lowers limit), remaining clamps at 0 (never -1!).
        (let ((cashpw-fc-review-new-limit 0))
          (should (= (cashpw-fc-remaining-new-cards day1) 0))
          (should (equal (mapcar (lambda (c) (oref c id))
                                 (cashpw-fc-filter-limit-new (list c-rev c-n1 c-n2) day1))
                         '("r1"))))
        ;; Skipping 5 days resets seen keys via (>= current-day reset-day).
        (should (= (cashpw-fc-remaining-new-cards day6) 2))
        (should (null cashpw-fc--new-seen-keys)))
      ;; Explicit -1 means unlimited.
      (let ((cashpw-fc-review-new-limit -1))
        (should (= (cashpw-fc-remaining-new-cards day6) -1))
        (should (= (length (cashpw-fc-filter-limit-new (list c-rev c-n1 c-n2 c-n3) day6)) 4))))))

(ert-deftest cashpw-fc-test-intraday-queue-and-learn-ahead ()
  "Verify step-aware intra-day queue priority, learn-ahead, and sibling removal."
  (let* ((t0 (cashpw-fc--parse-iso8601 "2026-12-24T10:00:00Z"))
         (t+5m (time-convert (time-add t0 300) 'list))
         (t+6m (time-convert (time-add t0 360) 'list))
         (t+10m (time-convert (time-add t0 600) 'list))
         (t+45m (time-convert (time-add t0 2700) 'list))
         (m1 (car (oref (cashpw-fc-test--make-card :id "m1" :positions-spec `(("front" :due ,t0))) positions)))
         (m2 (car (oref (cashpw-fc-test--make-card :id "m2" :positions-spec `(("front" :due ,t0))) positions)))
         (q-relearn (car (oref (cashpw-fc-test--make-card :id "q1" :positions-spec `(("front" :state 3 :due ,t+5m))) positions)))
         (q-learn (car (oref (cashpw-fc-test--make-card :id "q2" :positions-spec `(("front" :state 1 :due ,t+10m))) positions)))
         (q-far (car (oref (cashpw-fc-test--make-card :id "q3" :positions-spec `(("front" :state 1 :due ,t+45m))) positions)))
         (main (list m1 m2))
         (queue (list q-learn q-relearn q-far))
         (pop-main (lambda () (pop main))))
    ;; At t0: neither waiting item is due -> pops m1 from main.
    (let ((r1 (cashpw-fc--intraday-dequeue pop-main queue t0 1200)))
      (should (eq (car r1) m1))
      (setq queue (cdr r1)))
    ;; At t+6m: q-relearn (due t+5m) is due now -> interrupts main ahead of m2!
    (let ((r2 (cashpw-fc--intraday-dequeue pop-main queue t+6m 1200)))
      (should (eq (car r2) q-relearn))
      (setq queue (cdr r2)))
    ;; At t+6m again: q-learn (+10m) not due yet -> pops m2 from main.
    (let ((r3 (cashpw-fc--intraday-dequeue pop-main queue t+6m 1200)))
      (should (eq (car r3) m2))
      (setq queue (cdr r3)))
    ;; Main is now empty; q-learn (+10m) is within 20m learn-ahead -> served!
    (let ((r4 (cashpw-fc--intraday-dequeue pop-main queue t+6m 1200)))
      (should (eq (car r4) q-learn))
      (setq queue (cdr r4)))
    ;; Only q-far (+45m > t+6m + 20m) remains -> returns nil cleanly.
    (let ((r5 (cashpw-fc--intraday-dequeue pop-main queue t+6m 1200)))
      (should (null (car r5)))
      (should (equal (cdr r5) (list q-far))))
    ;; Suspending card removes siblings from waiting queue.
    (let ((cashpw-fc--intraday-queue (list q-far q-learn)))
      (cashpw-fc--scheduler-remove-siblings-after nil q-far)
      (should (equal cashpw-fc--intraday-queue (list q-learn))))))

;;; 5. Fork 3 & UX: Leech Predicate, Queue Count, Front Link, LaTeX, Sync, Keymaps, Capture

(ert-deftest cashpw-fc-test-leech-p-and-intraday-count ()
  "Verify FSRS-6 leech threshold boundaries and public intra-day queue counter."
  (let* ((c-leech (cashpw-fc-test--make-card
                   :id "l1"
                   :positions-spec '(("front" :difficulty 9.0 :stability 29.99))))
         (c-high-d (cashpw-fc-test--make-card
                    :id "l2"
                    :positions-spec '(("front" :difficulty 9.63 :stability 4.2))))
         (c-mature (cashpw-fc-test--make-card
                    :id "l3"
                    :positions-spec '(("front" :difficulty 9.63 :stability 30.0))))
         (c-ok (cashpw-fc-test--make-card
                :id "l4"
                :positions-spec '(("front" :difficulty 8.99 :stability 4.2))))
         (c-new (cashpw-fc-test--make-card
                 :id "l5"
                 :positions-spec '(("front" :difficulty nil :stability nil))))
         (c-no-stab (cashpw-fc-test--make-card
                     :id "l6"
                     :positions-spec '(("front" :difficulty 9.5 :stability nil))))
         (c-no-diff (cashpw-fc-test--make-card
                     :id "l7"
                     :positions-spec '(("front" :difficulty nil :stability 4.2)))))
    (should (cashpw-fc-leech-p (car (oref c-leech positions))))
    (should (cashpw-fc-leech-p (car (oref c-high-d positions))))
    (should-not (cashpw-fc-leech-p (car (oref c-mature positions))))
    (should-not (cashpw-fc-leech-p (car (oref c-ok positions))))
    (should-not (cashpw-fc-leech-p (car (oref c-new positions))))
    (should-not (cashpw-fc-leech-p (car (oref c-no-stab positions))))
    (should-not (cashpw-fc-leech-p (car (oref c-no-diff positions)))))
  (let ((cashpw-fc--intraday-queue nil))
    (should (= (cashpw-fc-intraday-queue-count) 0)))
  (let ((cashpw-fc--intraday-queue '(a b)))
    (should (= (cashpw-fc-intraday-queue-count) 2))))

(ert-deftest cashpw-fc-test-front-link-bounded-before-back ()
  "Verify front media link finder never crosses into `*** Back'."
  (with-temp-buffer
    (org-mode)
    (insert (concat "* Flashcards :noexport:\n"
                    "** Sign :fc:\n"
                    ":PROPERTIES:\n:ID: s1\n:FC_TYPE: double\n:END:\n"
                    "Front text with [[attachment:img.png]]\n\n"
                    "*** Back\n"
                    "[[attachment:answer.mp4][ASL]]\n"))
    (goto-char (point-min))
    (re-search-forward "^\\*\\* Sign")
    (beginning-of-line)
    (should-not (cashpw-fc--find-front-media-link)))
  (with-temp-buffer
    (org-mode)
    (insert (concat "* Flashcards :noexport:\n"
                    "** Sign :fc:\n"
                    ":PROPERTIES:\n:ID: s2\n:FC_TYPE: double\n:END:\n"
                    "[[attachment:prompt.mp4][ASL]]\n\n"
                    "*** Back\n"
                    "Hello\n"))
    (goto-char (point-min))
    (re-search-forward "^\\*\\* Sign")
    (beginning-of-line)
    (let ((pos (cashpw-fc--find-front-media-link)))
      (should pos)
      (goto-char pos)
      (should (looking-at-p "\\[\\[attachment:prompt\\.mp4\\]")))))

(ert-deftest cashpw-fc-test-latex-options-save-restore ()
  "Verify Org 10 LaTeX options apply review `:scale' and `:zoom' and restore."
  (let* ((orig '(:foreground auto :background "Transparent" :scale 2.0 :zoom 1.35 :page-width 0.6))
         (org-latex-preview-appearance-options (copy-sequence orig))
         (cashpw-fc--saved-latex-options nil)
         (cashpw-fc-review-latex-scale 2.0)
         (cashpw-fc-review-latex-zoom 1.6))
    (cashpw-fc--save-latex-options)
    (should (= (plist-get org-latex-preview-appearance-options :scale) 2.0))
    (should (= (plist-get org-latex-preview-appearance-options :zoom) 1.6))
    (should (= (plist-get org-latex-preview-appearance-options :page-width) 0.6))
    (cashpw-fc--restore-latex-options)
    (should (equal org-latex-preview-appearance-options orig))
    (should (null cashpw-fc--saved-latex-options))))

(ert-deftest cashpw-fc-test-revert-unmodified-note-buffers ()
  "Verify pre-review guard reverts unmodified changed `org-fc' buffers."
  (cashpw-fc-test--with-temp-dir root
    (let* ((fc-dir (expand-file-name "notes" root))
           (other-dir (expand-file-name "other" root))
           (f-clean (cashpw-fc-test--write-file (expand-file-name "clean.org" fc-dir) "v1\n"))
           (f-dirty (cashpw-fc-test--write-file (expand-file-name "dirty.org" fc-dir) "v1\n"))
           (f-other (cashpw-fc-test--write-file (expand-file-name "other.org" other-dir) "v1\n"))
           (org-fc-directories (list fc-dir))
           (b-clean (find-file-noselect f-clean))
           (b-dirty (find-file-noselect f-dirty))
           (b-other (find-file-noselect f-other)))
      (unwind-protect
          (progn
            (with-current-buffer b-dirty
              (goto-char (point-max))
              (insert "local unsaved edit\n"))
            ;; Mutate all three files on disk with a bumped mtime.
            (let ((future-time (time-add (current-time) 10)))
              (dolist (f (list f-clean f-dirty f-other))
                (cashpw-fc-test--write-file f "v2 from git pull\n")
                (set-file-times f future-time)))
            (let ((reverted (cashpw-fc-revert-unmodified-note-buffers)))
              (should (equal reverted (list b-clean)))
              (with-current-buffer b-clean
                (should (string= (buffer-string) "v2 from git pull\n")))
              (with-current-buffer b-dirty
                (should (buffer-modified-p))
                (should (string-match-p "local unsaved edit" (buffer-string))))
              (with-current-buffer b-other
                (should (string= (buffer-string) "v1\n")))))
        (dolist (b (list b-clean b-dirty b-other))
          (when (buffer-live-p b)
            (with-current-buffer b (set-buffer-modified-p nil))
            (kill-buffer b)))))))

(ert-deftest cashpw-fc-test-keymaps-in-place-and-capture-heading ()
  "Verify in-place keymap updates and Flashcards capture heading lookup."
  (let ((flip-before (cdr (assq 'org-fc-review-flip-mode minor-mode-map-alist)))
        (rate-before (cdr (assq 'org-fc-review-rate-mode minor-mode-map-alist))))
    (cashpw-fc-setup-review-keymaps)
    (should (eq org-fc-review-flip-mode-map flip-before))
    (should (eq org-fc-review-rate-mode-map rate-before))
    (should-not (lookup-key org-fc-review-flip-mode-map (kbd "p")))
    (should (string= (org-fc-keymap-hint org-fc-review-flip-mode-map)
                     "[n] flip [s] skip-card [S] suspend-card [e] edit [q] quit"))
    (should (string= (org-fc-keymap-hint org-fc-review-rate-mode-map)
                     "[0] rate-again [1] rate-hard [2] rate-good [3] rate-easy [s] skip-card [S] suspend-card [e] edit [q] quit")))

  ;; Capture target helper finds existing heading or creates `* Flashcards :noexport:'.
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Existing\n\n* Intro\nBody\n* TODO [#2] Flashcards :noexport:\n** Card\n")
    (cashpw-fc-capture-goto-flashcards-heading)
    (should (looking-at-p "^\\* TODO \\[#2\\] Flashcards :noexport:$")))
  (with-temp-buffer
    (org-mode)
    (insert "#+title: Fresh\n\n* Intro\nBody")
    (cashpw-fc-capture-goto-flashcards-heading)
    (should (looking-at-p "^\\* Flashcards :noexport:$"))
    (should (string-match-p "\n\\* Flashcards :noexport:\n\\'" (buffer-string)))))

(ert-deftest cashpw-fc-test-algo-constructor-strips-obsolete-nil ()
  "Verify algo constructor advice suppresses Emacs 30+ nil-arg messages."
  (let ((had-advice (advice-member-p #'cashpw-fc--strip-obsolete-algo-nil-arg
                                     'org-fc-algo-constructor))
        (messages nil))
    (unwind-protect
        (progn
          (advice-add 'org-fc-algo-constructor :filter-return
                      #'cashpw-fc--strip-obsolete-algo-nil-arg)
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (should (cl-typep (funcall (org-fc-algo-constructor 'fsrs6) ())
                              'org-fc-algo-fsrs6))
            (should (cl-typep (funcall (org-fc-algo-constructor 'sm2) ())
                              'org-fc-algo-sm2))
            (should (cl-typep (funcall (org-fc-algo-constructor 'fsrs6))
                              'org-fc-algo-fsrs6)))
          (should (null messages)))
      (unless had-advice
        (advice-remove 'org-fc-algo-constructor
                       #'cashpw-fc--strip-obsolete-algo-nil-arg)))))

(provide 'cashpw-fc-test)
;;; cashpw-fc-test.el ends here
