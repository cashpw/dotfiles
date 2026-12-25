;;; cashpw-blog-test.el --- Tests for cashpw-blog.el -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic offline ERT suite for `cashpw-blog'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'cashpw-blog)

;;; Fixture Helpers

(defun cashpw-blog-test--write-file (path content)
  "Write CONTENT to PATH, creating parent directories as needed."
  (make-directory (file-name-directory path) t)
  (with-temp-file path
    (insert content))
  path)

(defun cashpw-blog-test--read-file (path)
  "Return full string contents of PATH."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defmacro cashpw-blog-test--with-temp-dir (var &rest body)
  "Bind VAR to a fresh temporary directory, deleting it after BODY."
  (declare (indent 1))
  `(let ((,var (make-temp-file "cashpw-blog-test-" t)))
     (unwind-protect
         (progn ,@body)
       (when (file-directory-p ,var)
         (delete-directory ,var t)))))

(defun cashpw-blog-test--hash-to-sorted-alist (ht)
  "Convert hash-table HT into a key-sorted alist for parity comparisons."
  (let ((pairs nil))
    (maphash (lambda (k v) (push (cons k v) pairs)) ht)
    (sort pairs (lambda (a b) (string< (car a) (car b))))))

(defun cashpw-blog-test--index-snapshot (idx)
  "Return a deterministic comparable value for `cashpw-blog-index' IDX."
  (list :public-files (cashpw-blog-index-public-files idx)
        :id->loc (cashpw-blog-test--hash-to-sorted-alist
                  (cashpw-blog-index-id->loc idx))
        :ref->target (cashpw-blog-test--hash-to-sorted-alist
                      (cashpw-blog-index-ref->target idx))
        :backlinks (cashpw-blog-test--hash-to-sorted-alist
                    (cashpw-blog-index-backlinks idx))
        :private-ids (cashpw-blog-test--hash-to-sorted-alist
                      (cashpw-blog-index-private-ids idx))))

(defun cashpw-blog-test--build-rich-fixture (root)
  "Populate ROOT with notes, allowlist, bib, and image fixtures.
Returns plist with directory paths and known IDs."
  (let* ((notes-dir (expand-file-name "notes" root))
         (site-dir (expand-file-name "site" root))
         (allow-dir (expand-file-name "allow" root))
         (outside-dir (expand-file-name "outside" root))
         (id-alpha "11111111-1111-1111-1111-111111111111")
         (id-alpha-hd "11111111-1111-1111-1111-111111111112")
         (id-alpha-noexp "11111111-1111-1111-1111-111111111113")
         (id-alpha-fc "11111111-1111-1111-1111-111111111114")
         (id-beta "22222222-2222-2222-2222-222222222222")
         (id-priv "33333333-3333-3333-3333-333333333333")
         (id-fake-pub "44444444-4444-4444-4444-444444444444")
         (id-symlink "55555555-5555-5555-5555-555555555555")
         (id-trans-ok "66666666-6666-6666-6666-666666666666")
         (id-trans-sym "77777777-7777-7777-7777-777777777777"))
    (make-directory (expand-file-name "content/posts" site-dir) t)
    ;; Minimal bibliography for CSL tests.
    (cashpw-blog-test--write-file
     (expand-file-name "bibliography.bib" notes-dir)
     "@article{AlphaKey,\n  author = {Doe, Jane},\n  title = {Alpha Paper},\n  year = {2024}\n}\n\n@article{BetaKey,\n  author = {Smith, John},\n  title = {Beta Paper},\n  year = {2025}\n}\n\n@article{ExternalKey,\n  author = {Roe, Alex},\n  title = {External Study},\n  year = {2023}\n}\n")
    ;; Attachment PNG for alpha.org (minimal valid 1x1 PNG header bytes).
    (cashpw-blog-test--write-file
     (expand-file-name "attachments/11/111111-1111-1111-1111-111111111111/pic.png"
                       notes-dir)
     "\211PNG\r\n\032\n")
    ;; Public note alpha.org: duplicate/uppercase FILETAGS, malformed ROAM_REFS,
    ;; exported subheading ID, inherited :noexport: ID (no FC_ALGO), FC_ALGO ID,
    ;; image via :DIR:, epigraph, nested quote2/quote3, prompt, verbatim+footnote.
    (cashpw-blog-test--write-file
     (expand-file-name "alpha.org" notes-dir)
     (concat
      ":PROPERTIES:\n"
      ":ID:       " id-alpha "\n"
      ":LAST_MODIFIED: [2026-09-01 Tue 05:18]\n"
      ":DIR:      attachments/11/111111-1111-1111-1111-111111111111\n"
      ":ROAM_REFS: @AlphaKey] [cite:@AltAlpha] \"@QuotedRef\" \"[cite:@QuotedCite]\" https://example.com/@ignored/user\n"
      ":END:\n"
      "#+title: Alpha note\n"
      "#+hugo_custom_front_matter: :slug \"" id-alpha "\"\n"
      "#+author: Cash Prokop-Weaver\n"
      "#+date: [2026-01-10 Sat 10:00]\n"
      "#+filetags: :concept:hastodo:has_gallery:meta:\n"
      "#+FILETAGS: :PUBLIC:project:\n\n"
      "Verbatim =HAHA HUGOSHORTCODE2s0 HBHB=[fn:1] which works[fn:2].\n"
      "Inline[fn::inline side] and named[fn:nm:named side] notes.\n"
      "Link to [[id:" id-beta "][Beta]], private [[id:" id-priv "][Secret]], "
      "unknown [[id:99999999-9999-9999-9999-999999999999][Missing]], "
      "roam [[roam:SomeNode][Roam Text]], "
      "private file [[file:private.org][Priv File]], "
      "public file [[file:beta.org][Pub File]].\n"
      "Cite self [cite:@AlphaKey], public [cite:@BetaKey], external [cite:@ExternalKey].\n\n"
      "#+begin_src org\n"
      "Literal [cite:@BetaKey] inside src block stays untouched.\n"
      "#+end_src\n\n"
      "#+begin_epigraph :author \"Princess Irulan\" :cite Dune :detail p.1\n"
      "A beginning is a delicate time.\n"
      "#+end_epigraph\n\n"
      "#+begin_epigraph :author \"Only Author\"\n"
      "Partial epigraph.\n"
      "#+end_epigraph\n\n"
      "#+begin_epigraph\n"
      "Bare epigraph.\n"
      "#+end_epigraph\n\n"
      "#+begin_quote\n"
      "Level 1\n\n"
      "#+begin_quote2\n"
      "Level 2\n\n"
      "#+begin_quote3\n"
      "Level 3\n"
      "#+end_quote3\n"
      "#+end_quote2\n"
      "#+end_quote\n\n"
      "#+begin_prompt\n"
      "Follow these rules:\n\n"
      "1. First rule.\n"
      "2. Second rule.\n"
      "#+end_prompt\n\n"
      "#+attr_html: :class fullwidth\n"
      "#+caption: Demo picture\n"
      "[[file:pic.png]]\n\n"
      "* Exported Subheading\n"
      ":PROPERTIES:\n"
      ":ID:       " id-alpha-hd "\n"
      ":END:\n"
      "Subheading body.\n\n"
      "* Project Tasks :noexport:\n"
      "** Nested Hidden Task\n"
      ":PROPERTIES:\n"
      ":ID:       " id-alpha-noexp "\n"
      ":END:\n"
      "Hidden link [[id:" id-beta "][Should not create backlink]].\n\n"
      "* Cards\n"
      "** Card Parent\n"
      ":PROPERTIES:\n"
      ":FC_ALGO:  sm2\n"
      ":END:\n"
      "*** Nested Card Child\n"
      ":PROPERTIES:\n"
      ":ID:       " id-alpha-fc "\n"
      ":END:\n"
      "Card body.\n\n"
      "* Bibliography\n"
      "#+print_bibliography:\n\n"
      "* Footnotes\n\n"
      "[fn:1] Without spaces.\n\n"
      "[fn:2] Punctuation note.\n"))
    ;; Public note beta.org: links to alpha's subheading ID, date-only LAST_MODIFIED,
    ;; citations all rewritten or inside :noexport: so * Bibliography should be removed.
    (cashpw-blog-test--write-file
     (expand-file-name "beta.org" notes-dir)
     (concat
      ":PROPERTIES:\n"
      ":ID:       " id-beta "\n"
      ":LAST_MODIFIED: [2026-06-05 Fri]\n"
      ":ROAM_REFS: [cite:@BetaKey]\n"
      ":END:\n"
      "#+title: Beta note\n"
      "#+author: Cash Prokop-Weaver\n"
      "#+date: [2026-02-01 Sun 08:00]\n"
      "#+filetags: :public:concept:meta:\n\n"
      "Cross-file heading link: [[id:" id-alpha-hd "][Exported Subheading]].\n"
      "Public citation rewritten: [cite:@AlphaKey].\n\n"
      "* Flashcards :noexport:\n"
      "Citation only in noexport: [cite:@ExternalKey].\n\n"
      "* Bibliography\n"
      "#+print_bibliography:\n"))
    ;; Private note.
    (cashpw-blog-test--write-file
     (expand-file-name "private.org" notes-dir)
     (concat
      ":PROPERTIES:\n"
      ":ID:       " id-priv "\n"
      ":END:\n"
      "#+title: Secret private note\n"
      "#+filetags: :private:\n\n"
      "Secret body.\n"))
    ;; False-positive candidate: #+filetags: :public: ONLY inside src block.
    (cashpw-blog-test--write-file
     (expand-file-name "fake_public.org" notes-dir)
     (concat
      ":PROPERTIES:\n"
      ":ID:       " id-fake-pub "\n"
      ":END:\n"
      "#+title: Not actually public\n"
      "#+filetags: :private:\n\n"
      "#+begin_src org\n"
      "#+filetags: :public:\n"
      "#+end_src\n"))
    ;; External file symlinked into notes-dir (must be skipped!).
    (let ((sym-target (cashpw-blog-test--write-file
                       (expand-file-name "sym_note.org" outside-dir)
                       (concat ":PROPERTIES:\n:ID:       " id-symlink "\n:END:\n"
                               "#+title: Symlinked note\n#+filetags: :public:\n"))))
      (make-symbolic-link sym-target (expand-file-name "sym_note.org" notes-dir)))
    ;; Allowlisted transclusion file (with code-block :ID: that must be ignored)
    ;; plus a symlinked file in allow-dir (must be skipped!).
    (cashpw-blog-test--write-file
     (expand-file-name "config-demo.org" allow-dir)
     (concat
      "* Top\n"
      "*** Demo Heading\n"
      ":PROPERTIES:\n"
      ":ID:       " id-trans-ok "\n"
      ":END:\n"
      "Transcluded paragraph.\n\n"
      "**** Child Heading\n"
      "#+begin_src org\n"
      "* Not a real heading inside src\n"
      ":ID: %(org-id-new)\n"
      "#+end_src\n"
      "*** Sibling Heading\n"
      "Must not be included.\n"))
    (let ((sym-allow (cashpw-blog-test--write-file
                      (expand-file-name "secret-allow.org" outside-dir)
                      (concat "* Secret\n:PROPERTIES:\n:ID:       " id-trans-sym
                              "\n:END:\nSecret transclusion.\n"))))
      (make-symbolic-link sym-allow (expand-file-name "secret-allow.org" allow-dir)))
    (list :notes-dir notes-dir
          :site-dir site-dir
          :allow-dir allow-dir
          :id-alpha id-alpha
          :id-alpha-hd id-alpha-hd
          :id-alpha-noexp id-alpha-noexp
          :id-alpha-fc id-alpha-fc
          :id-beta id-beta
          :id-priv id-priv
          :id-fake-pub id-fake-pub
          :id-symlink id-symlink
          :id-trans-ok id-trans-ok
          :id-trans-sym id-trans-sym)))

;;; 1. Pure Scanner Tests (Variant B + Variant A2 Parity & Edge Cases)

(ert-deftest cashpw-blog-test-scanner-rg-and-a2-parity ()
  "Verify Variant B (`rg') and Variant A2 (pure Elisp) produce identical indexes."
  (cashpw-blog-test--with-temp-dir root
    (let* ((fx (cashpw-blog-test--build-rich-fixture root))
           (notes-dir (plist-get fx :notes-dir))
           (idx-rg (cashpw-blog-build-index notes-dir))
           (orig-executable-find (symbol-function 'executable-find))
           (idx-a2 (cl-letf (((symbol-function 'executable-find)
                              (lambda (cmd &rest args)
                                (unless (string= cmd "rg")
                                  (apply orig-executable-find cmd args)))))
                     (cashpw-blog-build-index notes-dir))))
      ;; Full 5-slot parity between rg and A2 fallback.
      (should (equal (cashpw-blog-test--index-snapshot idx-rg)
                     (cashpw-blog-test--index-snapshot idx-a2)))
      ;; Public files: only alpha.org and beta.org (no fake_public, no symlink).
      (should (equal (mapcar #'file-name-nondirectory
                             (cashpw-blog-index-public-files idx-rg))
                     '("alpha.org" "beta.org")))
      ;; id->loc: file IDs at pos 1, exported heading ID at * line, zero noexport/FC_ALGO.
      (let ((id->loc (cashpw-blog-index-id->loc idx-rg)))
        (should (= (cdr (gethash (plist-get fx :id-alpha) id->loc)) 1))
        (should (= (cdr (gethash (plist-get fx :id-beta) id->loc)) 1))
        (let ((hd-loc (gethash (plist-get fx :id-alpha-hd) id->loc)))
          (should hd-loc)
          (should (string= (file-name-nondirectory (car hd-loc)) "alpha.org"))
          (with-temp-buffer
            (insert-file-contents (car hd-loc))
            (goto-char (cdr hd-loc))
            (should (looking-at "^\\* Exported Subheading$"))))
        (should-not (gethash (plist-get fx :id-alpha-noexp) id->loc))
        (should-not (gethash (plist-get fx :id-alpha-fc) id->loc))
        (should-not (gethash (plist-get fx :id-priv) id->loc))
        (should-not (gethash (plist-get fx :id-fake-pub) id->loc))
        (should-not (gethash (plist-get fx :id-symlink) id->loc)))
      ;; private-ids: contains private note, rejected candidate, inherited noexport, FC_ALGO.
      (let ((priv (cashpw-blog-index-private-ids idx-rg)))
        (should (gethash (plist-get fx :id-priv) priv))
        (should (gethash (plist-get fx :id-fake-pub) priv))
        (should (gethash (plist-get fx :id-alpha-noexp) priv))
        (should (gethash (plist-get fx :id-alpha-fc) priv))
        (should-not (gethash (plist-get fx :id-alpha) priv))
        (should-not (gethash (plist-get fx :id-beta) priv))
        (should-not (gethash (plist-get fx :id-symlink) priv)))
      ;; Malformed multi-ref ROAM_REFS extracted cleanly; URL @ ignored.
      (let ((refs (cashpw-blog-index-ref->target idx-rg)))
        (should (equal (car (gethash "@AlphaKey" refs)) (plist-get fx :id-alpha)))
        (should (equal (car (gethash "@AltAlpha" refs)) (plist-get fx :id-alpha)))
        (should (equal (car (gethash "@QuotedRef" refs)) (plist-get fx :id-alpha)))
        (should (equal (car (gethash "@QuotedCite" refs)) (plist-get fx :id-alpha)))
        (should (equal (car (gethash "@BetaKey" refs)) (plist-get fx :id-beta)))
        (should-not (gethash "@ignored" refs)))
      ;; Backlinks: alpha links to beta, beta links to alpha's subheading ID -> alpha.
      (let ((bl (cashpw-blog-index-backlinks idx-rg)))
        (should (equal (gethash (plist-get fx :id-beta) bl)
                       (list (cons (plist-get fx :id-alpha) "Alpha note"))))
        (should (equal (gethash (plist-get fx :id-alpha) bl)
                       (list (cons (plist-get fx :id-beta) "Beta note"))))))))

(ert-deftest cashpw-blog-test-transclude-map-skips-symlinks-and-code-blocks ()
  "Verify allowlist scanner skips symlinks and `:ID:' inside code blocks."
  (cashpw-blog-test--with-temp-dir root
    (let* ((fx (cashpw-blog-test--build-rich-fixture root))
           (tmap (cashpw-blog--build-transclude-map (list (plist-get fx :allow-dir)))))
      (should (gethash (plist-get fx :id-trans-ok) tmap))
      (should-not (gethash (plist-get fx :id-trans-sym) tmap))
      (should-not (gethash "%(org-id-new)" tmap))
      (should (= (hash-table-count tmap) 1)))))

;;; 2. Derived `'cashpw-hugo' Backend Tests

(ert-deftest cashpw-blog-test-derived-backend-features ()
  "Verify sidenotes, epigraphs, quote2/3, prompt blocks, fail-closed links, citations, tags, lastmod, and :DIR: images."
  (cashpw-blog-test--with-temp-dir root
    (let* ((fx (cashpw-blog-test--build-rich-fixture root))
           (notes-dir (plist-get fx :notes-dir))
           (site-dir (plist-get fx :site-dir))
           (org-id-update-calls 0))
      (cl-letf (((symbol-function 'org-id-update-id-locations)
                 (lambda (&rest _) (cl-incf org-id-update-calls))))
        (let ((res (cashpw-blog-export-all
                    :notes-dir notes-dir
                    :site-dir site-dir
                    :transclude-allowlist (list (plist-get fx :allow-dir))
                    :verify-hugo nil)))
          (should (= (plist-get res :exported) 2))
          (should (= (plist-get res :changed) 2))
          (should (= org-id-update-calls 0))))
      (let ((alpha-md (cashpw-blog-test--read-file
                       (expand-file-name "content/posts/alpha.md" site-dir)))
            (beta-md (cashpw-blog-test--read-file
                      (expand-file-name "content/posts/beta.md" site-dir))))
        ;; 1. Front matter: lastmod full + date-only, stripped internal tags, zero categories.
        (should (string-match-p "^lastmod = 2026-09-01T05:18:00" alpha-md))
        (should (string-match-p "^tags = \\[\"project\"\\]$" alpha-md))
        (should-not (string-match-p "^tags =.*\"meta\"" alpha-md))
        (should-not (string-match-p "^categories =" alpha-md))
        (should (string-match-p "^lastmod = 2026-06-05T00:00:00" beta-md))
        (should-not (string-match-p "^tags =" beta-md))
        (should-not (string-match-p "^categories =" beta-md))
        ;; Fallback :slug injected from :ID: on beta.org.
        (should (string-match-p (format "^slug = \"%s\"" (plist-get fx :id-beta)) beta-md))
        ;; 2. Footnotes -> sidenotes: verbatim preserved, post-blank space preserved,
        ;; punctuation-adjacent spacing preserved, inline & named inline work, zero bottom footnotes.
        (should (string-match-p
                 "`HAHA HUGOSHORTCODE2s0 HBHB`{{< sidenote >}}Without spaces\\.{{< /sidenote >}} which works{{< sidenote >}}Punctuation note\\.{{< /sidenote >}}\\."
                 alpha-md))
        (should (string-match-p "{{< sidenote >}}inline side{{< /sidenote >}}" alpha-md))
        (should (string-match-p "{{< sidenote >}}named side{{< /sidenote >}}" alpha-md))
        (should-not (string-match-p "footnote-definition\\|\\[\\^fn:" alpha-md))
        ;; 3. Epigraphs: full, partial, bare.
        (should (string-match-p
                 "{{< epigraph author=\"Princess Irulan\" cite=\"Dune\" detail=\"p\\.1\" >}}A beginning is a delicate time\\.{{< /epigraph >}}"
                 alpha-md))
        (should (string-match-p
                 "{{< epigraph author=\"Only Author\" >}}Partial epigraph\\.{{< /epigraph >}}"
                 alpha-md))
        (should (string-match-p
                 "{{< epigraph >}}Bare epigraph\\.{{< /epigraph >}}"
                 alpha-md))
        ;; 4. Nested quote2 & quote3 under lexical-binding: t.
        (should (string-match-p "^> Level 1" alpha-md))
        (should (string-match-p "^> > Level 2" alpha-md))
        (should (string-match-p "^> > > Level 3" alpha-md))
        ;; 4b. Prompt special block: falls through to `org-hugo-special-block' with numbered list intact.
        (should (string-match-p
                 "<div class=\"prompt\">\n\nFollow these rules:\n\n1\\.[ \t]+First rule\\.\n2\\.[ \t]+Second rule\\.\n\n</div>"
                 alpha-md))
        ;; 5. Fail-closed links: public links resolve, private/unknown/roam/private-file redact.
        (should (string-match-p "\\[Beta\\]({{< relref \"beta\\.md\" >}})" alpha-md))
        (should (string-match-p "private Secret, unknown Missing, roam Roam Text, private file Priv File," alpha-md))
        (should (string-match-p "\\[Pub File\\]({{< relref \"beta\" >}})" alpha-md))
        (should-not (string-match-p (plist-get fx :id-priv) alpha-md))
        ;; 6. Cross-file heading anchor.
        (should (string-match-p
                 "\\[Exported Subheading\\]({{< relref \"alpha\\.md#exported-subheading\" >}})"
                 beta-md))
        ;; 7. :DIR: image resolution restoring :parent -> figure with class & caption + copied file.
        (should (file-exists-p (expand-file-name "static/ox-hugo/pic.png" site-dir)))
        (should (string-match-p "{{< figure src=\"/ox-hugo/pic\\.png\"" alpha-md))
        (should (string-match-p "class=\"fullwidth\"" alpha-md))
        (should (string-match-p "caption=.*Demo picture" alpha-md))
        ;; 8. AST citation rewrite: public cite -> relref, self & external stay CSL,
        ;; src block citation stays literal, empty bibliography stripped on beta.md.
        (should (string-match-p "public \\[Beta note\\]({{< relref \"beta\\.md\" >}})" alpha-md))
        (should (string-match-p "Literal \\[cite:@BetaKey\\] inside src block" alpha-md))
        (should (string-match-p "## Bibliography" alpha-md))
        (should (string-match-p "csl-entry" alpha-md))
        (should (string-match-p "\\[Alpha note\\]({{< relref \"alpha\\.md\" >}})" beta-md))
        (should-not (string-match-p "Bibliography\\|csl-bib-body" beta-md))))))

(ert-deftest cashpw-blog-test-missing-lastmod-omitted ()
  "Verify missing `:LAST_MODIFIED:' cleanly omits `lastmod' without crashing."
  (cashpw-blog-test--with-temp-dir root
    (let ((notes-dir (expand-file-name "notes" root))
          (site-dir (expand-file-name "site" root)))
      (cashpw-blog-test--write-file
       (expand-file-name "nolastmod.org" notes-dir)
       ":PROPERTIES:\n:ID:       aaaaaaaa-aaaa-aaaa-aaaa-aaaaaaaaaaaa\n:END:\n#+title: No lastmod\n#+date: [2026-01-01 Thu]\n#+filetags: :public:\n\nHello.\n")
      (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                              :transclude-allowlist nil :verify-hugo nil)
      (let ((md (cashpw-blog-test--read-file
                 (expand-file-name "content/posts/nolastmod.md" site-dir))))
        (should-not (string-match-p "^lastmod =" md))
        (should (string-match-p "^title = \"No lastmod\"" md))))))

(ert-deftest cashpw-blog-test-empty-custom-front-matter-gets-fallback-slug ()
  "Verify empty or slug-less `#+hugo_custom_front_matter:' still gets fallback `:slug'."
  (cashpw-blog-test--with-temp-dir root
    (let ((notes-dir (expand-file-name "notes" root))
          (site-dir (expand-file-name "site" root))
          (id-empty "bbbbbbbb-bbbb-bbbb-bbbb-bbbbbbbbbbbb")
          (id-other "cccccccc-cccc-cccc-cccc-cccccccccccc")
          (id-explicit "dddddddd-dddd-dddd-dddd-dddddddddddd"))
      (cashpw-blog-test--write-file
       (expand-file-name "empty_fm.org" notes-dir)
       (concat ":PROPERTIES:\n:ID:       " id-empty "\n:END:\n"
               "#+title: Empty custom FM\n"
               "#+hugo_custom_front_matter:\n"
               "#+date: [2026-01-02 Fri]\n"
               "#+filetags: :public:\n\nBody.\n"))
      (cashpw-blog-test--write-file
       (expand-file-name "other_fm.org" notes-dir)
       (concat ":PROPERTIES:\n:ID:       " id-other "\n:END:\n"
               "#+title: Other custom FM\n"
               "#+hugo_custom_front_matter: :extra \"keep\"\n"
               "#+date: [2026-01-03 Sat]\n"
               "#+filetags: :public:\n\nBody.\n"))
      (cashpw-blog-test--write-file
       (expand-file-name "explicit_slug.org" notes-dir)
       (concat ":PROPERTIES:\n:ID:       " id-explicit "\n:END:\n"
               "#+title: Explicit slug\n"
               "#+hugo_custom_front_matter: :slug \"custom-slug\"\n"
               "#+date: [2026-01-04 Sun]\n"
               "#+filetags: :public:\n\nBody.\n"))
      (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                              :transclude-allowlist nil :verify-hugo nil)
      (let ((empty-md (cashpw-blog-test--read-file
                       (expand-file-name "content/posts/empty_fm.md" site-dir)))
            (other-md (cashpw-blog-test--read-file
                       (expand-file-name "content/posts/other_fm.md" site-dir)))
            (explicit-md (cashpw-blog-test--read-file
                          (expand-file-name "content/posts/explicit_slug.md" site-dir))))
        (should (string-match-p (format "^slug = \"%s\"" id-empty) empty-md))
        (should (string-match-p (format "^slug = \"%s\"" id-other) other-md))
        (should (string-match-p "^extra = \"keep\"" other-md))
        (should (string-match-p "^slug = \"custom-slug\"" explicit-md))
        (should-not (string-match-p id-explicit explicit-md))))))

;;; 3. Transclusion Expander Tests

(ert-deftest cashpw-blog-test-transclude-only-contents-level-and-reject ()
  "Verify `:only-contents', `:level N', and fail-closed rejection on disallowed IDs."
  (cashpw-blog-test--with-temp-dir root
    (let* ((fx (cashpw-blog-test--build-rich-fixture root))
           (idx (cashpw-blog-build-index (plist-get fx :notes-dir)))
           (tmap (cashpw-blog--build-transclude-map (list (plist-get fx :allow-dir)))))
      ;; :only-contents strips heading and properties drawer.
      (with-temp-buffer
        (insert (format "#+transclude: [[id:%s][Demo]] :only-contents\n"
                        (plist-get fx :id-trans-ok)))
        (cashpw-blog--expand-transclusions idx tmap)
        (let ((res (buffer-string)))
          (should-not (string-match-p "Demo Heading\\|:PROPERTIES:" res))
          (should (string-match-p "Transcluded paragraph\\." res))
          (should-not (string-match-p "Sibling Heading" res))))
      ;; :level 2 shifts *** -> ** and **** -> ***, keeping * inside src block intact.
      (with-temp-buffer
        (insert (format "#+transclude: [[id:%s][Demo]] :level 2\n"
                        (plist-get fx :id-trans-ok)))
        (cashpw-blog--expand-transclusions idx tmap)
        (let ((res (buffer-string)))
          (should (string-match-p "^\\*\\* Demo Heading$" res))
          (should (string-match-p "^\\*\\*\\* Child Heading$" res))
          (should (string-match-p "^\\* Not a real heading inside src$" res))
          (should-not (string-match-p "Sibling Heading" res))))
      ;; Disallowed / private ID signals hard error.
      (should-error
       (with-temp-buffer
         (insert (format "#+transclude: [[id:%s][Secret]] :only-contents\n"
                         (plist-get fx :id-priv)))
         (cashpw-blog--expand-transclusions idx tmap)))
      ;; Symlinked file inside allowlist was excluded -> hard error.
      (should-error
       (with-temp-buffer
         (insert (format "#+transclude: [[id:%s][Symlink]] :only-contents\n"
                         (plist-get fx :id-trans-sym)))
         (cashpw-blog--expand-transclusions idx tmap))))))

;;; 4. Staging Verifier Tests

(ert-deftest cashpw-blog-test-verifier-catches-all-error-classes ()
  "Verify `cashpw-blog--verify-staging' catches every leak and integrity failure."
  (cashpw-blog-test--with-temp-dir root
    (let* ((staging (expand-file-name "staging" root))
           (site (expand-file-name "site" root))
           (priv-ht (make-hash-table :test 'equal))
           (priv-id "deadbeef-dead-beef-dead-beefdeadbeef")
           (idx (make-cashpw-blog-index
                 :public-files '("/tmp/a.org" "/tmp/b.org")
                 :id->loc (make-hash-table :test 'equal)
                 :ref->target (make-hash-table :test 'equal)
                 :backlinks (make-hash-table :test 'equal)
                 :private-ids priv-ht)))
      (puthash priv-id t priv-ht)
      ;; Only 1 staged post instead of 2 (count parity mismatch), plus every defect.
      (cashpw-blog-test--write-file
       (expand-file-name "content/posts/a.md" staging)
       (concat
        "+++\n"
        "title = \"Bad\"\n"
        "tags = [\"public\", \"hastodo\", \"meta\"]\n"
        "categories = [\"concept\"]\n"
        "+++\n\n"
        "Leaked UUID: " priv-id "\n"
        "Raw link: [[id:12345678-1234-1234-1234-123456789012][oops]]\n"
        "#+transclude: [[id:foo]]\n"
        "Broken verbatim: =HAHA HUGOSHORTCODE2s0 HBHB=\n"
        "Legacy: {{< REPLACED >}}\n"
        "<div class=\"csl-bib-body\">\n</div>\n"
        "{{< figure src=\"bare.png\" >}}\n"
        "{{< figure src=\"/ox-hugo/missing.png\" >}}\n"
        "[Broken]({{< relref \"does_not_exist.md\" >}})\n"))
      ;; Site _index.md with broken relref.
      (cashpw-blog-test--write-file
       (expand-file-name "content/_index.md" site)
       "+++\ntitle = 'Home'\n+++\n[Ghost]({{< relref \"ghost.md\" >}})\n")
      (let* ((errors (cashpw-blog--verify-staging staging site idx nil))
             (joined (mapconcat #'identity errors "\n")))
        (should (string-match-p "Post count mismatch" joined))
        (should (string-match-p "leaked private ID" joined))
        (should (string-match-p "internal tag \"public\" leaked" joined))
        (should (string-match-p "internal tag \"hastodo\" leaked" joined))
        (should (string-match-p "internal tag \"meta\" leaked" joined))
        (should (string-match-p "internal tag \"concept\" leaked" joined))
        (should (string-match-p "leaked raw id: link" joined))
        (should (string-match-p "unexpanded #\\+transclude:" joined))
        (should (string-match-p "leaked HAHA HUGOSHORTCODE" joined))
        (should (string-match-p "leaked REPLACED" joined))
        (should (string-match-p "empty <div class=\"csl-bib-body\">" joined))
        (should (string-match-p "bare local figure src=\"bare\\.png\"" joined))
        (should (string-match-p "missing staged asset /ox-hugo/missing\\.png" joined))
        (should (string-match-p "a\\.md: broken relref \"does_not_exist\\.md\"" joined))
        (should (string-match-p "content/_index\\.md: broken relref \"ghost\\.md\"" joined))))))

;;; 5. End-to-End 2-Pass Idempotency, Read-Only Source, Orphan Deletion & Single-File Export

(ert-deftest cashpw-blog-test-idempotency-readonly-orphan-and-single-file ()
  "Verify 2-pass idempotency, zero source mtime change, orphan deletion, and single-file export."
  (cashpw-blog-test--with-temp-dir root
    (let* ((fx (cashpw-blog-test--build-rich-fixture root))
           (notes-dir (plist-get fx :notes-dir))
           (site-dir (plist-get fx :site-dir))
           (allow (list (plist-get fx :allow-dir)))
           (alpha-src (expand-file-name "alpha.org" notes-dir))
           (beta-src (expand-file-name "beta.org" notes-dir))
           (priv-src (expand-file-name "private.org" notes-dir))
           (alpha-mtime-before (file-attribute-modification-time (file-attributes alpha-src)))
           (beta-mtime-before (file-attribute-modification-time (file-attributes beta-src))))
      ;; Pass 1: fresh export.
      (let ((r1 (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                                        :transclude-allowlist allow :verify-hugo nil)))
        (should (= (plist-get r1 :exported) 2))
        (should (= (plist-get r1 :changed) 2))
        (should (= (plist-get r1 :deleted) 0)))
      ;; Source mtimes completely untouched.
      (should (equal (file-attribute-modification-time (file-attributes alpha-src))
                     alpha-mtime-before))
      (should (equal (file-attribute-modification-time (file-attributes beta-src))
                     beta-mtime-before))
      ;; Pass 2: byte-identical idempotent re-export.
      (let* ((alpha-pass1 (cashpw-blog-test--read-file
                           (expand-file-name "content/posts/alpha.md" site-dir)))
             (r2 (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                                         :transclude-allowlist allow :verify-hugo nil)))
        (should (= (plist-get r2 :exported) 2))
        (should (= (plist-get r2 :changed) 0))
        (should (= (plist-get r2 :deleted) 0))
        (should (string= (cashpw-blog-test--read-file
                          (expand-file-name "content/posts/alpha.md" site-dir))
                         alpha-pass1)))
      ;; Single-file export: rejects private note, exports public note cleanly.
      (should-error
       (cashpw-blog-export-file priv-src :notes-dir notes-dir :site-dir site-dir
                                :transclude-allowlist allow)
       :type 'user-error)
      (let ((rs (cashpw-blog-export-file alpha-src :notes-dir notes-dir :site-dir site-dir
                                         :transclude-allowlist allow)))
        (should (= (plist-get rs :exported) 1))
        (should (= (plist-get rs :changed) 0)))
      ;; Un-publish beta.org -> re-export deletes orphaned beta.md cleanly.
      (with-temp-file beta-src
        (insert (replace-regexp-in-string ":public:" ":"
                                          (cashpw-blog-test--read-file beta-src))))
      (let ((r3 (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                                        :transclude-allowlist allow :verify-hugo nil)))
        (should (= (plist-get r3 :exported) 1))
        (should (= (plist-get r3 :deleted) 1))
        (should-not (file-exists-p (expand-file-name "content/posts/beta.md" site-dir)))
        (should (file-exists-p (expand-file-name "content/posts/alpha.md" site-dir)))))))

;;; 6. Interactive Helper Tests

(ert-deftest cashpw-blog-test-mark-and-unmark-public ()
  "Verify `cashpw-blog-mark-public' and `cashpw-blog-unmark-public' (with `_index.md' warning)."
  (cashpw-blog-test--with-temp-dir root
    (let* ((site-dir (expand-file-name "site" root))
           (note-file (expand-file-name "demo_post.org" root)))
      (cashpw-blog-test--write-file
       (expand-file-name "content/_index.md" site-dir)
       "+++\ntitle = 'Home'\n+++\nRead [Demo]({{< relref \"demo_post.md\" >}}).\n")
      (cashpw-blog-test--write-file
       note-file
       "#+title: Demo Post\n#+filetags: :concept:\n#+FILETAGS: :project:\n\nBody.\n")
      (with-temp-buffer
        (insert-file-contents note-file)
        (setq buffer-file-name note-file)
        (delay-mode-hooks (org-mode))
        (let ((messages nil))
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (let ((id (cashpw-blog-mark-public)))
              (should (stringp id))
              (should (not (string-empty-p id)))
              ;; Warned about missing :LAST_MODIFIED:.
              (should (seq-some (lambda (m) (string-match-p "LAST_MODIFIED" m))
                                messages)))))
        ;; Single merged #+filetags: containing :public:, plus :ID: and #+date:.
        (let ((text (buffer-string)))
          (should (string-match-p "^:ID:[ \t]+[^ \t\n]+" text))
          (should (string-match-p "^#\\+date: \\[" text))
          (should (string-match-p "^#\\+filetags: :concept:project:public:$" text))
          ;; Only 1 #+filetags: line remains.
          (let ((count 0) (pos 0))
            (while (string-match "^#\\+filetags:" text pos)
              (cl-incf count)
              (setq pos (match-end 0)))
            (should (= count 1))))
        ;; Unmark public -> removes :public: and warns about _index.md relref.
        (let ((warned nil))
          (cl-letf (((symbol-function 'display-warning)
                     (lambda (_type msg &rest _) (setq warned msg))))
            (let ((res (cashpw-blog-unmark-public site-dir)))
              (should (stringp res))
              (should (string-match-p "demo_post\\.md" res))
              (should (equal warned res)))))
        (should-not (string-match-p ":public:" (buffer-string)))
        (setq buffer-file-name nil)
        (set-buffer-modified-p nil)))))

(ert-deftest cashpw-blog-test-server-toggle-mocked ()
  "Verify `cashpw-blog-server-toggle' starts and stops managed process cleanly."
  (cashpw-blog-test--with-temp-dir root
    (let ((cashpw-blog--server-process nil)
          (kill-emacs-hook nil)
          (fake-proc 'mock-hugo-proc)
          (alive nil)
          (started-cmd nil)
          (deleted nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (_cmd &rest _) "/usr/bin/hugo"))
                ((symbol-function 'make-process)
                 (lambda (&rest plist)
                   (setq started-cmd (plist-get plist :command)
                         alive t)
                   fake-proc))
                ((symbol-function 'process-live-p)
                 (lambda (p) (and (eq p fake-proc) alive)))
                ((symbol-function 'delete-process)
                 (lambda (p)
                   (when (eq p fake-proc)
                     (setq alive nil deleted t)))))
        ;; Start.
        (should (eq (cashpw-blog-server-toggle root 1414) fake-proc))
        (should (equal started-cmd '("/usr/bin/hugo" "server" "-D" "--port" "1414")))
        (should (memq #'cashpw-blog--stop-server kill-emacs-hook))
        ;; Stop.
        (should-not (cashpw-blog-server-toggle root 1414))
        (should deleted)
        (should-not cashpw-blog--server-process)))))

(ert-deftest cashpw-blog-test-dry-run-and-failure-never-touch-site ()
  "Verify `:dry-run t' and verification failure leave `site-dir' untouched."
  (cashpw-blog-test--with-temp-dir root
    (let* ((fx (cashpw-blog-test--build-rich-fixture root))
           (notes-dir (plist-get fx :notes-dir))
           (site-dir (plist-get fx :site-dir))
           (allow (list (plist-get fx :allow-dir)))
           (posts-dir (expand-file-name "content/posts" site-dir)))
      ;; Dry run succeeds without writing any post to site-dir.
      (let ((res (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                                         :transclude-allowlist allow
                                         :dry-run t :verify-hugo nil)))
        (should (= (plist-get res :exported) 2))
        (should (= (plist-get res :changed) 0))
        (should (null (directory-files posts-dir nil "\\.md\\'"))))
      ;; Broken _index.md causes verification failure before touching site-dir.
      (cashpw-blog-test--write-file
       (expand-file-name "content/_index.md" site-dir)
       "+++\ntitle = 'Home'\n+++\n[Broken]({{< relref \"missing_post.md\" >}})\n")
      (should-error
       (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                               :transclude-allowlist allow :verify-hugo nil))
      (should (null (directory-files posts-dir nil "\\.md\\'"))))))

(ert-deftest cashpw-blog-test-registered-roam-link-redacted ()
  "Verify registered `:type \"roam\"' links fail closed to plain description."
  (let* ((saved-params (copy-alist org-link-parameters))
         (idx (make-cashpw-blog-index
               :public-files nil
               :id->loc (make-hash-table :test 'equal)
               :ref->target (make-hash-table :test 'equal)
               :backlinks (make-hash-table :test 'equal)
               :private-ids (make-hash-table :test 'equal)))
         (cashpw-blog--active-index idx))
    (unwind-protect
        (progn
          (org-link-set-parameters "roam" :follow #'ignore)
          (let ((link (org-element-create 'link '(:type "roam" :path "Private Target"))))
            (should (string= (cashpw-blog--link link "Safe Desc" nil) "Safe Desc"))
            (should (string= (cashpw-blog--link link nil nil) ""))))
      (setq org-link-parameters saved-params))))

(ert-deftest cashpw-blog-test-publish-confirm-and-abort ()
  "Verify `cashpw-blog-publish' aborts on `y-or-n-p' nil and commits+pushes on t."
  (cashpw-blog-test--with-temp-dir root
    (let ((site-dir (expand-file-name "site" root)))
      (make-directory site-dir t)
      ;; Case 1: user answers nil -> no add/commit/push executed.
      (let ((git-calls nil))
        (cl-letf (((symbol-function 'cashpw-blog-export-all)
                   (lambda (&rest _) '(:exported 1 :changed 1 :deleted 0)))
                  ((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) nil))
                  ((symbol-function 'cashpw-blog--git)
                   (lambda (_dir &rest args)
                     (push args git-calls)
                     (cond
                      ((equal args '("status" "--short")) '(0 . " M content/posts/a.md\n"))
                      ((equal args '("diff" "--stat")) '(0 . " content/posts/a.md | 2 +-\n"))
                      (t '(0 . ""))))))
          (let ((res (cashpw-blog-publish :site-dir site-dir :verify-hugo nil)))
            (should-not (plist-get res :published))
            (should (equal (nreverse git-calls)
                           '(("status" "--short") ("diff" "--stat")))))))
      ;; Case 2: user answers t -> add, commit, push executed in order.
      (let ((git-calls nil))
        (cl-letf (((symbol-function 'cashpw-blog-export-all)
                   (lambda (&rest _) '(:exported 1 :changed 1 :deleted 0)))
                  ((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                  ((symbol-function 'cashpw-blog--git)
                   (lambda (_dir &rest args)
                     (push args git-calls)
                     (cond
                      ((equal args '("status" "--short")) '(0 . " M content/posts/a.md\n"))
                      ((equal args '("diff" "--stat")) '(0 . " content/posts/a.md | 2 +-\n"))
                      (t '(0 . ""))))))
          (let ((res (cashpw-blog-publish :site-dir site-dir :verify-hugo nil)))
            (should (plist-get res :published))
            (should (equal (nreverse git-calls)
                           '(("status" "--short")
                             ("diff" "--stat")
                             ("add" "-A")
                             ("commit" "-m" "Update blog posts")
                             ("push" "origin" "main"))))))))))

(ert-deftest cashpw-blog-test-citation-only-backlinks ()
  "Verify `[cite:@Key]' citations without `[[id:...]]' links populate `## Backlinks' while ignoring non-exported/non-bare contexts."
  (cashpw-blog-test--with-temp-dir root
    (let* ((notes-dir (expand-file-name "notes" root))
           (site-dir (expand-file-name "site" root))
           (allow-dir (expand-file-name "allow" root))
           (id-target "10000000-0000-0000-0000-000000000001")
           (id-target2 "10000000-0000-0000-0000-000000000002")
           (id-citing "10000000-0000-0000-0000-000000000003")
           (id-trans "10000000-0000-0000-0000-000000000099")
           (neg-cases
            '(("neg_noexport"  "10000000-0000-0000-0000-000000000010" "NoexportKey")
              ("neg_src"       "10000000-0000-0000-0000-000000000011" "CodeBlockKey")
              ("neg_example"   "10000000-0000-0000-0000-000000000012" "ExampleBlockKey")
              ("neg_comment"   "10000000-0000-0000-0000-000000000013" "CommentKey")
              ("neg_verbatim"  "10000000-0000-0000-0000-000000000014" "VerbatimKey")
              ("neg_codespan"  "10000000-0000-0000-0000-000000000015" "CodeSpanKey")
              ("neg_styled"    "10000000-0000-0000-0000-000000000016" "StyledKey")
              ("neg_multi1"    "10000000-0000-0000-0000-000000000017" "MultiOne")
              ("neg_multi2"    "10000000-0000-0000-0000-000000000018" "MultiTwo")
              ("neg_prefixed"  "10000000-0000-0000-0000-000000000019" "PrefixedKey")
              ("neg_suffixed"  "10000000-0000-0000-0000-000000000020" "SuffixedKey")
              ("neg_drawer"    "10000000-0000-0000-0000-000000000021" "DrawerKey")
              ("neg_trans"     "10000000-0000-0000-0000-000000000022" "TranscludeLineKey")))
           (all-keys (append '("TargetKey" "TargetKey2")
                             (mapcar (lambda (c) (nth 2 c)) neg-cases))))
      (make-directory (expand-file-name "content/posts" site-dir) t)
      (cashpw-blog-test--write-file
       (expand-file-name "bibliography.bib" notes-dir)
       (mapconcat
        (lambda (k)
          (format "@article{%s,\n  author = {Doe, Jane},\n  title = {%s Paper},\n  year = {2025}\n}\n"
                  k k))
        all-keys "\n"))
      (cashpw-blog-test--write-file
       (expand-file-name "allow-snippet.org" allow-dir)
       (concat "* Snippet\n:PROPERTIES:\n:ID:       " id-trans "\n:END:\nAllowlisted body.\n"))
      ;; Target notes (note target.org self-cites [cite:@TargetKey]).
      (cashpw-blog-test--write-file
       (expand-file-name "target.org" notes-dir)
       (concat ":PROPERTIES:\n:ID:       " id-target "\n:ROAM_REFS: [cite:@TargetKey]\n:END:\n"
               "#+title: Target note\n#+date: [2026-03-01 Sun 10:00]\n#+filetags: :public:\n\n"
               "Self-citation stays excluded from backlinks: [cite:@TargetKey].\n\n"
               "* Bibliography\n#+print_bibliography:\n"))
      (cashpw-blog-test--write-file
       (expand-file-name "target2.org" notes-dir)
       (concat ":PROPERTIES:\n:ID:       " id-target2 "\n:ROAM_REFS: @TargetKey2\n:END:\n"
               "#+title: Target two\n#+date: [2026-03-01 Sun 10:00]\n#+filetags: :public:\n\n"
               "Target two body.\n"))
      (dolist (spec neg-cases)
        (cl-destructuring-bind (fname nid nkey) spec
          (cashpw-blog-test--write-file
           (expand-file-name (concat fname ".org") notes-dir)
           (concat ":PROPERTIES:\n:ID:       " nid "\n:ROAM_REFS: [cite:@" nkey "]\n:END:\n"
                   "#+title: " fname "\n#+date: [2026-03-01 Sun 10:00]\n#+filetags: :public:\n\n"
                   "Negative target body.\n"))))
      ;; Citing note with ZERO [[id:...]] links to any public note.
      (cashpw-blog-test--write-file
       (expand-file-name "citing.org" notes-dir)
       (concat ":PROPERTIES:\n:ID:       " id-citing "\n:END:\n"
               "#+title: Citing note\n#+date: [2026-03-02 Mon 10:00]\n#+filetags: :public:\n\n"
               "Pure citation link: [cite:@TargetKey].\n"
               "Paths ~/a and ~/b precede [cite:@TargetKey2].\n"
               "Styled [cite/t:@StyledKey], multi [cite:@MultiOne;@MultiTwo], "
               "prefixed [cite:see @PrefixedKey], suffixed [cite:@SuffixedKey p. 1].\n"
               "Inline verbatim =[cite:@VerbatimKey]= and code ~[cite:@CodeSpanKey]~.\n"
               "# Comment [cite:@CommentKey]\n"
               (format "#+transclude: [[id:%s][[cite:@TranscludeLineKey]]] :only-contents\n\n" id-trans)
               "#+begin_src org\n"
               "[cite:@CodeBlockKey]\n"
               "#+end_src\n\n"
               "#+begin_example\n"
               "[cite:@ExampleBlockKey]\n"
               "#+end_example\n\n"
               "* Public Section\n"
               ":PROPERTIES:\n"
               ":ROAM_REFS: [cite:@DrawerKey]\n"
               ":END:\n"
               "Body.\n\n"
               "* Hidden Section :noexport:\n"
               "Hidden [cite:@NoexportKey].\n\n"
               "* Bibliography\n#+print_bibliography:\n"))
      ;; Direct unit check: [[cite:@Key]] link syntax is not treated as a citation.
      (with-temp-buffer
        (insert ":PROPERTIES:\n:ID:       00000000-0000-0000-0000-000000000001\n:END:\n"
                "#+title: Link syntax check\n#+filetags: :public:\n\n"
                "Link [[cite:@TargetKey]] vs parens ([[cite:@TargetKey], [cite:@TargetKey2]]).\n")
        (let ((rec (cashpw-blog--parse-public-buffer "/tmp/check.org")))
          (should (equal (plist-get rec :outgoing-cites)
                         '("@TargetKey" "@TargetKey2")))))
      ;; Index assertions + rg/A2 parity.
      (let* ((idx (cashpw-blog-build-index notes-dir))
             (orig-executable-find (symbol-function 'executable-find))
             (idx-a2 (cl-letf (((symbol-function 'executable-find)
                                (lambda (cmd &rest args)
                                  (unless (string= cmd "rg")
                                    (apply orig-executable-find cmd args)))))
                       (cashpw-blog-build-index notes-dir)))
             (bl (cashpw-blog-index-backlinks idx)))
        (should (equal (cashpw-blog-test--index-snapshot idx)
                       (cashpw-blog-test--index-snapshot idx-a2)))
        (should (equal (gethash id-target bl) (list (cons id-citing "Citing note"))))
        (should (equal (gethash id-target2 bl) (list (cons id-citing "Citing note"))))
        (dolist (spec neg-cases)
          (should-not (gethash (nth 1 spec) bl))))
      ;; Full end-to-end export assertions.
      (cashpw-blog-export-all :notes-dir notes-dir
                              :site-dir site-dir
                              :transclude-allowlist (list allow-dir)
                              :verify-hugo nil)
      (let ((target-md (cashpw-blog-test--read-file
                        (expand-file-name "content/posts/target.md" site-dir)))
            (target2-md (cashpw-blog-test--read-file
                         (expand-file-name "content/posts/target2.md" site-dir)))
            (citing-md (cashpw-blog-test--read-file
                        (expand-file-name "content/posts/citing.md" site-dir))))
        (should (string-match-p "^## Backlinks" target-md))
        (should (string-match-p "^-[ \t]+\\[Citing note\\]({{< relref \"citing\\.md\" >}})" target-md))
        (should-not (string-match-p "^-[ \t]+\\[Target note\\]" target-md))
        (should (string-match-p "^## Backlinks" target2-md))
        (should (string-match-p "^-[ \t]+\\[Citing note\\]({{< relref \"citing\\.md\" >}})" target2-md))
        (should (string-match-p "\\[Target note\\]({{< relref \"target\\.md\" >}})" citing-md))
        (dolist (spec neg-cases)
          (let ((neg-md (cashpw-blog-test--read-file
                         (expand-file-name
                          (concat "content/posts/" (nth 0 spec) ".md")
                          site-dir))))
            (should-not (string-match-p "Backlinks" neg-md))))))))

;;; 7. Unreviewed Agent File-Option Guard Tests

(ert-deftest cashpw-blog-test-agent-markers-abort-export-and-skip-backlinks ()
  "Verify `#+agent_*:' file options fail closed without phantom backlinks."
  (cashpw-blog-test--with-temp-dir root
    (let* ((notes-dir (expand-file-name "notes" root))
           (site-dir (expand-file-name "site" root))
           (posts-dir (expand-file-name "content/posts" site-dir))
           (id-target "20000000-0000-0000-0000-000000000001")
           (id-opt "20000000-0000-0000-0000-000000000004")
           (id-priv "20000000-0000-0000-0000-000000000005")
           (target-src (expand-file-name "target.org" notes-dir))
           (opt-src (expand-file-name "draft_opts.org" notes-dir)))
      (make-directory posts-dir t)
      (cashpw-blog-test--write-file
       target-src
       (concat ":PROPERTIES:\n:ID:       " id-target "\n:END:\n"
               "#+title: Target note\n#+date: [2026-04-01 Wed 10:00]\n"
               "#+filetags: :public:\n\nClean public body.\n"))
      ;; Private note with agent file options must remain harmless.
      (cashpw-blog-test--write-file
       (expand-file-name "priv_agent.org" notes-dir)
       (concat ":PROPERTIES:\n:ID:       " id-priv "\n:END:\n"
               "#+title: Private AI draft\n#+filetags: :private:\n"
               "#+agent_source: [[id:" id-target "][Target note]]\n"
               "#+agent_draft: t\n\n"
               "Private AI text.\n"))
      ;; #+agent_source: [[id:...]] and #+agent_draft: abort export
      ;; and emit zero phantom backlinks to the referenced :public: note.
      (cashpw-blog-test--write-file
       opt-src
       (concat ":PROPERTIES:\n:ID:       " id-opt "\n:END:\n"
               "#+title: File option draft\n#+date: [2026-04-04 Sat 10:00]\n"
               "#+filetags: :public:\n"
               "#+agent_source: [[id:" id-target "][Target note]]\n"
               "#+agent_draft: t\n\nBody.\n"))
      (let* ((idx (cashpw-blog-build-index notes-dir))
             (orig-executable-find (symbol-function 'executable-find))
             (idx-a2 (cl-letf (((symbol-function 'executable-find)
                                (lambda (cmd &rest args)
                                  (unless (string= cmd "rg")
                                    (apply orig-executable-find cmd args)))))
                       (cashpw-blog-build-index notes-dir)))
             (bl (cashpw-blog-index-backlinks idx)))
        (should (equal (cashpw-blog-test--index-snapshot idx)
                       (cashpw-blog-test--index-snapshot idx-a2)))
        (should-not (gethash id-target bl)))
      (let ((errs (cashpw-blog--verify-source-org-file opt-src)))
        (should (= (length errs) 2)))
      (should-error
       (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                               :transclude-allowlist nil :dry-run t :verify-hugo nil))
      (should-error
       (cashpw-blog-export-file opt-src :notes-dir notes-dir :site-dir site-dir
                                :transclude-allowlist nil))
      (should (null (directory-files posts-dir nil "\\.md\\'")))
      ;; Exporting target.org alone also has zero phantom backlinks.
      (let ((res (cashpw-blog-export-file target-src :notes-dir notes-dir :site-dir site-dir
                                          :transclude-allowlist nil)))
        (should (= (plist-get res :exported) 1))
        (should-not (string-match-p
                     "Backlinks"
                     (cashpw-blog-test--read-file
                      (expand-file-name "content/posts/target.md" site-dir)))))
      ;; Removing the flagged :public: file leaves private file completely harmless.
      (delete-file opt-src)
      (let ((res (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                                         :transclude-allowlist nil :verify-hugo nil)))
        (should (= (plist-get res :exported) 1))))))

(ert-deftest cashpw-blog-test-agent-directives-strip-and-exemptions-pass ()
  "Verify `# @agent:' strips cleanly and block/`:noexport:'/`:FC_ALGO:' exemptions work."
  (cashpw-blog-test--with-temp-dir root
    (let* ((notes-dir (expand-file-name "notes" root))
           (site-dir (expand-file-name "site" root))
           (clean-src (expand-file-name "clean_agent.org" notes-dir))
           (leaked-src (expand-file-name "post_noexport_leak.org" notes-dir)))
      (make-directory (expand-file-name "content/posts" site-dir) t)
      (cashpw-blog-test--write-file
       clean-src
       (concat ":PROPERTIES:\n:ID:       30000000-0000-0000-0000-000000000001\n:END:\n"
               "#+title: Clean with agent directives\n#+date: [2026-04-05 Sun 10:00]\n"
               "#+filetags: :public:\n\n"
               "# @agent: tighten intro paragraph\n"
               "- Bullet one\n"
               "  # @agent: split this item later\n"
               "- Bullet two\n\n"
               "#+begin_comment\n"
               "Hidden comment text.\n"
               "#+agent_draft: t\n"
               "#+end_comment\n\n"
               "#+begin_src org\n"
               "#+agent_draft: t\n"
               "#+end_src\n\n"
               "#+begin_example\n"
               "#+agent_source: [[id:40000000-0000-0000-0000-000000000001]]\n"
               "#+end_example\n\n"
               "#+begin_export html\n"
               "#+agent_draft: t\n"
               "#+end_export\n\n"
               "* Draft :noexport:\n"
               "Hidden draft text.\n"
               "#+agent_draft: t\n\n"
               "** Nested Draft\n"
               "#+agent_draft: t\n\n"
               "* Cards\n"
               "** Card Prompt\n"
               ":PROPERTIES:\n"
               ":FC_ALGO:  sm2\n"
               ":END:\n"
               "#+agent_draft: t\n"
               "Flashcard draft.\n\n"
               "* Exported Conclusion\n"
               "Final reviewed paragraph.\n"))
      (should-not (cashpw-blog--verify-source-org-file clean-src))
      (let ((res-all (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                                             :transclude-allowlist nil :verify-hugo nil))
            (res-one (cashpw-blog-export-file clean-src :notes-dir notes-dir :site-dir site-dir
                                              :transclude-allowlist nil)))
        (should (= (plist-get res-all :exported) 1))
        (should (= (plist-get res-one :exported) 1)))
      (let ((md (cashpw-blog-test--read-file
                 (expand-file-name "content/posts/clean_agent.md" site-dir))))
        (should (string-match-p "Bullet one" md))
        (should (string-match-p "Bullet two" md))
        (should (string-match-p "Final reviewed paragraph\\." md))
        (should-not (string-match-p "@agent" md))
        (should-not (string-match-p "Hidden comment text" md))
        (should-not (string-match-p "Hidden draft text" md)))
      ;; Heading after :noexport: pops back to exported scope and catches file options.
      (cashpw-blog-test--write-file
       leaked-src
       (concat ":PROPERTIES:\n:ID:       30000000-0000-0000-0000-000000000002\n:END:\n"
               "#+title: Post noexport leak\n#+date: [2026-04-06 Mon 10:00]\n"
               "#+filetags: :public:\n\n"
               "* Draft :noexport:\n#+agent_draft: t\n\n"
               "* Exported After Draft\n"
               "#+agent_draft: t\n"
               "#+agent_source: [[id:40000000-0000-0000-0000-000000000001]]\n"
               "Oops.\n"))
      (should (= (length (cashpw-blog--verify-source-org-file leaked-src)) 2))
      (should-error
       (cashpw-blog-export-all :notes-dir notes-dir :site-dir site-dir
                               :transclude-allowlist nil :dry-run t :verify-hugo nil)))))

;;; 8. Flashcard Exclusion, `:REVIEW_DATA:' Guard, and Subheading Attachment Inheritance

(ert-deftest cashpw-blog-test-fc-exclusion-review-data-and-subheading-attachment ()
  "Verify `:fc:' outside `:noexport:' and `:REVIEW_DATA:' never leak, and subheading `attachment:' links resolve."
  (cashpw-blog-test--with-temp-dir root
    (let* ((notes-dir (expand-file-name "notes" root))
           (site-dir (expand-file-name "site" root))
           (id-note "50000000-0000-0000-0000-000000000001")
           (id-fc "50000000-0000-0000-0000-000000000002")
           (src (expand-file-name "fc_guard.org" notes-dir)))
      (make-directory (expand-file-name "content/posts" site-dir) t)
      (cashpw-blog-test--write-file
       (expand-file-name "attachments/50/000000-0000-0000-0000-000000000001/sub.png"
                         notes-dir)
       "\211PNG\r\n\032\n")
      (cashpw-blog-test--write-file
       src
       (concat ":PROPERTIES:\n"
               ":ID:       " id-note "\n"
               ":END:\n"
               "#+title: Flashcard Guard Note\n"
               "#+date: [2026-12-24 Thu 08:00]\n"
               "#+filetags: :public:\n\n"
               "Public intro.\n\n"
               "* Exported Section\n"
               ":REVIEW_DATA:\n"
               "| position | state | step | stability | difficulty | due | last-review |\n"
               "|----------+-------+------+-----------+------------+-----+-------------|\n"
               "| front | 2 | nil | 12.0 | 5.0 | 2027-01-01T00:00:00Z | 2026-01-01T00:00:00Z |\n"
               ":END:\n"
               "Subheading inherited attachment: [[attachment:sub.png]]\n\n"
               "* Unguarded Flashcards\n"
               "** Secret Flashcard Prompt :fc:\n"
               ":PROPERTIES:\n"
               ":ID:       " id-fc "\n"
               ":FC_CREATED: 2026-01-01T00:00:00Z\n"
               ":FC_TYPE: double\n"
               ":FC_ALGO: fsrs6\n"
               ":END:\n"
               ":REVIEW_DATA:\n"
               "| position | state | step | stability | difficulty | due | last-review |\n"
               "|----------+-------+------+-----------+------------+-----+-------------|\n"
               "| front | 2 | nil | 50.0 | 4.5 | 2027-02-01T00:00:00Z | 2026-02-01T00:00:00Z |\n"
               ":END:\n"
               "Secret prompt text.\n\n"
               "*** Back\n"
               "Secret flashcard answer.\n"))
      ;; Scanner excludes `:fc:' heading ID from public `id->loc' and marks it private.
      (let ((idx (cashpw-blog-build-index notes-dir)))
        (should-not (gethash id-fc (cashpw-blog-index-id->loc idx)))
        (should (gethash id-fc (cashpw-blog-index-private-ids idx))))
      ;; Export succeeds with zero leaks and resolves subheading attachment via inheritance.
      (let ((res (cashpw-blog-export-all :notes-dir notes-dir
                                         :site-dir site-dir
                                         :transclude-allowlist nil
                                         :verify-hugo nil)))
        (should (= (plist-get res :exported) 1)))
      (let ((md (cashpw-blog-test--read-file
                 (expand-file-name "content/posts/fc_guard.md" site-dir))))
        (should (string-match-p "Public intro\\." md))
        (should (string-match-p "/ox-hugo/sub\\.png" md))
        (should (file-exists-p (expand-file-name "static/ox-hugo/sub.png" site-dir)))
        (should-not (string-match-p "Secret Flashcard Prompt\\|Secret prompt text\\|Secret flashcard answer" md))
        (should-not (string-match-p "REVIEW_DATA\\|position.*state.*step" md))
        (should-not (string-match-p id-fc md)))
      ;; Verifier fails closed on raw `:REVIEW_DATA:' or rendered FSRS-6/SM-2 table,
      ;; while permitting inline code mentions like `:REVIEW_DATA:`.
      (let ((known (make-hash-table :test 'equal))
            (priv (make-hash-table :test 'equal))
            (bad-drawer (expand-file-name "bad_drawer.md" root))
            (bad-table (expand-file-name "bad_table.md" root))
            (bad-sm2 (expand-file-name "bad_sm2.md" root))
            (ok-code (expand-file-name "ok_code.md" root)))
        (cashpw-blog-test--write-file bad-drawer "+++\ntitle = \"Bad\"\n+++\n:REVIEW_DATA:\n")
        (cashpw-blog-test--write-file bad-table "+++\ntitle = \"Bad\"\n+++\n| position | state | step |\n|---|---|---|\n")
        (cashpw-blog-test--write-file bad-sm2 "+++\ntitle = \"Bad\"\n+++\n| position | ease | box |\n|---|---|---|\n")
        (cashpw-blog-test--write-file ok-code "+++\ntitle = \"Ok\"\n+++\nDiscussing `:REVIEW_DATA:` in code.\n")
        (should (cashpw-blog--verify-staged-file bad-drawer site-dir known priv))
        (should (cashpw-blog--verify-staged-file bad-table site-dir known priv))
        (should (cashpw-blog--verify-staged-file bad-sm2 site-dir known priv))
        (should-not (cashpw-blog--verify-staged-file ok-code site-dir known priv))))))

(provide 'cashpw-blog-test)
;;; cashpw-blog-test.el ends here
