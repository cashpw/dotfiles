(ert-deftest cashpw/centered-cursor-mode-wired-test ()
  "Verify `SPC t C' resolves and toggles `centered-cursor-mode' cleanly."
  (unless (and (fboundp 'cashpw/machine-p)
               (cashpw/machine-p 'personal-phone))
    (should (featurep 'mwheel))
    (let ((cmd (lookup-key doom-leader-map (kbd "t C"))))
      (should (eq cmd #'centered-cursor-mode))
      (should (commandp cmd))
      (let ((orig-buf (window-buffer (selected-window))))
        (with-temp-buffer
          (dotimes (i 40) (insert (format "line %d\n" i)))
          (goto-char (point-min))
          (unwind-protect
              (progn
                (set-window-buffer (selected-window) (current-buffer))
                (call-interactively cmd)
                (should centered-cursor-mode)
                (call-interactively cmd)
                (should-not centered-cursor-mode))
            (when (bound-and-true-p centered-cursor-mode)
              (centered-cursor-mode -1))
            (when (buffer-live-p orig-buf)
              (set-window-buffer (selected-window) orig-buf))))))))

(ert-deftest cashpw/persp-delete-frame-skips-dead-frame-test ()
  "Verify `persp-delete-frame' is guarded by `frame-live-p' and skips dead frames."
  (require 'persp-mode)
  (should (advice-member-p #'frame-live-p 'persp-delete-frame))
  (let* ((dead-frame (let ((after-make-frame-functions nil)
                           (delete-frame-functions nil))
                       (ignore-errors
                         (let ((f (make-frame)))
                           (delete-frame f)
                           f))))
         (deactivated-frames nil)
         (saved-frames nil)
         (logged-messages nil)
         (persp-before-deactivate-functions
          (list (lambda (type)
                  (when (eq type 'frame)
                    (push (selected-frame) deactivated-frames))))))
    (when dead-frame
      (should (framep dead-frame))
      (should-not (frame-live-p dead-frame)))
    (cl-letf (((symbol-function 'persp-frame-save-state)
               (lambda (frame &rest _)
                 (push frame saved-frames)))
              ((symbol-function 'persp--do-auto-action-if-needed)
               #'ignore)
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) logged-messages))))
      ;; Dead/non-live frames skip deactivation without logging an error.
      (when dead-frame
        (should-not (persp-delete-frame dead-frame)))
      (should-not (persp-delete-frame nil))
      (should-not (persp-delete-frame 'dead-frame-sentinel))
      (should (null deactivated-frames))
      (should (null saved-frames))
      (should-not (cl-some (lambda (msg)
                             (string-match-p "\\[persp-mode\\] Error" msg))
                           logged-messages))
      ;; Live frame still runs deactivation cleanly.
      (persp-delete-frame (selected-frame))
      (should (equal deactivated-frames (list (selected-frame))))
      (should (equal saved-frames (list (selected-frame)))))))

(ert-deftest cashpw/liberime-guard-test ()
  "Verify `liberime-load' `:before-while' guard and `cashpw/liberime-available-p'."
  (should (advice-member-p #'cashpw/liberime-load-guard-p 'liberime-load))
  (let* ((tmp-dir (make-temp-file "liberime-guard-test-" t))
         (fake-module (expand-file-name "liberime-core.so" tmp-dir))
         (fake-rime-src (expand-file-name "rime/src" tmp-dir))
         (fake-rime-header (expand-file-name "rime_api.h" fake-rime-src))
         (orig-locate (symbol-function 'locate-library))
         (orig-exists (symbol-function 'file-exists-p))
         (orig-exec (symbol-function 'executable-find)))
    (unwind-protect
        (progn
          (with-temp-file fake-module (insert ""))
          (make-directory fake-rime-src t)
          (with-temp-file fake-rime-header (insert ""))
          (unless (featurep 'liberime-core)
            (let ((process-environment (copy-sequence process-environment))
                  (liberime-module-file nil)
                  (liberime-auto-build t)
                  (module-file-suffix ".so"))
              (setenv "RIME_PATH" nil)
              (setenv "CPATH" nil)
              (setenv "C_INCLUDE_PATH" nil)
              (cl-letf (((symbol-function 'locate-library)
                         (lambda (library &rest args)
                           (unless (equal library "liberime-core")
                             (apply orig-locate library args))))
                        ((symbol-function 'file-exists-p)
                         (lambda (path)
                           (and (not (member path '("/usr/include/rime_api.h"
                                                    "/usr/local/include/rime_api.h")))
                                (funcall orig-exists path))))
                        ((symbol-function 'executable-find)
                         (lambda (cmd &rest args)
                           (if (member cmd '("gcc" "make"))
                               (concat "/usr/bin/" cmd)
                             (apply orig-exec cmd args)))))
                ;; Absent module and headers -> nil.
                (should-not (cashpw/liberime-available-p))
                ;; Explicit `liberime-module-file' -> non-nil even without auto-build.
                (let ((liberime-module-file fake-module)
                      (liberime-auto-build nil))
                  (should (cashpw/liberime-available-p)))
                ;; `$RIME_PATH/src/rime_api.h' -> non-nil iff auto-build is enabled.
                (setenv "RIME_PATH" (expand-file-name "rime" tmp-dir))
                (should (cashpw/liberime-available-p))
                (let ((liberime-auto-build nil))
                  (should-not (cashpw/liberime-available-p))))))
          ;; Advice skips automatic `liberime-load' when unavailable without popups,
          ;; while allowing explicit interactive `M-x liberime-load'.
          (require 'liberime)
          (let ((build-called nil)
                (popup-called nil)
                (preexisting-load-buf (get-buffer "*liberime load*"))
                (preexisting-help-buf (get-buffer "*liberime build help*")))
            (cl-letf (((symbol-function 'cashpw/liberime-available-p)
                       (lambda () nil))
                      ((symbol-function 'liberime-build)
                       (lambda (&rest _) (setq build-called t)))
                      ((symbol-function 'pop-to-buffer)
                       (lambda (&rest _) (setq popup-called t))))
              (let ((this-command 'evil-next-line))
                (should-not (liberime-load))
                (should-not build-called)
                (should-not popup-called)
                (unless preexisting-load-buf
                  (should-not (get-buffer "*liberime load*")))
                (unless preexisting-help-buf
                  (should-not (get-buffer "*liberime build help*"))))
              (let ((this-command 'liberime-load))
                (should (cashpw/liberime-load-guard-p))))))
      (when (file-directory-p tmp-dir)
        (delete-directory tmp-dir t)))))

(ert-deftest cashpw/display-guards-integration-test ()
  "Verify `cashpw-display-guards' attaches to real `.eln' packages and prevents hangs."
  (require 'cashpw-display-guards)
  (require 'popon)
  (require 'emojify)
  (require 'flymake-popon)
  (should (advice-member-p #'cashpw-display-guards--popon-make-framebuffer
                           'popon--make-framebuffer))
  (should (advice-member-p #'cashpw-display-guards--popon-buffer-visible-substring
                           'popon--buffer-visible-substring))
  (should (advice-member-p #'cashpw-display-guards--popon-render-lines
                           'popon--render-lines))
  (should (advice-member-p #'cashpw-display-guards--popon-make-overlays
                           'popon--make-overlays))
  (should (advice-member-p #'cashpw-display-guards--popon-redisplay-1
                           'popon--redisplay-1))
  (should (advice-member-p #'cashpw-display-guards--popon-x-y-at-posn
                           'popon-x-y-at-posn))
  (should (memq #'cashpw-display-guards--emojify-inhibit-p
                emojify-inhibit-in-buffer-functions))
  (should (advice-member-p #'cashpw-display-guards--emojify-images-available-p
                           'emojify--update-emojis-background-in-region))
  (should (advice-member-p #'cashpw-display-guards--emojify-display-emojis-in-region
                           'emojify-display-emojis-in-region))
  (should (advice-member-p #'cashpw-display-guards--flymake-popon-format-diagnostic
                           'flymake-popon-format-diagnostic))
  (should (advice-member-p #'cashpw-display-guards--flymake-popon-post-command
                           'flymake-popon--post-command))
  (should (advice-member-p #'cashpw-display-guards--flymake-popon-show
                           'flymake-popon--show))
  (should (advice-member-p #'cashpw-display-guards--flymake-popon-update-if-shown
                           'flymake-popon--update-if-shown))
  (should (advice-member-p #'cashpw-display-guards--flymake-popon-mode-after
                           'flymake-popon-mode))
  ;; Live `.eln' `popon-create' / `popon--redisplay-1' on an invisible-at-end buffer.
  (save-window-excursion
    (let ((buf (generate-new-buffer " *display-guards-popon*"))
          (pop nil))
      (unwind-protect
          (with-current-buffer buf
            (dotimes (i 25)
              (insert (format "row-%02d visible text\n" i)))
            (let ((inv-beg (save-excursion (goto-char (point-min)) (forward-line 4) (point)))
                  (inv-end (save-excursion (goto-char (point-min)) (forward-line 12) (point))))
              (put-text-property inv-beg inv-end 'invisible 'hidden))
            (setq-local buffer-invisibility-spec '(hidden))
            (set-window-buffer (selected-window) buf)
            (setq pop (popon-create "diag" '(0 . 0) (selected-window) buf))
            (popon-redisplay)
            (should (popon-live-p pop)))
        (when (popon-live-p pop)
          (popon-kill pop))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))
  ;; Live `.eln' `flymake-popon-format-diagnostic' long-token wrap bound.
  (with-temp-buffer
    (let* ((flymake-popon-width 30)
           (diag (flymake-make-diagnostic
                  (current-buffer) 1 1 :warning
                  (concat "https://example.com/" (make-string 120 ?x))))
           (formatted (flymake-popon-format-diagnostic diag)))
      (should (<= (length (split-string formatted "\n")) 8))))
  ;; On non-image displays under `image' style, `emojify-buffer-p' is nil.
  (with-temp-buffer
    (let ((emojify-display-style 'image))
      (unless (display-images-p)
        (should-not (emojify-buffer-p (current-buffer)))))))

(ert-deftest cashpw/hang-debug-wired-test ()
  "Verify `cashpw-hang-debug' is loaded and installed on `debug'."
  (should (featurep 'cashpw-hang-debug))
  (should (eq debug-on-event 'sigusr2))
  (should (advice-member-p #'cashpw-hang-debug--around-debug 'debug)))

(ert-deftest cashpw/vertico-window-width-fallback-test ()
  "Verify `vertico--window-width' never returns nil on unshown buffers."
  (require 'vertico)
  (should (advice-member-p #'cashpw/vertico--window-width-fallback
                           'vertico--window-width))
  (should (= (cashpw/vertico--window-width-fallback 42) 42))
  (with-temp-buffer
    (let ((w (vertico--window-width)))
      (should (and (integerp w) (> w 0))))))

;;; gptel UX Foundation Tests

(ert-deftest cashpw/gptel-strip-rewrite-fences-prog-mode-test ()
  "Strip lone outer Markdown fences in `prog-mode' buffers."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "```elisp\n(defun foo () 1)\n```\n")
    (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
    (should (equal (buffer-string) "(defun foo () 1)\n")))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "```python\ndef add(a, b):\n    return a + b\n```")
    (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
    (should (equal (buffer-string) "def add(a, b):\n    return a + b")))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "\n  ````\n  (list 1 2)\n  ````\n\n")
    (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
    (should (equal (buffer-string) "  (list 1 2)\n")))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "```go\ns := \"```\"\n```\n")
    (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
    (should (equal (buffer-string) "s := \"```\"\n")))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "```python\n```")
    (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
    (should (equal (buffer-string) "")))
  ;; Simulate `gptel-rewrite' `proc-buf' which sets `major-mode' directly.
  (with-temp-buffer
    (setq major-mode 'emacs-lisp-mode)
    (insert "```elisp\n(+ 1 2)\n```")
    (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
    (should (equal (buffer-string) "(+ 1 2)"))))

(ert-deftest cashpw/gptel-strip-rewrite-fences-preserves-safe-cases-test ()
  "Leave multi-block, prose-prefixed, unclosed, inline, and non-prog buffers intact."
  (let ((multi "```python\nx = 1\n```\ntext\n```python\ny = 2\n```\n")
        (prose "Updated version:\n```python\nx = 1\n```\n")
        (unclosed "```python\nx = 1\n")
        (inline "```foo```")
        (org-src "#+begin_src python\nx = 1\n#+end_src\n")
        (org-md "```python\nx = 1\n```\n"))
    (dolist (input (list multi prose unclosed inline))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert input)
        (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
        (should (equal (buffer-string) input))))
    (dolist (input (list org-src org-md))
      (with-temp-buffer
        (org-mode)
        (insert input)
        (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
        (should (equal (buffer-string) input))))
    (with-temp-buffer
      (text-mode)
      (insert org-md)
      (cashpw/gptel-strip-rewrite-fences (point-min) (point-max))
      (should (equal (buffer-string) org-md)))))

(defun cashpw/gptel-test--make-self-managed-backend (name models)
  "Construct a test `gptel-backend' subclass with NAME and MODELS.
Defines the struct lazily at runtime so `tests.el' loads cleanly under
`emacs --batch -Q' even when `gptel' is not on `load-path'."
  (require 'gptel)
  (unless (fboundp 'make-cashpw-test--self-managed-backend)
    (eval '(cl-defstruct (cashpw-test--self-managed-backend
                          (:include gptel-backend)))
          t))
  (funcall #'make-cashpw-test--self-managed-backend
           :name name :models models))

(ert-deftest cashpw/gptel-skip-auto-prompt-effective-backend-test ()
  "Resolve effective backend across buffer, Org props, and inline `@preset'."
  (require 'gptel)
  (require 'gptel-org)
  (let* ((custom-backend (cashpw/gptel-test--make-self-managed-backend
                          "CustomAgent" '(agent-default)))
         (gemini-backend (gptel-get-backend "Gemini"))
         (gptel--known-backends (cons (cons "CustomAgent" custom-backend)
                                      gptel--known-backends))
         (gptel--known-presets (cons '(custom-agent :backend "CustomAgent")
                                     gptel--known-presets))
         (cashpw/gptel-skip-auto-prompt-backend-types
          '(unloaded-nonexistent-backend cashpw-test--self-managed-backend)))
    ;; Global Gemini backend does not skip; unloaded type symbol does not error.
    (let ((gptel-backend gemini-backend))
      (with-temp-buffer
        (should-not (cashpw/gptel-skip-auto-prompt-p)))
      ;; Headingless Org buffer falls back cleanly to global backend.
      (with-temp-buffer
        (org-mode)
        (insert "Plain headingless text\n")
        (goto-char (point-max))
        (should-not (cashpw/gptel-skip-auto-prompt-p)))
      ;; Org GPTEL_BACKEND overrides global backend.
      (with-temp-buffer
        (org-mode)
        (insert "* Chat\n:PROPERTIES:\n:GPTEL_BACKEND: CustomAgent\n:END:\nHi\n")
        (goto-char (point-max))
        (should (eq (cashpw/gptel--effective-backend) custom-backend))
        (should (cashpw/gptel-skip-auto-prompt-p)))
      ;; Org GPTEL_PRESET resolves preset's :backend.
      (with-temp-buffer
        (org-mode)
        (insert "* Chat\n:PROPERTIES:\n:GPTEL_PRESET: custom-agent\n:END:\nHi\n")
        (goto-char (point-max))
        (should (eq (cashpw/gptel--effective-backend) custom-backend))
        (should (cashpw/gptel-skip-auto-prompt-p)))
      ;; Inline @preset overrides buffer backend for the pending user turn.
      (with-temp-buffer
        (insert "Earlier turn\n")
        (insert (propertize "Earlier reply\n" 'gptel 'response))
        (insert "@custom-agent explain this")
        (goto-char (point-max))
        (should (eq (cashpw/gptel--effective-backend) custom-backend))
        (should (cashpw/gptel-skip-auto-prompt-p)))
      ;; Earlier-turn @preset before a response does not leak into the next turn.
      (with-temp-buffer
        (insert "@custom-agent earlier turn\n")
        (insert (propertize "Earlier reply\n" 'gptel 'response))
        (insert "Follow-up without preset")
        (goto-char (point-max))
        (should (eq (cashpw/gptel--effective-backend) gemini-backend))
        (should-not (cashpw/gptel-skip-auto-prompt-p))))))

(ert-deftest cashpw/gptel-send-auto-prompt-seam-test ()
  "Verify `cashpw/gptel-send' honors skip list, default prompt, explicit prompts, and `C-u'."
  (require 'gptel)
  (let* ((custom-backend (cashpw/gptel-test--make-self-managed-backend
                          "CustomAgent" '(agent-default)))
         (gemini-backend (gptel-get-backend "Gemini"))
         (cashpw/gptel-skip-auto-prompt-backend-types
          '(cashpw-test--self-managed-backend))
         (llm-prompts-prompt--default "DEFAULT-PROMPT")
         (sent-system nil))
    (cl-letf (((symbol-function 'gptel-send)
               (lambda (&optional _)
                 (setq sent-system gptel-system-prompt))))
      ;; Skip backend preserves existing `gptel-system-prompt' interactively.
      (let ((gptel-backend custom-backend)
            (gptel-system-prompt "KEEP-ME")
            (current-prefix-arg nil))
        (setq sent-system nil)
        (call-interactively #'cashpw/gptel-send)
        (should (equal sent-system "KEEP-ME")))
      ;; Skip backend preserves existing `gptel-system-prompt' non-interactively.
      (let ((gptel-backend custom-backend)
            (gptel-system-prompt "KEEP-ME"))
        (setq sent-system nil)
        (cashpw/gptel-send)
        (should (equal sent-system "KEEP-ME")))
      ;; Direct backend applies `llm-prompts-prompt--default' interactively.
      (let ((gptel-backend gemini-backend)
            (gptel-system-prompt "KEEP-ME")
            (current-prefix-arg nil))
        (setq sent-system nil)
        (call-interactively #'cashpw/gptel-send)
        (should (equal sent-system "DEFAULT-PROMPT")))
      ;; Direct backend applies `llm-prompts-prompt--default' non-interactively.
      (let ((gptel-backend gemini-backend)
            (gptel-system-prompt "KEEP-ME"))
        (setq sent-system nil)
        (cashpw/gptel-send)
        (should (equal sent-system "DEFAULT-PROMPT")))
      ;; Explicit empty prompt (e.g., YouTube flow) still overrides.
      (let ((gptel-backend custom-backend)
            (gptel-system-prompt "KEEP-ME"))
        (setq sent-system nil)
        (cashpw/gptel-send "")
        (should (equal sent-system "")))
      ;; Explicit custom prompt (e.g., follow-up flow) still overrides.
      (let ((gptel-backend custom-backend)
            (gptel-system-prompt "KEEP-ME"))
        (setq sent-system nil)
        (cashpw/gptel-send "FOLLOW-UP")
        (should (equal sent-system "FOLLOW-UP")))
      ;; Interactive prefix arg sends empty system prompt.
      (let ((gptel-backend gemini-backend)
            (gptel-system-prompt "KEEP-ME")
            (current-prefix-arg '(4)))
        (setq sent-system nil)
        (call-interactively #'cashpw/gptel-send)
        (should (equal sent-system ""))))))

(ert-deftest cashpw/gptel-quick-no-max-tokens-test ()
  "Verify `gptel-quick' clears `gptel-max-tokens' and keeps `gptel-use-curl'."
  (require 'gptel-quick)
  (let ((captured-max-tokens :unset)
        (captured-use-curl :unset)
        (captured-backend nil)
        (captured-model nil)
        (gptel-use-curl t))
    (cl-letf (((symbol-function 'gptel-request)
               (lambda (&rest _)
                 (setq captured-max-tokens gptel-max-tokens
                       captured-use-curl gptel-use-curl
                       captured-backend gptel-backend
                       captured-model gptel-model))))
      (gptel-quick "hello world" 20)
      (should (null captured-max-tokens))
      (should (eq captured-use-curl t))
      (should (eq captured-backend (gptel-get-backend "Gemini")))
      (should (eq captured-model 'gemini-flash-latest)))))

(ert-deftest cashpw/gptel-set-model-atomic-scope-test ()
  "Verify `cashpw/gptel-set-model' sets backend and model atomically per scope."
  (require 'gptel)
  (let* ((orig-backend (default-value 'gptel-backend))
         (orig-model (default-value 'gptel-model))
         (gemini (gptel-get-backend "Gemini"))
         (alt-backend (cashpw/gptel-test--make-self-managed-backend
                       "AltBackend" '(alt-model))))
    (unwind-protect
        (with-temp-buffer
          ;; Buffer-local switch leaves global defaults untouched.
          (cashpw/gptel-set-model alt-backend 'alt-model t)
          (should (local-variable-p 'gptel-backend))
          (should (local-variable-p 'gptel-model))
          (should (eq gptel-backend alt-backend))
          (should (eq gptel-model 'alt-model))
          (should (eq (default-value 'gptel-backend) orig-backend))
          (should (eq (default-value 'gptel-model) orig-model))
          ;; Global switch clears buffer-local overrides and updates defaults.
          (cashpw/gptel-set-model gemini 'gemini-pro-latest nil)
          (should-not (local-variable-p 'gptel-backend))
          (should-not (local-variable-p 'gptel-model))
          (should (eq gptel-backend gemini))
          (should (eq gptel-model 'gemini-pro-latest))
          (should (eq (default-value 'gptel-backend) gemini))
          (should (eq (default-value 'gptel-model) 'gemini-pro-latest)))
      (setq-default gptel-backend orig-backend
                    gptel-model orig-model))))

(ert-deftest cashpw/browser-wired-test ()
  "Verify Doom browser routing, `SPC o b' binding, hook, and search engines."
  (require 'browse-url)
  (should (memq #'cashpw-browser-record-eww-url eww-after-render-hook))
  (should-not (commandp #'cashpw-browser-record-eww-url))
  (should (eq (keymap-lookup doom-leader-map "o b") #'cashpw-browser-select-url))
  (should (eq browse-url-browser-function #'eww-browse-url))
  (should (eq (browse-url-select-handler "https://reddit.com/r/emacs")
              #'browse-url-default-browser))
  (should (eq (browse-url-select-handler "https://accounts.google.com/signin")
              #'browse-url-default-browser))
  (should-not (browse-url-select-handler "https://example.org/article"))
  (require 'cashpw-browser)
  (should (equal (mapcar (lambda (e) (plist-get e :id))
                         cashpw-browser-search-engines)
                 '(duckduckgo isbn imdb wikipedia)))
  (should (equal cashpw-browser-url-history-exclude-patterns
                 '("isbnsearch\\.org"))))

(ert-deftest cashpw/jjdescription-description-empty-p-test ()
  "Verify JJ description emptiness checks comments, whitespace, prefixes, and ignore-rest."
  (with-temp-buffer
    (insert "JJ: Change ID: abcdef12\nJJ: This commit contains the following changes:\nJJ:     M foo.el\n")
    (should (cashpw/jjdescription-description-empty-p)))
  (with-temp-buffer
    (insert "   \n\t\nJJ: comment\n  \n")
    (should (cashpw/jjdescription-description-empty-p)))
  (with-temp-buffer
    (insert "Add feature\n\nJJ: comment\n")
    (should-not (cashpw/jjdescription-description-empty-p)))
  (with-temp-buffer
    (insert "\nJJ: comment\nJJ: ignore-rest\ndiff --git a/foo.el b/foo.el\n+bar\n")
    (should (cashpw/jjdescription-description-empty-p)))
  (with-temp-buffer
    (insert "Summary before diff\nJJ: ignore-rest\ndiff --git a/foo.el b/foo.el\n")
    (should-not (cashpw/jjdescription-description-empty-p)))
  (let ((majutsu-jjdescription-comment-prefix "#"))
    (with-temp-buffer
      (insert "\n# custom comment\n")
      (should (cashpw/jjdescription-description-empty-p)))
    (with-temp-buffer
      (insert "JJ: treated as content under custom prefix\n")
      (should-not (cashpw/jjdescription-description-empty-p)))))

(ert-deftest cashpw/jjdescription-maybe-insert-state-test ()
  "Verify Evil insert state activates only for empty JJ descriptions."
  (let ((insert-calls 0))
    (cl-letf (((symbol-function 'evil-insert-state)
               (lambda (&rest _) (setq insert-calls (1+ insert-calls)))))
      (with-temp-buffer
        (insert "\nJJ: comment\n")
        (cashpw/jjdescription-maybe-insert-state)
        (should (= insert-calls 1)))
      (with-temp-buffer
        (insert "Existing description\n\nJJ: comment\n")
        (cashpw/jjdescription-maybe-insert-state)
        (should (= insert-calls 1))))))

(ert-deftest cashpw/majutsu-wired-test ()
  "Verify `SPC j' bindings, `majutsu-diff-refine-hunk', and description hook."
  (dolist (spec '(("j j" . majutsu)
                  ("j f" . cashpw/jj-open-altered-file)
                  ("j d" . majutsu-diff)
                  ("j b" . majutsu-bookmark)
                  ("j o" . majutsu-op-log)
                  ("j a" . majutsu-annotate-addition)
                  ("j ?" . majutsu-dispatch)))
    (let ((cmd (lookup-key doom-leader-map (kbd (car spec)))))
      (should (eq cmd (cdr spec)))
      (should (commandp cmd))))
  (when (featurep 'server)
    (should (featurep 'majutsu-jjdescription)))
  (require 'majutsu)
  (should (eq majutsu-diff-refine-hunk t))
  (should (memq #'cashpw/jjdescription-maybe-insert-state
                majutsu-jjdescription-setup-hook))
  (should (memq #'bug-reference-mode
                majutsu-jjdescription-setup-hook)))

(ert-deftest cashpw/prose-setup-wired-test ()
  "Verify `cashpw-prose' wires `.jjdescription', hooks, Eglot, and Evil keys."
  (require 'cashpw-prose)
  (should (equal (assoc "\\.jjdescription\\'" auto-mode-alist)
                 '("\\.jjdescription\\'" . text-mode)))
  (should (eq (get 'cashpw-prose-flymake 'flymake-always-safe) t))
  (unless (and (fboundp 'cashpw/machine-p)
               (cashpw/machine-p 'personal-phone))
    (when (cashpw-prose--resolve-harper)
      (should (eq (car (cdr (eglot--lookup-mode 'org-mode)))
                  'cashpw-prose-harper-server))
      (should (eq (car (cdr (eglot--lookup-mode 'markdown-mode)))
                  'cashpw-prose-harper-server))
      (should (eq (car (cdr (eglot--lookup-mode 'text-mode)))
                  'cashpw-prose-harper-server))
      (should-not (eq (car-safe (cdr (eglot--lookup-mode 'yaml-mode)))
                      'cashpw-prose-harper-server))
      (should (memq #'cashpw-prose--eglot-managed-mode-hook
                    eglot-managed-mode-hook)))
    (when (or (cashpw-prose--resolve-harper)
              (cashpw-prose--resolve-lint-prose))
      (should (memq #'cashpw-prose--enable-buffer org-mode-hook))
      (should (memq #'cashpw-prose--enable-buffer markdown-mode-hook))
      (should (memq #'cashpw-prose--enable-buffer text-mode-hook)))
    (when (featurep 'evil)
      (let ((buf (generate-new-buffer "prose-evil-test.org")))
        (unwind-protect
            (with-current-buffer buf
              (org-mode)
              (evil-local-mode 1)
              (evil-normal-state)
              (cashpw-prose-lint-mode 1)
              (should (eq (key-binding (kbd "zG"))
                          #'cashpw-prose-add-glossary-term))
              (should (eq (key-binding (kbd "]s"))
                          #'flymake-goto-next-error))
              (should (eq (key-binding (kbd "[s"))
                          #'flymake-goto-prev-error))
              (cashpw-prose-lint-mode -1)
              (cashpw-prose-harper-mode 1)
              (should (eq (key-binding (kbd "z="))
                          #'cashpw-prose-harper-correct-at-point))
              (should (eq (key-binding (kbd "zg"))
                          #'cashpw-prose-harper-add-word))
              (should (eq (key-binding (kbd "zG"))
                          #'cashpw-prose-add-glossary-term))
              (should (eq (key-binding (kbd "]s"))
                          #'flymake-goto-next-error))
              (should (eq (key-binding (kbd "[s"))
                          #'flymake-goto-prev-error))
              (cashpw-prose-harper-mode -1))
          (when (buffer-live-p buf)
            (kill-buffer buf)))))))

(ert-deftest cashpw/elisp-package-file-template-test ()
  "Verify standalone Elisp files expand the private `__package' template cleanly."
  (let* ((tmp-dir (make-temp-file "cashpw-elisp-pkg-tpl-" t))
         (pkg-file (expand-file-name "sample-pkg.el" tmp-dir))
         (compile-dir (expand-file-name "compile" tmp-dir))
         (compile-file (expand-file-name "sample-pkg.el" compile-dir))
         (compile-log-buf-name " *cashpw-elisp-pkg-tpl-compile-log*")
         (pkg-buf nil))
    (unwind-protect
        (progn
          ;; Expand before requiring `package-lint' (which loads `finder') so
          ;; any regression back to unbound `finder-known-keywords' fails here.
          (setq pkg-buf (find-file-noselect pkg-file))
          (with-current-buffer pkg-buf
            (should (eq major-mode 'emacs-lisp-mode))
            (should (equal (cl-find-if #'+file-template-p +file-templates-alist)
                           '(emacs-lisp-mode :trigger "__package")))
            (+file-templates-check-h)
            (yas-exit-all-snippets)
            ;; Confirm private snippet replaces Doom's built-in `__package' cleanly.
            (let ((matches
                   (cl-remove-if-not
                    (lambda (tpl) (equal (yas--template-key tpl) "__package"))
                    (yas--all-templates (yas--get-snippet-tables 'emacs-lisp-mode)))))
              (should (= (length matches) 1))
              (should (file-in-directory-p
                       (yas--template-load-file (car matches))
                       doom-user-dir)))
            (should (eq lexical-binding t))
            (let ((content (buffer-string)))
              (should-not (string-match-p "finder-known-keywords" content))
              (should-not (string-match-p "github\\.com/cashweaver" content))
              (should (string-match-p
                       "^;;; sample-pkg\\.el --- Description -\\*- lexical-binding: t; -\\*-$"
                       content))
              (should (string-match-p
                       "^;; Author: Cash Prokop-Weaver <cashbweaver@gmail\\.com>$"
                       content))
              (should (string-match-p "^;; Version: 0\\.1\\.0$" content))
              (should (string-match-p "^;; Package-Requires: ((emacs \"30\\.1\"))$" content))
              (should (string-match-p "^;; Keywords: convenience$" content))
              (should (string-match-p
                       "^;; URL: https://github\\.com/cashpw/sample-pkg$"
                       content))
              (should (string-match-p
                       "^;; SPDX-License-Identifier: GPL-3\\.0-or-later$"
                       content))
              (should (string-match-p "^(provide 'sample-pkg)$" content))
              (should (string-match-p "^;;; sample-pkg\\.el ends here$" content)))
            ;; Verify package metadata parsing.
            (require 'package)
            (let ((desc (package-buffer-info)))
              (should (eq (package-desc-name desc) 'sample-pkg))
              (should (equal (package-desc-version desc) '(0 1 0)))
              (should (equal (alist-get :url (package-desc-extras desc))
                             "https://github.com/cashpw/sample-pkg"))
              (should (equal (alist-get :keywords (package-desc-extras desc))
                             '("convenience"))))
            ;; Verify checkdoc with keyword validation enabled and isolated buffers.
            (require 'checkdoc)
            (let (checkdoc-errors)
              (let ((checkdoc-create-error-function
                     (lambda (text start end &optional unfixable)
                       (push (list text start end unfixable) checkdoc-errors)
                       nil))
                    (checkdoc-autofix-flag nil)
                    (checkdoc-generate-compile-warnings-flag nil)
                    (checkdoc-package-keywords-flag t)
                    (checkdoc-diagnostic-buffer
                     (generate-new-buffer " *cashpw-checkdoc-test*")))
                (unwind-protect
                    (checkdoc-current-buffer t)
                  (when (buffer-live-p checkdoc-diagnostic-buffer)
                    (kill-buffer checkdoc-diagnostic-buffer))))
              (should (null checkdoc-errors)))
            ;; Verify strict byte-compilation on an unvisited copy (avoids daemon
            ;; `y-or-n-p' prompts and `elisp-autofmt' save hooks).
            (make-directory compile-dir t)
            (write-region (point-min) (point-max) compile-file nil 'silent)
            (let ((byte-compile-error-on-warn t)
                  (noninteractive t)
                  (byte-compile-log-buffer compile-log-buf-name))
              (should (eq t (byte-compile-file compile-file))))
            ;; Verify `package-lint' passes cleanly (required after expansion).
            (require 'package-lint)
            (should (null (package-lint-buffer))))
          ;; Confirm adjacent Elisp file-template rules were not shadowed.
          (dolist (case (list
                         (cons (expand-file-name ".dir-locals.el" tmp-dir)
                               '("/\\.dir-locals\\.el$"))
                         (cons (expand-file-name "sample-pkg-test.el" tmp-dir)
                               '("-test\\.el$" :mode emacs-ert-mode))
                         (cons (expand-file-name "lisp/sample-lib.el" doom-user-dir)
                               '("\\.el$" :when +file-templates-in-emacs-dirs-p
                                 :trigger "__doom-module" :mode emacs-lisp-mode))))
            (with-temp-buffer
              (emacs-lisp-mode)
              (setq-local buffer-file-name (car case))
              (should (equal (cl-find-if #'+file-template-p +file-templates-alist)
                             (cdr case))))))
      (when (buffer-live-p pkg-buf)
        (with-current-buffer pkg-buf
          (set-buffer-modified-p nil))
        (kill-buffer pkg-buf))
      (when-let* ((log-buf (get-buffer compile-log-buf-name)))
        (kill-buffer log-buf))
      (when (file-directory-p tmp-dir)
        (delete-directory tmp-dir t)))))

(ert-deftest cashpw/biblio-wired-test ()
  "Verify `isbn' retirement and `cashpw-isbn'/`cashpw-biblio'/Citar/BibTeX wiring."
  (should-not (featurep 'isbn))
  (should-not (fboundp 'cashpw/isbn-select-from-buffer))
  (should-not (fboundp 'cashpw/format-cited-author-for-org-roam))
  (should-not (fboundp 'cashpw/citar-full-names))
  (should-not (fboundp 'cashpw/org-roam-add-citation-as-ref))
  (should-not (fboundp 'cashpw/string-normalize-length))
  (should (commandp #'cashpw-biblio-bibtex-clean-entry))
  (should (commandp #'cashpw-biblio-zotra-add-entry-from-eww))
  (should (commandp #'cashpw-biblio-google-books-add-citation))
  (should-not (commandp #'cashpw-biblio-format-authors))
  (require 'eww)
  (should (eq (lookup-key (evil-get-auxiliary-keymap eww-mode-map 'normal)
                          (kbd (concat doom-localleader-key " @")))
              #'cashpw-biblio-zotra-add-entry-from-eww))
  (require 'org)
  (should (eq (lookup-key (evil-get-auxiliary-keymap org-mode-map 'normal)
                          (kbd (concat doom-localleader-key " @ b")))
              #'cashpw-biblio-google-books-add-citation))
  (require 'oc)
  (should (equal org-cite-global-bibliography cashpw/bibliographies))
  (require 'citar)
  (should (equal citar-bibliography cashpw/bibliographies))
  (should (equal citar-notes-paths (list cashpw/path--notes-dir)))
  (should (equal (alist-get 'fn citar-display-transform-functions)
                 '(cashpw-biblio-format-authors)))
  (should (alist-get 'sn citar-display-transform-functions))
  (should (alist-get 'etal citar-display-transform-functions))
  (should (string-search "%fn" (alist-get 'main citar-templates)))
  (should (alist-get 'suffix citar-templates))
  (should (alist-get 'preview citar-templates))
  (should (alist-get 'note citar-templates))
  (require 'bibtex)
  (should (eq bibtex-dialect 'biblatex))
  (should (eq bibtex-autokey-titleword-case-convert-function #'capitalize))
  (dolist (entry-type '("Video" "Movie" "Artwork" "Audio"))
    (should (assoc-string entry-type (bibtex-entry-alist 'biblatex) t)))
  (should (advice-member-p #'cashpw-biblio-bibtex-autokey-get-year
                           'bibtex-autokey-get-year))
  (should (advice-member-p #'cashpw-biblio-bibtex-generate-autokey
                           'bibtex-generate-autokey))
  (require 'zotra)
  (should (equal zotra-after-get-bibtex-entry-hook
                 '(cashpw-biblio-bibtex-clean-entry)))
  (should (memq #'cashpw-biblio-zotra-redirect-youtube
                zotra-url-redirect-functions))
  (should (memq #'zotra-url-redirect--arxiv
                zotra-url-redirect-functions)))

(ert-deftest cashpw/org-rolodex-wired-test ()
  "Verify `org-rolodex' Doom wiring and retired `org-roam-contacts' glue."
  (should-not (fboundp 'org-roam-contacts--get-all))
  (should-not (fboundp 'cashpw/email-set-to))
  (should-not (fboundp 'cashpw/email-select-contact-email))
  (should (memq #'cashpw/org-rolodex-message-setup message-mode-hook))
  (require 'message)
  (with-temp-buffer
    (message-mode)
    (should (memq #'org-rolodex-message-completion-at-point
                  completion-at-point-functions))
    (should (eq (lookup-key (evil-get-auxiliary-keymap message-mode-map 'normal)
                            (kbd (concat doom-localleader-key " h t")))
                #'org-rolodex-message-set-to))
    (should (eq (lookup-key (evil-get-auxiliary-keymap message-mode-map 'normal)
                            (kbd (concat doom-localleader-key " h T")))
                #'org-rolodex-message-append-to))
    (should (eq (lookup-key (evil-get-auxiliary-keymap message-mode-map 'normal)
                            (kbd (concat doom-localleader-key " h c")))
                #'org-rolodex-message-set-cc))
    (should (eq (lookup-key (evil-get-auxiliary-keymap message-mode-map 'normal)
                            (kbd (concat doom-localleader-key " h C")))
                #'org-rolodex-message-append-cc))
    (should (eq (lookup-key (evil-get-auxiliary-keymap message-mode-map 'normal)
                            (kbd (concat doom-localleader-key " h b")))
                #'org-rolodex-message-set-bcc))
    (should (eq (lookup-key (evil-get-auxiliary-keymap message-mode-map 'normal)
                            (kbd (concat doom-localleader-key " h B")))
                #'org-rolodex-message-append-bcc)))
  (when (locate-library "org-rolodex")
    (require 'org-rolodex)
    (should (equal org-rolodex-files (list cashpw/path--notes-dir)))
    (should (eq org-rolodex-source-function #'org-rolodex-source-org-mem))))

;;; Note Directory and Filetag Tests

(ert-deftest cashpw/notes-buffer-p-test ()
  "Verify `cashpw/notes-buffer-p' matches roam and extra directories cleanly."
  (let ((org-roam-directory "/tmp/notes")
        (cashpw/notes-extra-directories '("/tmp/extra-notes")))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/notes/a.org")
      (should (cashpw/notes-buffer-p)))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/notes/nested/sub/a.org")
      (should (cashpw/notes-buffer-p)))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/extra-notes/a.org")
      (should (cashpw/notes-buffer-p)))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/extra-notes/nested/a.org")
      (should (cashpw/notes-buffer-p)))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/notes-other/a.org")
      (should-not (cashpw/notes-buffer-p)))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/extra-notes-other/a.org")
      (should-not (cashpw/notes-buffer-p)))
    (with-temp-buffer
      (setq-local buffer-file-name nil)
      (should-not (cashpw/notes-buffer-p))))
  (let* ((extra (list nil "/tmp/extra-notes" nil))
         (org-roam-directory nil)
         (cashpw/notes-extra-directories extra))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/extra-notes/a.org")
      (should (cashpw/notes-buffer-p)))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/notes/a.org")
      (should-not (cashpw/notes-buffer-p)))
    (should (equal extra (list nil "/tmp/extra-notes" nil))))
  (let ((org-roam-directory nil)
        (cashpw/notes-extra-directories '(nil)))
    (with-temp-buffer
      (setq-local buffer-file-name "/tmp/notes/a.org")
      (should-not (cashpw/notes-buffer-p)))))

(ert-deftest cashpw/notes-buffer-filetags-test ()
  "Verify reading, consolidating, inserting, and skipping verbatim filetags."
  ;; Reads case-insensitive keyword, preserves tag case, ignores raw blocks.
  (with-temp-buffer
    (insert ":PROPERTIES:\n:ID: abc\n:END:\n"
            "#+title: Demo\n"
            "#+FILETAGS: :Concept:meta:\n"
            "#+filetags: :meta:public:\n\n"
            "#+begin_src org\n"
            "#+filetags: :ignored:\n"
            "#+end_src\n\n"
            "* Heading\n"
            "#+filetags: :under_heading:\n")
    (should (equal (cashpw/notes-buffer-filetags) '("Concept" "meta" "public")))
    (cashpw/notes-buffer-set-filetags '("Concept" "meta" "public"))
    (should (equal (buffer-string)
                   (concat ":PROPERTIES:\n:ID: abc\n:END:\n"
                           "#+title: Demo\n"
                           "#+filetags: :Concept:meta:public:\n\n"
                           "#+begin_src org\n"
                           "#+filetags: :ignored:\n"
                           "#+end_src\n\n"
                           "* Heading\n"
                           "#+filetags: :under_heading:\n")))
    ;; Unchanged normalized tag set leaves buffer unmodified.
    (set-buffer-modified-p nil)
    (cashpw/notes-buffer-set-filetags '("public" "Concept" "meta"))
    (should-not (buffer-modified-p))
    ;; Removing all tags drops the header line without touching raw block or heading.
    (cashpw/notes-buffer-set-filetags nil)
    (should (equal (buffer-string)
                   (concat ":PROPERTIES:\n:ID: abc\n:END:\n"
                           "#+title: Demo\n\n"
                           "#+begin_src org\n"
                           "#+filetags: :ignored:\n"
                           "#+end_src\n\n"
                           "* Heading\n"
                           "#+filetags: :under_heading:\n"))))
  ;; Inserts after top properties drawer without a trailing newline.
  (with-temp-buffer
    (insert ":PROPERTIES:\n:ID: abc\n:END:")
    (cashpw/notes-buffer-set-filetags '("hastodo"))
    (should (equal (buffer-string)
                   ":PROPERTIES:\n:ID: abc\n:END:\n#+filetags: :hastodo:\n")))
  ;; Inserts after leading keywords and before a preamble raw block.
  (with-temp-buffer
    (insert "#+title: Demo\n#+begin_src org\n#+filetags: :ignored:\n#+end_src\n")
    (should-not (cashpw/notes-buffer-filetags))
    (cashpw/notes-buffer-set-filetags '("concept"))
    (should (equal (buffer-string)
                   "#+title: Demo\n#+filetags: :concept:\n#+begin_src org\n#+filetags: :ignored:\n#+end_src\n")))
  ;; Empty tag set with no existing header line is a no-op.
  (with-temp-buffer
    (insert "#+title: Demo\n")
    (set-buffer-modified-p nil)
    (cashpw/notes-buffer-set-filetags nil)
    (should-not (buffer-modified-p))))

(ert-deftest cashpw/org-roam-update-hastodo-tag-extra-directory-test ()
  "Verify `hastodo' tag updates for notes under `cashpw/notes-extra-directories'."
  (let ((org-roam-directory "/tmp/notes")
        (cashpw/notes-extra-directories '("/tmp/extra-notes")))
    (with-temp-buffer
      (unwind-protect
          (progn
            (org-mode)
            (setq-local buffer-file-name "/tmp/extra-notes/sample.org")
            (insert "#+title: Sample\n#+filetags: :concept:\n\n* TODO Follow up\n")
            (cashpw/org-roam-update-hastodo-tag)
            (should (equal (cashpw/notes-buffer-filetags) '("concept" "hastodo")))
            (goto-char (point-min))
            (re-search-forward "^\\* TODO Follow up\n")
            (replace-match "")
            (cashpw/org-roam-update-hastodo-tag)
            (should (equal (cashpw/notes-buffer-filetags) '("concept"))))
        (set-buffer-modified-p nil)))))

;;; Org TODO Management Tests

(ert-deftest
    cashpw/org-todo-done-archives-without-polluting-preceding-heading-test ()
  "Test marking task DONE archives without mutating preceding headline."
  (let* ((temp-file (make-temp-file "test-todo-done-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert
           (concat
            "* TODO [#2] Repeater Task Above\n"
            "SCHEDULED: <2026-10-19 Mon ++1w>\n"
            ":PROPERTIES:\n"
            ":EFFORT:   5m\n"
            ":LAST_REPEAT: [2026-10-14 Wed 07:00]\n"
            ":END:\n"
            ":LOGBOOK:\n"
            "- State \"RESCHEDULE\" from \"TODO\"       "
            "[2026-10-14 Wed 07:00]\n"
            ":END:\n"
            "* TODO Target Task Below\n"
            "SCHEDULED: <2026-10-14 Wed>\n"
            ":PROPERTIES:\n"
            ":Created: [2026-10-02 Fri 12:10]\n"
            ":END:\n"))
          (save-buffer)
          (goto-char (point-max))
          (re-search-backward "Target Task Below")
          (let ((this-command 'org-todo))
            (org-todo "DONE"))
          ;; Verify target task was archived
          (goto-char (point-min))
          (should-not (re-search-forward "Target Task Below" nil t))
          (should (file-exists-p archive-file))
          (with-current-buffer (find-file-noselect archive-file)
            (goto-char (point-min))
            (should (re-search-forward "Target Task Below" nil t))
            (should (equal (org-get-todo-state) "DONE"))
            (should (equal (org-entry-get (point) "ARCHIVE_TODO") "DONE")))
          ;; Verify preceding repeating task is 100% untouched
          (goto-char (point-min))
          (re-search-forward "Repeater Task Above")
          (should (equal (org-entry-get (point) "SCHEDULED")
                         "<2026-10-19 Mon ++1w>"))
          (should (equal (org-entry-get (point) "LAST_REPEAT")
                         "[2026-10-14 Wed 07:00]"))
          (should-not (string-match-p "State \"DONE\"" (buffer-string))))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest
    cashpw/org-todo-done-repeater-advances-and-does-not-archive-test ()
  "Test marking repeater task DONE advances schedule and does not archive."
  (let* ((temp-file (make-temp-file "test-todo-repeater-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (cl-letf (((symbol-function 'current-time)
                   (lambda () (encode-time 0 0 10 14 10 2026)))
                  ((symbol-function 'org-today)
                   (lambda () (time-to-days (encode-time 0 0 10 14 10 2026)))))
          (with-current-buffer (find-file-noselect temp-file)
            (org-mode)
            (insert
             (concat
              "* TODO [#2] Repeater Task\n"
              "SCHEDULED: <2026-10-19 Mon ++1w>\n"
              ":PROPERTIES:\n"
              ":EFFORT:   5m\n"
              ":LAST_REPEAT: [2026-10-14 Wed 07:00]\n"
              ":END:\n"))
            (save-buffer)
            (goto-char (point-min))
            (re-search-forward "Repeater Task")
            (let ((this-command 'org-todo))
              (org-todo "DONE"))
            ;; Verify task is still in buffer with state reset to TODO
            (goto-char (point-min))
            (should (re-search-forward "Repeater Task" nil t))
            (should (equal (org-get-todo-state) "TODO"))
            (should (equal (org-entry-get (point) "SCHEDULED")
                           "<2026-10-26 Mon ++1w>"))
            (should-not (equal (org-entry-get (point) "LAST_REPEAT")
                               "[2026-10-14 Wed 07:00]"))
            (should (string-match-p "State \"DONE\" +from \"TODO\""
                                    (buffer-string)))
            (should-not (file-exists-p archive-file))))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-kill-cuts-subtree-test ()
  "Test marking a task KILL cuts it without polluting the preceding heading."
  (let* ((temp-file (make-temp-file "test-todo-kill-" nil ".org")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert
           (concat
            "* TODO Task Above\n"
            ":PROPERTIES:\n"
            ":EFFORT:   5m\n"
            ":END:\n"
            "* TODO Task Below To Kill\n"))
          (save-buffer)
          (goto-char (point-max))
          (re-search-backward "Task Below To Kill")
          (let ((this-command 'org-todo))
            (org-todo "KILL"))
          ;; Verify task below was cut
          (goto-char (point-min))
          (should-not (re-search-forward "Task Below To Kill" nil t))
          ;; Verify task above has no logbook pollution
          (goto-char (point-min))
          (re-search-forward "Task Above")
          (should-not (string-match-p "State \"KILL\"" (buffer-string))))
      (when-let* ((buf (get-file-buffer temp-file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (when (file-exists-p temp-file) (delete-file temp-file)))))

(ert-deftest
    cashpw/org-todo-agenda-done-archives-and-removes-from-agenda-test ()
  "Test marking item DONE from agenda archives and removes it from agenda."
  (let* ((temp-file (make-temp-file "test-agenda-todo-sync-" nil ".org"))
         (archive-file (concat temp-file "_archive"))
         (org-agenda-files (list temp-file))
         (pre-existing-agenda (get-buffer org-agenda-buffer-name)))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect temp-file)
            (org-mode)
            (insert
             (concat
              "* TODO [#2] Repeater Task Above\n"
              "SCHEDULED: <2026-10-19 Mon ++1w>\n"
              ":PROPERTIES:\n"
              ":EFFORT:   5m\n"
              ":LAST_REPEAT: [2026-10-14 Wed 07:00]\n"
              ":END:\n"
              "* TODO Target Task To Complete\n"
              "SCHEDULED: <2026-10-14 Wed>\n"))
            (save-buffer))
          (org-agenda-list nil "2026-10-14" 'day)
          (let ((agenda-buf (get-buffer org-agenda-buffer-name)))
            (with-current-buffer agenda-buf
              (goto-char (point-min))
              (re-search-forward "Target Task To Complete")
              (org-agenda-todo "DONE")
              (should-not (string-match-p "Target Task To Complete"
                                          (buffer-string))))
            (with-current-buffer (find-file-noselect temp-file)
              (should-not (string-match-p "Target Task To Complete"
                                          (buffer-string)))
              (goto-char (point-min))
              (re-search-forward "Repeater Task Above")
              (should (equal (org-entry-get (point) "SCHEDULED")
                             "<2026-10-19 Mon ++1w>"))
              (should-not (string-match-p "State \"DONE\"" (buffer-string))))
            (with-current-buffer (find-file-noselect archive-file)
              (goto-char (point-min))
              (should (re-search-forward "Target Task To Complete" nil t))
              (should (equal (org-get-todo-state) "DONE"))
              (should (equal (org-entry-get (point) "ARCHIVE_TODO") "DONE")))))
      (when (and (not pre-existing-agenda)
                 (get-buffer org-agenda-buffer-name))
        (kill-buffer org-agenda-buffer-name))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-done-property-noop-test ()
  "Test marking task with CASHPW_ON_DONE=noop DONE reverts to TODO."
  (let* ((temp-file (make-temp-file "test-todo-noop-prop-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert
           (concat
            "* TODO Task With Noop Property\n"
            ":PROPERTIES:\n"
            ":CASHPW_ON_DONE: noop\n"
            ":END:\n"))
          (save-buffer)
          (goto-char (point-min))
          (re-search-forward "Task With Noop Property")
          (let ((this-command 'org-todo))
            (org-todo "DONE"))
          ;; Verify task is still in buffer and reverted to TODO
          (goto-char (point-min))
          (should (re-search-forward "Task With Noop Property" nil t))
          (should (equal (org-get-todo-state) "TODO"))
          (should-not (file-exists-p archive-file)))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-done-property-keep-test ()
  "Test marking task with CASHPW_ON_DONE=keep DONE keeps it as DONE."
  (let* ((temp-file (make-temp-file "test-todo-keep-prop-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert
           (concat
            "* TODO Task With Keep Property\n"
            ":PROPERTIES:\n"
            ":CASHPW_ON_DONE: keep\n"
            ":END:\n"))
          (save-buffer)
          (goto-char (point-min))
          (re-search-forward "Task With Keep Property")
          (let ((this-command 'org-todo))
            (org-todo "DONE"))
          ;; Verify task remains in buffer with DONE state
          (goto-char (point-min))
          (should (re-search-forward "Task With Keep Property" nil t))
          (should (equal (org-get-todo-state) "DONE"))
          (should-not (file-exists-p archive-file)))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-done-property-delete-test ()
  "Test marking task with CASHPW_ON_DONE=delete DONE deletes it."
  (let* ((temp-file (make-temp-file "test-todo-delete-prop-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert
           (concat
            "* TODO Task Above\n"
            "* TODO Task With Delete Property\n"
            ":PROPERTIES:\n"
            ":CASHPW_ON_DONE: delete\n"
            ":END:\n"))
          (save-buffer)
          (goto-char (point-max))
          (re-search-backward "Task With Delete Property")
          (let ((this-command 'org-todo))
            (org-todo "DONE"))
          ;; Verify task was cut/deleted from buffer
          (goto-char (point-min))
          (should-not (re-search-forward "Task With Delete Property" nil t))
          (should (re-search-forward "Task Above" nil t))
          (should-not (file-exists-p archive-file)))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-done-filetag-noop-test ()
  "Test marking task DONE in noop_on_done file reverts to TODO."
  (let* ((temp-file (make-temp-file "test-todo-noop-tag-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert "#+filetags: :noop_on_done:\n\n* TODO Task In Noop File\n")
          (save-buffer)
          (goto-char (point-min))
          (re-search-forward "Task In Noop File")
          (let ((this-command 'org-todo))
            (org-todo "DONE"))
          ;; Verify task is still in buffer and reverted to TODO
          (goto-char (point-min))
          (should (re-search-forward "Task In Noop File" nil t))
          (should (equal (org-get-todo-state) "TODO"))
          (should-not (file-exists-p archive-file)))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-done-filetag-keep-test ()
  "Test marking task DONE in keep_on_done file keeps it as DONE."
  (let* ((temp-file (make-temp-file "test-todo-keep-tag-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert "#+filetags: :keep_on_done:\n\n* TODO Task In Keep File\n")
          (save-buffer)
          (goto-char (point-min))
          (re-search-forward "Task In Keep File")
          (let ((this-command 'org-todo))
            (org-todo "DONE"))
          ;; Verify task remains in buffer with DONE state
          (goto-char (point-min))
          (should (re-search-forward "Task In Keep File" nil t))
          (should (equal (org-get-todo-state) "DONE"))
          (should-not (file-exists-p archive-file)))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-done-filetag-delete-test ()
  "Test marking task DONE in delete_on_done file deletes it."
  (let* ((temp-file (make-temp-file "test-todo-delete-tag-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert
           (concat
            "#+filetags: :delete_on_done:\n\n"
            "* TODO Task Above\n"
            "* TODO Task In Delete File\n"))
          (save-buffer)
          (goto-char (point-max))
          (re-search-backward "Task In Delete File")
          (let ((this-command 'org-todo))
            (org-todo "DONE"))
          ;; Verify task was cut/deleted from buffer
          (goto-char (point-min))
          (should-not (re-search-forward "Task In Delete File" nil t))
          (should (re-search-forward "Task Above" nil t))
          (should-not (file-exists-p archive-file)))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest
    cashpw/org-todo-agenda-done-noop-reverts-and-updates-agenda-test ()
  "Test marking agenda task DONE with noop_on_done reverts in file and agenda."
  (let* ((temp-file (make-temp-file "test-agenda-noop-" nil ".org"))
         (archive-file (concat temp-file "_archive"))
         (org-agenda-files (list temp-file))
         (pre-existing-agenda (get-buffer org-agenda-buffer-name)))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect temp-file)
            (org-mode)
            (insert
             (concat
              "#+filetags: :noop_on_done:\n\n"
              "* TODO Target Task To Noop\n"
              "SCHEDULED: <2026-10-14 Wed>\n"))
            (save-buffer))
          (org-agenda-list nil "2026-10-14" 'day)
          (let ((agenda-buf (get-buffer org-agenda-buffer-name)))
            (with-current-buffer agenda-buf
              (goto-char (point-min))
              (re-search-forward "Target Task To Noop")
              (org-agenda-todo "DONE")
              (goto-char (point-min))
              (should (re-search-forward "TODO Target Task To Noop" nil t)))
            (with-current-buffer (find-file-noselect temp-file)
              (goto-char (point-min))
              (should (re-search-forward "Target Task To Noop" nil t))
              (should (equal (org-get-todo-state) "TODO"))
              (should-not (string-match-p "State \"DONE\"" (buffer-string))))
            (should-not (file-exists-p archive-file))))
      (when (and (not pre-existing-agenda)
                 (get-buffer org-agenda-buffer-name))
        (kill-buffer org-agenda-buffer-name))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-done-with-note-archives-test ()
  "Test marking task DONE with note logging archives it after note store."
  (let* ((temp-file (make-temp-file "test-todo-note-" nil ".org"))
         (archive-file (concat temp-file "_archive")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert "* TODO Task With Note\n"
                  "SCHEDULED: <2026-10-14 Wed>\n"
                  ":PROPERTIES:\n"
                  ":Created: [2026-10-02 Fri 12:10]\n"
                  ":END:\n")
          (save-buffer)
          (goto-char (point-max))
          (re-search-backward "Task With Note")
          (let ((this-command 'org-todo)
                (org-log-done 'note))
            (org-todo "DONE")
            (org-add-log-note)
            (with-current-buffer "*Org Note*"
              (insert "Completed note details"))
            (org-store-log-note)
            (run-hooks 'post-command-hook))
          ;; Verify target task was archived
          (goto-char (point-min))
          (should-not (re-search-forward "Task With Note" nil t))
          (should (file-exists-p archive-file))
          (with-current-buffer (find-file-noselect archive-file)
            (goto-char (point-min))
            (should (re-search-forward "Task With Note" nil t))
            (should (re-search-forward "Completed note details" nil t)))
          ;; Verify hook is cleaned up
          (should-not org-after-note-stored-hook))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-agenda-done-with-note-archives-test ()
  "Test marking agenda task DONE with note archives after note store."
  (let* ((temp-file (make-temp-file "test-agenda-note-" nil ".org"))
         (archive-file (concat temp-file "_archive"))
         (org-agenda-files (list temp-file))
         (pre-existing-agenda (get-buffer org-agenda-buffer-name)))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect temp-file)
            (org-mode)
            (insert
             (concat
              "* TODO Agenda Task With Note\n"
              "SCHEDULED: <2026-10-14 Wed>\n"))
            (save-buffer))
          (org-agenda-list nil "2026-10-14" 'day)
          (let ((agenda-buf (get-buffer org-agenda-buffer-name)))
            (with-current-buffer agenda-buf
              (goto-char (point-min))
              (re-search-forward "Agenda Task With Note")
              (let ((this-command 'org-agenda-todo)
                    (org-log-done 'note))
                (org-agenda-todo "DONE")
                (org-add-log-note)
                (with-current-buffer "*Org Note*"
                  (insert "Agenda note completed"))
                (org-store-log-note)
                (run-hooks 'post-command-hook))
              (should-not (string-match-p "Agenda Task With Note"
                                          (buffer-string))))
            (with-current-buffer (find-file-noselect temp-file)
              (should-not (string-match-p "Agenda Task With Note"
                                          (buffer-string))))
            (with-current-buffer (find-file-noselect archive-file)
              (should (string-match-p "Agenda Task With Note" (buffer-string)))
              (should (string-match-p "Agenda note completed" (buffer-string))))
            (should-not org-after-note-stored-hook)))
      (when (and (not pre-existing-agenda)
                 (get-buffer org-agenda-buffer-name))
        (kill-buffer org-agenda-buffer-name))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-todo-agenda-kill-cuts-subtree-test ()
  "Test marking agenda task KILL cuts subtree and removes it from agenda."
  (let* ((temp-file (make-temp-file "test-agenda-kill-" nil ".org"))
         (org-agenda-files (list temp-file))
         (pre-existing-agenda (get-buffer org-agenda-buffer-name)))
    (unwind-protect
        (progn
          (with-current-buffer (find-file-noselect temp-file)
            (org-mode)
            (insert "* TODO Task Above\n"
                    "SCHEDULED: <2026-10-14 Wed>\n"
                    ":PROPERTIES:\n"
                    ":EFFORT:   5m\n"
                    ":END:\n"
                    "* TODO Agenda Task To Kill\n"
                    "SCHEDULED: <2026-10-14 Wed>\n")
            (save-buffer))
          (org-agenda-list nil "2026-10-14" 'day)
          (let ((agenda-buf (get-buffer org-agenda-buffer-name)))
            (with-current-buffer agenda-buf
              (goto-char (point-min))
              (re-search-forward "Agenda Task To Kill")
              (org-agenda-todo "KILL")
              (should-not (string-match-p "Agenda Task To Kill"
                                          (buffer-string))))
            (with-current-buffer (find-file-noselect temp-file)
              (should-not (string-match-p "Agenda Task To Kill"
                                          (buffer-string)))
              (goto-char (point-min))
              (re-search-forward "Task Above")
              (should-not (string-match-p "State \"KILL\"" (buffer-string))))))
      (when (and (not pre-existing-agenda)
                 (get-buffer org-agenda-buffer-name))
        (kill-buffer org-agenda-buffer-name))
      (when-let* ((buf (get-file-buffer temp-file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (when (file-exists-p temp-file) (delete-file temp-file)))))

(ert-deftest cashpw/org-todo-note-abort-cleans-up-hook-test ()
  "Test aborting a log note cleans up the installed hook callback."
  (let* ((temp-file (make-temp-file "test-note-abort-" nil ".org")))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert "* TODO Task Aborting Note\n")
          (save-buffer)
          (goto-char (point-min))
          (re-search-forward "Task Aborting Note")
          (let ((this-command 'org-todo)
                (org-log-done 'note))
            (org-todo "DONE")
            (org-add-log-note)
            (with-current-buffer "*Org Note*"
              (org-kill-note-or-show-branches))
            (run-hooks 'post-command-hook))
          ;; Task should not be archived or cut
          (goto-char (point-min))
          (should (re-search-forward "Task Aborting Note" nil t))
          ;; Hook should be removed cleanly
          (should-not org-after-note-stored-hook))
      (when-let* ((buf (get-file-buffer temp-file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (when (file-exists-p temp-file) (delete-file temp-file)))))

(ert-deftest
    cashpw/org-todo-done-delayed-note-archives-after-store-test ()
  "Test marking task DONE requiring note archives only after storing note."
  (let* ((temp-file (make-temp-file "test-todo-delayed-note-" nil ".org"))
         (archive-file (concat temp-file "_archive"))
         (org-log-done 'note))
    (unwind-protect
        (with-current-buffer (find-file-noselect temp-file)
          (org-mode)
          (insert "* TODO Target Task Requiring Note\n")
          (save-buffer)
          (goto-char (point-min))
          (re-search-forward "Target Task Requiring Note")
          (let ((this-command 'org-todo))
            (org-todo "DONE")
            (save-current-buffer
              (org-add-log-note)))
          ;; Verify note buffer is active and task is not yet archived
          (should (equal (org-get-todo-state) "DONE"))
          (should-not (file-exists-p archive-file))
          (let ((note-buf (get-buffer "*Org Note*")))
            (should (buffer-live-p note-buf))
            (with-current-buffer note-buf
              (insert "Note explaining completion")
              (org-store-log-note))
            (run-hooks 'post-command-hook))
          ;; Verify task was archived with metadata and note preserved
          (goto-char (point-min))
          (should-not (re-search-forward "Target Task Requiring Note" nil t))
          (should (file-exists-p archive-file))
          (with-current-buffer (find-file-noselect archive-file)
            (goto-char (point-min))
            (should (re-search-forward "Target Task Requiring Note" nil t))
            (should (equal (org-get-todo-state) "DONE"))
            (should (equal (org-entry-get (point) "ARCHIVE_TODO") "DONE"))
            (should (string-match-p "Note explaining completion"
                                    (buffer-string)))))
      (when-let* ((note-buf (get-buffer "*Org Note*")))
        (kill-buffer note-buf))
      (dolist (f (list archive-file temp-file))
        (when-let* ((buf (get-file-buffer f)))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))
        (when (file-exists-p f) (delete-file f))))))

(ert-deftest cashpw/org-agenda-item-tags-marker-fallback-test ()
  "Verify marker-based fallback path when 'tags property is absent."
  (with-temp-buffer
    (org-mode)
    (insert "* Task :work:personal:\n")
    (let* ((marker (copy-marker (point-min)))
           (item (propertize "Task" 'org-marker marker)))
      (should (equal (cashpw/org-agenda-item-tags item) '("work" "personal"))))))

(ert-deftest cashpw/org-agenda-item-has-week-tag-p-test ()
  "Verify cashpw/org-agenda-item-has-week-tag-p detects YYYYwWW tags."
  (let ((item-with-week-tag (propertize "Task 1" 'tags '("work" "2026w22")))
        (item-without-week-tag (propertize "Task 2" 'tags '("work" "personal")))
        (item-with-malformed-tag (propertize "Task 3" 'tags '("2026w2" "2026w222"))))
    (should (cashpw/org-agenda-item-has-week-tag-p item-with-week-tag))
    (should-not (cashpw/org-agenda-item-has-week-tag-p item-without-week-tag))
    (should-not (cashpw/org-agenda-item-has-week-tag-p item-with-malformed-tag))))

(ert-deftest cashpw/org-agenda-item-future-week-p-test ()
  "Verify cashpw/org-agenda-item-future-week-p compares tags lexicographically."
  (cl-letf (((symbol-function 'cashpw-time-next-week-tag)
             (lambda () "2026w23")))
    (let ((item-past (propertize "Past" 'tags '("2026w22")))
          (item-current (propertize "Current" 'tags '("2026w23")))
          (item-future (propertize "Future" 'tags '("2026w24")))
          (item-no-tag (propertize "No Tag" 'tags '("work"))))
      (should-not (cashpw/org-agenda-item-future-week-p item-past))
      (should-not (cashpw/org-agenda-item-future-week-p item-current))
      (should (cashpw/org-agenda-item-future-week-p item-future))
      (should-not (cashpw/org-agenda-item-future-week-p item-no-tag)))))

(ert-deftest cashpw/org-agenda-view--plan--week-test ()
  "Verify the structural correctness of the custom Week Planner view."
  (cl-letf (((symbol-function 'cashpw-time-current-week-tag)
             (lambda () "2026w22"))
            ((symbol-function 'cashpw-time-next-week-tag)
             (lambda () "2026w23")))
    (let* ((view (cashpw/org-agenda-view--plan--week))
           (block (car view))
           (type (car block))
           (opts (caddr block))
           (groups-raw (cadr (assoc 'org-super-agenda-groups opts)))
           (groups (if (eq (car groups-raw) '\`) (cadr groups-raw) groups-raw))
           (eval-val (lambda (val)
                       (if (and (listp val) (eq (car val) '\,))
                           (eval (cadr val))
                         val))))
      ;; 1. Outer structure is a list of length 1 containing alltodo command
      (should (equal (length view) 1))
      (should (equal type 'alltodo))
      ;; 2. Header is correct
      (should (equal (cadr (assoc 'org-agenda-overriding-header opts)) "Week Planner & Backlog Board"))
      ;; 3. Groups structure matches spec
      (should (equal (plist-get (nth 0 groups) :name) "This Week"))
      (should (equal (funcall eval-val (plist-get (nth 0 groups) :tag)) "2026w22"))

      (should (equal (plist-get (nth 1 groups) :name) "Next Week"))
      (should (equal (funcall eval-val (plist-get (nth 1 groups) :tag)) "2026w23"))

      (should (equal (plist-get (nth 2 groups) :name) "Future Weeks"))
      (should (equal (plist-get (nth 2 groups) :pred) 'cashpw/org-agenda-item-future-week-p))

      (should (plist-get (nth 3 groups) :discard))
      (should (equal (plist-get (plist-get (nth 3 groups) :discard) :todo) "PROJ"))

      (should (equal (plist-get (nth 4 groups) :name) "Backlog"))
      (should (plist-get (nth 4 groups) :auto-map))
      (should (equal (plist-get (nth 4 groups) :transformer) 'cashpw/org-super-agenda--simplify-map))

      (should (plist-get (nth 5 groups) :discard)))))

(ert-deftest cashpw/org-agenda-update-week-tags-test ()
  "Test tag updates using cashpw/org-agenda-update-week-tags."
  ;; 1. Add a new week tag (replaces existing week tag)
  (should (equal (cashpw/org-agenda-update-week-tags '("work" "2026w21") "2026w22")
                 '("work" "2026w22")))
  ;; 2. Empty week tag removes existing week tag
  (should (equal (cashpw/org-agenda-update-week-tags '("work" "2026w21") "")
                 '("work")))
  ;; 3. Nil week tag removes existing week tag
  (should (equal (cashpw/org-agenda-update-week-tags '("work" "2026w21") nil)
                 '("work")))
  ;; 4. Invalid week tag signals a user-error
  (should-error (cashpw/org-agenda-update-week-tags '("work") "invalid-week")
                :type 'user-error))

(ert-deftest cashpw/org-agenda-assign-to-week-replaces-existing-week-tag ()
  "Test that assigning a new week tag replaces the existing week tag on the entry at point."
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Task 1 :work:2026w21:\n")
    (let ((marker (copy-marker (point-min))))
      (cl-letf (((symbol-function 'org-agenda-redo) #'ignore))
        (with-temp-buffer
          (insert "  Task 1\n")
          (put-text-property (point-min) (line-end-position) 'org-marker marker)
          (goto-char (point-min))
          (cashpw/org-agenda-assign-to-week "2026w22")
          (with-current-buffer (marker-buffer marker)
            (org-with-point-at marker
              (should (equal (org-get-tags) '("work" "2026w22"))))))))))

(ert-deftest cashpw/org-agenda-assign-to-week-removes-tag-when-empty ()
  "Test that assigning an empty string removes any existing week tag."
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Task 1 :work:2026w21:\n")
    (let ((marker (copy-marker (point-min))))
      (cl-letf (((symbol-function 'org-agenda-redo) #'ignore))
        (with-temp-buffer
          (insert "  Task 1\n")
          (put-text-property (point-min) (line-end-position) 'org-marker marker)
          (goto-char (point-min))
          (cashpw/org-agenda-assign-to-week "")
          (with-current-buffer (marker-buffer marker)
            (org-with-point-at marker
              (should (equal (org-get-tags) '("work"))))))))))

(ert-deftest cashpw/org-agenda-assign-to-week-removes-tag-when-nil ()
  "Test that assigning nil removes any existing week tag."
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Task 1 :work:2026w21:\n")
    (let ((marker (copy-marker (point-min))))
      (cl-letf (((symbol-function 'org-agenda-redo) #'ignore))
        (with-temp-buffer
          (insert "  Task 1\n")
          (put-text-property (point-min) (line-end-position) 'org-marker marker)
          (goto-char (point-min))
          (cashpw/org-agenda-assign-to-week nil)
          (with-current-buffer (marker-buffer marker)
            (org-with-point-at marker
              (should (equal (org-get-tags) '("work"))))))))))

(ert-deftest cashpw/org-agenda-assign-to-week-preserves-inherited-tags ()
  "Test that assigning a week tag does NOT convert inherited tags into local tags."
  (with-temp-buffer
    (org-mode)
    ;; Parent heading with :noexport: tag
    (insert "* Parent :noexport:\n")
    ;; Child heading (Task 1) with local :work: tag
    (insert "** TODO Task 1 :work:2026w21:\n")
    (let ((marker (copy-marker (line-beginning-position 0))))
      (cl-letf (((symbol-function 'org-agenda-redo) #'ignore))
        (with-temp-buffer
          (insert "  Task 1\n")
          (put-text-property (point-min) (line-end-position) 'org-marker marker)
          (goto-char (point-min))
          (cashpw/org-agenda-assign-to-week "2026w22")
          (with-current-buffer (marker-buffer marker)
            (org-with-point-at marker
              ;; Local tags should only be "work" and "2026w22". "noexport" should NOT be here locally!
              (should (equal (org-get-tags nil 'local) '("work" "2026w22")))
              ;; But it should still be inherited globally
              (should (member "noexport" (org-get-tags))))))))))

(ert-deftest cashpw/org-agenda-assign-to-week-no-marker-test ()
  "Test that cashpw/org-agenda-assign-to-week fails gracefully with a user-error if no marker is present."
  (with-temp-buffer
    (insert "  Task without marker\n")
    (goto-char (point-min))
    (should-error (cashpw/org-agenda-assign-to-week "2026w22") :type 'user-error)))

(ert-deftest cashpw/org-agenda-assign-to-week-invalid-marker-test ()
  "Test that cashpw/org-agenda-assign-to-week fails gracefully with a user-error if marker points to a dead buffer."
  (let ((marker (make-marker)))
    (with-temp-buffer
      (insert "  Task with dead marker\n")
      (put-text-property (point-min) (line-end-position) 'org-marker marker)
      (goto-char (point-min))
      (should-error (cashpw/org-agenda-assign-to-week "2026w22") :type 'user-error))))

(ert-deftest cashpw/org-agenda-assign-to-this-week-test ()
  "Test that cashpw/org-agenda-assign-to-this-week assigns the current week tag."
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Task 1 :work:\n")
    (let ((marker (copy-marker (point-min))))
      (cl-letf (((symbol-function 'org-agenda-redo) #'ignore)
                ((symbol-function 'cashpw-time-current-week-tag) (lambda () "2026w22")))
        (with-temp-buffer
          (insert "  Task 1\n")
          (put-text-property (point-min) (line-end-position) 'org-marker marker)
          (goto-char (point-min))
          (cashpw/org-agenda-assign-to-this-week)
          (with-current-buffer (marker-buffer marker)
            (org-with-point-at marker
              (should (equal (org-get-tags) '("work" "2026w22"))))))))))

(ert-deftest cashpw/org-agenda-assign-to-next-week-test ()
  "Test that cashpw/org-agenda-assign-to-next-week assigns the next week tag."
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Task 1 :work:\n")
    (let ((marker (copy-marker (point-min))))
      (cl-letf (((symbol-function 'org-agenda-redo) #'ignore)
                ((symbol-function 'cashpw-time-next-week-tag) (lambda () "2026w23")))
        (with-temp-buffer
          (insert "  Task 1\n")
          (put-text-property (point-min) (line-end-position) 'org-marker marker)
          (goto-char (point-min))
          (cashpw/org-agenda-assign-to-next-week)
          (with-current-buffer (marker-buffer marker)
            (org-with-point-at marker
              (should (equal (org-get-tags) '("work" "2026w23"))))))))))

(ert-deftest cashpw/org-reschedule-to-today-at-point-test ()
  "Test rescheduling an Org heading to today while preserving extra time properties."
  (let ((today-str (format-time-string "%Y-%m-%d %a")))
    
    ;; Case 1: Standard date with day name
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Task 1\nSCHEDULED: <2020-01-01 Wed>\n")
      (goto-char (point-min))
      (cashpw/org-reschedule-to-today-at-point)
      (should (string-match-p (regexp-quote (format "<%s>" today-str))
                              (buffer-string))))

    ;; Case 2: Date, time, duration, and repeater
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Task 2\nSCHEDULED: <2020-01-01 Wed 10:00-12:00 +1w>\n")
      (goto-char (point-min))
      (cashpw/org-reschedule-to-today-at-point)
      (should (string-match-p (regexp-quote (format "<%s 10:00-12:00 +1w>" today-str))
                              (buffer-string))))

    ;; Case 3: Missing day name in the original timestamp
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Task 3\nSCHEDULED: <2020-01-01>\n")
      (goto-char (point-min))
      (cashpw/org-reschedule-to-today-at-point)
      (should (string-match-p (regexp-quote (format "<%s>" today-str))
                              (buffer-string))))

    ;; Case 4: No SCHEDULED property present (graceful exit)
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Task 4\n")
      (goto-char (point-min))
      (cashpw/org-reschedule-to-today-at-point)
      (should (string= "* TODO Task 4\n" (buffer-string))))))

(ert-deftest cashpw/org-show-notification-test ()
  "Verify `cashpw/org-show-notification' strips properties and degrades on TTY."
  (require 'org-clock)
  (should (eq org-show-notification-handler #'cashpw/org-show-notification))
  (let ((calls nil)
        (messages nil)
        (propertized (propertize "Task \"foo\": time out" 'face 'bold)))
    (cl-letf (((symbol-function 'alert)
               (lambda (msg &rest args)
                 (push (cons msg args) calls)))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      ;; Ready macOS GUI daemon strips text properties and uses persistent desktop alert.
      (dlet ((alert-default-style 'osx-notifier)
             (ns-initialized t))
        (cashpw/org-show-notification propertized))
      (let ((call (car calls)))
        (should (equal (car call) "Task \"foo\": time out"))
        (should-not (text-properties-at 0 (car call)))
        (should (equal (cdr call) '(:title "Org" :category org :persistent t))))

      ;; Pre-GUI macOS daemon falls back to `:style message' without calling AppleScript.
      (setq calls nil)
      (dlet ((alert-default-style 'osx-notifier)
             (ns-initialized nil))
        (cashpw/org-show-notification propertized))
      (should (equal (cdar calls) '(:title "Org" :category org :style message)))

      ;; Headless Linux / Cloudtop falls back to `:style message' when DISPLAY/WAYLAND_DISPLAY unset.
      (setq calls nil)
      (dlet ((alert-default-style 'libnotify))
        (let ((process-environment nil))
          (cashpw/org-show-notification propertized)))
      (should (equal (cdar calls) '(:title "Org" :category org :style message)))

      ;; Linux desktop with DISPLAY uses persistent libnotify alert.
      (setq calls nil)
      (dlet ((alert-default-style 'libnotify))
        (let ((process-environment '("DISPLAY=:0")))
          (cashpw/org-show-notification propertized)))
      (should (equal (cdar calls) '(:title "Org" :category org :persistent t))))

    ;; Alert errors degrade cleanly to `message'.
    (setq messages nil)
    (cl-letf (((symbol-function 'alert)
               (lambda (&rest _) (error "notifier unavailable")))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (dlet ((alert-default-style 'osx-notifier)
             (ns-initialized t))
        (cashpw/org-show-notification propertized)))
    (should (equal messages '("Task \"foo\": time out")))

    ;; Unbound `alert' degrades cleanly to `message'.
    (setq messages nil)
    (cl-letf (((symbol-function 'alert) nil)
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (should-not (fboundp 'alert))
      (cashpw/org-show-notification propertized))
    (should (equal messages '("Task \"foo\": time out")))))

(ert-deftest cashpw/summarize-agenda-time-wired-test ()
  "Verify `summarize-agenda-time' wiring for `.today' and `.plan-week'."
  (require 'org-agenda)
  (should (featurep 'summarize-agenda-time))
  (should (bound-and-true-p summarize-agenda-time-mode))
  (should (memq #'summarize-agenda-time--update-header-line
                org-agenda-finalize-hook))
  (should (advice-member-p #'summarize-agenda-time--after-remove-entries
                           'org-remove-subtree-entries-from-agenda))
  ;; Retired hand-rolled scanner/header and old global hook should be absent.
  (should-not (fboundp 'cashpw/org-agenda-display-planned-capacity-header))
  (should-not (fboundp 'cashpw/org-agenda-get-property-on-line))
  (should-not (fboundp 'cashpw/org-agenda-calculate-total-effort))
  (should-not (fboundp 'cashpw/org-agenda-current-line-tags))
  (should-not (fboundp 'summarize-agenda-time--summarize))
  (cashpw/org-agenda-custom-commands--update)
  (let* ((today-gprops (nth 3 (assoc ".today" org-agenda-custom-commands)))
         (week-gprops (nth 3 (assoc ".plan-week" org-agenda-custom-commands)))
         (overdue-gprops (nth 3 (assoc ".overdue" org-agenda-custom-commands)))
         (review-gprops (nth 3 (assoc ".review-logged-today" org-agenda-custom-commands)))
         (today-fn (eval (cadr (assoc 'summarize-agenda-time-header-function today-gprops)) t))
         (week-fn (eval (cadr (assoc 'summarize-agenda-time-header-function week-gprops)) t)))
    (should (functionp today-fn))
    (should (functionp week-fn))
    (should-not (assoc 'summarize-agenda-time-header-function overdue-gprops))
    (should-not (assoc 'summarize-agenda-time-header-function review-gprops))
    ;; Today view: 6:00 cap, planning types only, day-span guard, Today vs Day label.
    (with-temp-buffer
      (insert (propertize "Sched\n" 'type "scheduled" 'effort-minutes 420.0))
      (insert (propertize "Backlog\n" 'type "tagsmatch" 'effort-minutes 180.0))
      (insert (propertize "Log\n" 'type "clock" 'effort-minutes 60.0))
      (let ((org-agenda-current-span 'day)
            (org-starting-day (org-today)))
        (let ((s (funcall today-fn)))
          (should (equal s "Planned Today: 7:00 / 6:00 (117%, +1:00 over)"))
          (should (eq (get-text-property 0 'face s) 'summarize-agenda-time-over))))
      (let ((org-agenda-current-span 'day)
            (org-starting-day (1+ (org-today))))
        (should (equal (funcall today-fn)
                       "Planned Day: 7:00 / 6:00 (117%, +1:00 over)")))
      (let ((org-agenda-current-span 'week)
            (org-starting-day (org-today)))
        (should (null (funcall today-fn)))))
    ;; Week view: 30:00 cap, local ISO week tag only (ignores inherited week tag).
    (cl-letf (((symbol-function 'cashpw-time-current-week-tag)
               (lambda () "2026w53")))
      (with-temp-buffer
        (insert (propertize "Local\n" 'effort-minutes 300.0 'tags '("2026w53")))
        (insert (propertize "Inherited\n" 'effort-minutes 600.0
                            'tags (list (propertize "2026w53" 'inherited t))))
        (let ((s (funcall week-fn)))
          (should (equal s "Planned This Week: 5:00 / 30:00 (17%)"))
          (should (eq (get-text-property 0 'face s) 'summarize-agenda-time-ok)))))))

(ert-deftest cashpw/calendar-ics-wired-test ()
  "Verify `calendar-ics.org' wiring and retired `org-gcal' glue."
  ;; Retired `org-gcal' / `org-gcal-extras' runtime state should be absent.
  (should-not (featurep 'org-gcal))
  (should-not (featurep 'org-gcal-extras))
  (should-not (fboundp 'cashpw/org-gcal-fetch))
  (should-not (fboundp 'cashpw/path-calendar))
  (should-not (boundp 'cashpw/path--personal-calendar))
  (should-not (boundp 'cashpw/path--sleep-calendar))
  (should-not (boundp 'org-gcal-client-id))
  (should-not (boundp 'org-gcal-client-secret))
  ;; Agenda files and clocktable list use `calendar-ics.org' without retired stubs.
  (should (member cashpw/path--personal-calendar-ics
                  (cashpw/org-agenda-files 'personal)))
  (cl-letf (((symbol-function 'cashpw/notes-files-with-tag) (lambda (&rest _) nil))
            ((symbol-function 'cashpw/notes-files-with-tags) (lambda (&rest _) nil))
            ((symbol-function 'org-extras-files-archive-files) (lambda (&rest _) nil)))
    (let ((clock-files (cashpw/org-clock--agenda-with-archives)))
      (should (member cashpw/path--personal-calendar-ics clock-files))
      (should-not (cl-some (lambda (f) (string-suffix-p "calendar-sleep.org" f))
                           clock-files))
      (should-not (cl-some (lambda (f) (string-suffix-p "calendar-personal.org" f))
                           clock-files))))
  ;; Custom agenda views build cleanly without void calendar helpers.
  (should (listp (cashpw/org-agenda-view--today)))
  (should (listp (cashpw/org-agenda-view--overdue)))
  ;; Agenda icon marks `calendar-ics.org' and no longer matches `calendar-personal.org'.
  (require 'org)
  (with-temp-buffer
    (org-mode)
    (insert "* Event\n")
    (goto-char (point-min))
    (let ((buffer-file-name "/tmp/calendar-ics.org"))
      (should (equal (cashpw/org-agenda-icon) "C "))))
  (with-temp-buffer
    (org-mode)
    (insert "* Event\n")
    (goto-char (point-min))
    (let ((buffer-file-name "/tmp/calendar-personal.org"))
      (should (equal (cashpw/org-agenda-icon) "  "))))
  ;; `SPC o n c' opens Commonplace and `SPC o n C' opens `calendar-ics.org' with matching labels.
  (let* ((notes-map (lookup-key doom-leader-map (kbd "o n")))
         (commonplace-cmd (lookup-key doom-leader-map (kbd "o n c")))
         (calendar-cmd (lookup-key doom-leader-map (kbd "o n C")))
         (opened nil))
    (should (keymapp notes-map))
    (should (equal (car-safe (alist-get ?c (cdr notes-map))) "Commonplace"))
    (should (equal (car-safe (alist-get ?C (cdr notes-map))) "Calendar"))
    (should (commandp commonplace-cmd))
    (should (commandp calendar-cmd))
    (cl-letf (((symbol-function 'cashpw/open-file)
               (lambda (path) (push path opened))))
      (call-interactively commonplace-cmd)
      (call-interactively calendar-cmd))
    (should (equal (mapcar #'expand-file-name (nreverse opened))
                   (list (expand-file-name "commonplace.org" cashpw/path--notes-dir)
                         (expand-file-name cashpw/path--personal-calendar-ics)))))
  ;; `cashpw/revert-common-files' targets `calendar-ics.org'.
  (let ((reverted nil))
    (cl-letf (((symbol-function 'cashpw/revert-file)
               (lambda (path) (push path reverted)))
              ((symbol-function 'org-extras-files-archive-files)
               (lambda (&rest _) nil)))
      (cashpw/revert-common-files))
    (should (member cashpw/path--personal-calendar-ics reverted))))

(ert-deftest cashpw/org-relay-wired-test ()
  "Verify `org-relay' / `org-relay-auto' wiring and retired Asana/weather removal."
  ;; Retired Asana, weather, location, and run-once-a-day symbols should be absent.
  (should-not (featurep 'asana))
  (should-not (featurep 'cashpw-weather))
  (should-not (boundp 'cashpw/path--personal-asana))
  (should-not (fboundp 'cashpw/org-refile))
  (should-not (advice-member-p #'cashpw/org-refile 'org-refile))
  (should-not (boundp 'cashpw/location-latitude))
  (should-not (boundp 'cashpw/location-longitude))
  (should-not (boundp 'cashpw/location-name))
  (should-not (fboundp 'cashpw/org-insert-todo))
  (should-not (fboundp 'cashpw/run-once-a-day))
  (should-not (boundp 'cashpw/run-once-a-day-hooks))
  (should-not (boundp 'cashpw/run-once-a-day-timer))
  ;; `persist' remains installed and loaded for `cashpw-fc'.
  (should (featurep 'persist))
  ;; Personal agenda files include Vikunja and ICS calendar, never Asana.
  (let ((personal-files (cashpw/org-agenda-files 'personal)))
    (should (member cashpw/path--personal-vikunja personal-files))
    (should (member cashpw/path--personal-calendar-ics personal-files))
    (should-not (cl-some (lambda (f) (string-suffix-p "asana.org" f))
                         personal-files)))
  ;; Core `org-relay' and `org-relay-auto' runtime state.
  (should (featurep 'org-relay))
  (should (featurep 'org-relay-auto))
  (should (bound-and-true-p org-relay-auto-sync-mode))
  (should (eq org-relay-save-buffers :unmodified))
  (should (eq org-relay-auto-agenda-catch-up t))
  (unless (cashpw/machine-p 'personal-phone)
    (should (memq #'cashpw/org-relay--enable-auto-sync after-init-hook)))
  ;; Named non-"server" test daemons disable startup catch-up to prevent live HTTP syncs.
  (when (and (stringp (daemonp)) (not (equal (daemonp) "server")))
    (should-not org-relay-auto-startup-catch-up)
    (should-not org-relay-auto--startup-timer)
    (should-not org-relay-auto--startup-unsub))
  ;; Guard logic preserves startup catch-up on "server" / non-daemon and clears on named daemon.
  (let ((called nil))
    (cl-letf (((symbol-function 'org-relay-auto-sync-mode)
               (lambda (arg) (push arg called))))
      (let ((org-relay-auto-startup-catch-up t))
        (cl-letf (((symbol-function 'daemonp) (lambda () "doom-test-999")))
          (cashpw/org-relay--enable-auto-sync))
        (should-not org-relay-auto-startup-catch-up))
      (let ((org-relay-auto-startup-catch-up t))
        (cl-letf (((symbol-function 'daemonp) (lambda () "server")))
          (cashpw/org-relay--enable-auto-sync))
        (should (eq org-relay-auto-startup-catch-up t)))
      (let ((org-relay-auto-startup-catch-up t))
        (cl-letf (((symbol-function 'daemonp) (lambda () nil)))
          (cashpw/org-relay--enable-auto-sync))
        (should (eq org-relay-auto-startup-catch-up t))))
    (should (equal called '(1 1 1))))
  ;; Personal sources registered on macOS / personal hosts with expected intervals.
  (when cashpw/org-relay-enable-personal-sources
    (let ((vik (cl-find 'vikunja org-relay-sources :key #'org-relay-source-name))
          (ics (cl-find 'gcal-ics org-relay-sources :key #'org-relay-source-name)))
      (should vik)
      (should ics)
      (should (= (org-relay-source-sync-interval vik) 900))
      (should (= (org-relay-source-sync-interval ics) 1800))))
  ;; Host-gating and non-clobbering registration preserve overlay sources.
  (let ((dummy-source (org-relay-source-create
                       :name 'dummy-overlay
                       :backend (org-relay-ics-create :url "/dev/null")
                       :target "/dev/null")))
    (let ((cashpw/org-relay-enable-personal-sources nil)
          (org-relay-sources (list dummy-source)))
      (cashpw/org-relay--register-personal-sources)
      (should (equal (mapcar #'org-relay-source-name org-relay-sources)
                     '(dummy-overlay))))
    (let ((cashpw/org-relay-enable-personal-sources t)
          (org-relay-sources (list dummy-source)))
      (cashpw/org-relay--register-personal-sources)
      (should (memq 'dummy-overlay (mapcar #'org-relay-source-name org-relay-sources)))
      (should (memq 'vikunja (mapcar #'org-relay-source-name org-relay-sources)))
      (should (memq 'gcal-ics (mapcar #'org-relay-source-name org-relay-sources)))))
  ;; After-sync agenda refresh hook registered at depth 20 (before auto observer at 90).
  (should (memq #'cashpw/org-relay--refresh-visible-agendas org-relay-after-sync-functions))
  (let ((refresh-pos (cl-position #'cashpw/org-relay--refresh-visible-agendas
                                  org-relay-after-sync-functions))
        (observer-pos (cl-position #'org-relay-auto--observe-after-sync
                                   org-relay-after-sync-functions)))
    (should (and refresh-pos observer-pos (< refresh-pos observer-pos))))
  ;; Agenda refresh guards: :applied, minibuffer, visibility, redo properties, eobp, inhibit-message.
  (require 'org-agenda)
  (let ((vis-redo-buf (generate-new-buffer " *test-agenda-vis-redo*"))
        (vis-series-buf (generate-new-buffer " *test-agenda-vis-series*"))
        (vis-plain-buf (generate-new-buffer " *test-agenda-vis-plain*"))
        (hidden-buf (generate-new-buffer " *test-agenda-hidden*")))
    (unwind-protect
        (progn
          (with-current-buffer vis-redo-buf
            (org-agenda-mode)
            (let ((inhibit-read-only t))
              (insert (propertize "Day agenda\n" 'org-redo-cmd '(ignore))))
            (goto-char (point-max)))
          (with-current-buffer vis-series-buf
            (org-agenda-mode)
            (let ((inhibit-read-only t))
              (insert (propertize "Series agenda\n" 'org-series-redo-cmd '(ignore))))
            (goto-char (point-min)))
          (with-current-buffer vis-plain-buf
            (org-agenda-mode)
            (let ((inhibit-read-only t))
              (insert "No redo prop\n"))
            (goto-char (point-min)))
          (with-current-buffer hidden-buf
            (org-agenda-mode)
            (let ((inhibit-read-only t))
              (insert (propertize "Hidden agenda\n" 'org-redo-cmd '(ignore))))
            (goto-char (point-min)))
          (let ((refreshed nil)
                (inhibit-seen nil))
            (cl-letf (((symbol-function 'get-buffer-window)
                       (lambda (buf &optional _all-frames)
                         (when (memq buf (list vis-redo-buf vis-series-buf vis-plain-buf))
                           (selected-window))))
                      ((symbol-function 'org-agenda-redo)
                       (lambda (&rest _)
                         (push (current-buffer) refreshed)
                         (push inhibit-message inhibit-seen))))
              ;; No :applied -> skip.
              (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () nil)))
                (cashpw/org-relay--refresh-visible-agendas
                 '((:source-name vikunja :applied nil)))
                (should-not refreshed))
              ;; Active minibuffer -> skip.
              (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () t)))
                (cashpw/org-relay--refresh-visible-agendas
                 '((:source-name vikunja :applied (op1))))
                (should-not refreshed))
              ;; Applied + no minibuffer -> refresh only visible buffers with redo property.
              (cl-letf (((symbol-function 'active-minibuffer-window) (lambda () nil)))
                (cashpw/org-relay--refresh-visible-agendas
                 '((:source-name vikunja :applied (op1))))
                (should (memq vis-redo-buf refreshed))
                (should (memq vis-series-buf refreshed))
                (should-not (memq vis-plain-buf refreshed))
                (should-not (memq hidden-buf refreshed))
                (should (equal inhibit-seen '(t t)))))))
      (dolist (b (list vis-redo-buf vis-series-buf vis-plain-buf hidden-buf))
        (when (buffer-live-p b) (kill-buffer b)))))
  ;; Leader bindings: `SPC d s`, `SPC d S`, `SPC o n v`.
  (let* ((agenda-map (lookup-key doom-leader-map (kbd "d")))
         (sync-cmd (lookup-key doom-leader-map (kbd "d s")))
         (status-cmd (lookup-key doom-leader-map (kbd "d S")))
         (notes-map (lookup-key doom-leader-map (kbd "o n")))
         (vikunja-cmd (lookup-key doom-leader-map (kbd "o n v")))
         (opened nil))
    (should (keymapp agenda-map))
    (should (equal (car-safe (alist-get ?s (cdr agenda-map))) "Sync"))
    (should (equal (car-safe (alist-get ?S (cdr agenda-map))) "Sync status"))
    (should (eq sync-cmd #'org-relay-sync-all-async))
    (should (eq status-cmd #'org-relay-status))
    (should (commandp sync-cmd))
    (should (commandp status-cmd))
    (should (keymapp notes-map))
    (should (equal (car-safe (alist-get ?v (cdr notes-map))) "Vikunja"))
    (should (commandp vikunja-cmd))
    (cl-letf (((symbol-function 'cashpw/open-file)
               (lambda (path) (push path opened))))
      (call-interactively vikunja-cmd))
    (should (equal (mapcar #'expand-file-name opened)
                   (list (expand-file-name cashpw/path--personal-vikunja)))))
  ;; `cashpw/revert-common-files' includes `todos-vikunja.org'.
  (let ((reverted nil))
    (cl-letf (((symbol-function 'cashpw/revert-file)
               (lambda (path) (push path reverted)))
              ((symbol-function 'org-extras-files-archive-files)
               (lambda (&rest _) nil)))
      (cashpw/revert-common-files))
    (should (member cashpw/path--personal-vikunja reverted)))
  ;; `SPC d n n` excludes `todos-vikunja.org'.
  (require 'org)
  (require 'org-mem)
  (let* ((roam-cmd (lookup-key doom-leader-map (kbd "d n n")))
         (selected-files nil)
         (keep-file (expand-file-name "roam-note.org" cashpw/path--notes-dir))
         (vik-file (expand-file-name cashpw/path--personal-vikunja))
         (todo-entry (make-org-mem-entry :todo-state "TODO"))
         (org-not-done-keywords '("TODO")))
    (should (commandp roam-cmd))
    (cl-letf (((symbol-function 'org-mem-all-files)
               (lambda () (list keep-file vik-file)))
              ((symbol-function 'org-mem-entries-in)
               (lambda (_f) (list todo-entry)))
              ((symbol-function 'cashpw/notes-files-with-tag)
               (lambda (&rest _) nil))
              ((symbol-function 'cashpw/org-select-and-go-to-todo)
               (lambda (files) (setq selected-files files))))
      (call-interactively roam-cmd))
    (should (member keep-file selected-files))
    (should-not (member vik-file selected-files))))

(ert-deftest cashpw/org-todo-meta-wired-test ()
  "Verify `read-multi' retirement, `SPC m M' binding, and `cashpw-org-todo-meta' wiring."
  (require 'org)
  (should-not (featurep 'read-multi))
  (should (fboundp 'cashpw-org-todo-meta))
  (should (commandp #'cashpw-org-todo-meta))
  (with-temp-buffer
    (org-mode)
    (should (eq (lookup-key (evil-get-auxiliary-keymap org-mode-map 'normal)
                            (kbd (concat doom-localleader-key " M")))
                #'cashpw-org-todo-meta)))
  (require 'cashpw-org-todo-meta)
  (let ((org-priority-highest 0)
        (org-priority-default 2)
        (org-priority-lowest 4))
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Smoke test item\n")
      (goto-char (point-min))
      (let ((state (cashpw-org-todo-meta--read-heading)))
        (unwind-protect
            (progn
              (should (eql (cashpw-org-todo-meta--state-priority state) 2))
              (should (member "Personal>Hobby>Emacs"
                              (cashpw-org-todo-meta--state-categories state))))
          (cashpw-org-todo-meta--free-marker state))))))

(ert-deftest cashpw/ox-pandoc-guarded-when-pandoc-absent-test ()
  "Verify `ox-pandoc' stays unloaded when `pandoc' is absent."
  (unless (executable-find "pandoc")
    (require 'ox)
    (should-not (featurep 'ox-pandoc))))

(ert-deftest cashpw/get-flattened-known-project-paths-test ()
  "Verify known project paths are abbreviated, slash-terminated, and deduplicated."
  (let ((cashpw/project-path-fns
         (list (lambda () (list (expand-file-name "~/proj/notes")
                                "~/proj/notes/"
                                "/tmp/example-project")))))
    (should (equal (cashpw/get-flattened-known-project-paths)
                   '("~/proj/notes/" "/tmp/example-project/")))))

(ert-deftest cashpw/projectile-refresh-known-paths-metadata-test ()
  "Verify refresh skips metadata by default and saves once interactively."
  (let ((cashpw/project-path-fns (list (lambda () '("/tmp/example-project"))))
        (projectile-known-projects nil)
        (save-count 0)
        (refresh-count 0))
    (require 'cashpw-projectile-titles)
    (let ((cashpw-projectile-titles-refresh-functions
           (list (lambda (done)
                   (setq refresh-count (1+ refresh-count))
                   (funcall done)))))
      (cl-letf (((symbol-function 'projectile-save-known-projects)
                 (lambda () (setq save-count (1+ save-count)))))
        ;; Non-interactive default skips disk save in batch and skips metadata.
        (let ((noninteractive t))
          (cashpw/projectile-refresh-known-paths)
          (should (equal projectile-known-projects '("/tmp/example-project/")))
          (should (= save-count 0))
          (should (= refresh-count 0)))
        ;; Interactive (refresh-metadata t) runs providers once and callback
        ;; re-syncs without recursing.
        (let ((noninteractive nil))
          (cashpw/projectile-refresh-known-paths t)
          (should (= refresh-count 1))
          (should (= save-count 2)))))))
