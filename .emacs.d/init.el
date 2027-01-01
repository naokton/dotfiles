;; -*- lexical-binding: t; -*-
;; Collect garbage less often, as lsp-mode recommends:
;; https://emacs-lsp.github.io/lsp-mode/page/performance/
(setq gc-cons-threshold (* 100 1024 1024))

;;;;----------------------------------------------------------------
;;;; leaf.el setup
;;;;----------------------------------------------------------------
(eval-and-compile
  (customize-set-variable
   'package-archives '(("melpa" . "https://melpa.org/packages/")
                       ("gnu" . "https://elpa.gnu.org/packages/")))
  (customize-set-variable 'package-native-compile t)
  (package-initialize)
  (unless (package-installed-p 'leaf)
    (package-refresh-contents)
    (package-install 'leaf))

  (leaf leaf-keywords
    :ensure t
    :config
    (leaf-keywords-init)))

;;;;----------------------------------------------------------------
;;;; System config
;;;;----------------------------------------------------------------
(leaf server
  :config
  (server-mode)
  ;; The emacs-compose mod of Claude Code opens a draft with emacsclient, fills
  ;; the prompt box when `server-done' kills its buffer, and then calls
  ;; `my/claude-draft-filled'.

  (defvar my/claude-draft-targets nil
    "Alist of (SESSION TERMINAL . SEND) for the open drafts.
SEND is non-nil once the draft is finished to be sent.")

  (defvar my/claude-draft-quotes nil
    "Alist of (SESSION . QUOTE).
Each QUOTE is added to the draft of its SESSION when that draft is shown.")

  (defvar-local my/claude-draft--source nil
    "The draft file that this `string-edit' buffer edits.
If Claude Code is not running the session, no draft file exists, and the value
is the session's reader.")

  (defvar my/claude-draft--sending nil
    "Non-nil if the draft being finished is to be sent, not only put in the prompt box.")

  (defun my/claude-draft-session (file)
    "Return the session id in the name of the draft FILE, or nil if not a draft."
    (let ((name (file-name-nondirectory (or file ""))))
      (when (string-match "\\`claude-draft-\\(.+\\)\\.md\\'" name)
        (match-string 1 name))))

  (defun my/claude-draft--target (session)
    "Return (TERMINAL) if the selected window shows SESSION, else nil."
    (let ((terminal (with-current-buffer (window-buffer)
                      (cond ((derived-mode-p 'ghostel-mode) (current-buffer))
                            ((derived-mode-p 'claude-reader-mode)
                             (ignore-errors (claude-reader-terminal)))))))
      (when (equal session (claude-reader-terminal-session-id terminal))
        (list terminal))))

  (defun my/claude-draft--show-terminal (session)
    "Select the terminal of the draft of SESSION, below the reader that hides it."
    (when-let* ((terminal (cadr (assoc session my/claude-draft-targets)))
                ((buffer-live-p terminal))
                (reader (claude-reader-terminal-reader terminal))
                (win (get-buffer-window reader)))
      (select-window win)
      (claude-reader-show-terminal)))

  (defun my/claude-draft-send ()
    "Finish the draft and send it."
    (interactive)
    (let ((my/claude-draft--sending t))
      (string-edit-done)))

  (defvar-keymap my/claude-draft-send-mode-map
    "C-c C-<return>" #'my/claude-draft-send)

  (define-minor-mode my/claude-draft-send-mode
    "Minor mode for a draft that \\[my/claude-draft-send] can send."
    :interactive nil
    (setq-local header-line-format
                (substitute-command-keys
                 "\\<string-edit-minor-mode-map>\\[string-edit-done] puts it in the prompt box, \\<my/claude-draft-send-mode-map>\\[my/claude-draft-send] sends, \\<string-edit-minor-mode-map>\\[string-edit-abort] aborts")))

  (defun my/claude-draft-edit (draft)
    "Edit the buffer DRAFT with `string-edit', or show its edit buffer again."
    (let* ((file (buffer-file-name draft))
           (session (my/claude-draft-session file))
           (target (my/claude-draft--target session))
           (edit (find-buffer 'my/claude-draft--source file)))
      (when (or target (not edit))
        (setf (alist-get session my/claude-draft-targets nil 'remove #'equal) target))
      (if edit
          (my/claude-draft--show edit)
        (my/claude-draft--edit-new draft file))
      (when target
        (with-current-buffer (window-buffer)
          (my/claude-draft-send-mode)))
      (when-let* ((quote (alist-get session my/claude-draft-quotes nil nil #'equal)))
        (setf (alist-get session my/claude-draft-quotes nil 'remove #'equal) nil)
        (my/claude-draft--add-quote quote))))

  (defun my/claude-draft--show (edit)
    "Select the window of the `string-edit' buffer EDIT, or show it below."
    (pop-to-buffer edit '((display-buffer-reuse-window
                           display-buffer-below-selected))))

  (defun my/claude-draft--add-quote (quote)
    "Add QUOTE to the end of the draft in the selected window, and put point below it."
    (with-current-buffer (window-buffer)
      (goto-char (point-max))
      (unless (bobp)
        (ensure-empty-lines 1))
      (insert quote "\n\n")
      (set-window-point nil (point)))
    ;; Grow the window to fit the draft, up to half of the frame.
    (fit-window-to-buffer nil (max (window-height) (/ (frame-height) 2))
                          (window-height)))

  (defun my/claude-draft--edit-new (draft file)
    (string-edit nil (with-current-buffer draft (buffer-string))
                 (lambda (text) (my/claude-draft--finish file text))
                 :abort-callback (lambda ()
                                   (when-let* ((buf (find-buffer-visiting file)))
                                     (with-current-buffer buf (server-done))))
                 :major-mode-sym #'markdown-ts-mode)
    (set-window-point nil (1+ (buffer-size draft)))
    (with-current-buffer (window-buffer)
      (setq my/claude-draft--source file)))

  (defun my/claude-draft--finish (file text)
    "Save TEXT as the draft FILE and give it back to Claude Code."
    (when-let* ((target (assoc (my/claude-draft-session file)
                               my/claude-draft-targets)))
      (setf (cddr target) my/claude-draft--sending))
    (if-let* ((draft (find-buffer-visiting file)))
        (progn
          (with-current-buffer draft
            (erase-buffer)
            (insert text)
            (save-buffer)
            (server-done))
          (let ((session (my/claude-draft-session file)))
            (unless (cddr (assoc session my/claude-draft-targets))
              (my/claude-draft--show-terminal session))))
      (write-region text nil file)
      (message "Claude Code no longer waits for the draft: compose again to get it back")))

  (defun my/claude-draft-filled (file filled refusal)
    "Send the draft FILE if asked to, now that the mod has tried to fill the prompt box.
FILLED is nil if Claude Code refused the draft, and REFUSAL may say why.
Do not press Enter while Claude Code is asking something: it would answer."
    (pcase-let* ((session (my/claude-draft-session file))
                 (`(,_ ,terminal . ,send) (assoc session my/claude-draft-targets))
                 (problem
                  (cond
                   ((not filled)
                    (format "Claude Code did not take the draft%s: compose again to get it back"
                            (if (string-empty-p refusal) "" (format " (%s)" refusal))))
                   ((and send (ghostel-status-buffer-state terminal '(blocked)))
                    "Claude Code is asking something: the draft is in its prompt box, not sent"))))
      (when problem
        (message "%s" problem))
      (when send
        (if problem
            (my/claude-draft--show-terminal session)
          (with-current-buffer terminal
            (ghostel-send-key "return")))
        (setf (alist-get session my/claude-draft-targets nil 'remove #'equal) nil))
      nil))

  (defun my/server-window (buffer)
    (if (my/claude-draft-session (buffer-file-name buffer))
        (my/claude-draft-edit buffer)
      (pop-to-buffer-same-window buffer)))
  (setq server-window #'my/server-window))

(leaf *saving
  :setq
  (auto-save-default . nil)
  (make-backup-files . nil)
  (create-lockfiles . nil)
  :config
  (auto-save-visited-mode t) ; Enable auto save (not auto-save-mode)
  )

(leaf *language
  :custom
  ;; The fonts show characters such as … → ─ in one column, not two.
  (cjk-ambiguous-chars-are-wide . nil)
  :config
  ;; This sets default-input-method, so it must run before the ddskk block.
  (set-language-environment "Japanese"))

(leaf *path
  :config
  (defun my/copy-file-path ()
    "Copy the current buffer file path to the clipboard."
    (interactive)
    (when buffer-file-name
      (let ((path (file-truename buffer-file-name)))
        (kill-new path)
        (message "Copied file path: %s" path))))

  (defun my/copy-region-with-location (beg end)
    "Copy the region with its file path and line range."
    (interactive "r")
    (unless buffer-file-name
      (user-error "Buffer is not visiting a file"))
    (let* ((path (if-let* ((root (projectile-project-root)))
                     (file-relative-name buffer-file-name root)
                   (abbreviate-file-name buffer-file-name)))
           (first (line-number-at-pos beg))
           ;; A region that ends at the start of a line does not include that line.
           (last (line-number-at-pos (max beg (1- end))))
           (lines (if (= first last) (format "%d" first) (format "%d-%d" first last))))
      (kill-new (format "%s:%s\n```\n%s\n```\n"
                        path lines
                        (string-trim-right (buffer-substring-no-properties beg end))))
      (deactivate-mark)
      (message "Copied %s:%s" path lines)))

  (defun my/open-in-default-app ()
    "Open the current buffer file or directory with the macOS `open' command."
    (interactive)
    (let ((path (expand-file-name (or buffer-file-name default-directory))))
      (unless (zerop (call-process "open" nil nil nil path))
        (user-error "Cannot open %s" path))
      (message "Opened: %s" path))))

(leaf exec-path-from-shell
  :ensure t
  :config
  (when (display-graphic-p)
    (exec-path-from-shell-initialize)))

(leaf *custom-export
  ;; custom-set-variables and custom-set-faces
  :setq
  `(custom-file . ,(expand-file-name "custom.el" user-emacs-directory))
  :config
  (when (file-exists-p custom-file)
    (load custom-file))
  )

(leaf *read-only-vendor-files
  :doc "Open builtin and installed packages in read-only mode."
  :init
  (defconst my/vendor-file-regexp
    (rx (or "/.emacs.d/elpa/"
            "/Emacs.app/Contents/Resources/"
            "/.venv/lib/python"))
    "Regexp matching vendored files that should be opened read-only.")
  (defun my/enable-read-only-for-vendor-files ()
    (when (and buffer-file-name
               (string-match-p my/vendor-file-regexp buffer-file-name))
      (read-only-mode 1)))
  :hook
  (find-file-hook . my/enable-read-only-for-vendor-files))

(leaf *lsp-use-plists
  :config
  (setenv "LSP_USE_PLISTS" "true"))

(leaf *wslg-clipboard
  :when (eq window-system 'pgtk)
  :setq
  ;; enable yanked value on WSLg to Windows
  ;; https://www.lukas-barth.net/blog/emacs-wsl-copy-clipboard
  (select-active-regions . nil))

;;;;----------------------------------------------------------------
;;;; Utilities
;;;;----------------------------------------------------------------
(leaf autorevert
  :custom
  (auto-revert-check-vc-info . t)
  :global-minor-mode global-auto-revert-mode)

(leaf delsel
  :global-minor-mode delete-selection-mode)

(leaf simple
  :bind
  ("C-h" . delete-backward-char)
  ("M-h" . backward-kill-word)
  ("C-x C-k" . my/kill-current-buffer)
  ("C-S-p" . (lambda () (interactive) (previous-line 3)))
  ("C-S-n" . (lambda () (interactive) (next-line 3)))
  :init
  (defun my/prev-buffer-skip-function (keep)
    "Return a `switch-to-prev-buffer-skip' function keeping windows on KEEP buffers.
Return nil, keeping the Emacs default, when KEEP is empty: `switch-to-prev-buffer'
applies no fallback of its own to a function valued `switch-to-prev-buffer-skip',
so a predicate skipping every candidate makes it give up and its caller delete
the window instead.
A side window keeps the Emacs default too. It shows a buffer displayed there
before, or closes when there is none."
    (when keep
      (lambda (window buffer _bury-or-kill)
        (unless (window-parameter window 'window-side)
          (not (memq buffer keep))))))

  (defun my/file-buffers-to-keep (killed)
    "Return the file buffers left once KILLED, the buffers about to be killed, are.
Fall back to `*scratch*', creating it, when they leave no file buffer behind, and
to nil when even that is being killed."
    (or (seq-difference (projectile-buffers-with-file (buffer-list)) killed)
        (let ((scratch (get-scratch-buffer-create)))
          (unless (memq scratch killed) (list scratch)))))

  (defun my/kill-current-buffer ()
    "Kill this buffer, leaving the window on another file buffer of its project.
Killing a project's last file buffer also kills all other non-file buffers. A
window never falls back to a special buffer: it shows a file buffer, or
`*scratch*' when no file buffer is left. Scopes `switch-to-prev-buffer-skip' to
this command instead of setting it globally."
    (interactive)
    (let* ((target (current-buffer))
           (root (projectile-project-root
                  (buffer-local-value 'default-directory target)))
           (other-buffers (and root (remq target (projectile-project-buffers root))))
           (other-file-buffers (projectile-buffers-with-file other-buffers))
           ;; Killing a project's last file buffer takes its non-file buffers along
           (kill-project (and (not other-file-buffers)
                              other-buffers
                              (buffer-file-name target)))
           (switch-to-prev-buffer-skip
            (my/prev-buffer-skip-function
             (or other-file-buffers
                 (my/file-buffers-to-keep
                  (if kill-project (cons target other-buffers) (list target)))))))
      (if kill-project (projectile-kill-buffers) (kill-current-buffer))))
  :custom
  (kill-whole-line . t))

(leaf minibuffer
  :bind
  ("M-i" . completion-at-point))

(leaf mouse
  :bind
  ([mouse-2] . nil)                     ; Disable middle click
  ;; Do not ring the bell for clicks in the margins. A mode's own binding for
  ;; them takes precedence.
  ("<left-margin> <mouse-1>" . ignore)
  ("<right-margin> <mouse-1>" . ignore))

(leaf isearch
  :bind
  ("C-S-s" . isearch-forward-symbol-at-point)
  (isearch-mode-map
   ("C-h" . isearch-delete-char)))

(leaf sequential-command
  ;; Ex. C-a multiple times; cycle beginning-of-line > beginning-of-buffer > return
  :ensure t
  :require t
  :bind
  ("C-a" . seq-home)
  ("C-e" . seq-end)
  :config
  (define-sequential-command seq-home
    beginning-of-line beginning-of-buffer seq-return)
  (define-sequential-command seq-end
    end-of-line end-of-buffer seq-return))

(leaf ibuffer
  :bind
  ("C-x C-b" . ibuffer)
  :hook
  (ibuffer-mode-hook . hl-line-mode))

(leaf tab-bar
  :custom
  (tab-bar-new-tab-choice . "*scratch*")
  (tab-bar-tab-name-function . #'my/project-name-or-default)
  (tab-bar-close-button-show . nil)
  ;; Separate tabs evenly. Without this, the last tab occupies whole right space.
  (tab-bar-auto-width-max . nil)
  ;; Add menu button and remove separater.
  (tab-bar-format . '(tab-bar-format-menu-bar tab-bar-format-tabs))
  :custom-face
  (tab-bar . '((t (:box (:line-width 1)))))
  (tab-bar-tab . '((t (:box (:line-width 1)))))
  (tab-bar-tab-inactive . '((t (:box (:line-width 1 :color "black") :background "#dfdfdf"))))
  :config
  (tab-bar-mode)
  (defun my/project-name-or-default ()
    "Return project name when in project, or default tab-bar tab name"
    (let ((project-name (projectile-project-name)))
      (if (string= "-" project-name)
          (tab-bar-tab-name-current)
        project-name)))
  )

(leaf package
  :hook
  (package-menu-mode-hook . hl-line-mode))

(leaf vertico
  ;; Minibuffer Completion UI
  :ensure t
  :custom
  (vertico-count . 30)
  (vertico-cycle . t)
  ;; Change from default vertico-sort-history-length-alpha (remove length).
  ;; This function is only used if completion command (completion table) doesn’t specify its own
  ;; display-sort-function.
  (vertico-sort-function . 'vertico-sort-history-alpha)
  ;; Exclude unrelated commands for the current mode from M-x list. 
  ;; This setting also affect outside of vertico.
  (read-extended-command-predicate . #'command-completion-default-include-p)
  ;; Allow recursive command in minibuffers
  (enable-recursive-minibuffers . t)
  ;; (read-extended-command-predicate . nil)
  :global-minor-mode t)

(leaf mb-depth
  :global-minor-mode minibuffer-depth-indicate-mode)

(leaf savehist
  :global-minor-mode t)

(leaf orderless
  :ensure t
  :init
  (defun my/orderless-consult-dispatch (word _index _total)
    "Dispatch orderless components that use end anchors, compatible with Consult's tofu.

Recognizes trailing \"$\" (end-of-string) and trailing \"\\_>\" (symbol-end).
Returns a pair (orderless-regexp . REGEXP) that appends `consult--tofu-regexp' so
the anchor still matches when Consult adds invisible disambiguation characters.

ref: URL `https://github.com/minad/consult/wiki#minads-orderless-configuration'"
    (cond
     ((string-suffix-p "$" word)
      `(orderless-regexp . ,(concat (substring word 0 -1) consult--tofu-regexp "*\\'")))
     ((string-suffix-p "\\_>" word)
      `(orderless-regexp . ,(concat (substring word 0 -3) consult--tofu-regexp "*\\_>")))))
  :custom
  (completion-styles . '(orderless basic))
  (completion-category-defaults . nil)
  ;; lsp-capf: replace lsp-mode's lsp-passthrough with orderless
  ;; ref: https://github.com/minad/corfu/wiki#basic-example-configuration-with-orderless
  (completion-category-overrides . '((file (styles partial-completion))
                                     (lsp-capf (styles orderless))))
  (orderless-matching-styles . '(orderless-literal orderless-regexp))
  (orderless-style-dispatchers . '(my/orderless-consult-dispatch
                                   orderless-affix-dispatch)))

(leaf consult
  :ensure t consult-flycheck consult-lsp
  :bind
  ("M-s" . consult-line)
  ("M-S" . my/consult-line-symbol-at-point)
  ("s-s" . consult-ripgrep)
  ("s-S" . my/consult-ripgrep-symbol-at-point)
  ("C-x b" . consult-buffer)
  ("C-x C-r" . consult-recent-file)
  ("M-g g" . consult-goto-line)
  ("M-g i" . consult-imenu)
  ("M-y" . consult-yank-from-kill-ring)
  ([remap projectile-switch-to-buffer] . consult-project-buffer) ; M-p b
  :init
  (defun my/consult-line-symbol-at-point ()
    (interactive)
    (let ((sym (thing-at-point 'symbol t)))
      (consult-line (when sym (concat "\\_<" sym "\\_>")))))
  (defun my/consult-ripgrep-symbol-at-point ()
    (interactive)
    (consult-ripgrep nil (thing-at-point 'symbol)))
  (defun my/consult-special-buffer-p (buf)
    "Return non-nil for a special buffer worth listing beside file buffers."
    (with-current-buffer buf
      (or (derived-mode-p 'ghostel-mode)
          (bound-and-true-p gptel-mode)
          (string-match-p (rx bos "*" (or "scratch" "pytest"))
                          (buffer-name)))))
  (defun my/consult-buffer-source (name query &rest props)
    "Return a `consult-buffer' source NAME for the buffers matching QUERY.
QUERY is a plist for `consult--buffer-query'.  It ignores
`consult-buffer-filter'.  PROPS are added to the source."
    `( :name ,name
       :category buffer
       :face consult-buffer
       :history buffer-name-history
       :state ,#'consult--buffer-state
       :items ,(lambda ()
                 (apply #'consult--buffer-query :sort 'visibility
                        :as #'consult--buffer-pair :exclude nil :buffer-list t
                        query))
       ,@props))
  (defvar my/consult-source-special-buffer
    (my/consult-buffer-source "Special Buffer"
                              '(:predicate my/consult-special-buffer-p)
                              :narrow ?*)
    "The few special buffers worth seeing next to file buffers.")
  (defvar my/consult-source-project-special-buffer
    (my/consult-buffer-source "Special Buffer"
                              '(:predicate my/consult-special-buffer-p
                                :directory project)
                              :narrow ?*)
    "Project-scoped counterpart of `my/consult-source-special-buffer'.")
  (defun my/consult-ghostel-buffer ()
    "Switch to a ghostel buffer, with preview like `consult-buffer'."
    (interactive)
    (consult-buffer
     (list (my/consult-buffer-source "Ghostel Buffer" '(:mode ghostel-mode)))))
  (defun my/consult-project-ghostel-buffer ()
    "Like `my/consult-ghostel-buffer', for the current project's ghostel buffers."
    (interactive)
    (consult-buffer
     (list (my/consult-buffer-source "Project Ghostel Buffer"
                                     '(:mode ghostel-mode :directory project)))))
  :custom
  (consult-async-min-input . 1)
  (consult-ripgrep-args . "rg --null --line-buffered --color=never --max-columns=1000 --path-separator /\
                           --smart-case --no-heading --with-filename --line-number --search-zip --sort=path") ; add --sort=path
  ;; restrict only to include buffer related sources
  (consult-buffer-sources . '(consult-source-buffer
                              my/consult-source-special-buffer
                              consult-source-hidden-buffer
                              consult-source-modified-buffer
                              consult-source-other-buffer))
  ;; restrict only to include buffer related sources
  (consult-project-buffer-sources . '(consult-source-project-buffer
                                     my/consult-source-project-special-buffer
                                     consult-source-project-buffer-hidden))
  ;; Hide every special buffer. `my/consult-source-special-buffer' adds back the
  ;; few worth seeing.
  (consult-buffer-filter . '("\\` " "\\`\\*"))
  :config
  (consult-customize
   consult-recent-file consult-ripgrep consult-xref
   :preview-key '(:debounce 0.5 any)))

(leaf xref
  :bind
  ("M-'" . xref-find-references)
  :hook
  (xref-after-return-hook . recenter)
  :custom
  (xref-prompt-for-identifier . nil)
  (xref-show-xrefs-function . #'consult-xref)
  (xref-show-definitions-function . #'consult-xref))

(leaf marginalia
  :ensure t
  :bind
  (minibuffer-local-map
   ("M-A" . marginalia-cycle))
  :global-minor-mode t
  :config
  (defun my/marginalia-buffer-path (buffer root)
    "Return BUFFER's file or directory, relative to project ROOT when non-nil."
    (let ((path (or (buffer-file-name buffer)
                    (buffer-local-value 'default-directory buffer))))
      (if root (file-relative-name path root) (abbreviate-file-name path))))
  (defun my/marginalia-annotate-buffer (cand)
    "Like `marginalia-annotate-buffer', with project name and project-relative path."
    (when-let* ((buffer (get-buffer cand)))
      (let ((root (projectile-project-root
                   (buffer-local-value 'default-directory buffer))))
        (marginalia--fields
         ((marginalia--buffer-status buffer))
         ((if root (projectile-project-name root) "")
          :width 20 :face 'marginalia-type)
         ((my/marginalia-buffer-path buffer root)
          :truncate 0.5 :face 'marginalia-file-name)))))
  (add-to-list 'marginalia-annotators
               '(buffer my/marginalia-annotate-buffer builtin none)))

(leaf corfu
  :ensure t
  :custom
  (corfu-auto . t)
  (corfu-auto-delay . 0.1)
  (corfu-auto-prefix . 1)
  (corfu-cycle . t)
  :global-minor-mode global-corfu-mode)

(leaf kind-icon
  ;; Add icon to corfu
  :ensure t
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))

(leaf embark
  :ensure t
  :bind
  ("C-x e" . embark-act)
  :custom
  (embark-help-key . "?")
  (embark-indicators . '(embark-minimal-indicator ; do not pop up key bindisgs buffer
                         embark-highlight-indicator
                         embark-isearch-highlight-indicator)))

(leaf embark-consult
  :ensure t)

(leaf avy
  :ensure t
  :bind
  ("C-;" . avy-goto-char-timer)
  :custom
  (avy-keys . '(?a ?o ?e ?u ?i ?d ?h ?t ?n)) ; dvorak adjustment
  (avy-timeout-seconds . 0.2))

(leaf undo-fu
  :ensure t
  ;; undo-limit/undo-strong-limit should be set when startup. If undo-limit is
  ;; set after load, undo limit remains default until you call undo.
  :leaf-defer nil
  :bind
  ("C-z" . undo-fu-only-undo)
  ("M-z" . undo-fu-only-redo)
  :setq
  ;; These are not undo-fu's variable.
  (undo-limit . 600000)
  (undo-strong-limit . 900000))

(leaf ddskk
  :ensure t
  :leaf-defer nil
  :hook
  (isearch-mode-hook . skk-isearch-mode-setup)
  (isearch-mode-end-hook . skk-isearch-mode-cleanup)
  :setq
  (default-input-method . "japanese-skk")
  (skk-jisyo . '("~/.skk-jisyo" . utf-8))
  (skk-use-act . t)
  (skk-kakutei-when-unique-candidate . t)
  (skk-extra-jisyo-file-list
   . '("~/.emacs.d/skk-get-jisyo/SKK-JISYO.JIS2"
       ("~/.emacs.d/skk-get-jisyo/SKK-JISYO.JIS2004" . euc-jis-2004)
       ("~/.emacs.d/skk-get-jisyo/SKK-JISYO.JIS3_4" . euc-jis-2004)
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.L"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.assoc"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.edict"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.fullname"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.geo"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.itaiji"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.jinmei"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.law"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.lisp"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.mazegaki"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.office.zipcode"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.okinawa"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.propernoun"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.pubdic+"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.station"
       "~/.emacs.d/skk-get-jisyo/SKK-JISYO.zipcode")))

;; (leaf migemo
;;   ;; requirements: brew install cmigemo
;;   :when (executable-find "cmigemo")
;;   :ensure t
;;   :require t
;;   :custom
;;   (migemo-command . "cmigemo")
;;   (migemo-options . '("-q" "--emacs"))
;;   (migemo-user-dictionary . nil)
;;   (migemo-regex-dictionary . nil)
;;   (migemo-coding-system . 'utf-8-unix)
;;   :config
;;   (leaf *macos-migemo
;;     :when (eq system-type 'darwin)
;;     :custom
;;     (migemo-dictionary . "/usr/local/share/migemo/utf-8/migemo-dict"))
;;   (leaf *linux-cmigemo
;;     :when (eq system-type 'gnu/linux)
;;     :custom
;;     (migemo-dictionary . "/usr/share/cmigemo/utf-8/migemo-dict"))
;;   (migemo-init))

(leaf ghostel
  :ensure t
  :commands (my/ghostel-new-here
             my/ghostel-new-below my/ghostel-new-right
             my/ghostel-new-tab my/ghostel-new-in-project
             my/ghostel-claude-here my/ghostel-claude-in-project
             my/ghostel-compose)
  :init
  (defvar-keymap my/ghostel-map
    :doc "Orchestration commands for ghostel terminals."
    "m" #'my/ghostel-new-here
    "2" #'my/ghostel-new-below
    "3" #'my/ghostel-new-right
    "t 2" #'my/ghostel-new-tab
    "p" #'my/ghostel-new-in-project
    "c" #'my/ghostel-claude-in-project
    "C" #'my/ghostel-claude-here
    "e" #'my/ghostel-compose
    "r" #'claude-reader-toggle
    "b" #'my/consult-ghostel-buffer
    "B" #'my/consult-project-ghostel-buffer)
  ;; A symbol only acts as a prefix key when its function cell holds the keymap.
  (defalias 'my/ghostel-map my/ghostel-map)
  :bind
  ("C-x m" . my/ghostel-map)
  ;; Stay copy-mode on M-w. C-w exit copy mode.
  (:ghostel-readonly-mode-map
   ("M-w" . kill-ring-save))
  (:ghostel-link-map
   ("<mouse-3>" . my/ghostel-open-link-in-other-window)
   ("s-<mouse-1>" . my/ghostel-open-link-in-tab))
  :custom
  ;; remove C-u and C-h, add f1
  (ghostel-keymap-exceptions . '("C-c" "C-x" "M-x" "M-:" "C-\\" "<f1>"))
  (ghostel-max-scrollback . 100000000)
  (ghostel-query-before-killing . t)
  (ghostel-buffer-name-function . 'ghostel-buffer-name-by-title)
  :hook
  (ghostel-mode-hook . my/ghostel-override-projectile-cycling)
  (ghostel-exit-functions . my/ghostel-delete-windows-on-exit)
  :config
  (defmacro my/ghostel-with-this-window (&rest body)
    "Run BODY, displaying the ghostel buffer it picks in the selected window."
    (declare (indent 0) (debug t))
    `(let ((display-buffer-overriding-action
            '(display-buffer-same-window (inhibit-same-window . nil))))
       ,@body))

  (defun my/ghostel-open-link-in-other-window (event)
    "Open the link at EVENT in an existing window other than the selected one.
Split a window only when no other window exists."
    (interactive "e")
    (let ((display-buffer-overriding-action
           '((display-buffer-reuse-window display-buffer-use-some-window))))
      (ghostel-open-link-at-click event)))
  (defun my/ghostel-open-link-in-tab (event)
    "Open the link at EVENT in the tab that shows its buffer, or in a new tab."
    (interactive "e")
    (let ((display-buffer-overriding-action
           '(display-buffer-in-tab (reusable-frames . t))))
      (ghostel-open-link-at-click event)))

  (defun my/ghostel-new-here ()
    (interactive)
    (my/ghostel-with-this-window
      (if (project-current) (ghostel-project t) (ghostel t))))
  (defun my/ghostel-new-below ()
    "Split the window below, like \\[split-window-below], and start a ghostel there."
    (interactive)
    (select-window (split-window-below))
    (my/ghostel-new-here))
  (defun my/ghostel-new-right ()
    "Split the window right, like \\[split-window-right], and start a ghostel there."
    (interactive)
    (select-window (split-window-right))
    (my/ghostel-new-here))
  (defun my/ghostel-new-tab ()
    "Open a new tab, like \\[tab-new], and start a ghostel there."
    (interactive)
    (tab-bar-new-tab)
    (my/ghostel-new-here))
  (defun my/ghostel-new-in-project ()
    "Ask for a known project and start a ghostel in its root, in the selected window."
    (interactive)
    (let ((default-directory
           (projectile-completing-read "Ghostel in project: "
                                       (projectile-relevant-known-projects)
                                       :category 'projectile-project)))
      (my/ghostel-new-here)))
  (defun my/ghostel-claude-here ()
    "Start a ghostel like `my/ghostel-new-here', and run claude there."
    (interactive)
    (with-current-buffer (my/ghostel-new-here)
      (ghostel-send-string "claude\r")))
  (defun my/ghostel-claude-in-project ()
    "Ask for a known project, start a ghostel in its root, and run claude there."
    (interactive)
    (with-current-buffer (my/ghostel-new-in-project)
      (ghostel-send-string "claude\r")))

  (defun my/ghostel-claude-running-p ()
    "Return non-nil when Claude Code is the foreground process of this terminal."
    (when-let* ((pid (ghostel-foreground-pid))
                ;; Not `comm': it is the version-named binary, e.g. \"2.1.331\".
                (args (alist-get 'args (process-attributes pid))))
      (equal (file-name-nondirectory (car (split-string args))) "claude")))

  (defun my/ghostel-claude-compose (&optional quote)
    "Run Claude Code's /compose in this terminal by its key, C-x C-o.
Add QUOTE, if non-nil, to the end of the draft."
    ;; If a draft failed to open, its quote is still stored: replace it, or
    ;; remove it if QUOTE is nil.
    (setf (alist-get (claude-reader-terminal-session-id (current-buffer))
                     my/claude-draft-quotes nil 'remove #'equal)
          quote)
    (ghostel-send-key "x" "ctrl")
    (ghostel-send-key "o" "ctrl"))

  (defun my/ghostel-compose ()
    "Compose text for this ghostel terminal in an Emacs buffer.
When Claude Code runs in the terminal, send C-x C-o instead.  Claude Code
binds it to the emacs-compose mod's /compose command, which opens the
current prompt draft with emacsclient."
    (interactive)
    (unless (derived-mode-p 'ghostel-mode)
      (user-error "Not in a ghostel buffer"))
    (if (my/ghostel-claude-running-p)
        (my/ghostel-claude-compose)
      (let ((target (current-buffer)))
        (string-edit nil ""
                     (lambda (text)
                       (with-current-buffer target
                         (ghostel-paste-string (string-trim-right text))))
                     :major-mode-sym #'markdown-ts-mode))))

  (defun my/ghostel-next-here ()
    "Show this project's next terminal in the selected window."
    (interactive)
    (my/ghostel-with-this-window (ghostel-project-next)))
  (defun my/ghostel-previous-here ()
    "Show this project's previous terminal in the selected window."
    (interactive)
    (my/ghostel-with-this-window (ghostel-project-previous)))
  ;; `projectile-mode-map' is a minor mode map, so it shadows the input-mode map
  ;; ghostel installs with `use-local-map'.  `minor-mode-overriding-map-alist' is
  ;; what displaces it buffer-locally; the parent keeps the rest of the map.
  (defvar-keymap my/ghostel-projectile-override-map
    :doc "Projectile's buffer cycling, rebound to ghostel terminals."
    :parent projectile-mode-map
    "C-." #'my/ghostel-next-here
    "C-," #'my/ghostel-previous-here)

  (defun my/ghostel-override-projectile-cycling ()
    "Cycle this project's terminals instead of its file buffers."
    (setf (alist-get 'projectile-mode minor-mode-overriding-map-alist)
          my/ghostel-projectile-override-map))

  (defun my/ghostel-delete-windows-on-exit (buf _event)
    "Close the windows showing BUF when its shell exits, except a frame's last one."
    (dolist (win (get-buffer-window-list buf nil t))
      ;; `window-parent' is nil for a frame's sole window
      (when (window-parent win)
        (delete-window win)))))

(leaf claude-reader
  ;; In user-lisp. Shows the messages of the Claude Code session in a ghostel
  ;; terminal in variable pitch, in the terminal's window.
  :commands claude-reader-toggle
  :autoload claude-reader-terminal-session-id
  :config
  (defun my/claude-reader--edit-past-draft (quote)
    "Edit a draft for this reader's session, which Claude Code is not running.
Finishing the draft resumes the session.  If the draft is already open, show
the draft again.  Add QUOTE, if non-nil, to the end of the draft."
    (let ((reader (current-buffer)))
      (if-let* ((edit (find-buffer 'my/claude-draft--source reader)))
          (my/claude-draft--show edit)
        ;; If the session is running outside Emacs, fail now, not after the user
        ;; has written the draft.
        (let ((id (claude-reader-past-session-id)))
          (string-edit nil ""
                       (lambda (text) (my/claude-reader--resume reader id text))
                       :major-mode-sym #'markdown-ts-mode))
        (with-current-buffer (window-buffer)
          (setq my/claude-draft--source reader)
          (my/claude-draft-send-mode)))
      (when quote
        (my/claude-draft--add-quote quote))))

  (defun my/claude-reader--running-terminal ()
    "Return this reader's terminal if Claude Code is running in it, or nil."
    (when-let* ((terminal (claude-reader-find-terminal))
                ((with-current-buffer terminal (my/ghostel-claude-running-p))))
      terminal))

  (defun my/claude-reader--fill-prompt-box (terminal text)
    "Put TEXT in the prompt box of Claude Code in TERMINAL, and show TERMINAL.
Signal an error if Claude Code is asking something, as TEXT would answer."
    (when (ghostel-status-buffer-state terminal '(blocked))
      (user-error "Claude Code is asking something"))
    (with-current-buffer terminal
      (ghostel-paste-string text))
    (claude-reader-show-terminal))

  (defun my/claude-reader--resume (reader id text)
    "Resume READER's session, whose id is ID, with the draft TEXT.
If the session was resumed while the draft was open, only put TEXT in the
prompt box.  After an error, add TEXT to the kill ring."
    (let ((send my/claude-draft--sending)
          (text (string-trim-right text)))
      (if (and send (string-empty-p text))
          (message "The draft is empty: nothing sent")
        (condition-case err
            (progn
              (when-let* ((win (get-buffer-window reader)))
                (select-window win))
              (with-current-buffer reader
                (let ((terminal (my/claude-reader--running-terminal)))
                  ;; The user can run another session in the reader's terminal
                  ;; while the draft is open.
                  (unless (equal id (if terminal
                                        (claude-reader-terminal-session-id terminal)
                                      (claude-reader-past-session-id)))
                    (user-error "This reader has changed to another session"))
                  (if (not terminal)
                      (claude-reader-resume-with-draft text send)
                    (my/claude-reader--fill-prompt-box terminal text)
                    (when send
                      (message "The session already runs: the draft is in its prompt box, not sent"))))))
          (error
           (kill-new text)
           (message "%s: the draft is in the kill ring"
                    (error-message-string err)))))))

  (defun my/claude-reader-compose ()
    "Compose a prompt for this reader's session below the reader.
If the region is active, add a quote of the region to the end of the prompt.
If Claude Code is not running the session, finishing the prompt resumes the
session."
    (interactive)
    (let ((quote (and (use-region-p)
                      (claude-reader-quote (region-beginning) (region-end))))
          (terminal (my/claude-reader--running-terminal)))
      (if (and terminal
               (not (find-buffer 'my/claude-draft--source (current-buffer))))
          (with-current-buffer terminal
            (my/ghostel-claude-compose quote))
        (save-current-buffer
          (my/claude-reader--edit-past-draft quote)))
      (deactivate-mark)))
  (keymap-set claude-reader-mode-map "e" #'my/claude-reader-compose))

(leaf ultra-scroll
  :ensure t
  :setq
  (scroll-conservatively . 101)
  (scroll-margin . 0)
  :config
  (ultra-scroll-mode 1))

(leaf buffer-env
  :ensure t
  :hook
  (hack-local-variables-hook . buffer-env-update)
  (comint-mode-hook . buffer-env-update)
  :custom
  (buffer-env-script-name . '("uv.lock" "Pipfile" ".envrc"))
  (buffer-env-verbose . t)
  :config
  (add-to-list 'buffer-env-command-alist
               '("/Pipfile\\'" . "\
command -v pipenv >/dev/null &&
pipenv --venv >/dev/null 2>&1 &&
pipenv run env -0 2>/dev/null"))
  (add-to-list 'buffer-env-command-alist
               '("/uv\\.lock\\'" . "\
command -v uv >/dev/null &&
uv sync --frozen >/dev/null 2>&1 &&
uv run env -0 2>/dev/null")))

(leaf compilation-mode
  :custom
  (compilation-scroll-output . 'first-error)
  :hook
  (compilation-filter-hook . ansi-color-compilation-filter) ; colorize output
  )

(leaf treesit
  :custom
  (treesit-enabled-modes . t))

(leaf lsp-mode
  :ensure t
  :bind
  (lsp-mode-map
   ([remap xref-find-apropos] . consult-lsp-symbols))
  :custom
  (lsp-enable-snippet . nil)
  (lsp-idle-delay . 0.2)
  (lsp-enable-links . nil)
  (lsp-enable-imenu . nil)
  (lsp-pylsp-plugins-pydocstyle-enabled . nil)
  (lsp-go-build-flags . ["-tags=integration"])
  (lsp-clients-typescript-log-verbosity . "off")
  (lsp-keep-workspace-alive . nil)
  (lsp-ruff-multi-root . nil)
  ;; Disable completion by company-mode and use corfu
  (lsp-completion-provider . :none)

  :setq
  ;; performance https://emacs-lsp.github.io/lsp-mode/page/performance/
  `(read-process-output-max . ,(* 3 1024 1024))

  :config
  (defun my/deno-or-js-lsp ()
    "Configure LSP mode for Deno if deno.json or deno.jsonc exists in project root."
    (when-let* ((proj (project-current)) (root (project-root proj)))
      (when (or (file-exists-p (expand-file-name "deno.json" root))
                (file-exists-p (expand-file-name "deno.jsonc" root)))
        (setq-local lsp-enabled-clients '(deno-ls))))
    (lsp))

  (defun my/cleanup-lsp-workspaces ()
    "Remove LSP workspace folders that no longer exist on the filesystem."
    (interactive)
    (let ((folders (lsp-session-folders (lsp-session))))
      (dolist (folder folders)
        (unless (file-directory-p folder)
          (lsp-workspace-folders-remove folder)))))
  (my/cleanup-lsp-workspaces)

  ;; Enable flycheck support for vue-mode
  ;; https://emacs-lsp.github.io/lsp-mode/page/faq/#the-flycheck-does-not-work-in-typescript-html-and-javascript-blocks-in-vue-mode-how-to-fix-that
  (mapc #'lsp-flycheck-add-mode '(typescript-mode js-mode css-mode vue-html-mode))

  :hook
  (yaml-ts-mode-hook . lsp)             ; npm install -g yaml-language-server
  (bash-ts-mode-hook . lsp)             ; npm i -g bash-language-server
  ;; (python-ts-mode-hook . lsp-deferred)  ; uv tool install 'python-lsp-server'
  (python-ts-mode-hook . lsp)           ; uv tool install ty
  ; npm i -g typescript-language-server; npm i -g typescript; brew install deno
  ((js-ts-mode-hook typescript-ts-mode-hook) . my/deno-or-js-lsp)
  (vue-mode-hook . lsp)                 ; npm i -g @vue/language-server typescript typescript-language-server
  (go-ts-mode-hook . lsp-deferred)      ; go install golang.org/x/tools/gopls@latest
  (rust-ts-mode-hook . lsp-deferred)    ; download and install rust-analyzer manually
  )


(leaf lsp-ui
  :ensure t
  :bind
  ("M-I" . lsp-ui-doc-show)
  :init
  (defun my/lsp-ui-ignore-tab-bar-motion ()
    "Prevent rings when hovering mouse over the tab bar.
ref: URL `https://github.com/emacs-lsp/lsp-ui/issues/681'"
    (local-set-key (kbd "<tab-bar> <mouse-movement>") #'ignore))
  :hook
  (lsp-after-initialize-hook . my/lsp-ui-ignore-tab-bar-motion)
  :custom
  (lsp-ui-doc-position . 'at-point))

(leaf ediff-wind
  :custom
  (ediff-window-setup-function . 'ediff-setup-windows-plain)
  (ediff-split-window-function . 'split-window-horizontally))

(leaf ediff-diff
  :custom
  (ediff-custom-diff-options . "-u"))

(leaf ediff-util
  :config
  (add-hook 'ediff-before-setup-hook #'tab-bar-new-tab)
  ;; Run after `ediff-cleanup-mess', which arranges windows in the selected tab.
  (add-hook 'ediff-quit-hook #'tab-bar-close-tab t))

(leaf magit
  :ensure t
  :custom
  (magit-diff-refine-hunk . 'all)
  (magit-buffer-name-format . "*%x%M%v: %t%x") ; prefix with "*" for buffer filtering by consult
  (magit-display-buffer-function . 'magit-display-buffer-fullcolumn-most-v1)
  (magit-format-file-function . 'magit-format-file-nerd-icons))

(leaf magit-ediff
  :custom
  ;; Ediff started from Magit does not run the global `ediff-quit-hook'.
  (magit-ediff-quit-hook . '(tab-bar-close-tab)))

(leaf recentf
  :custom
  (recentf-auto-cleanup . 600)
  (recentf-max-saved-items . 1000)
  (recentf-exclude . '("\\.elc$"
                       "\\.pyc$"
                       "\\.cache$"
                       "~/Documents/org/journal/.+$"
                       ))
  :global-minor-mode t)

(leaf projectile
  :ensure t
  :require t
  :bind
  (projectile-mode-map
   ("M-p" . projectile-command-map)
   ("C-." . projectile-next-project-buffer)
   ("C-," . projectile-previous-project-buffer))
  :init
  ;; Setting `projectile-buffers-filter-function' changes all projectile buffer related operations.
  ;; Bind it around the cycling commands instead.
  (defun my/projectile-file-buffers-only (orig-fun &rest args)
    "Call ORIG-FUN with ARGS, restricting projectile to file visiting buffers."
    (let ((projectile-buffers-filter-function #'projectile-buffers-with-file))
      (apply orig-fun args)))
  :custom
  (consult-project-function . (lambda (_) (projectile-project-root)))
  (projectile-project-search-path . '("~/src"))
  (projectile-current-project-on-switch . 'keep)
  :config
  (projectile-mode +1)
  (advice-add 'projectile-next-project-buffer :around #'my/projectile-file-buffers-only)
  (advice-add 'projectile-previous-project-buffer :around #'my/projectile-file-buffers-only))

(defun my/wrap-japanese ()
  "Wrap Japanese text between characters, not only at spaces."
  ;; kinsoku keeps characters such as 。 off the start of a line.
  (require 'kinsoku)
  (setq-local word-wrap-by-category t))

(leaf agent-shell
  :ensure t
  :custom
  (agent-shell-session-restore-verbosity . 'full)
  (agent-shell-show-welcome-message . nil)
  :hook
  ((agent-shell-mode-hook agent-shell-viewport-view-mode-hook
    agent-shell-viewport-edit-mode-hook) . my/wrap-japanese)
  ((agent-shell-mode-hook agent-shell-viewport-view-mode-hook)
   . my/agent-shell-frame-images)
  :config
  (defun my/agent-shell--match-image (limit)
    "Match the next image in a message before LIMIT, for `font-lock-keywords'."
    (when-let* ((beg (text-property-any (point) limit
                                        'agent-shell-markdown-preview t)))
      (goto-char (next-single-property-change
                  beg 'agent-shell-markdown-preview nil limit))
      (set-match-data (list beg (point)))
      t))
  (defun my/agent-shell-frame-images ()
    "Draw a border around images, to tell them from the background."
    ;; Not in the image itself: agent-shell makes a new one on each resize.
    (font-lock-add-keywords
     nil '((my/agent-shell--match-image
            0 '(:box (:line-width 1 :color "gray60")) prepend))))
  (defun my/agent-shell-show-sent-image (args)
    "Show an image that the user sent, when replayed, not just \"[image]\".
ARGS are those of `agent-shell-incoming-notification-functions'."
    (let-alist (map-nested-elt args '(:acp-notification params update))
      (when (and (equal .sessionUpdate "user_message_chunk")
                 (equal .content.type "image"))
        ;; agent-shell shows a chunk's text, whatever its type.
        (nconc .content
               `((text . ,(agent-shell-markdown-convert
                           (agent-shell--content-block-to-markdown .content)))))))
    ;; Let agent-shell handle it.
    nil)
  (add-hook 'agent-shell-incoming-notification-functions
            #'my/agent-shell-show-sent-image))

(leaf which-key
  :hook
  (after-init-hook . which-key-mode)
  :config
  (which-key-setup-side-window-right-bottom))

(leaf transpose-frame
  :ensure t
  :bind
  ("C-x C-t" . transpose-frame))

(leaf flycheck
  :ensure t
  :hook
  (after-init-hook . global-flycheck-mode)
  :custom-face
  (flycheck-info . '((t (:underline nil :inherit success))))
  :setq
  (flycheck-global-modes . '(sh-mode bash-ts-mode yaml-ts-mode)))

(leaf imenu-list
  :ensure t
  :bind
  ("s-i" . imenu-list-smart-toggle)
  :custom
  (imenu-list-focus-after-activation . t))

(leaf dumb-jump
  :ensure t
  :custom
  (dumb-jump-prefer-searcher . 'rg)
  :config
  ;; Depth 90 keeps dumb-jump last, so lsp-mode's backend wins where it applies.
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate 90))

(leaf diff-hl
  :doc "Git-gutter"
  :ensure t
  :hook
  (magit-post-refresh-hook . diff-hl-magit-post-refresh)
  :config
  (global-diff-hl-mode))

(leaf hl-todo
  :ensure t
  :hook
  (prog-mode-hook . hl-todo-mode)
  (sgml-mode-hook . hl-todo-mode))

(leaf wgrep
  :ensure t)

(leaf repeat
  :doc "built-in mode"
  :global-minor-mode t)

(leaf origami
  :ensure t lsp-origami
  :bind
  (origami-mode-map
   ("C-c f a" . origami-toggle-all-nodes)
   ("C-c f f" . origami-recursively-toggle-node))
  :hook
  (lsp-after-open-hook . lsp-origami-try-enable))

(leaf browse-at-remote
  :ensure t
  :custom
  (browse-at-remote-add-line-number-if-no-region-selected . nil))

(leaf macrostep
  :ensure t
  :bind
  (emacs-lisp-mode-map
   :package elisp-mode
   ("C-c e" . macrostep-expand)))

(leaf open-junk-file
  :ensure t
  :bind
  ("C-x j" . open-junk-file)
  :custom
  (open-junk-file-format . "~/junk/%Y/%Y%m%d-%H%M%S.org"))

(leaf rainbow-mode
  :ensure t
  :custom
  ;; prevent color name strings, e.g. red, blue, etc., from rainbowed
  (rainbow-x-colors . nil))

(leaf elec-pair
  :global-minor-mode electric-pair-mode)

(leaf symbol-overlay
  :ensure t
  :bind
  ("C-<f3>" . symbol-overlay-put)
  ("C-S-<f3>" . symbol-overlay-remove-all))

(leaf comp
  :custom
  (native-comp-async-report-warnings-errors . nil))

(leaf restclient :ensure t)

(leaf gptel
  :ensure t
  :bind
  (gptel-mode-map
   ("C-c C-<return>" . gptel-send)
   ("C-x C-s" . my/save-gptel))
  :init
  ;; TODO: use keychain via auth-source
  (defun my/retrieve-password-from-keychain (service account)
    "Retrieve password from macOS Keychain."
    (string-trim-right
     (shell-command-to-string
      (format "security find-generic-password -s '%s' -a '%s' -w" service account))))
  (defun my/retrieve-openapi-token ()
    (my/retrieve-password-from-keychain "OpenAI API Key" "local"))
  (defun my/retrieve-claude-token ()
    (my/retrieve-password-from-keychain "Claude API Key" "work"))
  (defvar my/save-gptel--directory "~/Documents/gptel-history/")
  (defun my/save-gptel ()
    "Save current gptel-mode buffer into a directory, `my/save-gptel--directory', with a timestamped
filename if not saved, otherwise save to the current file."
    (interactive)
    (if (buffer-file-name)
        (save-buffer)
      (make-directory my/save-gptel--directory t)
      (write-file (concat my/save-gptel--directory
                          (format-time-string "%Y%m%d-%H%M%S.")
                          (pcase major-mode
                            ('org-mode "org")
                            ('markdown-mode "md")
                            (_ "text"))))))
  :config
  (setq gptel-backend (gptel-make-anthropic "Claude"
                        :stream t
                        :key #'my/retrieve-claude-token))
  (add-to-list 'gptel-directives '(email . "You are an expert email editor specializing in natural English communication. Your task is to revise email drafts into clear, slightly casual English while maintaining the original message. When provided with an email draft and context, simply return the corrected version without explanations. Focus on:
- Converting unnatural expressions into common native English phrases
- Keeping language simple and concise
- Using a casual yet professional tone
- Maintaining the original message's intent
Provide only the revised email text without comments or explanations."))
  :custom
  (gptel-api-key . #'my/retrieve-openapi-token)
  (gptel-model . 'claude-opus-5)
  (gptel-default-mode . 'org-mode)
  (gptel-prompt-prefix-alist . '((markdown-mode . "## Request\n")
                                 (org-mode . "** Request\n")
                                 (text-mode . "## Request\n")))
  (gptel-response-prefix-alist . '((markdown-mode . "## Response\n")
                                 ;; (org-mode . "<< Response >>\n")
                                 (org-mode . "** Response\n")
                                 (text-mode . "<< Response >>\n")))
  (gptel-display-buffer-action . '(pop-to-buffer-same-window)))

;;;;----------------------------------------------------------------
;;;; Major modes/Language config
;;;;----------------------------------------------------------------
(leaf dired
  :bind
  (dired-mode-map
   ("r" . wdired-change-to-wdired-mode)
   ("C-o" . nil))
  :custom
  (dired-listing-switches . "-alh")
  (dired-kill-when-opening-new-dired-buffer . t)
  (dired-free-space . nil)
  :hook
  (dired-mode-hook . hl-line-mode))

(leaf dired-sidebar
  :ensure t
  :bind
  ("C-x C-n" . dired-sidebar-toggle-sidebar)
  :custom
  (dired-sidebar-theme . 'nerd-icons))

(leaf nerd-icons-dired
  :ensure t
  :hook dired-mode-hook)

(leaf help
  :custom
  (help-window-select . t)
  (help-window-keep-selected . t))

(leaf view
  :bind
  (view-mode-map
   ("h" . View-scroll-line-forward)
   ("t" . View-scroll-line-backward)
   ("H" . View-scroll-half-page-forward)
   ("T" . View-scroll-half-page-backward)))

(leaf org
  :ensure t
  :bind
  ("C-c a" . org-agenda)
  (org-mode-map
   ("C-c ," . org-insert-structure-template)
   ("C-c ." . my/org-insert-timestamp-today-inactive))
  :init
  (defun my/org-insert-timestamp-today-inactive ()
    "Insert inactive timestamp of today"
    (interactive)
    (org-insert-time-stamp (current-time) nil t))
  :custom
  (org-startup-truncated . nil)
  (org-startup-indented . t)
  (org-startup-with-inline-images . t)
  (org-src-preserve-indentation . t)
  (org-todo-keywords . '((sequence "TODO" "DOING" "DONE")))
  (org-image-actual-width . nil)
  (org-html-validation-link . nil)
  (org-html-head
   . "<style type=\"text/css\">
  body {
    margin: 0 auto;
    max-width: 90%;
  }
  div#table-of-contents {
    border: dashed 3px #AAA;
    margin: 2em;
    padding: 0 1em;
    max-width: 30em;
  }
  div#table-of-contents h2 {
    font-size: 1.3em;
  }
  code, pre {
    margin: 1em 0;
    white-space: pre-wrap;
    word-wrap: break-word;
  }
  li {
    margin: 0.7em 0;
  }
</style>"))

(leaf org-refile
  :init
  (defun my/org-refile-target ()
    (directory-files "~/Documents/org" t ".*\\.org$"))
  :custom
  (org-refile-targets . '((my/org-refile-target :maxlevel . 3))))

(leaf org-modern
  :ensure t
  :hook org-mode-hook
  :custom
  (org-modern-star . 'replace)
  (org-modern-list . '((?+ . "•") (?- . "🞆") (?* . "✶")))
  :config
  (set-face-attribute 'org-modern-symbol nil :family "Iosevka"))

(leaf org-journal
  :ensure t
  :bind
  ("C-c j" . org-journal-new-entry)
  :custom
  (org-journal-dir . "~/Documents/org/journal")
  (org-journal-date-format . "%Y-%m-%d")
  (org-journal-mode-hook . nil)         ; disable visual-line-mode
  (org-journal-find-file . 'find-file)
  (org-journal-carryover-items . "TODO=\"TODO\"|TODO=\"DOING\""))

(leaf python-pytest
  :ensure t
  :bind
  (python-ts-mode-map
   :package python
   ("C-c t" . python-pytest-dispatch))
  :config
  (defun my/python-pytest--extra-process-sentinel (proc event)
    "Beeps when error, and always switch to the window"
    (when (memq (process-status proc) '(exit signal))
      (let ((exit-code (process-exit-status proc)))
        (when (/= exit-code 0) (beep))
        (switch-to-buffer-other-window (process-buffer proc)))))
  (advice-add 'python-pytest--process-sentinel :after #'my/python-pytest--extra-process-sentinel)
  (add-to-list 'display-buffer-alist
               '("\\*pytest\\*"
                 (display-buffer-reuse-window display-buffer-in-side-window)
                 (side . bottom)
                 (reusable-frames . visible)
                 (window-height . 0.4)))
  :custom
  (python-pytest-executable . "uv run pytest -vv")
  (python-pytest-unsaved-buffers-behavior . 'save-all))

(leaf vue-mode
  :ensure t
  :init
  (defun my/vue-mode-clear-syntax-ppss-table ()
    "Work around vue-mode fontification breakage.
ref: URL `https://github.com/AdamNiederer/vue-mode/issues/74#issuecomment-577338222'"
    (setq syntax-ppss-table nil))
  :hook
  (vue-mode-hook . my/vue-mode-clear-syntax-ppss-table)
  (vue-mode-hook . prettier-mode))

(leaf js-ts-mode
  :custom
  (js-indent-level . 2))

(leaf prettier
  :ensure t
  :hook
  (js-base-mode-hook . prettier-mode)
  :custom
  (prettier-prettify-on-save-flag . nil))

(leaf go-ts-mode
  :custom
  (go-ts-mode-indent-offset . 4)) ; align with tab-width of 4

(leaf highlight-indent-guides
  :ensure t
  :custom
  (highlight-indent-guides-auto-odd-face-perc . 10)
  (highlight-indent-guides-auto-even-face-perc . 20)
  (highlight-indent-guides-method . 'column)
  :hook
  (yaml-ts-mode-hook . highlight-indent-guides-mode))

(leaf markdown-ts-mode
  :mode "\\.md\\'"
  :custom
  (markdown-ts-unordered-list-marker . '(("⦁ " . "- ")))
  :init
  (defun my/markdown-visual-wrap ()
    "Wrap at words, and indent wrapped lines to the start of the item's text."
    ;; Match the fixed-pitch list markers and leading whitespace.
    (add-function :filter-return (local 'adaptive-fill-function)
                  (lambda (prefix)
                    ;; Indent wrapped lines by the spaces shown in place of the
                    ;; quote marks. Not while editing, as auto-fill would insert
                    ;; the spaces.
                    (when (and markdown-ts-hide-markup
                               (derived-mode-p 'markdown-ts-view-mode)
                               (looking-at "[ \t>]*>[ \t>]*"))
                      (let ((spaces (replace-regexp-in-string
                                     "> ?" "  " (match-string-no-properties 0))))
                        (when (length> spaces (length prefix))
                          (setq prefix spaces))))
                    (and prefix (propertize prefix 'face 'fixed-pitch)))
                  '((name . my/fixed-pitch-prefix)))
    ;; The default also takes the ** of bold text, the # of a heading and
    ;; the pipes of a table row for a prefix.
    (setq-local adaptive-fill-regexp "[ \t>]*")
    (visual-line-mode 1)
    (my/wrap-japanese)
    (visual-wrap-prefix-mode 1))
  :hook
  ((markdown-ts-mode-hook markdown-ts-view-mode-hook) . my/markdown-visual-wrap)
  ((markdown-ts-mode-hook markdown-ts-view-mode-hook) . my/markdown-ignore-margin-clicks)
  ((markdown-ts-mode-hook markdown-ts-view-mode-hook) . my/markdown-hide-quote-marks)
  ((markdown-ts-mode-hook markdown-ts-view-mode-hook) . my/markdown-remove-diff-colors)
  (markdown-ts-view-mode-hook . my/markdown-keep-point-after-clicks)
  :config
  (defvar-keymap my/markdown-outline-override-map
    :doc "`outline-minor-mode-map' without its bindings for clicks in the margins."
    :parent outline-minor-mode-map
    "<left-margin>" nil
    "<right-margin>" nil)
  (defun my/markdown-ignore-margin-clicks ()
    "Do not fold headings with clicks in the margins."
    (setf (alist-get 'outline-minor-mode minor-mode-overriding-map-alist)
          my/markdown-outline-override-map))
  ;; Show list markers in the text color, not in gray. Use fixed-pitch so
  ;; that the space after the marker is not narrow.
  (set-face-attribute 'markdown-ts-list-marker nil :inherit 'fixed-pitch)
  ;; Workaround for Emacs 31.1.90. The link on a bare URL takes in a closing
  ;; parenthesis or Japanese punctuation after it, and opens as mailto:.
  (setq markdown-ts--bare-url-regexp
        (rx-let ((url-char (not (any space "][(){}<>\"`|、。，．（）「」『』")))
                 (parens (seq "(" (* url-char) ")")))
          (rx word-start (or "http" "https" "ftp" "file") "://"
              (* (or url-char parens "\\|"))
              (or parens
                  (not (any space "][(){}<>\"`|、。，．（）「」『』.,;:!?'*"))))))
  (define-advice markdown-ts--make-link-button
      (:filter-args (args) my/bare-url)
    (pcase-let ((`(,beg ,end ,url) args))
      (list beg end
            (replace-regexp-in-string "\\`mailto:\\([a-z]+://\\)" "\\1" url))))
  ;; Workaround for two bugs in Emacs 31.1.90 when markup is hidden. The
  ;; > on the first line of a quote is hidden correctly, but on the other lines:
  ;; - The > stays visible in a list or code block inside the quote, on lines
  ;;   with only a >, and on the line after such a line.
  ;; - In a quote inside a list, the indentation is hidden along with the >.
  ;; This shows each >, with any space after it, as two spaces. Hiding it would
  ;; leave the lines unaligned, as `visual-wrap-prefix-mode' would indent only
  ;; some of them.
  (defun my-markdown-fontify-quote-mark (node &rest _)
    (let ((beg (treesit-node-start node)))
      (when (and markdown-ts-hide-markup
                 ;; Skip code fences, whose lines the view mode hides.
                 (not (get-text-property (save-excursion (goto-char beg) (pos-eol))
                                         'invisible)))
        (add-text-properties
         beg (treesit-node-end node)
         (list 'invisible nil 'face 'fixed-pitch
               'display (replace-regexp-in-string
                         "> ?" "  " (treesit-node-text node t)))))))
  (defun my/markdown-hide-quote-marks ()
    (treesit-add-font-lock-rules
     (treesit-font-lock-rules
      :language 'markdown
      :feature 'paragraph
      '([(block_quote_marker) (block_continuation)]
        @my-markdown-fontify-quote-mark))))
  ;; Workaround for Emacs 31.1.90. After each command, Emacs moves point away
  ;; from hidden markup. This goes wrong on the character right after the markup:
  ;; - A click on it puts point on the next character, if point was after it.
  ;; - Dragging back to it leaves it out of the region.
  ;; - C-a or M-m on it goes to the line above, if the markup starts the line.
  (defun my/markdown-keep-point ()
    (when (and (memq this-command '(mouse-set-point mouse-set-region seq-home
                                    beginning-of-visual-line back-to-indentation))
               ;; Folded text is hidden by an overlay. There, let Emacs move
               ;; point, or it would stay inside the fold.
               (eq (get-char-property (point) 'invisible)
                   (get-text-property (point) 'invisible)))
      (setq disable-point-adjustment t)))
  (defun my/markdown-keep-point-after-clicks ()
    (add-hook 'post-command-hook #'my/markdown-keep-point nil t))
  ;; Workaround for Emacs 31.1.90. RET in a code block fails with
  ;; "number-or-marker-p, many" because ddskk advises `newline', and
  ;; `func-arity' of an advised function returns (0 . many).
  ;; `markdown-ts--run-command-in-code-block' expects a number there.
  (defun my/newline (&optional arg interactive)
    "Call `newline' from a function that has no advice."
    (interactive "*P\np")
    (newline arg interactive))
  (define-advice markdown-ts--run-command-in-code-block
      (:filter-args (args) my/unadvised-newline)
    (if (eq (nth 1 args) #'newline)
        (cons (car args) (cons #'my/newline (nthcdr 2 args)))
      args))
  ;; Workaround for Emacs 31.1.90. A heading's node in a quote ends after the
  ;; > of the next line (tree-sitter-markdown issue #248), whose text is then
  ;; hidden as the heading's trailing whitespace.
  (define-advice markdown-ts--fontify-atx-heading
      (:around (fontify node &rest args) my/stay-in-node)
    (save-restriction
      (narrow-to-region (point-min) (treesit-node-end node))
      (apply fontify node args)))
  ;; Workaround for Emacs 31.1.90. With two diffs in the buffer, the syntax
  ;; highlighting of `diff-mode' narrows to the wrong one and signals an error,
  ;; which leaves the text around them without its faces. Turn it off: it adds
  ;; only overlays, which are not copied to the Markdown buffer anyway.
  (defvar diff-font-lock-syntax)
  (define-advice markdown-ts--fontify-non-ts-collect-faces
      (:around (collect &rest args) my/no-diff-syntax)
    (let ((diff-font-lock-syntax nil))
      (apply collect args)))
  ;; Give the added, removed and @@ lines of a diff the backgrounds they have in
  ;; `diff-mode'. The faces that `diff-mode' gives the text do not suffice: the
  ;; block's gray background, an overlay, covers theirs, and they are wrong for a
  ;; block in a list or quote, whose indentation `diff-mode' takes for a part of
  ;; the diff.
  (define-advice markdown-ts--fontify-code-block
      (:after (node _override start end &rest _) my/diff-colors)
    (save-excursion
      (goto-char (treesit-node-start (treesit-node-parent node)))
      (let ((indent (- (point) (pos-bol)))
            (end (min end (treesit-node-end node))))
        (goto-char (max start (treesit-node-start node)))
        (forward-line 0)
        (when (memq (markdown-ts--language-at-node node) '(diff patch))
          (require 'diff-mode)
          ;; Negative priorities keep the selected region visible above the block
          ;; and its lines. The overlay of `claude-reader--mark-opened' is also
          ;; -1, but a line's is nested in it, and so is drawn above it.
          (when-let* ((block (cdr (get-char-property-and-overlay
                                   (point) 'markdown-ts-code-block))))
            (overlay-put block 'priority -2))
          (while (< (point) end)
            (skip-chars-forward " \t>" (+ (point) indent))
            (when-let* ((face (cond
                               ;; The lines with the names of the files.
                               ((or (looking-at "--- .*\n[ \t>]*\\+\\+\\+ ")
                                    (and (looking-at "\\+\\+\\+ ")
                                         (looking-back "^[ \t>]*--- .*\n[ \t>]*"
                                                       (pos-bol 0))))
                                nil)
                               ((looking-at "@@") 'diff-hunk-header)
                               ((looking-at "\\+") 'diff-added)
                               ((looking-at "-") 'diff-removed)))
                        (ov (make-overlay (point) (pos-bol 2))))
              (overlay-put ov 'my/diff-colors t)
              (overlay-put ov 'face `(:inherit ,face :extend t))
              (overlay-put ov 'priority -1)
              (overlay-put ov 'evaporate t))
            (forward-line 1))))))
  (defun my/markdown-remove-diff-colors ()
    "Remove the colors of diffs along with the faces, before font-lock adds both."
    (add-function :before (local 'font-lock-unfontify-region-function)
                  (lambda (beg end)
                    (remove-overlays beg end 'my/diff-colors t)))))

(leaf makefile-gmake-mode
  :mode "[Mm]akefile\\'")

(leaf groovy-mode
  :ensure t
  :mode "/Jenkinsfile[^/]*\\'" "Jenkinsfile\\'")

(leaf *install-language-modes-without-config
  :ensure (csv-mode
           dockerfile-mode
           nginx-mode
           powershell))

;;;;----------------------------------------------------------------
;;;; Appearance
;;;;----------------------------------------------------------------
(leaf *window-config
  :setq
  (inhibit-startup-message . t)
  ;; window title
  (frame-title-format . "%b [%f]")
  ;; initial size and position
  (initial-frame-alist . '((top . 100)
                           (left . 600)
                           (width . 160)
                           (fullscreen . fullheight)))
  :config
  ;; don't show default something
  (tool-bar-mode 0)
  (menu-bar-mode 0)
  (scroll-bar-mode 0))

(leaf window
  :bind
  ("C-x 2" . my/split-window-below-and-select)
  ("C-x 3" . my/split-window-right-and-select)
  (:window-prefix-map
   ("z" . my/toggle-window-zoom))
  :custom
  (split-window-preferred-direction . 'horizontal)
  (window-combination-resize . t)
  (display-buffer-base-action
   . '((display-buffer-reuse-window my/display-buffer-in-other-column)))
  :init
  (defun my/display-buffer-in-other-column (buffer alist)
    "Display BUFFER in the column that the selected window is not in.
With one column, add a new column on the right.  With two columns, add
a window at the bottom of the other column.  When that column already
has 4 windows, reuse its least recently used window.  With three or
more columns, return nil."
    (let* ((main (window-main-window))
           (left (window-left-child main)))
      (cond
       ((not left)
        (window--display-buffer
         buffer (split-window-no-error main nil 'right) 'window alist))
       ((= (window-child-count main) 2)
        (let* ((right (window-next-sibling left))
               (column (if (< (window-left-column) (window-left-column right)) right left))
               windows)
          ;; Push reverses the walk, so the bottom window comes first.
          (walk-window-subtree (lambda (w) (push w windows)) column)
          (if (< (length windows) 4)
              (window--display-buffer
               buffer (split-window-no-error (car windows) nil 'below) 'window alist)
            (when-let* ((lru (car (sort (seq-remove #'window-dedicated-p windows)
                                        :key #'window-use-time))))
              (window--display-buffer buffer lru 'reuse alist))))))))
  (defun my/split-window-below-and-select ()
    (interactive)
    (select-window (split-window-below))
    (scratch-buffer))
  (defun my/split-window-right-and-select ()
    (interactive)
    (select-window (split-window-right))
    (scratch-buffer))
  (defun my/toggle-window-zoom ()
    "Show only the selected window, or restore the windows from before the zoom."
    (interactive)
    (if-let* ((config (window-parameter nil 'my/zoom-config)))
        (let ((buffer (current-buffer))
              (pos (point)))
          (set-window-parameter nil 'my/zoom-config nil)
          (set-window-configuration config)
          (switch-to-buffer buffer nil t)
          (goto-char pos))
      (set-window-parameter nil 'my/zoom-config (current-window-configuration))
      (delete-other-windows))))

(leaf *only-ns
  :when (eq window-system 'ns)
  :config
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . light))  ;; Make fontface black for dark titelbar
  )

(leaf *font-config
  :config
  (create-fontset-from-ascii-font "JetBrains Mono-14:weight=normal:slant=normal" nil "mydefault")
  ;; Japanese (and other CJK) scripts
  (dolist (script '(han kana cjk-misc bopomofo kanbun hangul ideographic-description vertical-form))
    (set-fontset-font "fontset-mydefault" script "Noto Sans Mono CJK JP"))
  ;; Adjust to match full-width character with exactly two half-width
  (add-to-list 'face-font-rescale-alist '("Noto Sans Mono CJK JP" . 1.2))
  (set-fontset-font "fontset-mydefault" 'emoji "Apple Color Emoji")
  ;; Fallbacks. Need to be registered as explicit ranges since nil target is hidden by default fontset.
  ;; Everything above ASCII except the Personal Use Area to make NF precede in the range.
  (dolist (range '((#x80 . #xdfff) (#xf900 . #xeffff)))
    (set-fontset-font "fontset-mydefault" range "JetBrains Mono" nil 'append)
    (set-fontset-font "fontset-mydefault" range "Iosevka Term" nil 'append))

  ;; A separate fontset, so every character Noto Sans JP has uses it, and not the default face's fonts.
  ;; Iosevka Term for characters Noto Sans JP does not have (e.g. U+1F786).
  (create-fontset-from-ascii-font "Noto Sans JP" nil "myproportional")
  (set-fontset-font "fontset-myproportional" '(#x80 . #x10ffff) "Noto Sans JP")
  (set-fontset-font "fontset-myproportional" '(#x80 . #x10ffff) "Iosevka Term" nil 'append)

  ;; Nerd Font Icons
  (dolist (fontset '("fontset-mydefault" "fontset-myproportional"))
    (dolist (target '((#xe000 . #xf8ff) (#xf0000 . #xfffff) #x2630 #x2665 (#x276c . #x276d)))
      (set-fontset-font fontset target "Symbols Nerd Font Mono" nil 'prepend)))

  (add-to-list 'default-frame-alist '(font . "fontset-mydefault"))
  ;; :family, not :font. With :font, the height is set too and does not follow the default face.
  (set-face-attribute 'fixed-pitch nil :family "JetBrains Mono" :fontset "fontset-mydefault")
  (set-face-attribute 'variable-pitch nil :family "Noto Sans JP" :fontset "fontset-myproportional")
  )

(leaf modus-themes
  :ensure t
  :when (window-system)
  :custom
  (modus-themes-mixed-fonts . t)
  (modus-themes-bold-constructs . t)
  (modus-themes-italic-constructs . t)
  (modus-themes-headings
   . '((1 . (1.35))
       (2 . (1.3))
       (3 . (1.2))
       (4 . (1.1))
       (5 . (1.1))))
  (modus-operandi-palette-overrides
   . '(
       ;; Anthropic
       (bg-main            "#faf9f5")
       (bg-dim             "#f5f4ed")
       (bg-inactive        "#e8e6dc")
       (bg-active          "#e3dacc")
       ;; basic
       (fg-main          "#141414")
       (fg-dim           "#888888")
       ;; Common accents from standard-light-theme
       (red             "#b3303a")
       (red-warmer      "#e00033")
       (red-cooler      "#ce2b50")
       (red-faint       "#b22222")
       (green           "#228b22")
       (green-warmer    "#4f7400")
       (green-cooler    "#008858")
       (green-faint     "#61756c")
       ;; (yellow          "#a45f22")
       ;; (yellow-warmer   "#b6532f")
       ;; (yellow-cooler   "#a0522d")
       ;; (yellow-faint    "#76502a")
       (yellow          "#8b8b00") ; updated
       (yellow-warmer   "#eaa000") ; updated
       (yellow-cooler   "#b5b522") ; updated
       (yellow-faint    "#8b8b45") ; updated
       (blue            "#001faf")
       (blue-warmer     "#3a5fcd")
       (blue-cooler     "#0000ff")
       (blue-faint      "#483d8b")
       ;; (magenta         "#721045")
       ;; (magenta-warmer  "#8b2252")
       ;; (magenta-cooler  "#800080")
       ;; (magenta-faint   "#8f4499")
       (magenta         "#e91c7a") ; updated
       (magenta-warmer  "#ff1a9e") ; updated
       (magenta-cooler  "#d946b8") ; updated
       (magenta-faint   "#b8276e") ; updated
       (cyan            "#1f6fbf")
       (cyan-warmer     "#2f8fab")
       (cyan-cooler     "#008b8b")
       (cyan-faint      "#3f7a80")
       ;; colors from modus-themes-operandi-deuteranopia-palette
       (bg-added           "#d5d7ff")
       (bg-added-faint     "#e6e6ff")
       (bg-added-refine    "#babcef")
       (bg-added-fringe    "#275acc")
       (fg-added           "#303099")
       (fg-added-intense   "#0303cc")
       (bg-changed         "#eecfdf")
       (bg-changed-faint   "#f0dde5")
       (bg-changed-refine  "#e0b0d0")
       (bg-changed-fringe  "#9f6ab0")
       (fg-changed         "#6f1343")
       (fg-changed-intense "#7f0f9f")
       (bg-removed         "#f4f099")
       (bg-removed-faint   "#f6f6b7")
       (bg-removed-refine  "#ede06f")
       (bg-removed-fringe  "#c0b200")
       (fg-removed         "#553d00")
       (fg-removed-intense "#7f6f00")
       ;; adjust tone
       (fringe                  unspecified)
       (border                  bg-inactive)
       (bg-tab-current          bg-main)
       (bg-line-number-active   bg-inactive)
       (bg-line-number-inactive unspecified)
       (bg-mode-line-active     bg-inactive)
       (bg-mode-line-inactive   bg-dim)
       (modeline-err            yellow-faint)
       (bg-region               bg-cyan-intense)
       (bg-diff-context         bg-inactive)
       (docstring   fg-alt)
       (fnname      blue)
       (string      blue-warmer)
       (type        yellow)
       (variable    yellow)
       (fg-heading-1  fg-alt)
       (fg-heading-2  fg-alt)
       (fg-heading-3  fg-alt)
       (fg-heading-4  fg-alt)
       (fg-heading-5  fg-alt)
       (fg-heading-6  fg-alt)
       (fg-heading-7  fg-alt)
       (fg-heading-8  fg-alt)
       ))
  :config
  (load-theme 'modus-operandi :no-confirm))

(leaf mmm-mode
  :custom
  (mmm-submode-decoration-level . 0))

(leaf *appearance-config
  :custom
  (indent-tabs-mode . nil)   ; use spaces
  (tab-width . 4)            ; default is 8
  (fill-column . 100)
  (show-paren-delay . 0.03))  ; quick highlight

;; `markdown-ts-view-mode' does not run `markdown-ts-mode-hook'.
(leaf variable-pitch
  :init
  ;; With `variable-pitch-mode', spaces are narrow and list levels are
  ;; hard to see. Show leading whitespace in the fixed-pitch font.
  (defun my/fixed-pitch-indent ()
    "Show leading whitespace with the `fixed-pitch' face."
    (font-lock-add-keywords nil '(("^[ \t]+" 0 'fixed-pitch prepend)) 'append))
  (defun my/fixed-pitch-org-bullet ()
    "Show Org list bullets and the space after them with the `fixed-pitch' face."
    (font-lock-add-keywords nil '(("^[ \t]*\\([-+][ \t]\\)" 1 'fixed-pitch prepend)
                                  ("^[ \t]+\\(\\*[ \t]\\)" 1 'fixed-pitch prepend))
                            'append))
  :hook
  ((markdown-ts-mode-hook markdown-ts-view-mode-hook org-mode-hook) . variable-pitch-mode)
  ((markdown-ts-mode-hook markdown-ts-view-mode-hook org-mode-hook) . my/fixed-pitch-indent)
  (org-mode-hook . my/fixed-pitch-org-bullet))

(leaf center-margin
  :bind
  (:window-prefix-map
   ("c" . center-margin-mode)
   ("{" . center-margin-narrow)
   ("}" . center-margin-widen))
  :custom
  (center-margin-width . 100)
  (global-center-margin-modes . '((not ghostel-mode keymap-outline-mode) t))
  :global-minor-mode global-center-margin-mode)

(leaf auto-highlight-symbol
  :ensure t
  :require t
  :custom
  (ahs-idle-interval . 0.2)
  :config
  (global-auto-highlight-symbol-mode t))

(leaf doom-modeline
  :ensure t
  :require t
  ;; Initial setup: M-x nerd-icons-install-fonts
  :custom
  (doom-modeline-vcs-max-length . 24)
  (doom-modeline-enable-word-count . t)
  (doom-modeline-buffer-encoding . 'nondefault)
  (doom-modeline-buffer-file-name-style . 'relative-from-project)
  (doom-modeline-height . 28)
  (doom-modeline-env-version . nil)
  :config
  (doom-modeline-def-segment zoom-state
    "Show an icon while the window is zoomed by `my/toggle-window-zoom'."
    (when (window-parameter nil 'my/zoom-config)
      (format " %s " (doom-modeline-icon 'mdicon "nf-md-fullscreen" "⛶" "Z"
                                         :face 'doom-modeline-info))))
  (doom-modeline-add-segment 'zoom-state 'window-state)
  ;; Not in the claude-reader block, whose :config can run before this block.
  ;; At startup, Emacs compiles a changed claude-reader-history.el before it
  ;; reads init.el, and that loads claude-reader.
  (doom-modeline-def-segment claude-reader-title
    "The conversation's title, cut to leave room for the rest of the mode line."
    (let* ((title (string-replace
                   "Claude reader: " ""
                   ;; The buffer always counts as modified.
                   (let ((doom-modeline-highlight-modified-buffer-name nil))
                     (doom-modeline-segment--buffer-info-simple))))
           (right (format-mode-line (nth 2 (doom-modeline-format--claude-reader))
                                    'mode-line))
           (room (- (window-pixel-width)
                    ;; The spaces are for the bar on the left.
                    (string-pixel-width (concat right "   ")))))
      ;; Not `truncate-string-pixelwise', which resets the window's vscroll.
      (truncate-string-to-width
       title
       ;; With less than the ellipsis needs, it would not cut at all.
       (max 3 (/ (* (string-width title) room) (string-pixel-width title)))
       nil nil "…*")))
  ;; No line number or percentage, because the header line tells which prompt is
  ;; shown.
  (doom-modeline-def-modeline 'claude-reader
    '(bar window-state zoom-state matches claude-reader-title selection-info)
    '(misc-info major-mode process))
  (add-to-list 'doom-modeline-mode-alist '(claude-reader-mode . claude-reader))
  (doom-modeline-mode 1))
