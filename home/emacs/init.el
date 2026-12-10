;;; init.el -*- lexical-binding: t -*-
;;; Code:

;;;; Startup

(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 100 1024 1024))))

(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file 'noerror)

(setq use-package-always-defer t
      use-package-enable-imenu-support t)

(setq inhibit-startup-echo-area-message "nambiar")

;;;; Core

(defun my/beginning-of-line-dwim ()
  "Move to the first non-blank character; if already there, to column 0."
  (interactive "^")
  (let ((start (point)))
    (back-to-indentation)
    (when (= start (point))
      (beginning-of-line))))

(use-package emacs
  :custom
  ;; Files
  (make-backup-files nil)                  ; git is the backup; no foo~ files
  (create-lockfiles nil)                   ; no .#foo links in the tree
  (delete-by-moving-to-trash t)
  (large-file-warning-threshold (* 100 1024 1024))
  (confirm-nonexistent-file-or-buffer nil) ; C-x C-f new.txt opens without a confirm step
  ;; Editing
  (tab-width 4)
  (indent-tabs-mode nil)
  (sentence-end-double-space nil)
  (kill-do-not-save-duplicates t)
  (save-interprogram-paste-before-kill t)  ; text copied in another app survives the next kill
  ;; Minibuffer
  (use-short-answers t)
  (enable-recursive-minibuffers t)         ; run a command from inside another prompt
  (use-dialog-box nil)
  (completion-ignore-case t)
  (read-file-name-completion-ignore-case t)
  (read-buffer-completion-ignore-case t)
  ;; Display
  (cursor-in-non-selected-windows nil)
  (scroll-conservatively 101)              ; scroll line by line; never jump-recenter
  (scroll-preserve-screen-position t)      ; C-v then M-v comes back to the same spot
  (uniquify-buffer-name-style 'forward)    ; src/foo.rs and test/foo.rs, not foo.rs<2>
  (display-buffer-base-action              ; reuse a window instead of splitting
   '((display-buffer-reuse-window display-buffer-use-some-window)))
  (imenu-auto-rescan t)
  ;; Language servers send large JSON; read up to one full pipe (1 MiB) at a time.
  (read-process-output-max (* 1024 1024))
  (treesit-enabled-modes t)                ; Emacs 31: use every *-ts-mode that has a grammar
  (isearch-lazy-count t)                   ; 3/17 in the search prompt
  :bind
  (("C-<wheel-up>"   . pixel-scroll-precision) ; C-scroll scrolls instead of zooming
   ("C-<wheel-down>" . pixel-scroll-precision)
   ("C-x k"          . kill-current-buffer)
   ("C-a"            . my/beginning-of-line-dwim))
  :hook
  ((prog-mode text-mode) . delete-trailing-whitespace-mode) ; Emacs 31, runs on save
  (after-init . global-display-line-numbers-mode)
  (after-init . column-number-mode)
  (after-init . pixel-scroll-precision-mode)
  (after-init . electric-pair-mode)
  :init
  (blink-cursor-mode -1))

;;;; Remembering state across sessions

(use-package recentf
  :hook
  (after-init . recentf-mode)
  :custom
  (recentf-max-saved-items 200)            ; default 20 is too few for consult-buffer
  (recentf-autosave-interval 300)          ; Emacs 31: don't lose the list on a crash
  (recentf-auto-cleanup 'never)            ; don't stat every entry at startup...
  (recentf-exclude '("\\.\\(?:gz\\|xz\\|zip\\|7z\\|tar\\|png\\|jpe?g\\|gif\\|svg\\)\\'"
                     "COMMIT_EDITMSG\\'"
                     "\\`/nix/store/"))
   :config
  (add-hook 'kill-emacs-hook #'recentf-cleanup -90))

(use-package savehist
  :hook (after-init . savehist-mode)
  :custom
  (savehist-additional-variables
   '(kill-ring search-ring regexp-search-ring register-alist)))

(use-package saveplace
  :hook (after-init . save-place-mode))

(use-package autorevert
  :hook (after-init . global-auto-revert-mode))

;;;; Look

(load-theme 'catppuccin t)

(use-package hl-line
  :hook (after-init . global-hl-line-mode))

(use-package pulsar                         ; flash the line after a big jump
  :hook (after-init . pulsar-global-mode)
  :config
  (set-face-background 'pulsar-generic (catppuccin-color 'sapphire)))

(use-package doom-modeline
  :hook (after-init . doom-modeline-mode)
  :custom
  (doom-modeline-buffer-file-name-style 'relative-from-project) ; proj/src/foo.rs
  (doom-modeline-major-mode-icon nil)
  (doom-modeline-buffer-state-icon nil)    ; the name turns yellow when unsaved
  (doom-modeline-buffer-encoding nil))

;;;; Completion

(use-package vertico
  :hook (after-init . vertico-mode))

(use-package minibuffer
  :hook (minibuffer-setup . cursor-intangible-mode)
  :custom
  ;; Point can't wander into the "Find file: " prompt text.
  (minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt)))

(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)       ; also use orderless for Eglot, files, ...
  (completion-category-overrides '((file (styles partial-completion))))) ; ~/s/h/e -> ~/system/home/emacs

(use-package marginalia
  :hook (after-init . marginalia-mode))

(use-package consult
  :bind
  (("C-x b"   . consult-buffer)
   ("M-y"     . consult-yank-pop)
   ("M-g M-g" . consult-goto-line)
   ("M-g i"   . consult-imenu)
   ("M-g r"   . consult-ripgrep))
  :custom
  (consult-narrow-key "<"))

(use-package embark
  :bind (("C-." . embark-act)
         :map embark-identifier-map ("?" . gptel-quick)
         :map embark-region-map ("?" . gptel-quick)))

(use-package which-key
  :hook (after-init . which-key-mode))

(use-package corfu
  :hook (after-init . global-corfu-mode)
  :custom
  (corfu-auto t)                           ; pop up without TAB...
  (corfu-auto-delay 1)                     ; ...after 1s idle...
  (corfu-auto-prefix 3)                    ; ...once 3 characters are typed,
  (corfu-auto-trigger ".")                 ; or right after "." (members in C#/Rust/Go)
  (corfu-cycle t)
  (corfu-separator ?_))                    ; typing _ keeps the popup open (snake_case)

;;;; Editing

(use-package expreg
  :bind (("M-m" . expreg-expand)           ; orig. back-to-indentation, now on C-a
         ("M-M" . expreg-contract)))

(use-package puni                          ; kill/delete keep brackets balanced
  :hook ((prog-mode text-mode conf-mode) . puni-mode))

(use-package avy
  :bind ("M-i" . avy-goto-char-2)          ; orig. tab-to-tab-stop
  :custom (avy-background t))

(use-package vundo
  :bind ("C-x u" . vundo))                 ; orig. undo, which stays on C-/

;;;; Projects, Git, environment

(use-package project
  :bind (:map project-prefix-map
              ("m" . magit-project-status)
              ("t" . ghostel-project)
              ("T" . ghostel-project-list-buffers))
  :config
  ;; Choices in C-x p p.  Set here so they exist before magit/ghostel load.
  (add-to-list 'project-switch-commands '(magit-project-status "Magit") t)
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t))

(use-package magit
  :bind ("C-M-g" . magit-status)
  :config
  (require 'magit-flow)
  (define-key magit-status-mode-map (kbd "%") #'magit-flow))

(use-package ben                           ; async direnv: per-buffer flake environment
  :hook (after-init . ben-global-mode)
  :bind (:map ben-mode-map ("C-c b" . ben-command-map))
  :custom (ben-add-to-mode-line-misc-info nil))

(use-package server                        ; emacsclient opens files in this Emacs
  :demand t
  :config
  (unless (or (daemonp) (server-running-p))
    (server-start)))


;;;; Terminal

(use-package ghostel
  :bind (("C-x m" . ghostel)               ; orig. compose-mail
         :map ghostel-semi-char-mode-map
         ("C-s" . consult-line))           ; search the scrollback like a buffer
  :custom
  ;; Programs inside ghostel (git, claude, codex) edit in this Emacs.
  (ghostel-environment '("EDITOR=emacsclient" "VISUAL=emacsclient"))
  :config
  ;; From the shell: ghostel_cmd magit
  (add-to-list 'ghostel-eval-cmds '("magit" magit-status-setup-buffer)))

(use-package ghostel-compile               ; compile/recompile/C-x p c run in a real TTY
  :hook (after-init . ghostel-compile-global-mode))

(use-package ghostel-comint                ; full ANSI, OSC 7 and OSC 8 in M-x shell and REPLs
  :hook (after-init . ghostel-comint-global-mode))

(defun my/ghostel-report-hidden-finish (buffer status)
  "Say when a command ends in a ghostel BUFFER that is not on screen."
  (unless (get-buffer-window buffer 'visible)
    (ghostel-default-notify (buffer-name buffer)
                            (format "finished with exit status %s" status))))
(add-hook 'ghostel-command-finish-functions #'my/ghostel-report-hidden-finish)

;;;; Language servers

(defun my/eglot-ensure-after-direnv ()
  "Start Eglot once the language server binary is on `exec-path'.
In a direnv project the server comes from the flake, which ben loads
asynchronously, so wait for `ben-after-apply-hook'."
  (if (locate-dominating-file default-directory ".envrc")
      (add-hook 'ben-after-apply-hook #'eglot-ensure nil t)
    (eglot-ensure)))

(defun my/eglot-buffer-setup ()
  "Set up a buffer when Eglot starts or stops managing it.
While managed: inlay hints off (peek with C-c l i), format on save."
  (if (eglot-managed-p)
      (progn
        (eglot-inlay-hints-mode -1)
        (add-hook 'before-save-hook #'eglot-format-buffer nil t))
    (remove-hook 'before-save-hook #'eglot-format-buffer t)))

(use-package eglot
  :hook
  ((csharp-ts-mode rust-ts-mode go-ts-mode nix-mode) . my/eglot-ensure-after-direnv)
  (eglot-managed-mode . my/eglot-buffer-setup)
  :custom
  (eglot-extend-to-xref t)                 ; files reached by M-. stay attached to the server
  (eglot-events-buffer-config '(:size 0 :format full)) ; no JSON-RPC log: faster
  :bind
  (:map eglot-mode-map
        ("C-c l a" . eglot-code-actions)
        ("C-c l r" . eglot-rename)
        ("C-c l i" . eglot-momentary-inlay-hints)
        ("C-c l c" . eglot-show-call-hierarchy)
        ("C-c l t" . eglot-show-type-hierarchy)
        ("C-c l b" . flymake-show-buffer-diagnostics)
        ("C-c l p" . flymake-show-project-diagnostics)
        ("C-c l w" . eglot-reconnect)))

(use-package flymake
  :custom
  (flymake-inline-diagnostics '((current-line . eol))) ; Emacs 32: replaces sideline
  :config
  (set-face-foreground 'flymake-inline-annotation-face (catppuccin-color 'overlay1))
  (set-face-foreground 'flymake-error-inline "#b988a2")
  (set-face-foreground 'flymake-warning-inline "#bcb3a6"))

(use-package eldoc
  :custom (eldoc-echo-area-use-multiline-p nil)) ; one line in the echo area

(use-package eldoc-box
  :bind ("M-h" . eldoc-box-help-at-point)  ; orig. mark-paragraph
  :config
  (set-face-background 'eldoc-box-border (catppuccin-color 'green)))

(add-to-list 'auto-mode-alist '("\\.uxml\\'" . nxml-mode))
(add-to-list 'auto-mode-alist '("\\.uss\\'" . css-mode))

;;;; AI

;; Inline work: gptel on the ChatGPT subscription.
(use-package gptel
  :bind (("C-c a c" . gptel)                ; chat buffer
         ("C-c a s" . gptel-send)           ; send the region, or the buffer up to point
         ("C-c a r" . gptel-rewrite)        ; rewrite the region; review it as a diff
         ("C-c a m" . gptel-menu)           ; model, prompt and context for the next send
         ("C-c a x" . gptel-abort))
  :custom
  (gptel-model 'gpt-5.6-sol)
  (gptel-openai-oauth-login-method 'device) ; log in with a code instead of a browser callback
  (gptel-system-prompt
   "You are an assistant inside Emacs. Help me understand and improve code that I write.
Distinguish project evidence from inference. Cite files and symbols.
Explain the relevant control flow before you propose a change.
Do not propose code unless I ask for a change.
Prefer a native Eglot action when it already supplies the requested change.
After a proposal, name the native diagnostic, build, or test command that establishes correctness.")
  :config
  (setq gptel-backend (gptel-make-openai-oauth "OpenAI-sub")))

(use-package gptel-quick                    ; explain the thing at point in a popup
  :bind ("C-c a q" . gptel-quick))

(use-package gptel-commit                   ; draft a commit message from the staged diff
  :config
  (setq gptel-commit-prompt
        "Write a Git commit message for the staged diff. Output plain text only, no Markdown.
Start the first line with a lowercase prefix for the kind of change: feat:, fix:, np: for a nitpick, or another short category. Then summarize the change in the imperative mood. Keep the whole line within 72 characters.
If the diff doesn't show why the change was made, add a blank line and a short body that says why, wrapped at 72 columns."))

(use-package git-commit                     ; the commit message buffer, from Magit or a shell
  :defer 1                                  ; load 1s after startup, so `git commit' in ghostel gets it too
  :bind (:map git-commit-mode-map
              ("M-g" . gptel-commit)
              ("M-G" . gptel-commit-rationale))) ; asks why first

;; Agents: Claude Code and Codex over ACP, on their own subscriptions.
(use-package agent-shell
  :bind (("C-c a a" . agent-shell)          ; start, or switch to this project's agent
         ("C-c a t" . agent-shell-toggle)
         ("C-c a e" . agent-shell-send-dwim) ; the region, or the error at point
         ("C-c a f" . agent-shell-send-file))
  :custom
  ;; Offer only these two in the agent picker.
  (agent-shell-agent-configs '(agent-shell-anthropic-make-claude-code-config
                               agent-shell-openai-make-codex-config))
  ;; Give each agent this Emacs as an MCP server. The server starts with the
  ;; first agent session, on a random local port. Eval and send-keys ask first.
  (agent-shell-mcp-servers
   '(((name . "emacs")
      (type . "http")
      (url . (lambda ()
               (require 'emcp)
               (emcp-server-url (emcp-start 'full-control))))))))

;;; init.el ends here
