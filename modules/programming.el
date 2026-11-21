;;; programming.el --- Define and configure packages for programming modes -*- lexical-binding: t -*-

;;; Commentary:
;; Configuration for all Programming languages used

;;; Code:

;; display line numbers mode
;; (global-display-line-numbers-mode)
(add-hook 'prog-mode-hook #'display-line-numbers-mode)

;; Language Modes and config
;; =========================

(use-package aggressive-indent
  :ensure t)

(use-package tree-sitter
  :ensure t
  :config
  ;; (require 'tree-sitter-langs)
  (global-tree-sitter-mode)
  (add-hook 'tree-sitter-after-on-hook #'tree-sitter-hl-mode))

;; company mode - complete anything
(use-package company
  :ensure t
  :custom
  (company-selection-wrap-around t)
  :config
  (add-hook 'after-init-hook 'global-company-mode)
  (setq lsp-completion-provider :capf)
  (setq company-minimum-prefix-length 2
		company-idle-delay 0.0)) ;; default is 0.2
(use-package company-web
  :ensure t)
(use-package company-shell
  :ensure t)

;; flycheck
(use-package flycheck
  :ensure t
  :init (global-flycheck-mode))
(use-package flycheck-pos-tip
  :ensure t
  :after flycheck
  :init
  (setq flycheck-display-errors-function #'flycheck-pos-tip-error-messages))

;; hl-todo
(use-package hl-todo
  :ensure t
  :config
  (add-hook 'prog-mode-hook 'hl-todo-mode))

(use-package auto-highlight-symbol
  :ensure t
  :custom-face
  (ahs-face ((t (:background "#3e4147" :foreground "#bbc2cf"))))
  (ahs-plugin-defalt-face ((t (:background "#8795af" :foreground "Black"))))
  :config
  (add-hook 'prog-mode-hook 'auto-highlight-symbol-mode)
  ;;(global-auto-highlight-symbol-mode t)
  )

;;;
;; lsp mode - only Python uses it now; Go, Rust, Elixir and Clojure use eglot
;;;

(use-package lsp-mode
  :ensure t
  :defer t
  :diminish lsp-mode
  :commands (lsp lsp-deferred)
  :config
  ;; (add-to-list 'lsp-language-id-configuration '(python-mode . "python"))
  (add-hook 'lsp-mode-hook 'lsp-ui-mode)
  :custom
  (lsp-diagnostics-provider :capf)
  (lsp-headerline-breadcrumb-enable t)
  (lsp-headerline-breadcrumb-segments '(project file symbols))
  (lsp-lens-enable nil)
  ;; (lsp-disabled-clients '((python-mode . pyls)))
  (lsp-eldoc-render-all t)
  (lsp-idle-delay 0.6))

;; Optional - provides fancier overlays.
(use-package lsp-ui
  :ensure t
  :defer t
  :after lsp-mode
  :commands lsp-ui-mode
  :custom
  ;; (setq lsp-ui-doc-delay 1)
  ;; (setq lsp-ui-sideline-delay 2)
  (lsp-ui-doc-enable nil)
  (lsp-ui-doc-header t)
  ;; (lsp-ui-doc-use-childframe t)
  (lsp-ui-doc-position 'bottom)
  ;; (lsp-ui-doc-use-webkit t)
  (lsp-ui-doc-max-height 120)
  (lsp-ui-doc-max-height 30)
  (lsp-ui-sideline-enable t)
  (lsp-ui-sideline-ignore-duplicate t)
  (lsp-ui-sideline-show-symbol t)
  (lsp-ui-sideline-show-diagnostics t)
  (lsp-ui-sideline-show-code-actions t)
  (lsp-ui-sideline-code-actions-prefix "⟩")
  (lsp-ui-sideline-show-hover t)
  (lsp-ui-sideline-diagnostic-max-line-length 150)
  (lsp-ui-sideline-delay 1)
  ;; lsp-ui-imenu
  (lsp-ui-imenu-enable t)
  (lsp-ui-imenu-kind-position 'top)
  ;; lsp-ui-peek
  ;; (lsp-ui-peek-always-show t)
  ;; (lsp-ui-peek-enable t)
  ;; (lsp-ui-peek-peek-height 20)
  ;; (lsp-ui-peek-list-width 50)
  ;; (lsp-ui-peek-fontify 'on-demand) ;; never, on-demand, or always
  :config
  (setq lsp-enable-symbol-highlighting t)
  (setq lsp-ui-doc-enable nil)
  (setq lsp-ui-doc-show-with-cursor nil)
  (setq lsp-ui-doc-show-with-mouse nil)
  (setq lsp-lens-enable t)
  (setq lsp-headerline-breadcrumb-enable t)
  (setq lsp-ui-sideline-enable t)
  (setq lsp-modeline-code-actions-enable t)
  (setq lsp-eldoc-enable-hover t)
  (setq lsp-modeline-diagnostics-enable t)
  (setq lsp-signature-auto-activate t) ;; you could manually request them via `lsp-signature-activate`
  (setq lsp-signature-render-documentation t)
  (setq lsp-completion-show-detail t)
  (setq lsp-completion-show-kind t)
  ;;(fci-mode 0)
  :preface
  (defun ladicle/toggle-lsp-ui-doc ()
	(interactive)
	(if lsp-ui-doc-mode
        (progn
          (lsp-ui-doc-mode -1)
          (lsp-ui-doc--hide-frame))
	  (lsp-ui-doc-mode 1)))
  :bind
  ("C-c m"   . lsp-ui-imenu)
  ("C-c d"   . ladicle/toggle-lsp-ui-doc))

;; company-lsp integrates company mode completion with lsp-mode.
;; completion-at-point also works out of the box but doesn't support snippets.
;; NOTE company-lsp is deprecated
;; (use-package company-lsp
;;   :ensure t
;;   :commands company-lsp
;;   :config
;;   (push 'company-lsp company-backends))

;;;
;; eglot - built-in LSP client (Emacs 29+)
;; Used for: Go (gopls), Rust (rust-analyzer), Elixir (elixir-ls / Expert),
;;           Clojure (clojure-lsp)
;;;

(use-package eglot
  :commands (eglot eglot-ensure)
  :preface
  (defun pvik-eglot-format-on-save ()
	"Organize imports and format the current buffer via its language server."
	(when (eglot-managed-p)
	  ;; errors with \"No code actions here\" when imports are already tidy;
	  ;; don't let that abort the save
	  (ignore-errors (call-interactively #'eglot-code-action-organize-imports))
	  (eglot-format-buffer)))
  :bind (:map eglot-mode-map
			  ("C-c l a" . eglot-code-actions)
			  ("C-c l r" . eglot-rename)
			  ("C-c l f" . eglot-format-buffer)
			  ("C-c l o" . eglot-code-action-organize-imports)
			  ("C-c l i" . eglot-find-implementation)
			  ("C-c l t" . eglot-find-typeDefinition)
			  ("C-c l d" . eldoc-doc-buffer)
			  ("C-c l R" . eglot-reconnect)
			  ("C-c l q" . eglot-shutdown))
  :custom
  (eglot-autoshutdown t)        ; stop the server when its last buffer is killed
  (eglot-extend-to-xref t)      ; keep LSP active in files reached via M-. (stdlib, deps)
  (eglot-events-buffer-config '(:size 0 :format full)) ; no JSON-RPC logging, faster
  :config
  ;; Elixir: use whichever server is installed (eglot's default only knows
  ;; language_server.sh and start_lexical.sh)
  (add-to-list 'eglot-server-programs
			   `((elixir-mode elixir-ts-mode heex-ts-mode)
				 . ,(eglot-alternatives '("elixir-ls"
										  "language_server.sh"
										  ("expert" "--stdio")
										  "start_lexical.sh"))))
  (setq-default eglot-workspace-configuration
				'(:gopls (:staticcheck t
						  :completeUnimported t)
				  :rust-analyzer (:check (:command "clippy") ; on-save check
								  :inlayHints (:lifetimeElisionHints (:enable "skip_trivial")
											   :closureReturnTypeHints (:enable "always")
											   :parameterHints (:enable :json-false))))))

;; Show eglot diagnostics through flycheck (global-flycheck-mode is on) instead
;; of flymake, so there's one diagnostics UI and no duplicate errors.
(use-package flycheck-eglot
  :ensure t
  :after (flycheck eglot)
  :config
  (global-flycheck-eglot-mode 1))

;; go mode
(use-package go-mode
  :ensure t
  :mode "\\.go\\'"
  :hook
  ((go-mode . eglot-ensure)
   (go-mode . my-go-mode-hook))
  :preface
  (defun my-go-mode-hook ()
	(go-projectile-set-gopath)
	;; gopls: goimports + gofmt on save
	(add-hook 'before-save-hook #'pvik-eglot-format-on-save nil t))
  :config
  ;; gopls lives here
  (add-to-list 'exec-path "/home/elric/Work/gocode/bin"))
(use-package go-playground
  :ensure t)
(use-package go-projectile
  :ensure t)

;; Python
(use-package lsp-pyright
  :ensure t
  :custom (lsp-pyright-langserver-command "pyright") ;; or basedpyright
  :hook (python-mode . (lambda ()
                          (require 'lsp-pyright)
                          (lsp-deferred))))  ; or lsp

;; Rust Mode
;; LSP: rust-analyzer via eglot (clippy + inlay hint settings in the eglot block)
(use-package rust-mode
  :ensure t
  :mode "\\.rs\\'"
  :hook
  (rust-mode . eglot-ensure)
  (rust-mode . flycheck-mode)
  :bind
  (("C-c C-k". compile))
  :config
  (setq rust-format-on-save t)          ; rustfmt
  ;; (setq racer-cmd "~/.cargo/bin/racer") ;; Rustup binaries PATH
  ;; (setq racer-rust-src-path "~/.rustup/toolchains/nightly-x86_64-unknown-linux-gnu/lib/rustlib/src/rust/src") ;; Rust source code PATH
  ;; (add-hook 'rust-mode-hook #'racer-mode)
  ;; (add-hook 'racer-mode-hook #'eldoc-mode)
  ;; (add-hook 'racer-mode-hook #'company-mode)
  )

(use-package cargo
  :ensure t
  :hook (rust-mode . cargo-minor-mode))   ; C-c C-c prefix: build/run/test/clippy
(use-package flycheck-rust
  :ensure t
  :defer t
  :after (flycheck rust-mode)
  :config
  (with-eval-after-load 'rust-mode
	(add-hook 'flycheck-mode-hook #'flycheck-rust-setup)))
;; (use-package rustic
;;   :ensure t
;;   :defer t
;;   :after (rust-mode lsp-mode))
;; (use-package racer
;;   :ensure t
;;   :defer t
;;   :config
;;   (add-hook 'racer-mode-hook #'eldoc-mode))

;; (use-package rustic
;;   :ensure
;;   ;; :mode "\\.rs\\'"
;;   ;; :after (lsp-mode)
;;   :bind (:map rustic-mode-map
;;               ("M-j" . lsp-ui-imenu)
;;               ("M-?" . lsp-find-references)
;;               ("C-c C-c l" . flycheck-list-errors)
;;               ("C-c C-c a" . lsp-execute-code-action)
;;               ("C-c C-c r" . lsp-rename)
;;               ("C-c C-c q" . lsp-workspace-restart)
;;               ("C-c C-c Q" . lsp-workspace-shutdown)
;;               ("C-c C-c s" . lsp-rust-analyzer-status))
;;   :custom 
;;   (rustic-analyzer-command '("rustup" "run" "nightly" "rust-analyzer"))
;;   :config
;;   (setq rustic-lsp-client 'lsp-mode)
;;   ;; uncomment for less flashiness
;;   ;; (setq lsp-eldoc-hook nil)
;;   ;; (setq lsp-enable-symbol-highlighting nil)
;;   ;; (setq lsp-signature-auto-activate nil)

;;   ;; comment to disable rustfmt on save
;;   (setq rustic-format-on-save t)
;;   (add-hook 'rustic-mode-hook 'rk/rustic-mode-hook))

;; (defun rk/rustic-mode-hook ()
;;   ;; so that run C-c C-c C-r works without having to confirm, but don't try to
;;   ;; save rust buffers that are not file visiting. Once
;;   ;; https://github.com/brotzeit/rustic/issues/253 has been resolved this should
;;   ;; no longer be necessary.
;;   (when buffer-file-name
;;     (setq-local buffer-save-without-query t))
;;   (add-hook 'before-save-hook 'lsp-format-buffer nil t))

;;;
;; lisp-y
;;;

(use-package rainbow-delimiters
  :ensure t
  :defer t)

(use-package smartparens
  :ensure t
  ;;:defer t
  :hook ((emacs-lisp-mode . rainbow-delimiters-mode)
		 (emacs-lisp-mode . show-paren-mode)
		 (emacs-lisp-mode . turn-on-smartparens-strict-mode)
		 (emacs-lisp-mode . outline-minor-mode))
  :init
  (require 'smartparens-init)
  :config  
  (smartparens-global-mode t))


;; common lisp
;;(add-hook 'after-init-hook
;;		  (lambda ()
;;			(load (expand-file-name "~/.quicklisp/slime-helper.el"))))
;; Replace "sbcl" with the path to your implementation
;;(setq inferior-lisp-program "/usr/bin/sbcl")
;;(use-package slime
;;  :ensure t
;;  :bind ("C-c C-z" . slime)
;;  :config
;;  (setq inferior-lisp-program "/usr/bin/sbcl")
;;  (slime-setup '(slime-fancy slime-banner slime-quicklisp slime-asdf))
;;  (add-hook 'slime-mode-hook 'turn-on-smartparens-strict-mode)
;;  (add-hook 'slime-mode-hook #'rainbow-delimiters-mode)
;;  (add-hook 'slime-mode-hook #'aggressive-indent-mode)
;;  (add-hook 'slime-mode-hook #'show-paren-mode)
;;  (add-hook 'slime-mode-hook #'projectile-mode)
;;  (add-hook 'slime-mode-hook #'hl-todo-mode)
;;  (add-hook 'slime-mode-hook #'outline-minor-mode)
;;  ;; repl
;;  (add-hook 'slime-repl-mode-hook 'turn-on-smartparens-strict-mode)
;;  (add-hook 'slime-repl-mode-hook #'rainbow-delimiters-mode)
;;  (add-hook 'slime-repl-mode-hook #'aggressive-indent-mode)
;;  (add-hook 'slime-repl-mode-hook #'show-paren-mode))

;; erlang mode

;; (use-package ivy-erlang-complete
;;   :ensure t)

(use-package delight
  :ensure t)

(use-package erlang
  :load-path ("/usr/lib/erlang/lib/tools-3.5.3/emacs")
  ;; :hook (after-save . ivy-erlang-complete-reparse)
  ;; :custom (ivy-erlang-complete-erlang-root "<PATH TO OTP>/lib/erlang/")
  :mode (("\\.erl?$" . erlang-mode)
	 ("rebar\\.config$" . erlang-mode)
	 ("relx\\.config$" . erlang-mode)
	 ("sys\\.config\\.src$" . erlang-mode)
	 ("sys\\.config$" . erlang-mode)
	 ("\\.config\\.src?$" . erlang-mode)
	 ("\\.config\\.script?$" . erlang-mode)
	 ("\\.hrl?$" . erlang-mode)
	 ("\\.app?$" . erlang-mode)
	 ("\\.app.src?$" . erlang-mode)
	 ("\\Emakefile" . erlang-mode))
  :config
  ;; (ivy-erlang-complete-init)
  (setq erlang-root-dir "/usr/lib/erlang/")
  (setq exec-path (cons "/usr/lib/erlang/bin" exec-path))
  (setq erlang-man-root-dir "/usr/lib/erlang/man"))

;; (setq load-path (cons "/usr/lib/erlang/lib/tools-3.5.3/emacs" load-path))
;; (require 'erlang-start)

;; elixir
;;   LSP: elixir-ls / Expert / Lexical via eglot (see eglot-server-programs)
;;   .ex/.exs open in elixir-ts-mode. The first time, Emacs offers to download
;;   and build the elixir + heex tree-sitter grammars (into cache/tree-sitter/).
;;   elixir-mode stays installed: it provides `elixir-format' (mix format).
(use-package elixir-mode
  :ensure t
  :preface
  (defun elixir-save-hooks ()
	"Set up before-save hooks to format buffer."
	(add-hook 'before-save-hook 'elixir-format nil t))
  :init
  ;; the AUR elixir-ls package installs language_server.sh here
  (add-to-list 'exec-path "/usr/lib/elixir-ls/")
  :hook
  ((elixir-mode . eglot-ensure)
   (elixir-mode . elixir-save-hooks)))

(use-package elixir-ts-mode             ; built into Emacs 30+
  :init
  ;; Emacs 31's way to remap elixir-mode -> elixir-ts-mode
  (setopt treesit-enabled-modes '(elixir-ts-mode))
  :hook
  ((elixir-ts-mode . eglot-ensure)
   (elixir-ts-mode . elixir-save-hooks)))

;; gleam
;;  run M-x gleam-ts-install-grammar
(use-package gleam-ts-mode
  :mode (rx ".gleam" eos))

;; clojure
;;   static analysis / navigation / lint: clojure-lsp via eglot
;;   REPL / eval / runtime docs:          CIDER (M-x cider-jack-in)
(use-package clojure-mode
  :ensure t
  :preface
  (defun pvik-clojure-mode-setup ()
	"Per-buffer setup for Clojure, ClojureScript and cljc buffers."
	(clj-refactor-mode 1)
	(yas-minor-mode 1) ; for adding require/use/import statements
	(cljr-add-keybindings-with-prefix "M-RET")
	(eglot-ensure))
  :hook
  ((clojure-mode . turn-on-smartparens-strict-mode)
   (clojure-mode . rainbow-delimiters-mode)
   (clojure-mode . aggressive-indent-mode)
   (clojure-mode . show-paren-mode)
   (clojure-mode . hl-todo-mode)
   (clojure-mode . outline-minor-mode)
   (clojure-mode . cider-mode)
   (clojure-mode . pvik-clojure-mode-setup))
  :config
  (setq clojure-align-forms-automatically t))

(use-package cider
  :ensure t
  :defer t
  :hook
  ((cider-mode . eldoc-mode)
   (cider-repl-mode . turn-on-smartparens-strict-mode)
   (cider-repl-mode . rainbow-delimiters-mode))
  :custom
  (cider-repl-display-help-banner nil)
  (cider-repl-history-file (expand-file-name "cider-repl-history" user-emacs-directory))
  ;; clojure-lsp already shows docs for the symbol at point; CIDER keeps arglists
  (cider-eldoc-display-for-symbol-at-point nil)
  :config
  ;; (setq nrepl-hide-special-buffers t)
  ;; (setq nrepl-log-messages t)
  ;; (setq cider-repl-use-pretty-printing t)
  ;; (setq nrepl-repl-buffer-name-template "*cider-repl (%r%S)")
  )

(use-package helm-cider
  :ensure t
  :after cider
  :config
  (helm-cider-mode 1))   ; global mode

(use-package clj-refactor
  :ensure t
  :defer t)

;; flycheck linting where clojure-lsp isn't running (needs the clj-kondo binary);
;; in eglot buffers flycheck-eglot uses clojure-lsp's diagnostics (clj-kondo built in)
(use-package flycheck-clj-kondo
  :ensure t
  :after (flycheck clojure-mode))


;; Janet
(use-package janet-mode
  :ensure t
  :after (smartparens rainbow-delimiters aggressive-indent projectile)
  :config
  ;;:init
  (add-hook 'janet-mode-hook 'turn-on-smartparens-strict-mode)
  (add-hook 'janet-mode-hook #'rainbow-delimiters-mode)
  (add-hook 'janet-mode-hook #'aggressive-indent-mode)
  (add-hook 'janet-mode-hook #'show-paren-mode)
  (add-hook 'janet-mode-hook #'projectile-mode)
  (add-hook 'janet-mode-hook #'hl-todo-mode)
  (add-hook 'janet-mode-hook #'outline-minor-mode))

;; Fennel
(use-package fennel-mode
  :ensure t
  :after (smartparens rainbow-delimiters aggressive-indent projectile)
  :config
  ;;:init
  (add-hook 'fennel-mode-hook 'turn-on-smartparens-strict-mode)
  (add-hook 'fennel-mode-hook #'rainbow-delimiters-mode)
  (add-hook 'fennel-mode-hook #'aggressive-indent-mode)
  (add-hook 'fennel-mode-hook #'show-paren-mode)
  (add-hook 'fennel-mode-hook #'projectile-mode)
  (add-hook 'fennel-mode-hook #'hl-todo-mode)
  (add-hook 'fennel-mode-hook #'outline-minor-mode))

;; Lua
(use-package lua-mode
  :ensure t
  :config
  ;;:init
  (add-hook 'lua-mode-hook #'rainbow-delimiters-mode)
  (add-hook 'lua-mode-hook #'aggressive-indent-mode)
  (add-hook 'lua-mode-hook #'show-paren-mode)
  (add-hook 'lua-mode-hook #'projectile-mode)
  (add-hook 'lua-mode-hook #'hl-todo-mode)
  (add-hook 'lua-mode-hook #'outline-minor-mode))


;; OCaml
;; Major mode for OCaml programming
;;(use-package tuareg
;;  :ensure t
;;  :mode (("\\.ocamlinit\\'" . tuareg-mode)))

;; Major mode for editing Dune project files
;;(use-package dune
;;  :ensure t)

;; Merlin provides advanced IDE features
;; requires:
;;   opam install merlin
;;(use-package merlin
;;  :ensure t
;;  :config
;;  (add-hook 'tuareg-mode-hook #'merlin-mode)
;;  (add-hook 'merlin-mode-hook #'company-mode)
;;  ;; we're using flycheck instead
;;  (setq merlin-error-after-save nil))

;; (use-package merlin-eldoc
;;   :ensure t
;;   :hook ((tuareg-mode) . merlin-eldoc-setup))

;; ;; This uses Merlin internally
;; (use-package flycheck-ocaml
;;   :ensure t
;;   :config
;;   (flycheck-ocaml-setup))

;; utop configuration
;; requires:
;;   opam install utop
;; (use-package utop
;;   :ensure t
;;   :config
;;   (add-hook 'tuareg-mode-hook #'utop-minor-mode))

;; ocaml lsp-server
;; requires:
;;   opam install ocaml-lsp-server ocamlformat
;; (use-package ocaml-eglot
;;   :ensure t
;;   :after tuareg
;;   :hook
;;   (tuareg-mode . ocaml-eglot)
;;   (ocaml-eglot . eglot-ensure))

;;; Frontend / Javascript

(use-package typescript-mode
  :ensure t)

(use-package svelte-mode
  :ensure t)

(provide 'programming)



;;; programming.el ends here
