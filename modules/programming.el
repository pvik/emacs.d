;;; programming.el --- Define and configure packages for programming modes -*- lexical-binding: t -*-

;;; Commentary:
;; Configuration for all Programming languages used

;;; Code:

;; display line numbers mode
;; (global-display-line-numbers-mode)
(add-hook 'prog-mode-hook #'display-line-numbers-mode)

;; Language Modes and config
;; =========================

;;;
;; Tree-sitter
;;   Files open in tree-sitter modes: Go, Python and Elixir use Emacs's
;;   built-in ts modes, Rust uses rust-mode built on rust-ts-mode (see
;;   rust-mode), Clojure uses clojure-ts-mode, Gleam gleam-ts-mode.
;;   Grammars live in cache/tree-sitter/. A missing one is offered for
;;   download the first time a file needs it (clojure-ts-mode installs its
;;   own without asking); building needs git and a C compiler.
;;;

;; Emacs 31: open files in these instead of go-mode, python-mode, elixir-mode
(setopt treesit-enabled-modes
        '(go-ts-mode go-mod-ts-mode go-work-ts-mode
          python-ts-mode
          elixir-ts-mode))
;; Modes from installed packages that Emacs doesn't remap by itself
(dolist (remap '((go-dot-mod-mode . go-mod-ts-mode)  ; go-mode's go.mod/go.work modes
                 (go-dot-work-mode . go-work-ts-mode)
                 ;; clojure-ts-mode adds these only once it's loaded
                 (clojure-mode . clojure-ts-mode)
                 (clojurescript-mode . clojure-ts-clojurescript-mode)
                 (clojurec-mode . clojure-ts-clojurec-mode)))
  (add-to-list 'major-mode-remap-alist remap))

(use-package aggressive-indent
  :ensure t
  :defer t)

;; company mode - complete anything
(use-package company
  :ensure t
  :custom
  (company-selection-wrap-around t)
  :config
  (add-hook 'after-init-hook 'global-company-mode)
  (setq company-minimum-prefix-length 2
		company-idle-delay 0.0)) ;; default is 0.2
(use-package company-web
  :ensure t
  :defer t)
(use-package company-shell
  :ensure t
  :defer t)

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
;; eglot - built-in LSP client (Emacs 29+)
;; Used for: Go (gopls), Rust (rust-analyzer), Python (ty),
;;           Elixir (elixir-ls / Expert), Clojure (clojure-lsp), Gleam (gleam lsp)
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
			  ("C-c l q" . eglot-shutdown)
			  ;; carried over from lsp-ui
			  ("C-c m"   . helm-imenu)       ; symbols in buffer (eglot feeds imenu)
			  ("C-c d"   . eldoc-doc-buffer)) ; docs for thing at point
  :custom
  (eglot-autoshutdown t)        ; stop the server when its last buffer is killed
  (eglot-extend-to-xref t)      ; keep LSP active in files reached via M-. (stdlib, deps)
  (eglot-events-buffer-config '(:size 0 :format full)) ; no JSON-RPC logging, faster
  :config
  ;; Python: ty (Astral, Rust). eglot's default list would try pylsp and
  ;; pyright first.
  (add-to-list 'eglot-server-programs
			   '((python-mode python-ts-mode) . ("ty" "server")))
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

;; Go: .go, go.mod and go.work open in the built-in go-ts-mode,
;; go-mod-ts-mode and go-work-ts-mode (see Tree-sitter above).
(use-package go-ts-mode                 ; built in
  :hook
  ((go-ts-mode . eglot-ensure)
   (go-ts-mode . my-go-mode-hook))
  :preface
  (defun my-go-mode-hook ()
	;; one tab per indentation level, as gofmt writes it (the default
	;; offset of 8 means two tabs with this config's tab-width of 4)
	(setq-local go-ts-mode-indent-offset tab-width)
	(go-projectile-set-gopath)
	;; gopls: goimports + gofmt on save
	(add-hook 'before-save-hook #'pvik-eglot-format-on-save nil t))
  :config
  ;; gopls and other `go install'ed tools live in $GOPATH/bin
  (add-to-list 'exec-path (expand-file-name "bin" (or (getenv "GOPATH") "~/Work/gocode"))))
(use-package go-mode                    ; go-playground and go-projectile need it
  :ensure t
  :defer t)
(use-package go-playground
  :ensure t
  :defer t)
(use-package go-projectile
  :ensure t
  :commands go-projectile-set-gopath)   ; called from my-go-mode-hook

;; Python
;; LSP: ty via eglot. It uses the project's .venv, or $VIRTUAL_ENV from
;; envrc/direnv (eglot starts the server with the buffer's environment).
;; Configure it with [tool.ty] in pyproject.toml or a ty.toml.
;; .py files open in python-ts-mode (see Tree-sitter above);
;; python-base-mode-hook runs for both python-mode and python-ts-mode.
(use-package python                     ; built-in
  :hook (python-base-mode . eglot-ensure))

;; Rust Mode
;; LSP: rust-analyzer via eglot (clippy + inlay hint settings in the eglot block)
;; rust-mode is built on the tree-sitter rust-ts-mode (highlighting,
;; indentation) and keeps its own extras: rustfmt on save, cargo-minor-mode.
(use-package rust-mode
  :ensure t
  :init
  (setq rust-mode-treesitter-derive t)  ; must be set before rust-mode loads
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

;; erlang-mode ships with Erlang/OTP, in <root>/lib/tools-X.Y.Z/emacs.
;; Linux packages: /usr/lib/erlang. Homebrew: .../Cellar/erlang/<v>/lib/erlang,
;; found by following the `erl' symlink.
(defvar pvik-erlang-root
  (seq-find (lambda (root) (file-expand-wildcards (expand-file-name "lib/tools-*/emacs" root)))
            (delq nil (list (when-let* ((erl (executable-find "erl")))
                              ;; <root>/bin/erl -> <root>
                              (file-name-parent-directory
                               (file-name-directory (file-truename erl))))
                            "/usr/lib/erlang/"
                            "/opt/homebrew/lib/erlang/"
                            "/usr/local/lib/erlang/")))
  "Erlang/OTP install directory, or nil if Erlang isn't installed.")

(use-package erlang
  :if pvik-erlang-root
  :load-path (lambda ()
               (last (sort (file-expand-wildcards
                            (expand-file-name "lib/tools-*/emacs" pvik-erlang-root))
                           #'string-version-lessp)))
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
  (setq erlang-root-dir pvik-erlang-root)
  (add-to-list 'exec-path (expand-file-name "bin" pvik-erlang-root))
  (setq erlang-man-root-dir (expand-file-name "man" pvik-erlang-root)))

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
  ;; (Homebrew's elixir-ls is on PATH as `elixir-ls')
  (when (file-directory-p "/usr/lib/elixir-ls/")
    (add-to-list 'exec-path "/usr/lib/elixir-ls/"))
  :hook
  ((elixir-mode . eglot-ensure)
   (elixir-mode . elixir-save-hooks)))

(use-package elixir-ts-mode             ; built in; enabled under Tree-sitter above
  :hook
  ((elixir-ts-mode . eglot-ensure)
   (elixir-ts-mode . elixir-save-hooks)))

;; gleam
;;   LSP: `gleam lsp' (built into the gleam binary) via eglot; gleam-ts-mode
;;   adds it to eglot-server-programs. The first .gleam file offers to
;;   download and build the tree-sitter grammar (into cache/tree-sitter/,
;;   needs git and a C compiler); M-x gleam-ts-install-grammar does it by hand.
(use-package gleam-ts-mode
  :ensure t
  :mode (rx ".gleam" eos)
  :hook (gleam-ts-mode . eglot-ensure)
  :custom
  (gleam-ts-format-on-save t))          ; gleam format

;; clojure
;;   editing (highlighting, indentation): clojure-ts-mode (tree-sitter);
;;     .clj/.edn, .cljs and .cljc open in clojure-ts-mode,
;;     clojure-ts-clojurescript-mode and clojure-ts-clojurec-mode, which
;;     derive from clojure-ts-mode, so its hook covers all three
;;   static analysis / navigation / lint: clojure-lsp via eglot
;;   REPL / eval / runtime docs:          CIDER (M-x cider-jack-in)
(use-package clojure-ts-mode
  :ensure t
  :preface
  (defun pvik-clojure-mode-setup ()
	"Per-buffer setup for Clojure, ClojureScript and cljc buffers."
	(clj-refactor-mode 1)
	(yas-minor-mode 1) ; for adding require/use/import statements
	(cljr-add-keybindings-with-prefix "M-RET")
	(eglot-ensure))
  :hook
  ((clojure-ts-mode . turn-on-smartparens-strict-mode)
   (clojure-ts-mode . rainbow-delimiters-mode)
   (clojure-ts-mode . aggressive-indent-mode)
   (clojure-ts-mode . show-paren-mode)
   (clojure-ts-mode . hl-todo-mode)
   (clojure-ts-mode . outline-minor-mode)
   (clojure-ts-mode . cider-mode)
   (clojure-ts-mode . pvik-clojure-mode-setup))
  :custom
  (clojure-ts-align-forms-automatically t))

(use-package clojure-mode               ; CIDER and clj-refactor build on it
  :ensure t
  :defer t)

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
  :after (flycheck clojure-ts-mode))


;; Janet
(use-package janet-mode
  :ensure t
  :hook
  ((janet-mode . turn-on-smartparens-strict-mode)
   (janet-mode . rainbow-delimiters-mode)
   (janet-mode . aggressive-indent-mode)
   (janet-mode . show-paren-mode)
   (janet-mode . projectile-mode)
   (janet-mode . hl-todo-mode)
   (janet-mode . outline-minor-mode)))

;; Fennel
(use-package fennel-mode
  :ensure t
  :hook
  ((fennel-mode . turn-on-smartparens-strict-mode)
   (fennel-mode . rainbow-delimiters-mode)
   (fennel-mode . aggressive-indent-mode)
   (fennel-mode . show-paren-mode)
   (fennel-mode . projectile-mode)
   (fennel-mode . hl-todo-mode)
   (fennel-mode . outline-minor-mode)))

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
  :ensure t
  :defer t)

(use-package svelte-mode
  :ensure t
  :defer t)

(provide 'programming)



;;; programming.el ends here
