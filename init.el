;;; init.el --- Summary -*- lexical-binding: t -*-
;;; Commentary:
;;; Emacs init file
;;; GC, UI chrome and package-quickstart are set up in early-init.el.

;;; Code:

;; Profile emacs startup
(add-hook 'emacs-startup-hook
          (lambda ()
            (message "*** Emacs loaded in %s with %d garbage collections."
                     (format "%.2f seconds"
                             (float-time
                              (time-subtract after-init-time before-init-time)))
                     gcs-done)))

;; Add my library path to load-path
(push "~/.emacs.d/modules/" load-path)
(require 'private)

;; Emacs Personal Functions and Customization
;; ==========================================
;; Loaded early: key bindings below (incl. use-package :bind) use its commands.
(require 'pvik-core)

;; for key bindings
(pvik-keys-minor-mode 1)

;; Kill ring <-> system clipboard, in GUI and terminal frames
(require 'pvik-clipboard)

;; Minimal UI (menu, tool and scroll bars are disabled in early-init.el)
(tooltip-mode -1)

;; Mouse in terminal frames too: click, drag to select, wheel to scroll.
;; Emacs 31 turns it on by itself only in some terminals; this covers the
;; rest (Ghostty, Terminal.app, tmux...). The terminal's own selection then
;; needs Shift-drag (Option-drag in iTerm2); M-w copies Emacs's selection
;; to the clipboard.
(xterm-mouse-mode 1)

(setq-default
 inhibit-startup-screen t
 initial-scratch-message ";;-*- lexical-binding: t -*-\n\n;; Happy Hacking!!\n\n;; C-c o n : Open Notes\n;; C-c o w : Work Notes\n;; C-c o p : Project Notes\n\n;; -----\n"
 left-margin-width 1 right-margin-width 1     ; Add left and right margins
 cursor-type '(bar . 2)          ; set cursor type to bar
 line-spacing pvik-line-spacing  ; line spacing - in private.el
 word-wrap t)

(global-visual-line-mode t)
(delete-selection-mode 1)        ; Replace region when inserting text
(global-hl-line-mode t)          ; Highlight current line
(setq use-short-answers t)       ; y/n instead of yes/no in all prompts

;; handling auto backups
(setq
 backup-by-copying t      ; don't clobber symlinks
 delete-old-versions t
 kept-new-versions 6
 kept-old-versions 2
 version-control t)       ; use versioned backups

;; store all backup and autosave files in the tmp dir
(setq backup-directory-alist
      `((".*" . "/tmp/")))
(setq auto-save-file-name-transforms
      `((".*" "/tmp/" t)))

(global-display-fill-column-indicator-mode 1)

;;;
;; use package
;;;

;; Packages are already activated before init.el loads (package-quickstart,
;; see early-init.el), so there's no `package-initialize' here.
(require 'package)

(setq package-archives '(("melpa" . "https://melpa.org/packages/")
                         ("melpa-stable" . "https://stable.melpa.org/packages/")
                         ("elpa" . "https://elpa.gnu.org/packages/")))

;; Pin here, not with use-package's `:pin': that calls `package-initialize',
;; which reads every package description and archive list on each startup.
(setq package-pinned-packages '((projectile . "melpa-stable")))

(require 'use-package)

;; Installing a package normally rebuilds the quickstart file right away, once
;; per package, and calls `package-initialize' again (which warns during
;; startup). Instead, let installs delete the outdated file and rebuild it
;; once, after startup.
(defun pvik-ensure-package (name args state &optional no-refresh)
  "Like `use-package-ensure-elpa', but don't rebuild quickstart on install.
NAME, ARGS, STATE and NO-REFRESH are passed on unchanged."
  (let ((package-quickstart nil))
    (use-package-ensure-elpa name args state no-refresh)))
(setq use-package-ensure-function #'pvik-ensure-package)

(add-hook 'emacs-startup-hook
          (lambda ()
            (unless (file-exists-p package-quickstart-file)
              (package-quickstart-refresh))))

;; Copy PATH etc. from the login shell. A daemon (systemd, launchd, a WM
;; autostart) or a GUI Emacs started from a launcher/Dock doesn't inherit
;; the shell's environment, so it wouldn't find gopls, rust-analyzer, ty...
;; Terminal Emacs started from a shell already has it. Runs `zsh -l -i'
;; (the variables are set in ~/.zshrc), about 0.15s.
(use-package exec-path-from-shell
  :ensure t
  :if (or (daemonp) (memq window-system '(mac ns x pgtk)))
  :custom
  (exec-path-from-shell-variables '("PATH" "MANPATH" "GOPATH" "RUSTUP_TOOLCHAIN"))
  :config
  (exec-path-from-shell-initialize))

;; Treat org as not built-in, so `:ensure t' installs the ELPA version.
(require 'finder-inf nil t)             ; loads `package--builtins'
(setq package--builtins (assq-delete-all 'org package--builtins)
      package--builtin-versions (assq-delete-all 'org package--builtin-versions))

;; org-mode
;; ========

(use-package org
  :ensure t
  :defer t
  :hook (org-mode . display-line-numbers-mode)
  :config
  (setq org-default-notes-file (expand-file-name pvik-default-notes-file))
  ;; hide leading stars
  (setq org-startup-indented t
		org-hide-leading-stars t)
  (setq org-adapt-indentation t)
  (setq org-startup-with-inline-images t)
  (org-babel-do-load-languages
    'org-babel-load-languages
    '(;; (d2 . t)
      (mermaid . t))))

;;;
;; Keep Emacs.d clean
;;;

;; Change the user-emacs-directory to keep unwanted things out of ~/.emacs.d
(setq user-emacs-directory (expand-file-name "~/.emacs.d/cache/")
      url-history-file (expand-file-name "url/history" user-emacs-directory))

;; Keep customization settings in a temporary file
(setq custom-file
      (if (boundp 'server-socket-dir)
          (expand-file-name "custom.el" server-socket-dir)
        (expand-file-name (format "emacs-custom-%s.el" (user-uid)) temporary-file-directory)))
(load custom-file t)

;;;
;; Default use UTF-8
;;;

(set-default-coding-systems 'utf-8)

;; Terminal frames take their encoding from the locale. Without a UTF-8
;; one (LANG=C, or macOS Terminal with "Set locale environment variables
;; on startup" off) non-ASCII text and the mode-line icons show up as
;; \uXXXX escapes.
(add-hook 'tty-setup-hook
          (lambda ()
            (set-terminal-coding-system 'utf-8-unix)
            (set-keyboard-coding-system 'utf-8-unix)))

;;;
;; Navigation
;; ==========

;; Smarter C-a (move to beginning of line) - in pvik-core.el
(global-set-key (kbd "C-a")  #'me/beginning-of-line-dwim)

(global-set-key (kbd "M-s-]")  #'forward-paragraph)
(global-set-key (kbd "M-s-[")  #'backward-paragraph)

;; =======================================================
;; =======================================================

;;;
;; Packages
;;;

(use-package projectile
  :ensure t
  :init
  (projectile-mode +1)
  :bind (:map projectile-mode-map
              ;; ("s-p" . projectile-command-map)
              ("C-c p" . projectile-command-map))
  :config
  (setq projectile-project-search-path '("~/common-lisp/" "~/Work/"))
  ;; ignoring specific buffers by name
  (setq projectile-globally-ignored-buffers
		'("*scratch*"))
  ;; ignoring buffers by their major mode
  (setq projectile-globally-ignored-modes
		'("erc-mode"
		  "help-mode"
		  "completion-list-mode"
		  "Buffer-menu-mode"
		  "gnus-.*-mode"
		  "occur-mode")))

;;;
;; Buffers
;;;

;; kill this buffer key bind
(global-set-key (kbd "C-x C-k .") (lambda ()
                              (interactive)
                              (kill-buffer (buffer-name))))

;; tabs, spaces & indents

;; Enable tabs and set prefered indentation width in spaces
;; (In this case the indent size is 2-spaces wide)
(setq-default indent-tabs-mode t)
(setq-default standard-indent 4)
(setq-default tab-width 4)

;; Make the backspace properly erase the tab instead of
;; removing 1 space at a time.
(setq backward-delete-char-untabify-method 'hungry)

(defvar *protected-buffers* '("*scratch*" "*Messages*")
  "Buffers that cannot be killed.")

(dolist (buffer *protected-buffers*)
  (with-current-buffer buffer
    (emacs-lock-mode 'kill)))

(column-number-mode 1)

(use-package doom-themes
  :ensure t
  :config
  (setq doom-themes-enable-bold nil  ; if nil, bold is universally disabled
		doom-themes-enable-italic t) ; if nil, italics is universally disabled

  (doom-themes-visual-bell-config) ;; Enable flashing mode-line on errors
  (doom-themes-org-config) ;; Corrects (and improves) org-mode's native fontification.
  ;; treemacs icons (nerd-icons) and faces, applied when treemacs loads
  (setq doom-themes-treemacs-theme "doom-atom") ; or "doom-colors": colourful file icons
  (doom-themes-treemacs-config)
  ;; font heights are set after the theme loads, at the end of this file
  (let ((line (face-attribute 'mode-line :underline)))
    (set-face-attribute 'mode-line          nil :overline   line)
    (set-face-attribute 'mode-line-inactive nil :overline   line)
    (set-face-attribute 'mode-line-inactive nil :underline  line)
    (set-face-attribute 'mode-line          nil :box        nil)
    (set-face-attribute 'mode-line-inactive nil :box        nil)))

(use-package doom-modeline
  :ensure t
  :hook (after-init . doom-modeline-mode))

;;;
;; Helm
;;;

(use-package helm
  :ensure t
  :bind (("M-x" . helm-M-x)
		 ("C-x b" . helm-mini)
		 ("C-x C-f" . helm-find-files)
         ("M-<f5>" . helm-find-files)
         ([f10] . helm-buffers-list)
         ([S-f10] . helm-recentf)
         ("C-x r b" . helm-filtered-bookmarks)
         ("M-y" . helm-show-kill-ring)
         ("C-c h o" . helm-occur)
		 :map helm-map
		 ("<tab>" . helm-execute-persistent-action) ; rebind tab to run persistent action
		 ("C-i"   . helm-execute-persistent-action) ; make TAB work in terminal
		 ("C-z"   . helm-select-action)) ; list actions using C-z
  :init
  (setq helm-move-to-line-cycle-in-source     t ; move to end or beginning of source when reaching top or bottom of source.
		helm-ff-search-library-in-sexp        t ; search for library in `require' and `declare-function' sexp.
		helm-scroll-amount                    8 ; scroll 8 lines other window using M-<next>/M-<prior>
		helm-echo-input-in-header-line t)
  (add-hook 'helm-minibuffer-set-up-hook #'helm-hide-minibuffer-maybe)
  (setq helm-boring-buffer-regexp-list
		(list
		 (rx "*magit-")
		 (rx "*EGLOT")
		 (rx "*Ibuffer*")
		 (rx "*helm")
         (rx " ")))
  (setq helm-autoresize-min-height 20)
  :config
  (helm-autoresize-mode 1)
  (helm-mode 1))

;; helm-projectile
(use-package helm-projectile
  :ensure t
  :after (helm projectile)
  ;; :init (setq projectile-require-project-root nil)
  :init
  (global-set-key (kbd "C-x p") #'helm-projectile)
  :config
  (helm-projectile-on))

(use-package treemacs
  :ensure t
  :defer t
  :config
  (treemacs-project-follow-mode)
  ;; Load with treemacs, not only on C-c n p: it makes project-follow-mode
  ;; find projects with projectile (else project.el) and keeps projectile's
  ;; file cache in sync with files created/renamed/deleted in treemacs.
  (require 'treemacs-projectile)
  :bind
  (:map global-map
        ("C-c n t"       . treemacs-select-window)
        ;; ("C-x t 1"   . treemacs-delete-other-windows)
        ("C-c n n"   . treemacs)
        ("C-c n p"   . pvik-treemacs-switch-project) ; in pvik-core.el
        ;; ("C-x t d"   . treemacs-select-directory)
        ;; ("C-x t B"   . treemacs-bookmark)
        ;; ("C-x t C-t" . treemacs-find-file)
        ;; ("C-x t M-t" . treemacs-find-tag)
		))

(use-package treemacs-projectile        ; loaded by treemacs's :config
  :ensure t
  :defer t)

;; refresh treemacs' git status after staging/committing etc. in magit
(use-package treemacs-magit
  :ensure t
  :after (treemacs magit))

;; loaded by org-babel-do-load-languages when org loads
(use-package ob-mermaid                 ; finds mmdc on exec-path
  :ensure t
  :defer t)

;; magit
(use-package magit
  :ensure t
  :bind ("C-x g" . magit-status))

;; Programming
;; ==========

(require 'programming)

;; Restclient
(use-package restclient
  :ensure t
  :defer t)
(use-package company-restclient
  :ensure t
  :defer t)
(use-package ob-restclient
  :ensure t
  :defer t)

(use-package htmlize
  :ensure t
  :defer t)

;; Data modes
;; ==========
;; .json uses the built-in js-json-mode

(use-package toml-mode
  :ensure t
  :mode "\\.toml\\'")
(use-package yaml-mode
  :ensure t
  :mode "\\.yaml\\'")

;; CSV
(use-package csv-mode
  :ensure t
  :mode "\\.csv\\'"
  :config
  (setq-default csv-align-padding 2))

;; markdown mode
(use-package markdown-mode
  :ensure t
  :commands (markdown-mode gfm-mode)
  :mode (("README\\.md\\'" . gfm-mode)
         ("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :init (setq markdown-command "multimarkdown")
  :config
  (setq-default
   markdown-asymmetric-header t
   markdown-split-window-direction 'right))
(use-package markdown-toc
  :ensure t
  :defer t)

;; flyspell (for text files). Needs a spell checker; macOS ships none
;; (brew install aspell), and without one every text buffer would error.
(when (seq-some #'executable-find '("aspell" "hunspell" "enchant-2" "ispell"))
  (add-hook 'text-mode-hook #'flyspell-mode))
(global-set-key (kbd "<f8>") 'ispell-word)
(global-set-key (kbd "M-<f8>") 'flyspell-check-next-highlighted-word) ; in pvik-core.el

;; Desktop - restored automatically once init finishes
(setq desktop-path '("~/.emacs.d/cache/"))
;; A second Emacs (say emacs -nw for a commit message while the GUI one is
;; open) leaves the desktop to the Emacs using it: no "desktop file in use"
;; question at startup and no "Save desktop?" on exit. A lock left by an
;; Emacs that crashed doesn't count.
(setq desktop-load-locked-desktop 'check-pid)
(add-hook 'desktop-not-loaded-hook (lambda () (desktop-save-mode 0)))
(desktop-save-mode 1)

;; Theme
(if (or (daemonp) (display-graphic-p))
	  (load-theme 'doom-one t) ;; GUI Theme
	  (load-theme 'doom-dracula t))

;; fonts - for all frames, including ones a daemon creates later. Unlike
;; `set-frame-font', a font that isn't installed on this machine doesn't
;; abort the rest of init; Emacs tries the alternatives in order instead
;; (Menlo ships with macOS, DejaVu Sans Mono with most Linux distros).
(let ((font (or pvik-default-font "Source Code Pro")))
  (setopt face-font-family-alternatives
          (cons (list font "Source Code Pro" "Menlo" "DejaVu Sans Mono" "Monospace")
                face-font-family-alternatives))
  (set-face-attribute 'default nil
                      :family font
                      :height pvik-default-font-height
                      :weight 'normal))
(set-face-attribute 'mode-line          nil :height pvik-modeline-active-font-height) ;; defined in private.el
(set-face-attribute 'mode-line-inactive nil :height pvik-modeline-inactive-font-height)

;; garbage collect when Emacs loses focus
(add-function :after after-focus-change-function
              (lambda ()
                (unless (frame-focus-state)
                  (garbage-collect))))

;;;
;; macOS
;;;
(when (eq system-type 'darwin)
  (require 'osx))

;;;
;; LLM
;;;
(require 'llm)

;; enabled last so its hook runs before other modes' hooks
(use-package envrc
  :ensure t
  :hook (after-init . envrc-global-mode))

;; Restore GC after startup (and after the desktop is restored). 16MB means
;; fewer pauses than the 800KB default.
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold (* 16 1024 1024)
                  gc-cons-percentage 0.1)))

;;; init.el ends here
