;;; osx.el --- macOS specific code  -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded from init.el only on macOS (system-type darwin).

;;; Code:

;; Option is Meta; Command is Super, so s-c / s-v / s-x / s-z work as in
;; other Mac apps (Emacs binds those by default).
;; In a terminal (emacs -nw) these don't apply: the terminal app decides
;; what the keys send, and Cmd-C / Cmd-V stay its own copy and paste. For
;; Option as Meta turn on "Use Option as Meta key" (Terminal), set "Left
;; Option key" to Esc+ (iTerm2), or `macos-option-as-alt = true' (Ghostty).
(setq mac-option-modifier 'meta
      mac-command-modifier 'super)

;; Clipboard: GUI frames use the macOS clipboard natively, terminal frames
;; go through pbcopy/pbpaste (pvik-clipboard.el).

;; The BSD ls in macOS has no --dired. Use GNU ls if it's installed
;; (brew install coreutils), else tell dired not to ask for it.
(if-let* ((gls (executable-find "gls")))
    (setq insert-directory-program gls)
  (setq dired-use-ls-dired nil))

(provide 'osx)

;;; osx.el ends here
