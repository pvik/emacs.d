;;; osx.el --- macOS specific code  -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded from init.el only on macOS (system-type darwin).

;;; Code:

;; Option is Meta; Command is Super, so s-c / s-v / s-x / s-z work as in
;; other Mac apps (Emacs binds those by default).
(setq mac-option-modifier 'meta
      mac-command-modifier 'super)

;; Clipboard. GUI frames use the macOS clipboard natively. Terminal frames
;; (emacs -nw, emacsclient -t) can't reach it, so kills and yanks there go
;; through pbcopy/pbpaste. LANG makes them read/write UTF-8 even when Emacs
;; was started by launchd without a locale.
(defun pvik-osx-copy (text)
  "Put TEXT on the macOS clipboard."
  (if (display-graphic-p)
      (gui-select-text text)
    (let* ((process-connection-type nil)    ; a pipe, not a pty
           (process-environment (cons "LANG=en_US.UTF-8" process-environment))
           (coding-system-for-write 'utf-8)
           (proc (start-process "pbcopy" nil "pbcopy")))
      (process-send-string proc text)
      (process-send-eof proc))))

(defun pvik-osx-paste ()
  "Return the macOS clipboard text, or nil if it's what Emacs last killed."
  (if (display-graphic-p)
      (gui-selection-value)
    (let ((text (with-temp-buffer
                  (let ((process-environment (cons "LANG=en_US.UTF-8" process-environment))
                        (coding-system-for-read 'utf-8))
                    (call-process "pbpaste" nil t nil))
                  (buffer-string))))
      (unless (or (string-empty-p text)
                  (equal text (car kill-ring)))
        text))))

(setq interprogram-cut-function #'pvik-osx-copy
      interprogram-paste-function #'pvik-osx-paste)

;; The BSD ls in macOS has no --dired. Use GNU ls if it's installed
;; (brew install coreutils), else tell dired not to ask for it.
(if-let* ((gls (executable-find "gls")))
    (setq insert-directory-program gls)
  (setq dired-use-ls-dired nil))

(provide 'osx)

;;; osx.el ends here
