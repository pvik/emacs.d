;;; pvik-clipboard.el --- Kill ring and system clipboard  -*- lexical-binding: t; -*-

;;; Commentary:
;; Kills go to the system clipboard, and C-y / M-y yank what other apps
;; copied, in GUI and terminal frames, on Linux and macOS.
;;
;; GUI frames (X11, pgtk/Wayland, macOS) reach the clipboard natively.
;; Terminal frames (emacs -nw, emacsclient -t) can't, so they run the
;; platform's clipboard tool:
;;   macOS    pbcopy / pbpaste     (built in)
;;   Wayland  wl-copy / wl-paste   (wl-clipboard)
;;   X11      xclip or xsel
;; Under Wayland it has to be wl-clipboard: text xclip/xsel copy through
;; XWayland doesn't reach Wayland apps.
;;
;; Over SSH, or with no tool, kills fall back to OSC 52: Emacs enables it
;; on terminals that report support, and the terminal copies to the
;; clipboard of the machine it runs on. Text copied elsewhere can then only
;; be pasted with the terminal's own paste key.
;;
;; The tools plug in underneath `gui-select-text' / `gui-selection-value'
;; (the default `interprogram-cut-function' / `interprogram-paste-function'),
;; so terminal frames get the same kill-ring behaviour as GUI frames, also
;; in a daemon that has both.

;;; Code:

(setq select-enable-clipboard t      ; kills go to the clipboard (the default)
      ;; Before a kill replaces the clipboard, save what another app put
      ;; there in the kill ring, so it can still be yanked with M-y.
      save-interprogram-paste-before-kill t
      kill-do-not-save-duplicates t) ; don't repeat the last kill

;;;
;; Terminal frames
;;;

(defun pvik-clipboard--commands (selection)
  "Return (COPY-COMMAND . PASTE-COMMAND) for SELECTION, or nil.
SELECTION is `CLIPBOARD' or `PRIMARY'.  nil means no tool reaches it
from the selected frame's terminal."
  (let ((primary (eq selection 'PRIMARY)))
    (cond
     ((not (memq selection '(CLIPBOARD PRIMARY))) nil)
     ;; Over SSH a tool would use the remote machine's clipboard; OSC 52
     ;; reaches the local one.
     ((getenv "SSH_TTY") nil)
     ((eq system-type 'darwin)
      (unless primary '(("pbcopy") . ("pbpaste"))))
     ((and (getenv "WAYLAND_DISPLAY") (executable-find "wl-copy"))
      (let ((flags (and primary '("--primary"))))
        `(("wl-copy" ,@flags)
          . ("wl-paste" ,@flags "--no-newline" "--type" "text"))))
     ((and (getenv "DISPLAY") (executable-find "xclip"))
      (let ((sel (if primary "primary" "clipboard")))
        `(("xclip" "-selection" ,sel) . ("xclip" "-selection" ,sel "-o"))))
     ((and (getenv "DISPLAY") (executable-find "xsel"))
      (let ((sel (if primary "--primary" "--clipboard")))
        `(("xsel" ,sel "--input") . ("xsel" ,sel "--output")))))))

(defmacro pvik-clipboard--with-process-setup (&rest body)
  "Run BODY, which calls a clipboard tool, with a known cwd and encoding."
  (declare (indent 0))
  `(let ((default-directory "/")  ; a remote or deleted cwd breaks call-process
         ;; pbcopy/pbpaste take their encoding from the locale, which an
         ;; Emacs started by launchd may not have.
         (process-environment (if (eq system-type 'darwin)
                                  (cons "LC_ALL=en_US.UTF-8" process-environment)
                                process-environment))
         (coding-system-for-read 'utf-8)
         (coding-system-for-write 'utf-8-unix))
     (with-demoted-errors "Clipboard: %S"
       ,@body)))

(defun pvik-clipboard--copy (command text)
  "Send TEXT to the clipboard tool COMMAND.  Return non-nil on success."
  (pvik-clipboard--with-process-setup
    ;; Output goes nowhere: xclip, xsel and wl-copy stay in the background
    ;; to serve the clipboard, and Emacs would wait on a pipe they hold.
    (eql 0 (apply #'call-process-region text nil (car command) nil nil nil
                  (cdr command)))))

(defun pvik-clipboard--paste (command)
  "Return the output of the clipboard tool COMMAND, or nil if it failed."
  (with-temp-buffer
    (pvik-clipboard--with-process-setup
      (when (eql 0 (apply #'call-process (car command) nil '(t nil) nil
                          (cdr command)))
        (buffer-string)))))

(cl-defmethod gui-backend-set-selection :around
  (selection value &context (window-system nil))
  "On a text terminal, copy VALUE to SELECTION with a clipboard tool.
Without one, fall back to OSC 52 (term/xterm.el), if enabled."
  (let ((copy (car (pvik-clipboard--commands selection))))
    (unless (and copy (stringp value) (pvik-clipboard--copy copy value))
      (cl-call-next-method))))

(cl-defmethod gui-backend-get-selection :around
  (selection type &context (window-system nil))
  "On a text terminal, read SELECTION of TYPE with a clipboard tool."
  (let ((paste (cdr (pvik-clipboard--commands selection))))
    (if (and paste (memq type '(STRING UTF8_STRING TEXT)))
        (pvik-clipboard--paste paste)
      (cl-call-next-method))))

;; Pasting with the terminal's paste key (Cmd-V, Ctrl-Shift-V) arrives as
;; one `xterm-paste' event. Let it replace the region, as C-y does under
;; `delete-selection-mode'.
(put 'xterm-paste 'delete-selection t)

;;;
;; helm
;;;

;; M-y lists the kill ring as it is. Pull in what other apps copied first,
;; as C-y does, so it shows up at the top. Right after a C-y that has
;; happened already, and helm leaves out the newest entry (the one just
;; yanked).
(define-advice helm-show-kill-ring (:before (&rest _) pvik-clipboard-sync)
  (unless (eq last-command 'yank)
    (ignore-errors (current-kill 0))))  ; errors when there's nothing at all

(provide 'pvik-clipboard)

;;; pvik-clipboard.el ends here
