;;; early-init.el --- Loaded before packages and the first frame -*- lexical-binding: t -*-

;;; Commentary:
;; Startup-critical settings that must be in place before package
;; activation and before the first frame is drawn.

;;; Code:

;; No GC while starting up; init.el restores a sane threshold afterwards.
(setq gc-cons-threshold most-positive-fixnum
      gc-cons-percentage 0.6)

;; Packages are activated right after this file. Quickstart loads all
;; package autoloads from one precomputed file instead of scanning elpa/.
;; package-install/delete keep it up to date (M-x package-quickstart-refresh
;; rebuilds it by hand).
(setq package-quickstart t)

;; Prefer a newer .el over a stale .elc.
(setq load-prefer-newer t)

;; Native compilation: log async warnings instead of popping up *Warnings*.
(setq native-comp-async-report-warnings-errors 'silent)

;; Disable UI chrome before any frame is drawn (no flicker, no redraw).
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq tool-bar-mode nil
      scroll-bar-mode nil)
(menu-bar-mode -1)    ; also removes it from an already-open terminal frame (emacs -nw)

;; Don't resize the frame when fonts and faces change during startup.
(setq frame-inhibit-implied-resize t)

;;; early-init.el ends here
