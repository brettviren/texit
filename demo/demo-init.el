;;; demo-init.el --- Settings for bin/texit-demo -*- lexical-binding: t; -*-

;;; Commentary:

;; Only what makes a bare Emacs pleasant; texit itself needs none of it.

;;; Code:

(setq inhibit-startup-screen t ring-bell-function #'ignore make-backup-files nil auto-save-default nil create-lockfiles nil)
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(add-to-list 'default-frame-alist '(width . 170))
(add-to-list 'default-frame-alist '(height . 50))
(require 'texit)
(when (locate-library "texit-autoloads") (load "texit-autoloads" nil t))

;;; demo-init.el ends here
