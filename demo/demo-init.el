;;; demo-init.el --- Settings for bin/texit-demo -*- lexical-binding: t; -*-

;;; Commentary:

;; What makes a bare Emacs pleasant, and a few keys for the demo.  texit
;; itself needs only the hooks at the end.

;;; Code:

(setq inhibit-startup-screen t ring-bell-function #'ignore make-backup-files nil auto-save-default nil create-lockfiles nil
      org-startup-folded nil org-confirm-babel-evaluate t)
(when (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(add-to-list 'default-frame-alist '(width . 170))
(add-to-list 'default-frame-alist '(height . 50))
(load "texit-autoloads" nil t)
(with-eval-after-load 'ox (require 'texit-org))

(defun demo-pdf ()
  "Write the PDF of the current buffer and open it."
  (interactive)
  (save-buffer)
  (find-file-other-window (if (derived-mode-p 'org-mode) (progn (require 'texit-org) (texit-org-export-to-pdf)) (car (ensure-list (texit-export-file buffer-file-name 'pdf))))))

(keymap-global-set "<f6>" #'texit-preview-mode)
(keymap-global-set "<f7>" #'texit-live-mode)
(keymap-global-set "<f8>" #'texit-edit-mode)
(keymap-global-set "<f9>" #'demo-pdf)

(add-hook 'org-mode-hook #'texit-preview-mode)
(add-hook 'latex-mode-hook #'texit-preview-mode)

;;; demo-init.el ends here
