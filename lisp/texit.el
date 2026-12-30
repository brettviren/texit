;;; texit.el --- Typeset LaTeX inside Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tex, outlines, hypermedia
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; texit interprets LaTeX documents and fragments in Emacs Lisp and renders
;; them as SVG, PNG or PDF, or into a buffer, without running TeX.
;;
;; This file has the interface that the rest of the package is built on:
;;
;;   `texit-typeset'          a document (string) -> `texit-doc' with pages
;;   `texit-fragment'         a fragment -> an image box with its baseline
;;   `texit-export-file'      a .tex file -> .pdf, .svg or .png

;;; Code:

(require 'texit-session)
(require 'texit-svg)
(require 'texit-pdf)
(require 'texit-png)

(cl-defun texit-typeset (text &key file (passes 4) preamble)
  "Typeset the LaTeX document TEXT and return a `texit-doc'.
FILE is its file name, used to find other files.  At most PASSES rounds are
made to settle cross references.  If PREAMBLE is a string, TEXT is only the
body of a document that starts with it.  The same goes for a TEXT without
\\documentclass, for which `texit-default-preamble' is used."
  (texit-session-update
   (texit-session-create file (or preamble (unless (string-match-p "^[^%\n]*\\\\document\\(class\\|style\\)" text) texit-default-preamble)))
   text :passes passes))

(defun texit-page-svg (doc n &rest args)
  "SVG text of page N (from 0) of DOC; ARGS go to `texit--svg'."
  (let ((b (nth 1 (nth n (texit-doc-pages doc)))))
    (texit--with-session (texit-doc-session doc)
      (apply #'texit--svg (texit--box-ops b) (aref b 1) (texit--box-height b) args))))

(provide 'texit)
;;; texit.el ends here
