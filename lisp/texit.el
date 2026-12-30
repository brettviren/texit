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

(require 'texit-packages)

(cl-defstruct (texit-state (:constructor texit--make-state))
  "A saved TeX state: what a format file or typeset preamble leaves behind."
  eqtb patterns)

(cl-defstruct texit-doc
  "A typeset document."
  pages          ; list of (page BOX NUMBER X Y)
  nodes          ; the main vertical list
  errors         ; list of (MESSAGE POSITION FILE FILE-POSITION)
  width height   ; paper size in sp
  state track labels toc source messages)

(defvar texit--kernel nil "State with the LaTeX kernel loaded.")

(defun texit--save-state ()
  "Copy of the current state."
  (texit--make-state :eqtb (copy-sequence texit--eqtb)))

(defun texit--restore-state (state)
  "Make a copy of STATE current."
  (let ((n (length texit--eqtb)))
    (setq texit--eqtb (copy-sequence (texit-state-eqtb state)))
    (unless (and (= n (length texit--eqtb)) texit--level texit--stamp)
      (setq texit--level (make-vector (length texit--eqtb) 0)
            texit--stamp (make-vector (length texit--eqtb) -1)))
    (fillarray texit--level 0)
    (texit--ensure-eqtb)
    (texit--reset-run)
    (setq texit--nest nil texit--stop nil texit--prev-depth texit--ignore-depth texit--has-migrating nil
          texit--pages nil texit--page-count 0 texit--marks nil texit--messages nil)
    (texit--new-epoch)))

(defun texit--load-kernel ()
  "Create `texit--kernel' unless it exists."
  (unless texit--kernel
    (texit--init-state)
    (texit--load-patterns)
    (dolist (f '("texit-kernel" "texit-classes" "texit-packages"))
      (let* ((file (expand-file-name (concat "tex/" f ".tex") texit-directory)))
        (when (file-readable-p file)
          (texit--reset-run)
          (setq texit--stop nil)
          (texit--run-main (texit--file-source file) f nil)
          (dolist (e (reverse texit--errors))
            (display-warning 'texit (format "%s:%s: %s" f (nth 3 e) (car e)))))))
    (setq texit--kernel (texit--save-state))))

(defun texit--run-main (text name main)
  "Run source TEXT, a string or vector, in the current state."
  (setq texit--src (if (vectorp text) text (vconcat text)) texit--len (length texit--src)
        texit--pos 0 texit--rstate 0 texit--src-name name texit--src-main main texit--stop nil texit--at-boundary t)
  (texit--main-loop))

(defun texit--finish-run ()
  "Close everything that the source left open and return the vertical list."
  (setq texit--stop nil)
  (texit--close-groups 0)
  (let ((guard 0))
    (while (and texit--nest (< (cl-incf guard) 1000))
      (if (and (= texit--mode (texit$ HMODE)) (not texit--inner)) (texit--end-graf)
        (let ((l (texit--pop-nest))) (setq texit--list (append (reverse l) texit--list))))))
  (when (and (= texit--mode (texit$ HMODE))) (texit--end-graf))
  (reverse texit--list))

(defun texit--labels-equal (a b)
  (and (= (hash-table-count a) (hash-table-count b))
       (catch 'no (maphash (lambda (k v) (unless (equal v (gethash k b)) (throw 'no nil))) a) t)))

(cl-defun texit-typeset (text &key file (passes 3) state)
  "Typeset the LaTeX document TEXT and return a `texit-doc'.
FILE is its file name, used to find other files.  At most PASSES runs are
made to settle cross references."
  (texit--load-kernel)
  (let* ((texit--input-dir (if file (file-name-directory (expand-file-name file)) default-directory))
         (default-directory texit--input-dir)
         (texit--jobname (if file (file-name-base file) "texit"))
         (texit--labels (make-hash-table :test #'equal)) (texit--toc nil) (texit--refs-used nil) (texit--citations nil)
         (gc-cons-threshold (max gc-cons-threshold (* 256 1024 1024)))
         (src (vconcat text)) (pass 0) doc again)
    (while (progn
             (setq pass (1+ pass))
             (texit--restore-state (or state texit--kernel))
             (let ((texit--labels-new (make-hash-table :test #'equal)) (texit--toc-new nil) (texit--undefined-refs nil) (cites texit--citations) nodes)
               (setq texit--track (make-hash-table) texit--refs-used nil)
               (let ((ab (catch 'texit-abort (texit--run-main src (or file "main") t) nil)))
                 (when ab (push (list (format "Gave up: %s" ab) texit--src-beg nil texit--pos) texit--errors)))
               (setq nodes (or (catch 'texit-abort (let ((n (texit--finish-run))) (and (listp n) n))) (and (listp texit--list) (reverse texit--list))))
               (let ((errors (reverse texit--errors)))
                 (catch 'texit-abort (texit--build-pages nodes))
                 (setq texit--toc-new (nreverse texit--toc-new))
                 (setq again (and texit--refs-used (< pass passes)
                                  (or (not (texit--labels-equal texit--labels-new texit--labels)) (not (equal texit--toc texit--toc-new))
                                      (/= (length cites) (length texit--citations)))))
                 (setq texit--labels texit--labels-new texit--toc texit--toc-new)
                 (dolist (r texit--undefined-refs) (push (list (format "Reference `%s' undefined" r) 0 nil 0) errors))
                 (setq doc (make-texit-doc :pages (reverse texit--pages) :nodes nodes :errors errors :track texit--track
                                           :width (texit--dimcs "paperwidth") :height (texit--dimcs "paperheight") :labels texit--labels :toc texit--toc
                                           :source text :messages (reverse texit--messages)))))
             again))
    doc))

(defun texit-page-svg (doc n &rest args)
  "SVG text of page N (from 0) of DOC; ARGS go to `texit--svg'."
  (let ((b (nth 1 (nth n (texit-doc-pages doc)))))
    (apply #'texit--svg (texit--box-ops b) (aref b 1) (texit--box-height b) args)))

(provide 'texit)
;;; texit.el ends here
