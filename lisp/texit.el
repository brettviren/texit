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
(require 'texit-mathml)
(require 'texit-bib)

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


(defun texit--text-preamble (text)
  "Part of the document TEXT before its body, or nil."
  (and (string-match "^[^%\n]*\\\\document\\(?:class\\|style\\)" text)
       (string-match "^[^%\n]*\\(\\\\begin *{document}\\)" text)
       (substring text 0 (match-beginning 1))))


;;;; Fragments

(cl-defstruct texit-fragment
  "A typeset piece of LaTeX."
  box session x y width height          ; the part of BOX to show, in sp
  depth                                 ; below the baseline, or nil for a display
  errors)

(defvar texit--fragment-sessions nil "Alist from (PREAMBLE . DIRECTORY) to session.")

(defun texit--fragment-session (preamble dir)
  (let* ((key (cons preamble dir)) (e (assoc key texit--fragment-sessions)))
    (unless e
      (let ((s (texit-session-create (expand-file-name "fragment" dir) preamble)))
        (setq e (cons key s) texit--fragment-sessions (take 12 (cons e texit--fragment-sessions)))
        (setf (texit-session-text s) "" (texit-session-src s) [])
        (let (texit--eqtb texit--level texit--stamp (texit--pdf-objs texit--pdf-objs) (texit--pdf-nobjs texit--pdf-nobjs) (texit--vfiles texit--vfiles) (texit--hyph-exceptions texit--hyph-exceptions) (texit--input-dir dir))
          (texit--session-start s))))
    (cdr e)))

(defun texit-display-math-p (text)
  "Non-nil if the LaTeX fragment TEXT is to stand on lines of its own."
  (string-match-p "\\`\\s-*\\(?:\\\\\\[\\|\\$\\$\\|\\\\begin{\\(?:equation\\|align\\|gather\\|multline\\|flalign\\|alignat\\|displaymath\\|eqnarray\\|math\\(?:pic\\)?\\)?\\)" text))

(cl-defun texit-typeset-fragment (text &key preamble dir width display equation counters environments)
  "Typeset the LaTeX fragment TEXT and return a `texit-fragment'.
PREAMBLE defaults to `texit-default-preamble', DIR to `default-directory'.
A fragment is set as part of a line unless DISPLAY is non-nil or it is a
displayed formula or environment; then it is set to WIDTH (a TeX dimension,
by default \\textwidth).  EQUATION is the number that the first equation gets,
COUNTERS an alist of such numbers for other counters.  Those of ENVIRONMENTS
that are not defined are typeset as a quote that begins with the name."
  (let* ((s (texit--fragment-session (or preamble texit-default-preamble) (file-name-as-directory (expand-file-name (or dir default-directory)))))
         (display (or display (texit-display-math-p text) (string-match-p "\\`\\s-*\\\\begin{" text) (string-match-p "\n[ \t]*\n" text)))
         (pre (concat (if equation (format "\\setcounter{equation}{%d}" (1- equation)) "")
                      (mapconcat (lambda (c) (format "\\csname texit@fragcounter\\endcsname{%s}{%d}" (car c) (1- (cdr c)))) counters "")
                      (mapconcat (lambda (e) (format "\\csname texit@fallbackenv\\endcsname{%s}{%s}" e (capitalize e))) environments "")
                      (if display (format "\\texitfragv{%s}" (or width "\\textwidth")) "\\texitfragh ")))
         (src (concat pre text "\n\\texitfragend")) box errors)
    (setf (texit-session-text s) src (texit-session-src s) (vconcat src) (texit-session-base-pos s) 0 (texit-session-done s) nil (texit-session-rest s) nil)
    (texit--with-session s
      (let ((c nil) (i (+ (texit$ BOX) (texit--val (texit--eq CSBASE (- (texit--cs-index "texit@fragbox") (texit$ CSBASE)))))))
        (unwind-protect
            (progn
              (while (not (and c (texit-chunk-final c)))
                (setq c (texit--run-chunk s (length src))) (push c (texit-session-done s)) (setq errors (append errors (texit-chunk-errors c))))
              (setq box (or (aref texit--eqtb i) (texit--hpack nil))))
          (while (texit-session-done s) (texit--session-undo s))))
      (let* ((n (length pre)) (ink (texit--box-ink box)) (w (aref box 1)) (h (aref box 2)) (d (aref box 3))
             (l (min 0 (or (nth 0 ink) 0))) (r (max w (or (nth 2 ink) 0))) (tp (min 0 (or (nth 1 ink) 0))) (b (max (+ h d) (or (nth 3 ink) 0))))
        (when (and display ink) (setq l (nth 0 ink) r (nth 2 ink) tp (nth 1 ink) b (nth 3 ink)))
        (make-texit-fragment :box box :session s :x l :y tp :width (max 65536 (- r l)) :height (max 65536 (- b tp)) :depth (unless display (- b h))
                             :errors (mapcar (lambda (e) (cons (car e) (cons (and (numberp (nth 1 e)) (max 0 (- (nth 1 e) n))) (cddr e)))) errors))))))

(defun texit-fragment-svg (frag &rest args)
  "SVG text for FRAG; ARGS are as for `texit--svg'."
  (texit--with-session (texit-fragment-session frag)
    (apply #'texit--svg (texit--box-ops (texit-fragment-box frag)) (texit-fragment-width frag) (texit-fragment-height frag) :x0 (texit-fragment-x frag) :y0 (texit-fragment-y frag) args)))

(defcustom texit-scale 1.0
  "Magnification of typeset text shown in Emacs.
At 1.0, 10pt type is as large as the default font."
  :type 'number :group 'texit)

(defun texit-pixels-per-point ()
  "Number of pixels that a TeX point takes on the display."
  (* texit-scale
     (if (display-graphic-p)
         (/ (float (let ((f (face-font 'default))) (or (and f (let ((i (font-info f))) (and i (aref i 2)))) 13))) 10.0)
       1.3)))

(defun texit--color-name (face attribute)
  "FACE's color ATTRIBUTE as #rrggbb."
  (let* ((c (face-attribute face attribute nil 'default)) (v (and (stringp c) (color-values c))))
    (if v (apply #'format "#%02x%02x%02x" (mapcar (lambda (x) (ash x -8)) v)) (if (eq attribute :foreground) "#000000" "#ffffff"))))

(cl-defun texit-fragment-image (frag &key scale fg bg)
  "Emacs image descriptor for FRAG.
SCALE is relative to the default size; FG and BG are colors."
  (let* ((k (* (or scale 1.0) (texit-pixels-per-point))) (d (texit-fragment-depth frag)) (h (texit-fragment-height frag)))
    (list 'image :type 'svg :data (texit-fragment-svg frag :unit "px" :scale k :fg (or fg (texit--color-name 'default :foreground)) :bg bg)
          :scale 1 :ascent (if d (max 0 (min 100 (round (/ (* 100.0 (- h d)) h)))) 'center))))

;;;; Files

(defun texit--file-text (file)
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

;;;###autoload
(defun texit-export-file (file &optional format output)
  "Typeset LaTeX FILE and write it as FORMAT: pdf, svg or png.
OUTPUT is the name of the result, by default that of FILE with another
extension.  SVG and PNG files hold one page each; with several pages their
names get -1, -2 and so on.  Return the list of files written."
  (interactive (list (read-file-name "LaTeX file: " nil (buffer-file-name) t) (intern (completing-read "Format: " '("pdf" "svg" "png") nil t nil nil "pdf"))))
  (let ((doc (texit-typeset (texit--file-text file) :file file)))
    (prog1 (texit-write doc (or format 'pdf) (or output (concat (file-name-sans-extension file) "." (symbol-name (or format 'pdf)))))
      (texit--report doc))))

(defun texit--report (doc)
  (let ((e (texit-doc-errors doc)))
    (when e (message "texit: %d problem%s, first: %s" (length e) (if (cdr e) "s" "") (caar e)))))

(defun texit-write (doc format output)
  "Write DOC as FORMAT to OUTPUT; return the list of files written."
  (if (eq format 'pdf) (list (texit-pdf-write doc output))
    (let ((n (length (texit-doc-pages doc))))
      (cl-loop for p in (texit-doc-pages doc) for i from 0
               for f = (if (= n 1) output (format "%s-%d.%s" (file-name-sans-extension output) (1+ i) (file-name-extension output))) collect f
               do (if (eq format 'svg) (let ((coding-system-for-write 'utf-8)) (write-region (texit-page-svg doc i) nil f nil 'silent))
                    (texit-png-write (texit-doc-session doc) (nth 1 p) f))))))

(declare-function texit-org-export-to-html "texit-org")
(declare-function org-export-as "ox")

(defun texit--batch-org (file format)
  "LaTeX for the Org FILE, or nil if it was written as FORMAT html."
  (require 'texit-org)
  (with-current-buffer (let ((enable-local-variables :safe)) (find-file-noselect file))
    (if (eq format 'html) (ignore (texit-org-export-to-html))
      (substring-no-properties (org-export-as 'texit)))))

(defun texit-batch ()
  "Typeset the files named on the command line.
Use: emacs --batch -l texit -f texit-batch [--format=pdf|svg|png|html] FILES.
The files are LaTeX or Org; html is for Org only."
  (let ((format 'pdf) (bad nil))
    (dolist (a command-line-args-left)
      (if (string-match "\\`--format=\\(.*\\)" a) (setq format (intern (match-string 1 a)))
        (let* ((t0 (float-time)) (name (file-name-sans-extension a)) (org (string-suffix-p ".org" a))
               (text (if org (texit--batch-org a format) (texit--file-text a)))
               (doc (and text (texit-typeset text :file (if org (expand-file-name (concat name ".tex")) a))))
               (out (if doc (texit-write doc format (format "%s.%s" name format)) (list (concat name ".html")))))
          (dolist (e (and doc (texit-doc-errors doc)))
            (setq bad t)
            (let ((src (texit-session-text (texit-doc-session doc))))
              (message "%s:%s: %s" (or (nth 2 e) (if org (concat a " (as LaTeX)") a)) (if (nth 1 e) (1+ (cl-count ?\n src :end (min (nth 1 e) (length src)))) "?") (car e))))
          (message "%s: %s%.2f s -> %s" a (if doc (format "%d pages, " (length (texit-doc-pages doc))) "") (- (float-time) t0) (string-join out " ")))))
    (setq command-line-args-left nil)
    (kill-emacs (if bad 1 0))))

(provide 'texit)
;;; texit.el ends here
