;;; texit-org.el --- Org documents through texit -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Export back-ends for the dispatcher (C-c C-e x):
;;
;;   PDF, SVG and PNG   what Org's LaTeX exporter writes, typeset by texit
;;   HTML               Org's HTML with formulas as MathML, and pictures such
;;                      as TikZ's as SVG, so that a page needs no scripts
;;
;; `texit-org-pdf-mode' makes Org's own "PDF" exports use texit as well.

;;; Code:

(require 'texit)
(require 'ox-latex)
(require 'ox-html)

;;;; PDF, SVG and PNG

(defun texit-org--logo (text _backend _info)
  "Turn TeXiT in TEXT into \\TeXiT{}, as Org does with TeX and LaTeX.
A filter, because Org does not ask derived back-ends about text in headlines."
  (let ((case-fold-search nil))
    (replace-regexp-in-string "\\<TeXiT\\>" "\\\\\\&{}" text t)))

(org-export-define-derived-backend 'texit 'latex
  :filters-alist '((:filter-plain-text . texit-org--logo))
  :menu-entry
  '(?x "Export with texit"
       ((?p "As PDF file" texit-org-export-to-pdf)
        (?o "As PDF file and open" (lambda (a s v b) (let ((f (texit-org-export-to-pdf a s v b))) (if a f (org-open-file f)))))
        (?s "As SVG files" (lambda (a s v b) (texit-org-export-to-file 'svg a s v b)))
        (?g "As PNG files" (lambda (a s v b) (texit-org-export-to-file 'png a s v b)))
        (?h "As HTML file with MathML" texit-org-export-to-html)
        (?w "As HTML file with MathML and open" (lambda (a s v b) (let ((f (texit-org-export-to-html a s v b))) (if a f (org-open-file f))))))))

(defun texit-org-export-to-file (format &optional async subtreep visible-only body-only ext-plist)
  "Export the current Org buffer to a FORMAT file: pdf, svg or png.
ASYNC, SUBTREEP, VISIBLE-ONLY, BODY-ONLY and EXT-PLIST are as for
`org-latex-export-to-pdf'.  Return the name of the (first) file."
  (let ((out (expand-file-name (org-export-output-file-name (format ".%s" format) subtreep))))
    (if async
        (org-export-async-start (lambda (f) (org-export-add-to-stack f 'texit))
          `(progn (require 'texit-org) (texit-org-export-to-file ',format nil ,subtreep ,visible-only ,body-only ',ext-plist)))
      (let* ((text (org-export-as 'texit subtreep visible-only body-only ext-plist))
             (doc (texit-typeset (substring-no-properties text) :file (concat (file-name-sans-extension out) ".tex")))
             (files (texit-write doc format out)))
        (texit--report doc)
        (car files)))))

;;;###autoload
(defun texit-org-export-to-pdf (&optional async subtreep visible-only body-only ext-plist)
  "Export the current Org buffer to PDF with texit.
The arguments are as for `org-latex-export-to-pdf'."
  (interactive)
  (texit-org-export-to-file 'pdf async subtreep visible-only body-only ext-plist))

(defun texit-org-compile (texfile)
  "Make the PDF of TEXFILE; for `org-latex-pdf-process'."
  (let ((f (expand-file-name (if (string-match "\\`'\\(.*\\)'\\'" texfile) (match-string 1 texfile) (replace-regexp-in-string "\\\\\\(.\\)" "\\1" texfile)))))
    (texit-export-file f 'pdf)))

(defvar texit-org--saved-process nil)
;;;###autoload
(define-minor-mode texit-org-pdf-mode
  "Use texit wherever Org makes a PDF file from LaTeX."
  :global t :group 'texit
  (require 'ox-latex)
  (if texit-org-pdf-mode
      (unless (eq org-latex-pdf-process 'texit-org-compile)
        (setq texit-org--saved-process org-latex-pdf-process org-latex-pdf-process 'texit-org-compile))
    (when (eq org-latex-pdf-process 'texit-org-compile) (setq org-latex-pdf-process texit-org--saved-process))))

;;;; HTML

(org-export-define-derived-backend 'texit-html 'html
  :translate-alist '((latex-fragment . texit-org--html-fragment) (latex-environment . texit-org--html-environment))
  :filters-alist '((:filter-parse-tree . texit-org--html-prepare)))

(defun texit-org-preamble (&optional info)
  "LaTeX preamble for fragments of the current Org buffer, or that of INFO."
  (let ((info (or info (texit-org--environment))))
    (org-latex-make-preamble info nil t)))

(defvar texit-org--in-buffer-keywords
  "^[ \t]*#\\+\\(?:LATEX_[A-Z_]+\\|SETUPFILE\\|INCLUDE\\|OPTIONS\\|TITLE\\|SUBTITLE\\|AUTHOR\\|DATE\\|EMAIL\\|LANGUAGE\\|MACRO\\|BIBLIOGRAPHY\\|CITE_EXPORT\\|EXPORT_[A-Z_]+\\|EXCLUDE_TAGS\\|SELECT_TAGS\\|BIND\\|TODO\\|TAGS\\|LINK\\|CONSTANTS\\|PROPERTY\\|DESCRIPTION\\|KEYWORDS\\):.*")

(defvar-local texit-org--environment-cache nil)
(defun texit-org--keywords ()
  "The lines of the current buffer that set export options."
  (let ((case-fold-search t) r)
    (save-excursion (save-restriction (widen) (goto-char (point-min))
      (while (re-search-forward texit-org--in-buffer-keywords nil t) (push (match-string-no-properties 0) r))))
    (nreverse r)))
(defun texit-org--environment ()
  "Export options of the current buffer."
  (let ((k (texit-org--keywords)))
    (unless (and texit-org--environment-cache (equal k (car texit-org--environment-cache)))
      (setq texit-org--environment-cache
            (cons k (save-excursion (org-combine-plists (org-export--get-export-attributes 'latex) (org-export-get-environment 'latex))))))
    (cdr texit-org--environment-cache)))

(defvar texit-org--numbers nil "While exporting HTML: hash from label to equation number.")

(defun texit-org--html-prepare (tree _backend info)
  "Number the equations of TREE and store what formulas need in INFO."
  (let* ((labels (make-hash-table :test #'equal)) (numbers (make-hash-table :test #'eq)) (n 0)
         (frag (texit-typeset-fragment "$x$" :preamble (texit-org-preamble (org-export-get-environment 'latex)))))
    (org-element-map tree 'latex-environment
      (lambda (e)
        (puthash e n numbers)
        (texit-mathml (org-element-property :value e) nil nil :number (lambda (tag lab) (let ((x (or tag (number-to-string (setq n (1+ n)))))) (when lab (puthash lab x labels)) x)))
        (let ((name (org-element-property :name e))) (when name (puthash name (number-to-string n) labels))))
      info)
    (plist-put info :texit-session (texit-fragment-session frag))
    (plist-put info :texit-labels labels) (plist-put info :texit-numbers numbers)
    tree))

(defun texit-org--math-environment-p (text)
  (string-match-p "\\`\\s-*\\\\begin{\\(?:equation\\|align\\|flalign\\|alignat\\|gather\\|multline\\|eqnarray\\|displaymath\\|math\\|split\\|cases\\|[a-zA-Z]*matrix\\|array\\)\\*?}" text))

(defun texit-org--html-fragment (fragment _contents info)
  "MathML for the LaTeX FRAGMENT; INFO is the export state."
  (let ((v (org-element-property :value fragment)))
    (if (string-match "\\`\\\\\\(eqref\\|ref\\) *{\\([^}]*\\)}\\'" v)
        (let* ((k (match-string 2 v)) (n (gethash k (plist-get info :texit-labels) "??")))
          (format (if (equal (match-string 1 v) "eqref") "<a href=\"#%s\">(%s)</a>" "<a href=\"#%s\">%s</a>") (url-hexify-string k) (org-html-encode-plain-text n)))
      (texit-mathml v (plist-get info :texit-session)))))

(defun texit-org--html-environment (env _contents info)
  "HTML for the LaTeX environment ENV: MathML, or else a picture."
  (let* ((v (org-remove-indentation (org-element-property :value env))) (s (plist-get info :texit-session)) (n (gethash env (plist-get info :texit-numbers) 0)) (ids nil)
         (name (org-element-property :name env)))
    (when name (push name ids))
    (let ((html (if (texit-org--math-environment-p v)
                    (texit-mathml v s nil :number (lambda (tag lab) (when lab (push lab ids)) (or tag (number-to-string (setq n (1+ n))))))
                  (let ((f (texit-typeset-fragment v :preamble (texit-session-preamble s) :display t)))
                    (texit-fragment-svg f :links t)))))
      (format "<div class=\"equation-container\"%s>%s%s</div>\n" (if ids (format " id=\"%s\"" (url-hexify-string (car ids))) "")
              (mapconcat (lambda (i) (format "<a id=\"%s\"></a>" (url-hexify-string i))) (cdr ids) "") html))))

;;;###autoload
(defun texit-org-export-to-html (&optional async subtreep visible-only body-only ext-plist)
  "Export the current Org buffer to an HTML file with MathML formulas.
The arguments are as for `org-html-export-to-html'."
  (interactive)
  (let ((file (org-export-output-file-name (concat "." org-html-extension) subtreep)) (org-export-coding-system org-html-coding-system))
    (org-export-to-file 'texit-html file async subtreep visible-only body-only (append ext-plist '(:with-latex t :html-mathjax-template "")))))

(provide 'texit-org)
;;; texit-org.el ends here
