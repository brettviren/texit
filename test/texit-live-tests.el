;;; texit-live-tests.el --- Tests of source maps and pages -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'org)
(require 'texit-live)
(require 'texit-org-source)

(defvar texit-live-tests-directory (file-name-directory (or load-file-name buffer-file-name)))
(defun texit-live-tests-file (name) (expand-file-name name texit-live-tests-directory))

(defmacro texit-live-tests-with (file &rest body)
  "Do BODY in a buffer with a copy of FILE."
  (declare (indent 1))
  `(let ((org-inhibit-startup t) (user-full-name "Nobody"))
     (with-temp-buffer
       (insert-file-contents (texit-live-tests-file ,file))
       (setq buffer-file-name nil default-directory (file-name-directory (texit-live-tests-file ,file)))
       (if (string-suffix-p ".org" ,file) (org-mode) (latex-mode))
       ,@body)))

(defun texit-live-tests-normalize (s)
  (dolist (r '(("\\\\label{[^}]*}\n?" . "") ("\\\\ref{[^}]*}" . "\\\\ref{}") ("\\\\hyperref\\[[^]]*\\]" . "\\\\hyperref[]") ("^%.*\n" . "") ("^ *\\\\?\\(?:pdf\\)?\\(?:author\\|title\\|date\\)=?{.*},?\n" . "") ("[ \t]+$" . "")))
    (setq s (replace-regexp-in-string (car r) (cdr r) s)))
  s)

(ert-deftest texit-org-source-like-ox-latex ()
  "The block by block translation is what Org's exporter writes."
  (texit-live-tests-with "../demo/paper.org"
    (let* ((org-export-time-stamp-file nil) (org-export-use-babel nil) (map (texit-org-source-update)))
      (should (equal (texit-live-tests-normalize (replace-regexp-in-string "\\\\usepackage\\[round\\]{natbib}\n" "" (texit-map-text map)))
                     (texit-live-tests-normalize (substring-no-properties (org-export-as 'latex))))))))

(ert-deftest texit-org-source-positions ()
  (dolist (f '("../demo/paper.org" "../demo/features.org"))
    (texit-live-tests-with f
      (let* ((map (texit-org-source-update)) (text (texit-map-text map)) (n 0))
        (dotimes (i (length text))
          (let ((p (texit-map-to-buffer map i)))
            (when (and p (not (memq (aref text i) '(?\s ?\n))))
              (setq n (1+ n)) 
              ;; Only $...$ is written differently, as \(...\).
              (should (or (eq (aref text i) (char-after p))
                          (and (eq (char-after p) ?$) (string-match-p "\\`\\\\[()]" (substring text (if (eq (aref text i) ?\\) i (1- i)) (+ i 2)))))))))
        (should (> n 900))
        ;; And back.
        (goto-char (point-min)) (search-forward "Text before the first" nil t)
        (dolist (w '("periodic" "Centered" "second note" "quality factor"))
          (goto-char (point-min))
          (when (search-forward w nil t)
            (let ((i (texit-map-from-buffer map (match-beginning 0))))
              (should (equal (substring text i (+ i (length w))) w)))))))))

(ert-deftest texit-org-source-incremental ()
  "Edits give the same as translating afresh."
  (texit-live-tests-with "../demo/features.org"
    (texit-org-source-update)
    (random "texit")
    (dotimes (_ 60)
      (goto-char (+ (point-min) (random (buffer-size))))
      (pcase (random 4) (0 (insert "x")) (1 (delete-region (point) (min (point-max) (+ (point) (random 30))))) (2 (insert "\n\n")) (_ (insert "*b* $x$ ")))
      (let ((a (texit-map-text (texit-org-source-update)))
            (b (let ((text (buffer-string))) (with-temp-buffer (insert text) (let ((org-inhibit-startup t)) (org-mode)) (texit-map-text (texit-org-source-update))))))
        (should (equal (texit-live-tests-normalize a) (texit-live-tests-normalize b)))))))

(ert-deftest texit-live-finds-its-way ()
  (dolist (f '("../demo/paper.org" "cases/article-1.tex"))
    (texit-live-tests-with f
      (let* ((doc (texit-buffer-doc)) (n 0))
        (should-not (texit-preview--doc-errors doc))
        (dolist (w (if (string-suffix-p "org" f) '("angular" "Amplitude" "wrong, but" "keeps") '("the")))
          (goto-char (point-min)) (search-forward w)
          (let* ((b (match-beginning 0)) (i (texit-map-from-buffer texit--map b)) (l (texit-doc-locate doc i)) (j (texit-doc-source-at doc (nth 0 l) (+ 100000 (nth 1 l)) (nth 2 l))))
            (should l) (setq n (1+ n))
            (should (<= b (texit-map-near texit--map j) (+ b (length w))))))
        (should (> n 0))))))

(ert-deftest texit-live-finds-words-in-arguments ()
  "Text in the arguments of commands leads to its own place in the source."
  (texit-live-tests-with "cases/article-1.tex"
    (let ((doc (texit-buffer-doc)))
      (dolist (w '("Introduction" "somewhat" "Bold" "emphasised" "values" "Conclusion"))
        (goto-char (point-min)) (search-forward w)
        (let* ((b (match-beginning 0)) (l (texit-doc-locate doc (texit-map-from-buffer texit--map b))))
          (should (<= b (texit-map-near texit--map (texit-doc-source-at doc (nth 0 l) (+ 100000 (nth 1 l)) (nth 2 l))) (+ b (length w)))))))))

(ert-deftest texit-live-edits-are-incremental ()
  "An edit in a long document typesets only a small part of it again."
  (texit-live-tests-with "large.org"
    (texit-buffer-doc)
    (should-not (texit-doc-errors texit--doc))
    (goto-char (/ (point-max) 2)) (re-search-forward "[a-z] [a-z]")
    (let ((n 0))
      (cl-letf* ((f (symbol-function 'texit--run-chunk)) ((symbol-function 'texit--run-chunk) (lambda (&rest a) (setq n (1+ n)) (apply f a))))
        (insert "w") (texit-buffer-doc) (should (< n 4))))))

(ert-deftest texit-live-pages ()
  (texit-live-tests-with "../demo/paper.org"
    (switch-to-buffer (current-buffer))
    (texit-live-mode 1) (texit-live-refresh)
    (with-current-buffer texit-live--view
      (should (= (length texit-view--pages) 2)) (should (aref (aref texit-view--pages 0) 2)) (goto-char (point-min))
      (should (eq 'slice (car-safe (car-safe (get-text-property (1+ (point)) 'display))))))
    (let ((img (with-current-buffer texit-live--view (aref (aref texit-view--pages 0) 2))))
      (search-forward "This note") (insert " really") (texit-live-refresh)
      (should-not (equal img (with-current-buffer texit-live--view (aref (aref texit-view--pages 0) 2)))))
    (texit-live-mode -1) (should-not texit-live--view)))

(ert-deftest texit-org-source-logo ()
  "The logo in the views comes from the word in the buffer."
  (with-temp-buffer
    (insert "Some TeXiT here.\n* A TeXiT heading\n")
    (let ((org-inhibit-startup t)) (org-mode))
    (let* ((m (texit-org-source-update)) (s (texit-map-text m)) (i (string-search "\\TeXiT{}" s)))
      (should i)
      (should (equal (texit-map-to-buffer m (1+ i)) 6))
      (should (string-search "section{A \\TeXiT{} heading}" s)))))

(ert-deftest texit-org-source-no-newline ()
  "The last line does not need a newline."
  (dolist (c '(("Text.\n* " . "section{") ("* A\nb\n* C" . "section{C}") ("* C\nSCHEDULED: <2026-12-31 Thu>" . "section{C}") ("Text.\n* COMMENT no\nhidden" . "Text")))
    (with-temp-buffer
      (insert (car c))
      (let ((org-inhibit-startup t)) (org-mode))
      (let ((s (texit-map-text (texit-org-source-update))))
        (should (string-search (cdr c) s))
        (should-not (string-search "hidden" s))))))

;; Source blocks coloured by engrave-faces, which need not be installed.

(defvar org-latex-src-block-backend)
(defun texit-live-tests-engrave ()
  "Stand-in for `engrave-faces-latex-buffer': colours strings and defun."
  (let ((s (buffer-string)) (b (generate-new-buffer " *engraved*")))
    (with-current-buffer b
      (insert "\\color{EFD}"
              (replace-regexp-in-string
               "\"[^\"\n]*\"\\|\\_<\\(?:defun\\|if\\)\\_>\\|[][{}\\$%&#_^~]"
               (lambda (m) (pcase m ("\\" "\\char92{}") ("^" "\\char94{}") ("~" "\\char126{}") ((or "[" "]") m)
                             ((pred (string-match-p "\\`\"")) (format "\\EFs{%s}" (replace-regexp-in-string "[{}]" "\\\\\\&" m))) ((pred (string-match-p "\\`[a-z]")) (format "\\EFk{%s}" m)) (_ (concat "\\" m))))
               s t t)))
    b))
(defmacro texit-live-tests-engraved (&rest body)
  "Do BODY with Org's `engraved' back-end for source blocks and a small engrave-faces."
  `(let ((org-latex-src-block-backend 'engraved))
     ;; `let' would bind `features' lexically.
     (cl-progv '(features engrave-faces-latex-output-style engrave-faces-current-preset-style engrave-faces-latex-mathescape)
         (list (append '(engrave-faces engrave-faces-latex) features) 'preset nil nil)
       (cl-letf (((symbol-function 'engrave-faces-latex-gen-preamble)
                  (lambda (&optional _theme) "\\definecolor{EFD}{HTML}{000000}\n\\definecolor{EFk}{HTML}{9370db}\n\\newcommand{\\EFk}[1]{\\textcolor{EFk}{#1}} % keyword\n\\definecolor{EFs}{HTML}{8b2252}\n\\newcommand{\\EFs}[1]{\\textcolor{EFs}{#1}} % string\n"))
                 ((symbol-function 'engrave-faces-get-theme) #'ignore)
                 ((symbol-function 'engrave-faces-latex-buffer) #'texit-live-tests-engrave))
         ,@body))))

(ert-deftest texit-org-source-engraved ()
  "The preamble defines what the coloured source blocks use."
  (texit-live-tests-engraved
   (with-temp-buffer
     (let ((org-inhibit-startup t)) (org-mode))
     (insert "One.\n")
     (let ((text (texit-map-text (texit-org-source-update)))) (should-not (string-search "tcolorbox" text)))
     ;; The first block changes the preamble.
     (insert "\n#+begin_src emacs-lisp\n(defun f (x) {_$%&#^~\\}\n  (if x \"a string\" 'other))\n#+end_src\n\nInline src_elisp{(if \"b\")} code.\n")
     (let* ((text (texit-map-text (texit-org-source-update))) (doc (texit-typeset (substring-no-properties text))))
       (should (string-search "\\newcommand{\\EFk}" text))
       (should-not (texit-doc-errors doc)) (should (= 1 (length (texit-doc-pages doc)))))
     ;; So does a theme.
     (insert "\n#+attr_latex: :engraved-theme my-own\n#+begin_src emacs-lisp\n(if \"c\")\n#+end_src\n")
     (let ((text (texit-map-text (texit-org-source-update))))
       (should (string-search "\\newcommand{\\engravedthememyown}" text))
       (should-not (texit-doc-errors (texit-typeset (substring-no-properties text))))))))

(ert-deftest texit-engraved-over-pages ()
  "A long block goes on on the next page, in a box there too."
  (texit-live-tests-engraved
   (with-temp-buffer
     (let ((org-inhibit-startup t)) (org-mode))
     (insert "#+begin_src emacs-lisp\n") (dotimes (i 90) (insert (format "(if \"line %d\")\n" i))) (insert "#+end_src\n")
     (let ((doc (texit-typeset (substring-no-properties (texit-map-text (texit-org-source-update))))))
       (should-not (texit-doc-errors doc)) (should (= 2 (length (texit-doc-pages doc))))))))

(provide 'texit-live-tests)
;;; texit-live-tests.el ends here
