;;; texit-edit-tests.el --- Tests of editing the typeset document -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; These run without a display, so they look at what would be shown.

;;; Code:

(require 'ert)
(require 'texit-live-tests)
(require 'texit-edit)

(defmacro texit-edit-tests-with (file &rest body)
  "Do BODY in a buffer with a copy of FILE and `texit-edit-mode' on."
  (declare (indent 1))
  `(texit-live-tests-with ,file
     (switch-to-buffer (current-buffer))
     (let ((texit-edit-popup 'line)) (texit-edit-mode 1) ,@body)))

(defun texit-edit-tests-do (command &optional n)
  "Do COMMAND, N times, as if from the keyboard."
  (dotimes (_ (or n 1))
    (setq this-command command) (call-interactively command) (run-hooks 'post-command-hook) (setq last-command this-command)))
(defun texit-edit-tests-type (string)
  (mapc (lambda (c) (insert c) (setq this-command 'self-insert-command) (run-hooks 'post-command-hook)) string))
(defun texit-edit-tests-go (string)
  (goto-char (point-min)) (search-forward string) (setq this-command 'goto-char) (run-hooks 'post-command-hook))

(defun texit-edit-tests-check ()
  "Check that the entries cover the buffer and the rows their entries."
  (let ((at (point-min)))
    (dolist (e texit-edit--entries)
      (should (= (overlay-start (texit-entry-over e)) at)) (setq at (overlay-end (texit-entry-over e)))
      (texit-edit--ensure e)
      (when (texit-entry-overs e)
        (let ((p (overlay-start (texit-entry-over e))))
          (dolist (o (texit-entry-overs e)) (should (= (overlay-start o) p)) (setq p (overlay-end o)))
          (should (= p at)))))
    (should (= at (point-max)))))

(defun texit-edit-tests-shown ()
  "Everything that is shown: the glyphs and where they come from."
  (cl-loop for e in texit-edit--entries do (texit-edit--ensure e)
           append (cl-loop for r across (texit-entry-rows e) collect (cons (texit-row-height r) (mapcar (lambda (c) (cons (+ (texit-edit--beg e) (aref c 0)) (round (aref c 1)))) (texit-row-chars r))))))

(ert-deftest texit-edit-covers-the-buffer ()
  (dolist (f '("../demo/paper.org" "../demo/features.org" "cases/article-1.tex"))
    (texit-edit-tests-with f (texit-edit-tests-check)
      ;; Turned off, nothing is left.
      (texit-edit-mode -1) (should-not (cl-some (lambda (o) (overlay-get o 'texit-entry)) (overlays-in (point-min) (point-max)))))))

(ert-deftest texit-edit-typing ()
  "What is typed appears, and equals what a fresh start shows."
  (dolist (f '(("../demo/paper.org" "response to a") ("cases/article-1.tex" "olden times")))
    (texit-edit-tests-with (car f)
      (texit-edit-tests-go (nth 1 f))
      (texit-edit-tests-type " quite new *thing* and $x^2$ too")
      (should (texit-edit--visible-p (- (point) 3)))
      (texit-edit-tests-check)
      (let ((a (progn (texit-edit--do-pages) (texit-edit-tests-shown))))
        (texit-edit-mode -1) (setq texit--session nil) (texit-edit-mode 1) (texit-edit--do-pages)
        (should (equal a (texit-edit-tests-shown)))))))

(ert-deftest texit-edit-shows-the-source ()
  "Entering a formula shows its source; leaving hides it."
  (texit-edit-tests-with "../demo/paper.org"
    (texit-edit-tests-go "frequency")
    (should-not texit-edit--object)
    (texit-edit-tests-do 'forward-char 3)
    (should (eq (nth 2 texit-edit--object) 'latex-fragment))
    (should (string-search "omega_0" (overlay-get texit-edit--line-popup 'before-string)))
    ;; Typing goes to the source.
    (texit-edit-tests-type "x")
    (should (string-search "\\(x\\omega_0" (buffer-string)))
    (should (string-search "(x\\omega" (overlay-get texit-edit--line-popup 'before-string)))
    (texit-edit-tests-go "derives") (should-not texit-edit--object) (should-not texit-edit--line-popup)
    (dolist (x '(("ddot" latex-environment) ("periodic" bold) ("def amplitude" src-block) ("10.01" table)))
      (texit-edit-tests-go (car x)) (backward-char) (texit-edit-tests-do 'ignore)
      (should (eq (nth 2 texit-edit--object) (nth 1 x))))))

(ert-deftest texit-edit-source-in-latex ()
  (texit-edit-tests-with "cases/article-1.tex"
    (dolist (x '(("Bold" macro) ("tabular" environment) ("sec:math}" macro) ("e^{-" environment) ("documentclass" preamble) ("See" nil)))
      (texit-edit-tests-go (car x)) (backward-char) (texit-edit-tests-do 'ignore)
      (should (eq (nth 2 texit-edit--object) (nth 1 x))))))

(ert-deftest texit-edit-moving ()
  "Lines down and up again pass the same places, and markup is skipped."
  (dolist (f '("../demo/paper.org" "../demo/features.org" "cases/article-1.tex"))
    (texit-edit-tests-with f
      (goto-char (point-min)) (texit-edit-tests-do 'ignore)
      (let ((n 0) (last -1))
        (while (and (< (point) (point-max)) (< n 400)) (should (> (point) last)) (setq last (point) n (1+ n)) (texit-edit-tests-do 'texit-edit-next-line))
        (should (< 10 n 400))
        (setq n 0 last (1+ (point-max)))
        (while (and (> (point) (point-min)) (< n 400)) (should (< (point) last)) (setq last (point) n (1+ n)) (texit-edit-tests-do 'texit-edit-previous-line))
        (should (< 10 n 400)))))
  (texit-edit-tests-with "../demo/paper.org"
    (texit-edit-tests-go "Introduction") (texit-edit-tests-do 'texit-edit-beginning-of-line)
    (should (looking-at-p "Introduction"))
    (texit-edit-tests-do 'texit-edit-end-of-line) (should (looking-back "Introduction" (- (point) 20)))
    ;; Every place that the cursor stops at can be told from the one before.
    (texit-edit-tests-go "A mass")
    (dotimes (_ 200) (let ((p (point))) (texit-edit-tests-do 'forward-char) (should (> (point) p)) (should (texit-edit--stop-p (point)))))))

(ert-deftest texit-edit-new-paragraph ()
  (texit-edit-tests-with "../demo/paper.org"
    (texit-edit-tests-go "for the result.") (texit-edit-tests-do 'texit-edit-newline)
    (should (texit-edit--blank-line-p (point)))
    (should (string-search "for the result.\n\n\n" (buffer-string)))
    ;; An empty line makes it a paragraph of its own.
    (texit-edit-tests-do 'texit-edit-newline)
    (texit-edit-tests-type "Another one.") (texit-edit-tests-check)
    (should (string-search "for the result.\n\nAnother one.\n\n" (buffer-string)))
    (texit-edit-tests-go "keeps its energy.") (texit-edit-tests-do 'texit-edit-newline) (texit-edit-tests-type "Item")
    (should (string-search "energy.\n- Item\n" (buffer-string)))
    (should (texit-edit--visible-p (1- (point))))))

(defvar texit-edit-tests-state nil)
(defun texit-edit-tests-random (n)
  "A number below N; Org uses `random' too, so that is not repeatable."
  (cl-random n texit-edit-tests-state))

(ert-deftest texit-edit-random ()
  "Random edits leave the display as a fresh start would make it."
  (setq texit-edit-tests-state (cl-make-random-state 4))
  (texit-edit-tests-with "../demo/features.org"
    (dotimes (i 40)
      (goto-char (+ (point-min) (texit-edit-tests-random (buffer-size))))
      (pcase (texit-edit-tests-random 4) (0 (delete-region (point) (min (point-max) (+ (point) (texit-edit-tests-random 20))))) (1 (insert "\n\n")) (2 (insert " *b* ")) (_ (insert "word ")))
      (texit-edit-tests-do 'ignore)
      (texit-edit-tests-check)
      (when (= 0 (% i 10))
        (texit-edit--do-pages)
        (let ((a (texit-edit-tests-shown)) (p (point)))
          (texit-edit-mode -1) (setq texit--session nil) (texit-edit-mode 1) (texit-edit--do-pages) (goto-char p)
          (should (equal a (texit-edit-tests-shown))))))))

(defun texit-edit-tests-caret ()
  "What is shown before the cursor in its row, and whether the cursor is right after it."
  (cl-destructuring-bind (e i x . _) texit-edit--caret
    (let* ((cs (texit-row-chars (aref (texit-entry-rows e) i))) (l (car (last cs))))
      (list (concat (cl-loop for c in cs collect (char-after (+ (texit-edit--beg e) (aref c 0)))))
            (and l (< (abs (- x (+ (aref l 1) (aref l 3)))) 0.01))))))

(ert-deftest texit-edit-type-at-end ()
  "A headline or item typed at the end of the buffer shows with every key."
  (dolist (before '("Text.\n" "Text.\n\n" "#+options: num:nil\n\nText.\n\n"))
    (dolist (typed '(("* Hi" "*" " " "H" "Hi") ("- it" "-" " " "i" "it") ("1. it" nil nil " " "i" "it") ("* TODO x" "*" " " "T" "TO" "TOD" "TODO" nil "TODOx")))
      (with-temp-buffer
        (insert before) (let ((org-inhibit-startup t)) (org-mode)) (switch-to-buffer (current-buffer))
        (let ((texit-edit-popup 'line))
          (texit-edit-mode 1)
          (goto-char (point-max)) (run-hooks 'post-command-hook)
          (cl-loop for c across (car typed) for want in (cdr typed) do
                   (texit-edit-tests-type (string c)) (texit-edit-tests-check)
                   ;; A lone star is still text, after what is before it.
                   (when (and want (not (equal want "*")))
                     (let ((got (texit-edit-tests-caret)))
                       (should (equal (cons (car typed) (list want t)) (cons (car typed) got))))))
          (texit-edit-mode -1))))))

(ert-deftest texit-edit-type-tag ()
  (with-temp-buffer
    (insert "* A x") (let ((org-inhibit-startup t)) (org-mode)) (switch-to-buffer (current-buffer))
    (let ((texit-edit-popup 'line))
      (texit-edit-mode 1) (goto-char (point-max)) (run-hooks 'post-command-hook)
      (texit-edit-tests-type " :t")
      (should (equal (texit-edit-tests-caret) '("Ax:t" t)))
      (texit-edit-tests-type ":")
      (should (equal (texit-edit-tests-caret) '("Axt" t)))
      (texit-edit-mode -1))))

(ert-deftest texit-edit-newline-and-back ()
  "ENTER adds one newline, and from the empty line the line above is one up."
  (dolist (doc '((org-mode "First one.\n\n* Heading|") (org-mode "* Heading\nFirst one.\n\nSecond one.|") (org-mode "* Heading\nText.|\n\nLast one.\n") (org-mode "#+options: num:nil\n\nText.\n\n** Heading|\n\nMore.\n")
                 (latex-mode "\\documentclass{article}\n\\begin{document}\nFirst one.\n\nSecond one.|\n\n\\end{document}\n")))
    (with-temp-buffer
      (insert (nth 1 doc)) (let ((org-inhibit-startup t)) (funcall (nth 0 doc))) (switch-to-buffer (current-buffer))
      (goto-char (point-min)) (search-forward "|") (delete-char -1)
      (let ((texit-edit-popup 'line) (p (point)) (text (buffer-string)) (last-command nil))
        (texit-edit-mode 1) (run-hooks 'post-command-hook)
        (dotimes (n 2)
          (goto-char p) (setq this-command 'goto-char) (run-hooks 'post-command-hook) (setq last-command 'goto-char)
          (texit-edit-tests-do 'texit-edit-newline (1+ n))
          (should (= (point) (+ p n 1))) (should (= (buffer-size) (+ (length text) n 1)))
          (should (texit-edit--blank-line-p (point)))
          (dolist (c '(texit-edit-beginning-of-line texit-edit-end-of-line)) (texit-edit-tests-do c) (should (= (point) (+ p n 1))))
          (texit-edit-tests-do 'delete-backward-char (1+ n))
          (should (= (point) p)) (should (equal (buffer-string) text))
          (texit-edit-tests-do 'texit-edit-newline (1+ n))
          (texit-edit-tests-do 'texit-edit-previous-line)
          (should (= (line-number-at-pos) (line-number-at-pos p)))
          (should (looking-at-p "Heading\\|Text\\|Second"))
          (delete-region p (+ p n 1)) (setq this-command 'undo) (run-hooks 'post-command-hook))
        (texit-edit-mode -1)))))

(provide 'texit-edit-tests)
;;; texit-edit-tests.el ends here

(ert-deftest texit-edit-verbatim-positions ()
  "All that is visible in a code block is where it says."
  (texit-edit-tests-with "../demo/paper.org"
    (texit-edit-tests-go "amplitude(")
    (let* ((e (car texit-edit--caret)) (b (texit-edit--beg e)))
      (should (equal (mapconcat (lambda (r) (mapconcat (lambda (c) (string (char-after (+ b (aref c 0))))) (texit-row-chars r) ""))
                                (append (texit-entry-rows e) nil) "\n")
                     (save-excursion
                       (goto-char (point-min)) (re-search-forward "begin_src python\n")
                       (let ((s (point))) (re-search-forward "^#\\+end_src")
                            (replace-regexp-in-string " " "" (string-trim (buffer-substring-no-properties s (match-beginning 0)))))))))))

(ert-deftest texit-edit-engraved ()
  "Typing in a coloured source block shows where it is typed."
  (texit-live-tests-engraved
   (with-temp-buffer
     (let ((org-inhibit-startup t)) (org-mode))
     (insert "Before.\n\n#+begin_src emacs-lisp\n(defun foo (x) {_[$%&#^~\\}]\n  (if x \"string\" 'other)) {a}\n#+end_src\n\nAfter src_elisp{(if \"b{c}\")} it.\n")
     (switch-to-buffer (current-buffer))
     (let ((texit-edit-popup 'line))
       (texit-edit-mode 1) (texit-edit-tests-check)
       (should-not (texit-doc-errors (texit-session-doc texit--session)))
       ;; All that is visible is where it says.
       (dolist (w '(("defun" . "(defun foo (x) {_[$%&#^~\\}]\n  (if x \"string\" 'other)) {a}") ("After" . "After (if \"b{c}\") it.")))
         (texit-edit-tests-go (car w))
         (let* ((e (car texit-edit--caret)) (b (texit-edit--beg e)))
           (should (equal (mapconcat (lambda (r) (mapconcat (lambda (c) (string (char-after (+ b (aref c 0))))) (texit-row-chars r) "")) (append (texit-entry-rows e) nil) "")
                          (replace-regexp-in-string "[ \n]" "" (cdr w))))))
       (dolist (w '("defun" "string" "other")) (texit-edit-tests-go w) (should (texit-edit--visible-p (1- (point)))))
       (texit-edit-tests-go "string") (texit-edit-tests-type "zq")
       (should (string-search "\"stringzq\"" (buffer-string)))
       (should (texit-edit--visible-p (1- (point)))) (texit-edit-tests-check)))))

(ert-deftest texit-edit-formula-positions ()
  "Every kind of formula in the tour can be entered."
  (texit-edit-tests-with "../demo/tour.org"
    (dolist (x '("\\sum_{k=1}^n" "\\frac{n(n" "e^{i\\pi} +" "\\nabla\\cdot"))
      (texit-edit-tests-go x)
      (should texit-edit--object)
      (let ((c (nth 5 (texit-edit--place (point)))) (b (texit-edit--beg (car texit-edit--caret))))
        (should (<= (nth 0 texit-edit--object) (+ b (aref c 0)) (nth 1 texit-edit--object)))))))
