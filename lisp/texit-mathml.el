;;; texit-mathml.el --- LaTeX math to MathML -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Converts formulas to MathML for HTML pages.  This works from the source,
;; as the structure is what matters, but macros defined by the document are
;; looked up in the state that texit is in after its preamble.

;;; Code:

(require 'texit-session)
(require 'texit-symbols)

(declare-function quail-select-package "quail")
(declare-function quail-lookup-key "quail")

(eval-and-compile
  (defun texit--latin-ltx (names)
    "Alist from NAMES to characters according to the TeX input method."
    (require 'quail)
    (load "quail/latin-ltx" nil t)
    (with-temp-buffer
      (quail-select-package "TeX")
      (delq nil (mapcar (lambda (n) (let* ((d (car-safe (quail-lookup-key (concat "\\" n)))) (d (if (consp d) (cdr d) d)) (c (cond ((characterp d) d) ((stringp d) (aref d 0)) ((vectorp d) (let ((x (aref d 0))) (if (stringp x) (aref x 0) x))))))
                                      (and c (cons n c))))
                        names)))))

(defconst texit--mathml-chars
  (append '(("to" . ?→) ("gets" . ?←) ("ldots" . ?…) ("dots" . ?…) ("dotsc" . ?…) ("dotsb" . ?⋯) ("dotsm" . ?⋯) ("cdots" . ?⋯) ("vdots" . ?⋮) ("ddots" . ?⋱) ("int" . ?∫) ("iint" . ?∬) ("iiint" . ?∭) ("oint" . ?∮)
            ("epsilon" . ?ϵ) ("varepsilon" . ?ε) ("phi" . ?ϕ) ("varphi" . ?φ) ("|" . ?∥) ("Vert" . ?∥) ("lVert" . ?∥) ("rVert" . ?∥) ("vert" . ?|) ("lvert" . ?|) ("rvert" . ?|) ("lbrace" . ?{) ("rbrace" . ?}) ("{" . ?{) ("}" . ?})
            ("langle" . ?⟨) ("rangle" . ?⟩) ("%" . ?%) ("&" . ?&) ("#" . ?#) ("$" . ?$) ("_" . ?_) ("hbar" . ?ℏ) ("backslash" . ?\\) ("colon" . ?:) ("mapsto" . ?↦) ("longrightarrow" . ?⟶) ("longleftarrow" . ?⟵) ("Longrightarrow" . ?⟹)
            ("iff" . ?⟺) ("implies" . ?⟹) ("longmapsto" . ?⟼) ("neq" . ?≠) ("ne" . ?≠) ("cong" . ?≅) ("notin" . ?∉) ("doteq" . ?≐) ("models" . ?⊨) ("angle" . ?∠) ("degree" . ?°) ("prime" . ?′) ("lbrack" . ?\[) ("rbrack" . ?\]) ("ang" . ?∠)
            ("hookrightarrow" . ?↪) ("hookleftarrow" . ?↩) ("bowtie" . ?⋈) ("Box" . ?□) ("P" . ?¶) ("S" . ?§) ("copyright" . ?©) ("dag" . ?†) ("ddag" . ?‡)
            ("intop" . ?∫) ("ointop" . ?∮) ("smallint" . ?∫) ("varbigtriangleup" . ?△) ("varbigtriangledown" . ?▽) ("ldotp" . ?.) ("cdotp" . ?·) ("mathparagraph" . ?¶) ("mathsection" . ?§) ("mathdollar" . ?$)
            ("unlhd" . ?⊴) ("unrhd" . ?⊵) ("boxdot" . ?⊡) ("upharpoonright" . ?↾) ("downharpoonright" . ?⇂) ("upharpoonleft" . ?↿) ("downharpoonleft" . ?⇃) ("rightsquigarrow" . ?⇝) ("preccurlyeq" . ?≼) ("vartriangle" . ?△)
            ("doublebarwedge" . ?⩞) ("smallfrown" . ?⌢) ("precneqq" . ?⪵) ("succneqq" . ?⪶) ("varsubsetneq" . ?⊊) ("varsupsetneq" . ?⊋) ("varsubsetneqq" . ?⫋) ("varsupsetneqq" . ?⫌) ("varnothing" . ?∅) ("Finv" . ?Ⅎ) ("Game" . ?⅁)
            ("eqsim" . ?≂) ("Bbbk" . ?𝕜) ("hslash" . ?ℏ) ("arrowvert" . ?|) ("Arrowvert" . ?∥))
          (eval-when-compile (texit--latin-ltx (mapcar #'car (append texit--math-symbols texit--ams-symbols texit--math-delimiters)))))
  "Characters for math commands.")

(defconst texit--mathml-functions
  '("arccos" "arcsin" "arctan" "arg" "cos" "cosh" "cot" "coth" "csc" "deg" "det" "dim" "exp" "gcd" "hom" "inf" "ker" "lg" "lim" "liminf" "limsup" "ln" "log" "max" "min" "Pr" "sec" "sin" "sinh" "sup" "tan" "tanh" "tr"))
(defconst texit--mathml-accents
  '(("hat" . "^") ("widehat" . "^") ("bar" . "‾") ("overline" . "‾") ("vec" . "→") ("dot" . "˙") ("ddot" . "¨") ("tilde" . "~") ("widetilde" . "~") ("check" . "ˇ") ("breve" . "˘") ("acute" . "´") ("grave" . "`") ("overrightarrow" . "→") ("overleftarrow" . "←") ("overbrace" . "⏞")))
(defconst texit--mathml-variants
  '(("mathbf" . bold) ("boldsymbol" . bold-italic) ("bm" . bold-italic) ("mathbb" . double-struck) ("mathcal" . script) ("mathscr" . script) ("mathfrak" . fraktur) ("mathsf" . sans) ("mathtt" . mono) ("mathrm" . normal) ("mathit" . italic) ("operatorname" . function)))

(defvar texit--mathml-toks nil)
(defvar texit--mathml-variant nil)
(defvar texit--mathml-tag nil)
(defvar texit--mathml-number nil "Function giving the number for a row with source TOKENS, or nil.")

(defun texit--mathml-tokenize (s)
  (let ((i 0) (n (length s)) r)
    (while (< i n)
      (let ((c (aref s i)))
        (cond ((= c ?\\) (if (string-match "\\([a-zA-Z@]+\\)\\*?[ \t\n]*" s (1+ i))
                             (if (= (match-beginning 0) (1+ i)) (progn (push (concat "\\" (match-string 1 s)) r) (setq i (match-end 1)))
                               (push (substring s i (min n (+ i 2))) r) (setq i (+ i 2)))
                           (push (substring s i (min n (+ i 2))) r) (setq i (+ i 2))))
              ((= c ?%) (setq i (1+ (or (string-search "\n" s i) n))))
              (t (push (char-to-string c) r) (setq i (1+ i))))))
    (nreverse r)))

(defun texit--mathml-esc (s) (texit--xml-escape s))

(defun texit--mathml-peek ()
  (while (and texit--mathml-toks (string-match-p "\\`[ \t\n~]\\'" (car texit--mathml-toks))) (pop texit--mathml-toks))
  (car texit--mathml-toks))

(defun texit--mathml-raw-arg ()
  "The next argument as a list of tokens."
  (if (not (equal (texit--mathml-peek) "{")) (and texit--mathml-toks (list (pop texit--mathml-toks)))
    (pop texit--mathml-toks)
    (let ((d 1) r)
      (while (and texit--mathml-toks (> d 0))
        (let ((x (pop texit--mathml-toks))) (cond ((equal x "{") (setq d (1+ d))) ((equal x "}") (setq d (1- d)))) (when (> d 0) (push x r))))
      (nreverse r))))
(defun texit--mathml-text-arg () (mapconcat #'identity (texit--mathml-raw-arg) ""))
(defun texit--mathml-opt-arg ()
  (when (equal (texit--mathml-peek) "[")
    (pop texit--mathml-toks)
    (let (r) (while (and texit--mathml-toks (not (equal (car texit--mathml-toks) "]"))) (push (pop texit--mathml-toks) r)) (pop texit--mathml-toks) (nreverse r))))

(defun texit--mathml-of (toks)
  "MathML of TOKS as one element."
  (let ((texit--mathml-toks toks)) (texit--mathml-row (texit--mathml-list nil))))
(defun texit--mathml-arg () (texit--mathml-of (texit--mathml-raw-arg)))
(defun texit--mathml-row (l) (if (and l (null (cdr l))) (car l) (concat "<mrow>" (apply #'concat l) "</mrow>")))

(defun texit--mathml-letter (c)
  "Element for the letter or digit C in the current variant."
  (let ((v texit--mathml-variant) (up (and (>= c ?A) (<= c ?Z))) (lo (and (>= c ?a) (<= c ?z))) (dg (and (>= c ?0) (<= c ?9))) u)
    (cl-flet ((off (a b d) (cond (up (+ a (- c ?A))) (lo (+ b (- c ?a))) ((and dg d) (+ d (- c ?0))))))
      (setq u (pcase v
                ('bold (off #x1D400 #x1D41A #x1D7CE)) ('bold-italic (off #x1D468 #x1D482 #x1D7CE)) ('sans (off #x1D5A0 #x1D5BA #x1D7E2)) ('mono (off #x1D670 #x1D68A #x1D7F6))
                ('double-struck (or (cdr (assq c '((?C . ?ℂ) (?H . ?ℍ) (?N . ?ℕ) (?P . ?ℙ) (?Q . ?ℚ) (?R . ?ℝ) (?Z . ?ℤ)))) (off #x1D538 #x1D552 #x1D7D8)))
                ('script (or (cdr (assq c '((?B . ?ℬ) (?E . ?ℰ) (?F . ?ℱ) (?H . ?ℋ) (?I . ?ℐ) (?L . ?ℒ) (?M . ?ℳ) (?R . ?ℛ) (?e . ?ℯ) (?g . ?ℊ) (?o . ?ℴ)))) (off #x1D49C #x1D4B6 nil)))
                ('fraktur (or (cdr (assq c '((?C . ?ℭ) (?H . ?ℌ) (?I . ?ℑ) (?R . ?ℜ) (?Z . ?ℨ)))) (off #x1D504 #x1D51E nil))))))
    (cond (dg (format "<mn>%c</mn>" (or u c))) (u (format "<mi>%c</mi>" u)) ((memq v '(normal function)) (format "<mi mathvariant=\"normal\">%c</mi>" c)) (t (format "<mi>%c</mi>" c)))))

(defun texit--mathml-delim ()
  (let* ((x (texit--mathml-peek))) (pop texit--mathml-toks)
    (cond ((or (null x) (equal x ".")) "") ((equal x "<") "⟨") ((equal x ">") "⟩") ((string-prefix-p "\\" x) (let ((c (cdr (assoc (substring x 1) texit--mathml-chars)))) (if c (texit--mathml-esc (char-to-string c)) ""))) (t (texit--mathml-esc x)))))

(defun texit--mathml-list (end)
  "Elements up to one of the tokens END, which is removed."
  (let (r)
    (while (and (texit--mathml-peek) (not (member (car texit--mathml-toks) end)))
      (let ((x (car texit--mathml-toks)))
        (cond
         ((member x '("^" "_" "'")) (push (texit--mathml-scripts (if r (pop r) "<mrow></mrow>")) r))
         ((member x '("\\over" "\\choose" "\\atop"))
          (pop texit--mathml-toks)
          (let* ((n (texit--mathml-row (nreverse r))) (d (texit--mathml-row (texit--mathml-list end))))
            (setq r (list (pcase x ("\\over" (format "<mfrac>%s%s</mfrac>" n d)) ("\\atop" (format "<mfrac linethickness=\"0\">%s%s</mfrac>" n d)) (_ (format "<mrow><mo>(</mo><mfrac linethickness=\"0\">%s%s</mfrac><mo>)</mo></mrow>" n d)))) texit--mathml-toks (if end (cons (car end) texit--mathml-toks) texit--mathml-toks))))
         (t (let ((e (texit--mathml-atom))) (when e (push e r)))))))
    (pop texit--mathml-toks)
    ;; Digits next to each other are one number.
    (let ((s (nreverse r)) o)
      (dolist (e s) (if (and o (string-match-p "\\`<mn>[0-9.]+</mn>\\'" e) (string-match-p "\\`<mn>[0-9.]+</mn>\\'" (car o))) (setcar o (concat (substring (car o) 0 -5) (substring e 4))) (push e o)))
      (nreverse o))))

(defun texit--mathml-scripts (base)
  "Attach the scripts that follow to BASE."
  (let (sup sub (primes 0))
    (while (member (texit--mathml-peek) '("^" "_" "'"))
      (pcase (pop texit--mathml-toks)
        ("'" (setq primes (1+ primes))) ("^" (setq sup (texit--mathml-arg-or-atom))) (_ (setq sub (texit--mathml-arg-or-atom)))))
    (when (> primes 0) (let ((p (format "<mo>%s</mo>" (make-string primes ?′)))) (setq sup (if sup (concat "<mrow>" p sup "</mrow>") p))))
    (let ((under (or (string-match-p "movablelimits\\|<munder\\|<mover" base))))
      (cond ((and sup sub) (format (if under "<munderover>%s%s%s</munderover>" "<msubsup>%s%s%s</msubsup>") base sub sup))
            (sup (format (if under "<mover>%s%s</mover>" "<msup>%s%s</msup>") base sup)) (t (format (if under "<munder>%s%s</munder>" "<msub>%s%s</msub>") base sub))))))

(defun texit--mathml-arg-or-atom ()
  (if (equal (texit--mathml-peek) "{") (texit--mathml-arg) (or (texit--mathml-atom) "<mrow></mrow>")))

(defun texit--mathml-table (toks cls)
  "MathML table for TOKS, the body of an environment of class CLS."
  (let* ((texit--mathml-toks toks) rows row cell (d 0) (tag nil) (lab nil)
         (numf (and (memq cls '(align gather)) texit--mathml-number)) (texit--mathml-number nil)
         (number (lambda () (cond ((eq tag 'none) nil) (numf (funcall numf tag lab)) (t tag)))))
    (while texit--mathml-toks
      (let ((x (pop texit--mathml-toks)))
        (cond ((and (= d 0) (equal x "&")) (push (nreverse cell) row) (setq cell nil))
              ((and (= d 0) (member x '("\\\\" "\\cr"))) (texit--mathml-opt-arg) (push (nreverse cell) row) (push (cons (funcall number) (nreverse row)) rows) (setq row nil cell nil tag nil lab nil))
              ((and (= d 0) (equal x "\\hline")))
              ((and (= d 0) (member x '("\\nonumber" "\\notag"))) (setq tag 'none))
              ((and (= d 0) (equal x "\\label")) (setq lab (texit--mathml-text-arg)))
              ((and (= d 0) (equal x "\\tag")) (setq tag (texit--mathml-text-arg)))
              (t (cond ((member x '("{" "\\begin" "\\left")) (setq d (1+ d))) ((member x '("}" "\\right")) (setq d (1- d))) ((equal x "\\end") (setq d (1- d))))
                 (push x cell)))))
    (when (or row (cl-some (lambda (x) (not (string-match-p "\\`[ \n\t]\\'" x))) cell)) (push (nreverse cell) row) (push (cons (funcall number) (nreverse row)) rows))
    (format "<mtable%s>%s</mtable>"
            (pcase cls ('align " displaystyle=\"true\" columnalign=\"right left\" columnspacing=\"0em 2em\" rowspacing=\"0.3em\"") ('cases " columnalign=\"left left\"") ('gather " displaystyle=\"true\"") (_ ""))
            (mapconcat (lambda (r) (let ((i -1)) (format "<mtr>%s%s</mtr>"
                                                         (mapconcat (lambda (c) (setq i (1+ i)) (format "<mtd%s>%s</mtd>" (pcase cls ('align (if (cl-evenp i) " style=\"text-align:right;padding-right:0\"" " style=\"text-align:left;padding-left:0\"")) ('cases " style=\"text-align:left\"") (_ ""))
                                                                                                        (texit--mathml-of (if (and (eq cls 'align) (cl-oddp i)) (append '("{" "}") c) c)))) (cdr r) "")
                                                         (if (car r) (format "<mtd style=\"text-align:right;padding-left:3em\"><mtext>(%s)</mtext></mtd>" (texit--mathml-esc (car r))) ""))))
                       (nreverse rows) ""))))

(defun texit--mathml-env (name)
  (let ((d 1) body (star (string-suffix-p "*" name)))
    (while (and texit--mathml-toks (> d 0))
      (let ((x (pop texit--mathml-toks)))
        (when (equal x "\\begin") (setq d (1+ d)))
        (if (and (equal x "\\end") (= 0 (setq d (1- d)))) (texit--mathml-raw-arg) (push x body))))
    (setq body (nreverse body)) (ignore star)
    (pcase (string-remove-suffix "*" name)
      ((and n (or "matrix" "smallmatrix" "pmatrix" "bmatrix" "Bmatrix" "vmatrix" "Vmatrix"))
       (let ((tb (texit--mathml-table body nil)) (f (cdr (assoc n '(("pmatrix" "(" ")") ("bmatrix" "[" "]") ("Bmatrix" "{" "}") ("vmatrix" "|" "|") ("Vmatrix" "∥" "∥"))))))
         (if f (format "<mrow><mo>%s</mo>%s<mo>%s</mo></mrow>" (car f) tb (cadr f)) tb)))
      ("cases" (format "<mrow><mo>{</mo>%s</mrow>" (texit--mathml-table body 'cases)))
      ((or "array" "alignat" "alignedat") (let ((texit--mathml-toks body)) (texit--mathml-opt-arg) (texit--mathml-raw-arg) (setq body texit--mathml-toks)) (texit--mathml-table body (if (equal name "array") nil 'align)))
      ((or "align" "aligned" "split" "flalign" "eqnarray") (texit--mathml-table body 'align))
      ((or "gather" "gathered" "multline") (texit--mathml-table body 'gather))
      (_ (texit--mathml-of body)))))

(defun texit--mathml-atom ()
  "Element for what comes next, or nil if it shows nothing."
  (let* ((x (pop texit--mathml-toks)) (c (aref x 0)) (n (and (= c ?\\) (substring x 1))) y)
    (cond
     ((equal x "{") (texit--mathml-row (texit--mathml-list '("}"))))
     ((null n)
      (cond ((or (and (>= c ?0) (<= c ?9)) (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))) (texit--mathml-letter c))
            ((and (= c ?.) (string-match-p "\\`[0-9]\\'" (or (car texit--mathml-toks) ""))) "<mn>.</mn>")
            ((memq c '(?} ?& ?$)) nil) ((= c ?-) "<mo>−</mo>") ((= c ?*) "<mo>∗</mo>")
            ((memq c '(?\( ?\) ?\[ ?\] ?|)) (format "<mo stretchy=\"false\">%c</mo>" c))
            ((and (> c 127) (memq (get-char-code-property c 'general-category) '(Ll Lu Lo))) (format "<mi>%c</mi>" c))
            (t (format "<mo>%s</mo>" (texit--mathml-esc x)))))
     ((member n '("frac" "dfrac" "tfrac" "cfrac")) (let* ((a (texit--mathml-arg-or-atom)) (b (texit--mathml-arg-or-atom))) (format (if (equal n "dfrac") "<mstyle displaystyle=\"true\"><mfrac>%s%s</mfrac></mstyle>" "<mfrac>%s%s</mfrac>") a b)))
     ((member n '("binom" "dbinom" "tbinom")) (let* ((a (texit--mathml-arg-or-atom)) (b (texit--mathml-arg-or-atom))) (format "<mrow><mo>(</mo><mfrac linethickness=\"0\">%s%s</mfrac><mo>)</mo></mrow>" a b)))
     ((equal n "sqrt") (let ((o (texit--mathml-opt-arg))) (if o (format "<mroot>%s%s</mroot>" (texit--mathml-arg-or-atom) (texit--mathml-of o)) (format "<msqrt>%s</msqrt>" (texit--mathml-arg-or-atom)))))
     ((equal n "left") (let ((a (texit--mathml-delim)) (l (texit--mathml-list '("\\right")))) (format "<mrow><mo>%s</mo>%s<mo>%s</mo></mrow>" a (apply #'concat l) (texit--mathml-delim))))
     ((equal n "middle") (format "<mo>%s</mo>" (texit--mathml-delim)))
     ((string-match "\\`\\([bB]igg?\\)[lrm]?\\'" n) (let ((s (cdr (assoc (match-string 1 n) '(("big" . "1.2em") ("Big" . "1.8em") ("bigg" . "2.4em") ("Bigg" . "3em")))))) (format "<mo stretchy=\"true\" minsize=\"%s\" maxsize=\"%s\">%s</mo>" s s (texit--mathml-delim))))
     ((equal n "begin") (texit--mathml-env (texit--mathml-text-arg)))
     ((member n '("text" "mbox" "textrm" "hbox" "textnormal" "intertext" "textit" "textbf")) (format "<mtext>%s</mtext>" (texit--mathml-esc (replace-regexp-in-string "\\` \\| \\'" " " (replace-regexp-in-string "[$]\\|\\\\[a-zA-Z]+ ?" "" (texit--mathml-text-arg))))))
     ((setq y (assoc n texit--mathml-variants))
      (when (equal (car texit--mathml-toks) "*") (pop texit--mathml-toks))
      (let ((a (texit--mathml-raw-arg)))
        (if (and (memq (cdr y) '(function normal)) (cdr a) (cl-every (lambda (s) (string-match-p "\\`[a-zA-Z ]\\'" s)) a)) (format (if (eq (cdr y) 'function) "<mi>%s</mi><mo>&#x2061;</mo>" "<mi>%s</mi>") (string-join a))
          (let ((texit--mathml-variant (cdr y))) (texit--mathml-of a)))))
     ((setq y (assoc n texit--mathml-accents)) (format "<mover accent=\"true\">%s<mo stretchy=\"%s\">%s</mo></mover>" (texit--mathml-arg-or-atom) (if (string-match-p "wide\\|over" n) "true" "false") (cdr y)))
     ((equal n "underbrace") (format "<munder>%s<mo>⏟</mo></munder>" (texit--mathml-arg-or-atom))) ((equal n "underline") (format "<munder>%s<mo>_</mo></munder>" (texit--mathml-arg-or-atom)))
     ((member n '("overset" "stackrel")) (let* ((a (texit--mathml-arg-or-atom)) (b (texit--mathml-arg-or-atom))) (format "<mover>%s%s</mover>" b a)))
     ((equal n "underset") (let* ((a (texit--mathml-arg-or-atom)) (b (texit--mathml-arg-or-atom))) (format "<munder>%s%s</munder>" b a)))
     ((member n '("xrightarrow" "xleftarrow")) (let ((o (texit--mathml-opt-arg)) (a (texit--mathml-arg))) (format "<munderover><mo stretchy=\"true\">%s</mo>%s%s</munderover>" (if (equal n "xrightarrow") "→" "←") (if o (texit--mathml-of o) "<mrow></mrow>") a)))
     ((member n '("pmod" "bmod" "mod")) (if (equal n "bmod") "<mo>mod</mo>" (format "<mspace width=\"1em\"/><mo>(</mo><mi>mod</mi><mspace width=\"0.3em\"/>%s<mo>)</mo>" (texit--mathml-arg))))
     ((member n texit--mathml-functions) (if (member n '("lim" "max" "min" "sup" "inf" "limsup" "liminf" "det" "gcd" "Pr")) (format "<mo movablelimits=\"true\">%s</mo>" (or (cdr (assoc n '(("limsup" . "lim sup") ("liminf" . "lim inf")))) n)) (format "<mi>%s</mi>" n)))
     ((setq y (assoc n '(("," . "0.167em") (":" . "0.222em") (">" . "0.222em") (";" . "0.278em") ("!" . "-0.167em") ("quad" . "1em") ("qquad" . "2em") (" " . "0.25em") ("enspace" . "0.5em") ("thinspace" . "0.167em")))) (format "<mspace width=\"%s\"/>" (cdr y)))
     ((member n '("label" "phantom" "vphantom" "hphantom" "hspace" "vspace" "color")) (texit--mathml-raw-arg) nil)
     ((equal n "tag") (setq texit--mathml-tag (texit--mathml-text-arg)) nil)
     ((equal n "textcolor") (let ((c (texit--mathml-text-arg))) (format "<mstyle mathcolor=\"%s\">%s</mstyle>" (texit--mathml-esc c) (texit--mathml-arg))))
     ((member n '("displaystyle" "textstyle" "scriptstyle" "limits" "nolimits" "nonumber" "notag" "mathstrut" "strut" "centering" "allowbreak" "relax" "/" "\\" "right" "end" "ensuremath")) nil)
     ((equal n "not") (let* ((a (or (texit--mathml-atom) "<mo>/</mo>"))) (replace-regexp-in-string "</m" "̸</m" a t)))
     ((equal n "mathop") (let ((a (texit--mathml-arg))) (format "<mrow data-op=\"movablelimits\">%s</mrow>" a)))
     ((setq y (cdr (assoc n texit--mathml-chars)))
      (let ((s (texit--mathml-esc (char-to-string y))) (cl (nth 1 (or (assoc n texit--math-symbols) (assoc n texit--ams-symbols)))))
        (cond ((eql cl 1) (if (member n '("smallint")) (format "<mo>%s</mo>" s) (format "<mo movablelimits=\"true\" largeop=\"true\">%s</mo>" s)))
              ((or (memql cl '(0 7)) (member n '("hbar"))) (format (if (and cl (or (= cl 7) (memq texit--mathml-variant '(normal)))) "<mi mathvariant=\"normal\">%s</mi>" "<mi>%s</mi>") s))
              (t (format "<mo>%s</mo>" s)))))
     (t (let ((m (and texit--eqtb (gethash n texit--cs-table) (aref texit--eqtb (gethash n texit--cs-table)))) )
          (if (and (vectorp m) (or (null (aref m 3)) (aref m 1)) (< (length texit--mathml-toks) 20000))
              ;; A macro of the document.
              (let* ((first nil) (args (cl-loop repeat (if (aref m 3) 0 (aref m 0)) collect (string-join (texit--mathml-raw-arg)))) (s ""))
                (ignore first)
                (dolist (seg (aref m 1)) (setq s (concat (if (integerp seg) (concat "{" (nth (1- seg) args) "}") (texit--toks-string seg)) s)))
                (setq texit--mathml-toks (append (texit--mathml-tokenize s) texit--mathml-toks))
                nil)
            (format "<mtext>%s</mtext>" (texit--mathml-esc x))))))))

(cl-defun texit-mathml (text &optional session display &key number)
  "Convert the LaTeX formula TEXT, with or without its delimiters, to MathML.
SESSION supplies the document's macros.  DISPLAY makes it a displayed formula.
NUMBER is called with the argument of \\tag and that of \\label, each nil if
there is none, for every equation that LaTeX numbers; it returns the number."
  (let* ((s (string-trim text)) (texit--mathml-tag nil) (lab nil)
         (env (and (string-match "\\`\\\\begin{\\([a-z]+\\)\\(\\*?\\)}" s) (cons (match-string 1 s) (equal (match-string 2 s) "*"))))
         (display (or display env (string-match-p "\\`\\(?:\\\\\\[\\|\\$\\$\\)" s)))
         (s (cond ((string-match "\\`\\(?:\\\\[[(]\\|\\$\\$?\\)\\(\\(?:.\\|\n\\)*?\\)\\(?:\\\\[])]\\|\\$\\$?\\)\\'" s) (match-string 1 s)) (t s)))
         (rows (member (car env) '("align" "flalign" "alignat" "gather" "eqnarray")))
         (texit--mathml-number (and number rows (not (cdr env)) number))
         (max-lisp-eval-depth (max 4000 max-lisp-eval-depth))
         (body (let ((texit--mathml-toks (texit--mathml-tokenize s)) (texit--eqtb (and session (texit-session-eqtb session)))) (texit--mathml-row (texit--mathml-list nil))))
         (tag (cond ((and number env (not (cdr env)) (member (car env) '("equation" "multline")))
                     (when (string-match "\\\\label *{\\([^}]*\\)}" text) (setq lab (match-string 1 text)))
                     (funcall number texit--mathml-tag lab))
                    ((not rows) texit--mathml-tag)))
         (math (format "<math xmlns=\"http://www.w3.org/1998/Math/MathML\"%s>%s</math>" (if display " display=\"block\"" "") body)))
    (if (null tag) math
      (format "<div class=\"texit-equation\" style=\"display:flex;align-items:center\"><div style=\"flex:1\">%s</div><div>(%s)</div></div>" math (texit--mathml-esc tag)))))

(provide 'texit-mathml)
;;; texit-mathml.el ends here
