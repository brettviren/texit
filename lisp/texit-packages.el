;;; texit-packages.el --- Lisp support for emulated packages -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Primitives used by tex/texit-packages.tex: parsing of package options,
;; environments that need their whole body, page geometry, listings, units,
;; clever references and the like.

;;; Code:

(require 'texit-page)

(texit-defconsts U-GEOM 26541 U-SETLIST 26542 U-LSTSET 26543)

(defun texit--at (str) (texit--tokenize-at str))
(defun texit--braced (toks) (append (list (texit--tok 1 ?{)) toks (list (texit--tok 2 ?}))))
(defun texit--insert-toks (toks) (setq texit--toks (append toks texit--toks)))
(defun texit--insert (fmt &rest args) (texit--insert-toks (texit--at (apply #'format fmt args))))

;;;; Environments that need their body first

(defun texit--collect-body (env)
  "Read tokens up to the \\end{ENV} that matches; drop the \\end."
  (let ((depth 1) r tk (begin (texit--cs "begin")) (end (texit--cs "end")) (n 0))
    (while (> depth 0)
      (setq tk (texit--next-plain))
      (cond
       ((< tk 0) (setq depth 0) (texit--error "\\begin{%s} without \\end" env))
       ((or (= tk begin) (= tk end))
        (let* ((a (texit--read-arg)) (same (equal (texit--plain-string a) env)))
          (when same (setq depth (if (= tk begin) (1+ depth) (1- depth))))
          (when (> depth 0) (setq r (nconc (list (texit--tok 2 ?})) (reverse a) (list (texit--tok 1 ?{) tk) r)))))
       (t (push tk r) (setq n (1+ n)))))
    (nreverse r)))

(texit-defp "texit@collect" (_)
  ;; \texit@collect{env}{code}: code{body}\end{env}
  (let* ((env (texit--arg-string)) (code (texit--read-arg)) (beg texit--src-beg) (body (texit--collect-body env)))
    (setq texit--src-beg beg)
    (texit--insert-toks (append code (texit--braced body) (texit--at (format "\\end{%s}" env))))))

(defun texit--trial (fn)
  "Call FN and undo every change it makes to the state; return its value."
  (let ((epoch texit--epoch) (journal texit--journal) (level (copy-sequence texit--save-stack)) (list texit--list)
        (toc texit--toc-new) (labels (copy-hash-table texit--labels-new)) (errs texit--errors) old)
    (texit--new-epoch)
    (setq old texit--level texit--level (copy-sequence texit--level))
    (prog1 (funcall fn)
      (dolist (e texit--journal) (aset texit--eqtb (car e) (cdr e)))
      (setq texit--level old texit--save-stack level texit--list list texit--toc-new toc texit--labels-new labels texit--errors errs)
      (setq texit--epoch-counter (1+ texit--epoch-counter) texit--epoch epoch texit--journal journal)
      ;; Slots stamped during the trial may be journalled again: harmless.
      )))

(texit-defp "texit@tabx" (_)
  ;; \texit@tabx{width}{spec}{table}: find the width of X columns, then set
  (let* ((w (texit--eval-dimen (texit--toks-string (texit--read-arg)))) (spec (texit--read-arg)) (tab (texit--read-arg))
         (n (max 1 (cl-count ?X (texit--expand-colspec-x spec)))) (i (texit--val (aref texit--eqtb (texit--cs-index "TX@col@width")))) (w0 (/ w n)) r)
    (texit--lset i w0)
    (setq r (texit--trial (lambda () (texit--list-width (texit--run-toks (copy-sequence tab) (texit$ HMODE) t)))))
    (texit--lset i (max 65536 (- w0 (/ (- r w) n))))
    (texit--insert-toks tab)))
(defun texit--expand-colspec-x (spec)
  "Letters of column specification SPEC, after expanding * and new column types."
  (mapcar (lambda (tk) (if (< tk (texit$ CS)) (logand tk (texit$ CHMASK)) 0))
          (let ((s spec) r) (while s (let ((tk (pop s)))
                                       (if (and (= (logand tk (texit$ CHMASK)) ?*) (< tk (texit$ CS)) s)
                                           (let* ((texit--toks (append s (list -5))) (n (string-to-number (texit--plain-string (texit--read-arg)))) (a (texit--read-arg)))
                                             (setq s (append (cl-loop repeat n append a) (remq -5 texit--toks))))
                                         (push tk r))))
               (nreverse r))))
(texit-defx "texit@lowerspec" (_)
  (setq texit--toks (append (mapcar (lambda (tk) (if (and (< tk (texit$ CS)) (memq (logand tk (texit$ CHMASK)) '(?L ?C ?R ?J))) (texit--tok 11 (downcase (logand tk (texit$ CHMASK)))) tk)) (texit--read-arg)) texit--toks)))

(texit-defp "texit@mlrows" (_)
  (let ((rows nil) cur (d 0) (cr (texit--cs "\\")))
    (dolist (tk (texit--read-arg))
      (when (< tk (texit$ CS)) (pcase (ash tk -21) (1 (cl-incf d)) (2 (cl-decf d))))
      (if (and (= tk cr) (= d 0)) (progn (push (nreverse cur) rows) (setq cur nil)) (push tk cur)))
    (push (nreverse cur) rows)
    (setq rows (nreverse rows))
    (texit--insert-toks
     (cl-loop for (r . more) on rows for first = t then nil append
              (append (when first (texit--at "\\texit@mlfirst"))
                      (if more r (append (texit--at "\\texit@mlnumber") (texit--braced r)))
                      (list (texit--cs* "cr")))))))

(defun texit--box-reg (name) (+ (texit$ BOX) (texit--val (aref texit--eqtb (texit--cs-index name)))))

(texit-defp "texit@listmark" (_) (texit--tail-append (texit--whatsit 'lt (intern (texit--arg-string)))))
(texit-defp "texit@ltput" (_)
  ;; Move the rows of \@tempboxa to the main list with head and foot marked.
  (let* ((b (aref texit--eqtb (texit--box-reg "@tempboxa"))) (rows (and b (aref b 5))) (shift (max 0 (/ (- (texit-p "hsize") (if b (aref b 1) 0)) 2))) cur parts)
    (dolist (n rows)
      (if (and (vectorp n) (= (aref n 0) 8) (eq (aref n 1) 'lt)) (progn (push (cons (aref n 2) (nreverse cur)) parts) (setq cur nil))
        (push (cond ((and (vectorp n) (= (aref n 0) 0)) (texit--with n 4 (+ shift (aref n 4))))
                    ((and (vectorp n) (= (aref n 0) 2)) (texit--with (texit--hpack (list n)) 4 shift)) (t n))
              cur)))
    (setq cur (nreverse cur))
    (let* ((head (cdr (assq 'head parts))) (first (if (assq 'firsthead parts) (cdr (assq 'firsthead parts)) head)) (foot (cdr (assq 'foot parts))) (last (if (assq 'lastfoot parts) (cdr (assq 'lastfoot parts)) foot)))
      (dolist (n first) (texit--tail-append n))
      (texit--tail-append (texit--whatsit 'head head foot))
      (while cur
        (let ((n (pop cur)))
          (texit--tail-append n)
          ;; Break only after rows, and not before a rule.
          (when (and (= (aref n 0) 0) cur (not (and (= (aref (car cur) 0) 0) (<= (texit--box-height (car cur)) 65536)))) (texit--tail-append (texit--penalty-node 0)))))
      (texit--tail-append (texit--whatsit 'endhead))
      (dolist (n last) (texit--tail-append n)))))
(texit-defp "texit@multicolput" (_)
  (let* ((k (max 1 (string-to-number (texit--arg-string)))) (sep (texit--eval-dimen (texit--toks-string (texit--read-arg)))) (w (texit--eval-dimen (texit--toks-string (texit--read-arg)))) (rule (texit--eval-dimen (texit--toks-string (texit--read-arg))))
         (i (texit--box-reg "@tempboxa")) (b (aref texit--eqtb i)))
    (when b (texit--tail-append (texit--whatsit 'columns k (aref b 5) sep w rule)) (texit--rawset i nil))))

(texit-defp "texit@setrowcolor" (_) (setq texit--row-bg (texit--color-literal (texit--color-args))))
(texit-defp "texit@setcellcolor" (_) (setq texit--cell-bg (texit--color-literal (texit--color-args))))

;;;; Geometry

(defun texit--geom-dimen (v) (if (equal v "") 0 (texit--eval-dimen v)))
(texit-defp "texit@geometry@set" (_)
  (let* ((new (texit--keyvals (texit--read-arg))) (a (append (reverse new) (texit--u U-GEOM))) (one 4736286))
    (texit--gset (texit$ U-GEOM) a)
    (cl-labels ((get (&rest ks) (let ((e (cl-find-if (lambda (x) (member (car x) ks)) a))) (and e (cdr e))))
                (dim (&rest ks) (let ((v (apply #'get ks))) (and v (not (equal v "*")) (texit--geom-dimen (car (split-string (string-trim v "{" "}") ","))))))
                (dim2 (&rest ks) (let ((v (apply #'get ks))) (and v (texit--geom-dimen (car (last (split-string (string-trim v "{" "}") ",")))))))
                (setd (n v) (texit--gset (texit--val (aref texit--eqtb (texit--cs-index n))) v))
                (on (k) (equal (get k) "true"))
                (flag (n) (eq (aref texit--eqtb (texit--cs-index n)) (texit--iftrue))))
      (dolist (o new) (let ((m (aref texit--eqtb (texit--cs-index (concat "texit@opt@" (car o)))))) (when (and m (string-match-p "paper\\'" (car o))) (texit--exec-toks (list (texit--cs (concat "texit@opt@" (car o))))))
                           (when (member (car o) '("twoside" "landscape" "twocolumn")) (texit--exec-toks (list (texit--cs (concat "texit@opt@" (car o))))))))
      (when (dim "paperwidth" "papersize") (setd "paperwidth" (dim "paperwidth" "papersize"))) (when (dim "paperheight" "papersize") (setd "paperheight" (dim2 "paperheight" "papersize")))
      (dolist (k '("headheight" "headsep" "footskip" "marginparwidth" "marginparsep" "columnsep")) (when (dim k) (setd k (dim k))))
      (when (dim "head") (setd "headheight" (dim "head"))) (when (dim "foot") (setd "footskip" (dim "foot")))
      (when (or (on "nohead") (on "noheadfoot")) (setd "headheight" 0) (setd "headsep" 0)) (when (or (on "nofoot") (on "noheadfoot")) (setd "footskip" 0))
      (unless (on "pass")
        (let* ((two (flag "if@twoside")) (pw (texit--dimreg "paperwidth")) (ph (texit--dimreg "paperheight"))
               (l (dim "left" "lmargin" "inner" "hmargin" "margin" "innermargin")) (r (dim2 "right" "rmargin" "outer" "hmargin" "margin" "outermargin"))
               (tp (dim "top" "tmargin" "vmargin" "margin")) (bt (dim2 "bottom" "bmargin" "vmargin" "margin")) (bind (or (dim "bindingoffset") 0))
               (w (dim "textwidth" "width" "totalwidth" "total" "text" "body")) (h (dim2 "textheight" "height" "totalheight" "total" "text" "body")) (hr (get "hmarginratio" "marginratio" "ratio")) (vr (get "vmarginratio" "marginratio" "ratio"))
               (hh (texit--dimreg "headheight")) (hs (texit--dimreg "headsep")) (fs (texit--dimreg "footskip")) (ihf (on "includeheadfoot")) (extra (+ (if (or ihf (on "includehead")) (+ hh hs) 0) (if (or ihf (on "includefoot")) fs 0)))
               (ph0 (- pw bind)) (scale (lambda (k) (let ((s (or (get k) (get "scale")))) (if s (string-to-number s) 0.7)))) ratio)
          (when (get "lines") (setq h (+ (texit-p "topskip" ) 0)) (setq h (+ (aref (texit-p "topskip") 0) (* (1- (string-to-number (get "lines"))) (aref (texit-p "baselineskip") 0)))))
          (setq ratio (lambda (s d1 d2) (if (and s (string-match "\\([0-9.]+\\):\\([0-9.]+\\)" s)) (let ((a (string-to-number (match-string 1 s))) (b (string-to-number (match-string 2 s)))) (/ (float a) (+ a b))) (/ (float d1) (+ d1 d2)))))
          ;; Horizontal.
          (cond ((and l r) (setq w (- ph0 l r))) ((and l w) (setq r (- ph0 l w))) ((and r w) (setq l (- ph0 r w)))
                ;; One margin given: the other follows from the ratio if there is one, else from the default width.
                (l (setq r (if hr (round (* l (- (/ 1.0 (funcall ratio hr 1 1)) 1))) (round (* .3 ph0 (if two .4 .5)))) w (- ph0 l r)))
                (r (setq l (if hr (round (/ r (- (/ 1.0 (funcall ratio hr 1 1)) 1))) (round (* .3 ph0 (if two .4 .5)))) w (- ph0 l r)))
                (t (unless w (setq w (round (* ph0 (funcall scale "hscale"))))) (setq l (round (* (- ph0 w) (funcall ratio hr (if two 2 1) (if two 3 1)))) r (- ph0 l w))))
          ;; Vertical.
          (cond ((and tp bt) (setq h (- ph tp bt extra))) ((and tp h) (setq bt (- ph tp h extra))) ((and bt h) (setq tp (- ph bt h extra)))
                (tp (setq bt (if vr (round (* tp (- (/ 1.0 (funcall ratio vr 2 3)) 1))) (round (* .12 ph))) h (- ph tp bt extra)))
                (bt (setq tp (if vr (round (/ bt (- (/ 1.0 (funcall ratio vr 2 3)) 1))) (round (* .12 ph))) h (- ph tp bt extra)))
                (t (unless h (setq h (- (round (* ph (funcall scale "vscale"))) extra))) (setq tp (round (* (- ph h extra) (if (on "centering") .5 (if (on "vcentering") .5 (funcall ratio vr 2 3))))))))
          (setd "textwidth" w) (setd "textheight" h) (setd "oddsidemargin" (- (+ l bind) one)) (setd "evensidemargin" (- (if two r l) one))
          (setd "topmargin" (- tp one (if (or ihf (on "includehead")) 0 (+ hh hs))))))
      (texit--unread (texit--cs "texit@aftergeometry")))))

;;;; Headers

(texit-defp "texit@fancyset" (_)
  (let* ((which (texit--arg-string)) (places (split-string (upcase (texit--arg-string)) "[ ,]+" t)) (toks (texit--read-arg)) (m (texit--make-macro toks)))
    (dolist (p (or places '("LCR")))
      (dolist (w (append which nil))
        (dolist (eo (or (cl-remove-if-not (lambda (c) (memq c '(?E ?O))) (append p nil)) '(?E ?O)))
          (dolist (lcr (or (cl-remove-if-not (lambda (c) (memq c '(?L ?C ?R))) (append p nil)) '(?L ?C ?R)))
            (texit--gset (texit--cs-index (format "f@ncy@%c%c%c" w eo lcr)) m)))))))

;;;; Lists

(defun texit--list-keys (env depth)
  "Settings made by \\setlist for ENV at DEPTH."
  (cl-loop for (where . keys) in (reverse (texit--u U-SETLIST))
           when (or (equal where "") (let ((w (split-string where "[ ,]+" t))) (and (or (member env w) (not (cl-some (lambda (x) (string-match-p "[a-z]" x)) w)))
                                                                                    (let ((nums (cl-remove-if-not (lambda (x) (string-match-p "\\`[0-9]+\\'" x)) w))) (or (null nums) (member (number-to-string depth) nums))))))
           append keys))
(texit-defp "texit@setlistx" (_)
  (let ((w (texit--arg-string)) (k (texit--keyvals (texit--read-arg)))) (texit--lset (texit$ U-SETLIST) (cons (cons w k) (texit--u U-SETLIST)))))

(texit-defp "texit@enumitem" (_)
  (let* ((env (texit--arg-string)) (toks (texit--read-arg)) (num (equal env "enumerate")) (depth (1+ (texit--internal (aref texit--eqtb (texit--cs-index (if num "@enumdepth" "@itemdepth"))))))
         (ctr (concat "enum" (nth (min 4 depth) '("" "i" "ii" "iii" "iv")))) (lab (if num (concat "label" ctr) (concat "labelitem" (nth (min 4 depth) '("" "i" "ii" "iii" "iv")))))
         (keys (append (texit--list-keys env depth) (texit--keyvals toks))) (hook "") (star nil) (label nil))
    (cl-flet ((add (fmt &rest a) (setq hook (concat hook (apply #'format fmt a)))))
      (dolist (k keys)
        (let ((n (car k)) (v (cdr k)))
          (pcase n
            ("label" (setq label (if num (replace-regexp-in-string "\\\\\\(arabic\\|alph\\|Alph\\|roman\\|Roman\\|fnsymbol\\) *\\*" (lambda (m) (format "\\%s{%s}" (string-trim (substring m 1 -1)) ctr)) v t t) v)))
            ("nosep" (add "\\topsep\\z@skip\\partopsep\\z@skip\\itemsep\\z@skip\\parsep\\z@skip ")) ("noitemsep" (add "\\itemsep\\z@skip\\parsep\\z@skip "))
            ((or "topsep" "partopsep" "itemsep" "parsep" "rightmargin" "labelsep" "labelwidth" "itemindent" "listparindent") (unless (equal v "*") (add "\\%s\\texit@calc{%s}\\relax " n v)))
            ("leftmargin" (if (string-match-p "\\*" v) (setq star t) (setq star nil) (add "\\leftmargin\\texit@calc{%s}\\relax " v)))
            ("start" (add "\\global\\c@%s\\numexpr%s-1\\relax " ctr v)) ("resume" (add "\\global\\c@%s\\csname texit@resume@%s\\endcsname\\relax " ctr ctr))
            ("before" (add "%s " v)) ("font" (if (equal env "description") (add "\\def\\makelabel##1{\\hspace\\labelsep\\normalfont%s ##1}" v) (add "\\let\\texit@mkl\\makelabel\\def\\makelabel##1{\\texit@mkl{%s ##1}}" v)))
            ("align" (when (equal v "left") (add "\\def\\makelabel##1{##1\\hfil}"))) ("wide" (add "\\leftmargin\\z@\\itemindent\\labelsep\\labelwidth\\z@\\advance\\itemindent\\parindent "))
            ((or "ref" "after" "style" "series" "resume*" "widest" "labelindent" "first" "topsep*" "left" "") (when (equal n "left") (add "\\leftmargin\\texit@calc{%s}\\advance\\leftmargin\\labelwidth\\advance\\leftmargin\\labelsep " (car (split-string v "\\.\\.")))))
            (_ (when (and num (equal v "true") (string-match "[aAiI1]" n))
                 ;; enumerate package: a sample label.
                 (setq label (replace-match (concat (cdr (assoc (match-string 0 n) '(("a" . "\\\\alph") ("A" . "\\\\Alph") ("i" . "\\\\roman") ("I" . "\\\\Roman") ("1" . "\\\\arabic")))) "{" ctr "}") t nil n)
                       star t))))))
      (when num (add "\\def\\texit@curlist{%s}" ctr))
      (when label
        (texit--defmacro lab label)
        (when num (texit--lset (texit--cs-index (concat "p@" ctr)) (texit--make-macro nil))
              (texit--defmacro (concat "the" ctr) (replace-regexp-in-string "\\`(\\(.*\\))\\'" "\\1" (replace-regexp-in-string "[.:]\\'" "" label)))))
      (when star
        (if num (add "\\begingroup\\c@%s%d \\settowidth\\@tempdima{\\%s}\\expandafter\\endgroup\\expandafter\\labelwidth\\the\\@tempdima\\leftmargin\\labelwidth\\advance\\leftmargin\\labelsep " ctr (if (and label (string-match-p "\\(alph\\|Alph\\)" label)) 13 8) lab)
          (add "\\settowidth\\labelwidth{\\%s}\\leftmargin\\labelwidth\\advance\\leftmargin\\labelsep " (if (equal env "description") "relax" lab)))))
    (texit--lset (texit--cs-index "texit@listhook") (texit--make-macro (texit--hash-toks (texit--at hook))))))

(defun texit--hash-toks (toks)
  "Turn doubled parameter characters in TOKS into what a macro body needs."
  toks)

;;;; Captions

(texit-defp "texit@captionkeys" (_)
  (dolist (k (texit--keyvals (texit--read-arg)))
    (let ((v (cdr k)))
      (texit--defmacro "texit@capon" "1")
      (texit--lset (texit--cs-index "@makecaption") (aref texit--eqtb (texit--cs-index "texit@capmake")))
      (cl-flet ((fonts (v) (mapconcat (lambda (f) (pcase (string-trim f) ("bf" "\\bfseries") ("it" "\\itshape") ("sl" "\\slshape") ("sc" "\\scshape") ("sf" "\\sffamily") ("rm" "\\rmfamily") ("tt" "\\ttfamily") ("md" "\\mdseries") ("up" "\\upshape") ("small" "\\small") ("footnotesize" "\\footnotesize") ("scriptsize" "\\scriptsize") ("normalsize" "\\normalsize") ("large" "\\large") ((pred (string-prefix-p "\\")) f)  (_ ""))) (split-string (string-trim v "{" "}") "[,+]" t) "")))
        (pcase (car k)
          ("font" (texit--defmacro "texit@capfont" (fonts v))) ("labelfont" (texit--defmacro "texit@caplabelfont" (fonts v))) ("textfont" nil)
          ("labelsep" (texit--defmacro "texit@capsep" (pcase v ("period" ". ") ("space" " ") ("quad" "\\quad ") ("newline" "\\par ") ("none" "") ("endash" " \\textendash\\ ") (_ ": "))))
          ("justification" (texit--defmacro "texit@capjust" (pcase v ("centering" "\\centering") ("raggedright" "\\raggedright") ("raggedleft" "\\raggedleft") (_ ""))))
          ("singlelinecheck" (texit--exec-toks (list (texit--cs (if (member v '("false" "off" "no" "0")) "texit@capsinglefalse" "texit@capsingletrue")))))
          ((or "skip" "aboveskip") (texit--exec-toks (texit--at (format "\\abovecaptionskip\\texit@calc{%s}\\relax" v)))) ("belowskip" (texit--exec-toks (texit--at (format "\\belowcaptionskip\\texit@calc{%s}\\relax" v)))))))))

;;;; Listings

(defconst texit--lst-modes '(("c++" . "c++") ("bash" . "sh") ("sh" . "sh") ("shell" . "sh") ("elisp" . "emacs-lisp") ("lisp" . "lisp") ("tex" . "latex") ("latex" . "latex") ("javascript" . "js") ("js" . "js") ("json" . "js") ("ocaml" . "tuareg") ("text" . "text") ("html" . "html") ("make" . "makefile") ("yaml" . "yaml") ("fortran" . "f90") ("matlab" . "octave") ("r" . "R") ("diff" . "diff") ("jsonnet" . "js"))
  "Major modes for languages whose mode has another name.")
(defun texit--fontify (lang code)
  "CODE of LANG propertized with `texit-face': keyword, comment, string and others."
  (let* ((l (downcase (replace-regexp-in-string "\\`\\[.*\\]" "" (string-trim lang)))) (mode (intern (concat (or (cdr (assoc l texit--lst-modes)) l) "-mode"))))
    (if (or (equal l "") (not (fboundp mode))) code
      (with-current-buffer (get-buffer-create (format " *texit-%s*" mode))
        (let ((inhibit-message t) (inhibit-modification-hooks t))
          (erase-buffer) (insert code)
          (unless (eq major-mode mode) (delay-mode-hooks (condition-case nil (funcall mode) (error nil))))
          (ignore-errors (font-lock-ensure))
          (let ((p (point-min)) (out (copy-sequence code)))
            (while (< p (point-max))
              (let* ((e (next-single-property-change p 'face nil (point-max))) (f (get-text-property p 'face)) (f (if (consp f) (car f) f))
                     (k (pcase f ((or 'font-lock-keyword-face 'sh-quoted-exec) 'keyword) ((or 'font-lock-comment-face 'font-lock-comment-delimiter-face) 'comment) ((or 'font-lock-string-face 'font-lock-doc-face) 'string)
                               ((or 'font-lock-function-name-face 'font-lock-function-call-face) 'function) ('font-lock-type-face 'type) ((or 'font-lock-builtin-face 'font-lock-preprocessor-face) 'builtin) ('font-lock-constant-face 'constant) ('font-lock-variable-name-face 'variable) ('font-lock-number-face 'number))))
                (when k (put-text-property (1- p) (1- e) 'texit-face k out))
                (setq p e)))
            out))))))
(defconst texit--minted-styles '((keyword "008000" t) (comment "3D7B7B" nil t) (string "BA2121") (function "0000FF") (type "B00040") (builtin "008000") (constant "880000") (number "666666") (variable "19177C")))
(defun texit--default-highlight (lang code)
  (let ((s (texit--fontify lang code)) (i 0) (minted (texit--macro-string "texit@lstminted")) (custom (lambda (n) (texit--macro-string (concat "texit@ls@" n)))))
    (while (< i (length s))
      (let* ((j (next-single-property-change i 'texit-face s (length s))) (k (get-text-property i 'texit-face s)))
        (when k
          (let ((c (funcall custom (symbol-name k))))
            (cond (c (put-text-property i j 'texit-style c s))
                  (minted (let ((m (cdr (assq k texit--minted-styles)))) (when m (put-text-property i j 'texit-style (format "\\color[HTML]{%s}%s%s" (car m) (if (nth 1 m) "\\bfseries" "") (if (nth 2 m) "\\itshape" "")) s))))
                  ((eq k 'keyword) (put-text-property i j 'texit-style "\\bfseries" s)) ((eq k 'comment) (put-text-property i j 'texit-style "\\itshape" s)))))
        (setq i j)))
    s))
(setq texit-highlight-function #'texit--default-highlight)

(texit-defp "texit@lstset" (_) (texit--lset (texit$ U-LSTSET) (append (texit--u U-LSTSET) (texit--keyvals (texit--read-arg)))))
(texit-defp "texit@lststyle" (_) (let ((n (texit--arg-string))) (texit--lset (texit--cs-index (concat "texit@lststyle@" n)) (texit--make-macro (texit--read-arg)))))
(texit-defp "texit@lstkeys" (_)
  (let* ((keys (append (texit--u U-LSTSET) (texit--keyvals (texit--read-arg)))) (code "") (frame nil) (bg nil) (num nil) (cap nil) (lab nil) (pos "t") (fv nil))
    (cl-labels ((add (fmt &rest a) (setq code (concat code (apply #'format fmt a))))
                (one (k)
                  (let ((v (cdr k)))
                    (pcase (car k)
                      ("style" (let ((m (aref texit--eqtb (texit--cs-index (concat "texit@lststyle@" v))))) (when m (mapc #'one (texit--keyvals (texit--body-toks (aref m 1)))))))
                      ("basicstyle" (add "\\def\\texit@lstbasic{%s}" v)) ((or "keywordstyle" "commentstyle" "stringstyle") (add "\\def\\texit@ls@%s{%s}" (substring (car k) 0 -5) (replace-regexp-in-string "\\`\\[[^]]*\\]" "" v)))
                      ("language" (add "\\def\\texit@lstlang{%s}" (replace-regexp-in-string "\\`\\[[^]]*\\]" "" v))) ("numbers" (setq num (not (equal v "none")))) ("linenos" (setq num (not (equal v "false")))) ("numberstyle" (add "\\def\\texit@lstnumstyle{%s}" v)) ("numbersep" (add "\\def\\texit@lstnumsep{%s}" v))
                      ("frame" (setq frame v)) ("backgroundcolor" (setq bg v)) ("bgcolor" (setq bg (format "\\color{%s}" v))) ("caption" (setq cap (replace-regexp-in-string "\\`\\[[^]]*\\]" "" v))) ("label" (setq lab v)) ("captionpos" (setq pos v)) ("firstnumber" (when (string-match-p "\\`[0-9]+\\'" v) (add "\\def\\texit@lstfirst{%s}" v)))
                      ("xleftmargin" (add "\\def\\texit@lstleft{%s}" v)) ("fontsize" (add "\\def\\texit@lstbasic{%s\\ttfamily}" v)) ("texit@minted" (add "\\def\\texit@lstminted{1}")) ("texit@fv" (setq fv t) (add "\\def\\texit@lstlang{}\\texit@fvlist") (mapc #'one (texit--keyvals (texit--macro-toks "texit@fvkeys"))))
                      ;; fvextra makes a paragraph of a line that it can break.
                      ("breaklines" (when fv (add "\\let\\texit@lststrut\\%s" (if (equal v "true") "strut" "relax"))))
                      ("commandchars" (add "\\def\\texit@lstcmd{%s}" v))))))
      (mapc #'one keys)
      (when num (add "\\let\\texit@lstnumber\\texit@%snumleft" (if fv "fv" "lst")))
      (when bg (add "\\def\\texit@lstbg{\\rlap{\\hskip-3pt{%s\\vrule\\@width\\dimexpr\\linewidth+6pt\\relax\\@height\\ht\\strutbox\\@depth\\dp\\strutbox}}}" bg))
      (when (and frame (not (member frame '("none" ""))))
        (let ((all (member frame '("single" "shadowbox" "trBL" "tblr" "tlrb" "trbl"))) (tb (or (member frame '("lines" "topline" "bottomline" "tb")))))
          (when (or all tb) (add "\\def\\texit@lstframetop{\\nointerlineskip\\hbox{\\hskip\\dimexpr\\@totalleftmargin-3.4pt\\relax\\vrule\\@width\\dimexpr\\linewidth+6.8pt\\relax\\@height.4pt}\\nointerlineskip\\kern3pt}\\def\\texit@lstframebot{\\nointerlineskip\\kern3pt\\hbox{\\hskip\\dimexpr\\@totalleftmargin-3.4pt\\relax\\vrule\\@width\\dimexpr\\linewidth+6.8pt\\relax\\@height.4pt}\\prevdepth3.4pt}"))
          (when (or all (member frame '("leftline" "l")))
            (add "\\def\\texit@lstside{\\rlap{\\hskip-3.4pt\\vrule\\@width.4pt\\@height\\ht\\strutbox\\@depth\\dp\\strutbox%s}}\\expandafter\\def\\expandafter\\texit@lstbg\\expandafter{\\texit@lstbg\\texit@lstside}" (if all "\\hskip\\dimexpr\\linewidth+6pt\\relax\\vrule\\@width.4pt" "")))))
      (when cap
        (let ((c (format "\\refstepcounter{lstlisting}%s\\addcontentsline{lol}{lstlisting}{\\numberline{\\thelstlisting}%s}{\\@makecaption{\\lstlistingname~\\thelstlisting}{%s}}" (if lab (format "\\label{%s}" lab) "") cap cap)))
          (if (string-search "b" pos) (add "\\def\\texit@lstcapbot{%s}" c) (add "\\def\\texit@lstcaptop{\\begingroup\\abovecaptionskip\\smallskipamount\\belowcaptionskip\\smallskipamount%s\\par\\endgroup}" c)))))
    (texit--insert-toks (texit--at code))))

;;;; Options and text that are read as they are

(defun texit--raw-group (close)
  "Read source text up to CLOSE, one of ] and }, that is not inside braces."
  (let ((p texit--pos) (d 0) (found nil))
    (while (and (not found) (< p texit--len))
      (let ((c (aref texit--src p)))
        (cond ((eq c ?\\) (setq p (1+ p)))
              ((and (= d 0) (eq c close)) (setq found t))
              ((eq c ?{) (setq d (1+ d))) ((eq c ?}) (setq d (1- d)))))
      (setq p (1+ p)))
    (when found (prog1 (concat (cl-subseq texit--src texit--pos (1- p))) (setq texit--pos p texit--rstate 1)))))

(texit-defp "texit@rawopt" (_)
  ;; \texit@rawopt{macro}: the macro with the [options] that come right after
  ;; it, or with none.  Does not look at what is verbatim.
  (let* ((beg texit--src-beg) (mac (texit--read-arg)) (o (if texit--toks (let ((o (texit--opt-arg))) (if (eq o 'none) nil o))
                                     (when (and (< texit--pos texit--len) (eq (aref texit--src texit--pos) ?\[))
                                       (setq texit--pos (1+ texit--pos)) (texit--tokenize (or (texit--raw-group ?\]) ""))))))
    (setq texit--src-beg beg)
    (texit--insert-toks (append mac (list (texit--tok 12 ?\[)) (list (texit--tok 1 ?{)) o (list (texit--tok 2 ?}) (texit--tok 12 ?\]))))))

(texit-defp "texit@Verb" (tok)
  ;; \texit@Verb[options] and then {text} or +text+
  (let* ((beg texit--src-beg) (o (texit--opt-arg)) (keys (append (texit--keyvals (texit--macro-toks "texit@fvkeys")) (unless (eq o 'none) (texit--keyvals (texit--strip-braces o)))))
         (cmd (texit--command-chars (or (cdr (assoc "commandchars" (reverse keys))) "none"))))
    (ignore tok)
    (setq texit--src-beg beg)
    (let ((text (cond (texit--toks (texit--read-arg))
                      ((and (< texit--pos texit--len) (eq (aref texit--src texit--pos) ?{))
                       (setq texit--pos (1+ texit--pos))
                       (let ((s (or (texit--raw-group ?}) ""))) (if cmd (texit--command-toks s cmd) (texit--verb-toks s))))
                      ((and cmd (< texit--pos texit--len) (cl-position (aref texit--src texit--pos) texit--src :start (1+ texit--pos)))
                       (let* ((b (1+ texit--pos)) (e (cl-position (aref texit--src texit--pos) texit--src :start b)))
                         (setq texit--pos (1+ e) texit--rstate 1)
                         (texit--command-toks (concat (cl-subseq texit--src b e)) cmd)))
                      (t 'verb))))
      (texit--insert-toks (if (eq text 'verb) (list (texit--cs "verb"))
                            (append (list (texit--cs "texit@Verbbox") (texit--tok 1 ?{)) text (list (texit--tok 2 ?}))))))))

;;;; Colored boxes

(defun texit--macro-toks (name)
  "The replacement text of parameterless macro NAME as tokens."
  (let ((m (aref texit--eqtb (texit--cs-index name)))) (and (vectorp m) (texit--body-toks (aref m 1)))))

(defun texit--strip-braces (toks)
  "TOKS without spaces around them and, if they are one group, its braces."
  (let ((sp (texit--tok 10 32)) (g (texit--groups toks)))
    (if (and g (null (cdr g)) (consp (car g))) (caar g)
      (while (eq (car toks) sp) (setq toks (cdr toks)))
      (setq toks (reverse toks)) (while (eq (car toks) sp) (setq toks (cdr toks)))
      (nreverse toks))))

(defun texit--groups (toks)
  "Split TOKS, without the spaces at top level: (CONTENTS) for a group, or a token."
  (let ((d 0) r cur)
    (dolist (tk toks)
      (let ((cat (if (< -1 tk (texit$ CS)) (ash tk -21) -1)))
        (cond ((and (= cat 1) (= (setq d (1+ d)) 1)) (setq cur nil))
              ((and (= cat 2) (= (setq d (1- d)) 0)) (push (list (nreverse cur)) r))
              ((> d 0) (push tk cur))
              ((= cat 10) nil)
              (t (push tk r)))))
    (nreverse r)))

(defun texit--tcb-keys (toks)
  "Parse the options TOKS of a tcolorbox into an alist from name to tokens."
  (let (r)
    (dolist (p (texit--split-toks toks ?,))
      (let* ((e (cl-position (texit--tok 12 ?=) p)) (k (string-trim (texit--toks-string (if e (take e p) p)))) (v (and e (nthcdr (1+ e) p))))
        (cond ((equal k ""))
              ((member k '("IfNoValueTF" "IfNoValueT" "IfNoValueF" "IfValueTF" "IfValueT" "IfValueF"))
               (let* ((g (mapcar (lambda (x) (if (consp x) (car x) (list x))) (texit--groups v))) (none (equal (car g) (list (texit--cs "NoValue"))))
                      (yes (if (string-prefix-p "IfNo" k) none (not none))))
                 (setq r (append (reverse (texit--tcb-keys (cond ((string-suffix-p "TF" k) (nth (if yes 1 2) g)) ((eq yes (string-suffix-p "T" k)) (nth 1 g))))) r))))
              (t (push (cons k (texit--strip-braces v)) r)))))
    (nreverse r)))

(defvar texit--tcb nil "Properties of the open tcolorboxes, innermost first.")
(texit-defp "texit@tcbstart" (_)
  ;; \texit@tcbstart{keys}: begins the box for the contents
  (let ((keys (append (texit--tcb-keys (texit--macro-toks "texit@tcbkeys")) (texit--tcb-keys (texit--read-arg)))) (frame "black!75!white") (back "black!5!white")
        (fore "black") (tfore "white") (font nil) (tfont nil) (title nil) (before "0.5\\baselineskip plus 2pt") (after "0.5\\baselineskip plus 2pt") (width "\\linewidth") (brk nil)
        (sep "1mm") (l "4mm") (r "4mm") (tp "2mm") (bt "2mm") (rl ".5mm") (rr ".5mm") (rt ".5mm") (rb ".5mm"))
    (dolist (k keys)
      (let ((v (texit--toks-string (cdr k))))
        (pcase (car k)
          ("colback" (setq back v)) ("colframe" (setq frame v)) ((or "colupper" "coltext") (setq fore v)) ("coltitle" (setq tfore v))
          ("fontupper" (setq font (cdr k))) ("fonttitle" (setq tfont (cdr k))) ("title" (setq title (cdr k))) ("notitle" (setq title nil)) ("width" (setq width v))
          ("breakable" (setq brk (not (equal v "false")))) ("unbreakable" (setq brk nil))
          ("boxsep" (setq sep v)) ("left" (setq l v)) ("right" (setq r v)) ("top" (setq tp v)) ("bottom" (setq bt v))
          ("leftrule" (setq rl v)) ("rightrule" (setq rr v)) ("toprule" (setq rt v)) ("bottomrule" (setq rb v)) ("boxrule" (setq rl v rr v rt v rb v))
          ("before skip" (setq before v)) ("after skip" (setq after v)) ((or "beforeafter skip" "beforeafter skip balanced") (setq before v after v)))))
    (cl-flet ((dim (s) (texit--eval-with (format "\\dimexpr %s\\relax" (if (string-match-p "\\`[-+.0-9 ]+\\'" s) (concat s "pt") s)) #'texit--scan-dimen))
              (col (s) (texit--color-literal (texit--color-expr s))))
      (let* ((w (dim width)) (sep (dim sep)) (rl (dim rl)) (rr (dim rr)) (in (- w rl rr (* 2 sep) (dim l) (dim r))))
        (push (list :width w :left (+ rl sep (dim l)) :top (+ sep (dim tp)) :bottom (+ sep (dim bt)) :rl rl :rr rr :rt (dim rt) :rb (dim rb) :sep sep
                    :frame (col frame) :back (col back) :title (and title t) :break brk :shift (texit--eval-with "\\@totalleftmargin" #'texit--scan-dimen))
              texit--tcb)
        (texit--insert-toks
         (append (texit--at (format "\\def\\texit@tcbbefore{\\glueexpr %s\\relax}\\def\\texit@tcbafter{\\glueexpr %s\\relax}\\texit@tcbbegin" before after))
                 (when title (append (texit--at (format "\\setbox\\texit@tcbtitle\\vbox\\bgroup\\texit@tcbinner{%dsp}\\color{%s}" in tfore)) tfont (list (texit--tok 1 ?{)) title (list (texit--tok 2 ?})) (texit--at "\\par\\egroup")))
                 (texit--at (format "\\setbox\\texit@tcbbox\\vbox\\bgroup\\texit@tcbinner{%dsp}\\color{%s}" in fore)) font (list (texit--cs "ignorespaces"))))))))

(defun texit--tcb-parts (list)
  "Split the vertical LIST where a page can end, between lines."
  (let (r cur)
    (dolist (n list)
      (if (and (vectorp n) (= (aref n 0) (texit$ N-PENALTY)) cur)
          (when (< (aref n 1) 10000) (push (nreverse cur) r) (setq cur nil))
        (push n cur)))
    (when cur (push (nreverse cur) r))
    (nreverse r)))

(texit-defp "texit@tcbship" (_)
  ;; Appends the finished box to the vertical list.  A box that can go over
  ;; pages becomes a pile of parts, each with its piece of the background.
  (let* ((p (pop texit--tcb)) (bi (+ (texit$ BOX) (texit--val (aref texit--eqtb (texit--cs-index "texit@tcbbox"))))) (ti (+ (texit$ BOX) (texit--val (aref texit--eqtb (texit--cs-index "texit@tcbtitle")))))
         (box (aref texit--eqtb bi)) (tb (and (plist-get p :title) (aref texit--eqtb ti))) (list (and box (aref box 5))) (stack nil) (first t)
         (parts (or (if (plist-get p :break) (texit--tcb-parts list) (list list)) (list nil))) (w (plist-get p :width)) (rl (plist-get p :rl)) (iw (- w rl (plist-get p :rr))))
    (when box
      (texit--rawset bi nil)
      (cl-flet ((paint (color x w h) (list (texit--whatsit 'color 'push color 0) (let ((b (texit--hpack (list (vector (texit$ N-RULE) w h 0))))) (aset b 4 x) b) (texit--whatsit 'color 'pop nil 0) (texit--kern-node (- h)))))
        (while parts
          (let* ((part (pop parts)) (open (reverse stack)) (_ (setq stack (texit--colors-at-end part stack)))
                 (c (texit--vpack (append open part (mapcar (lambda (_) (texit--whatsit 'color 'pop nil 0)) stack)) nil nil 0))
                 (head (if (and first tb) (+ (plist-get p :rt) (* 2 (plist-get p :sep)) (aref tb 2) (aref tb 3)) 0)) (rt (if first (plist-get p :rt) 0)) (rb (if parts 0 (plist-get p :rb)))
                 (y (+ head rt (if first (plist-get p :top) 0))) (h (+ y (aref c 2) (aref c 3) (if parts 0 (+ rb (plist-get p :bottom)))))
                 ;; So that no line shows between two parts.
                 (more (if parts 13107 0)) b)
            (aset c 4 (plist-get p :left))
            (setq b (texit--vpack (append (paint (plist-get p :frame) 0 w (+ h more)) (list (texit--kern-node (+ head rt)))
                                          (paint (plist-get p :back) rl iw (- (+ h more) head rt rb)) (list (texit--kern-node (- (+ head rt))))
                                          (when (and first tb) (let ((tb (copy-sequence tb)) (dy (+ (plist-get p :rt) (plist-get p :sep)))) (aset tb 4 (plist-get p :left))
                                                                 (list (texit--kern-node dy) tb (texit--kern-node (- (+ dy (aref tb 2) (aref tb 3)))))))
                                          (list (texit--kern-node y) c))
                                  h nil))
            (aset b 1 w) (aset b 3 0) (aset b 4 (plist-get p :shift))
            (setq texit--prev-depth texit--ignore-depth)
            (texit--append-to-vlist b)
            (when parts (texit--tail-append (texit--penalty-node 0)))
            (setq first nil)))))))

(texit-defp "texit@inputverb" (_)
  (let* ((n (texit--arg-string)) (pre (texit--toks-string (texit--read-arg))) (post (texit--toks-string (texit--read-arg))) (f (texit--find-file n '("" ".tex"))))
    (if f (texit--open-source (concat pre "\n" (texit--file-string f) (if (string-suffix-p "\n" (texit--file-string f)) "" "\n") post "\n") n)
      (texit--error "File `%s' not found" n))))

;;;; References

(defun texit--cref-name (type cap plural)
  (let* ((k (format "texit@cr%s%s@%s" (if plural "p" "") (if cap "C" "") type)) (s (texit--macro-string k)))
    (cond (s s) (cap (let ((s (texit--macro-string (format "texit@cr%s@%s" (if plural "p" "") type)))) (if s (concat (upcase (substring s 0 1)) (substring s 1)) (capitalize type))))
          (t (concat type (if plural "s" ""))))))
(texit-defp "texit@crefs" (_)
  (let* ((cap (equal (texit--arg-string) "C")) (keys (split-string (texit--arg-string) "," t "\\s-*")) groups)
    (dolist (k keys) (let* ((e (texit--lookup-label k 3)) (ty (or (nth 3 e) "??")) (g (assoc ty groups))) (if g (setcdr g (append (cdr g) (list k))) (setq groups (append groups (list (list ty k)))))))
    (texit--insert "%s" (mapconcat (lambda (g)
                                     (let* ((refs (mapcar (lambda (k) (if (equal (car g) "equation") (format "(\\ref{%s})" k) (format "\\ref{%s}" k))) (cdr g))) (n (length refs)))
                                       (format "%s~%s" (texit--cref-name (car g) cap (> n 1)) (cond ((= n 1) (car refs)) ((= n 2) (concat (car refs) " and~" (cadr refs))) (t (concat (mapconcat #'identity (butlast refs) ", ") " and~" (car (last refs))))))))
                                   groups " and "))))
(texit-defp "texit@crefn" (_) (let ((cap (equal (texit--arg-string) "C"))) (texit--insert "%s" (texit--cref-name (or (nth 3 (texit--lookup-label (texit--arg-string) 3)) "") cap nil))))

(texit-defp "texit@natcite" (_)
  (let* ((kind (aref (texit--arg-string) 0)) (pre (texit--toks-string (texit--read-arg))) (post (texit--toks-string (texit--read-arg))) (keys (split-string (texit--arg-string) "," t "\\s-*")) (num (eq (aref texit--eqtb (texit--cs-index "iftexit@nbnum")) (texit--iftrue)))
         (o (or (texit--macro-string "texit@nbo") "(")) (c (or (texit--macro-string "texit@nbc") ")")) items)
    (dolist (k keys)
      (cl-pushnew k texit--citations :test #'equal)
      (let* ((e (texit--lookup-label (concat "bib@" k))) (v (and e (let ((x (nth 0 e))) (if (stringp x) x (texit--toks-string x))))) (m (and v (string-match "\\`\\(.*?\\) *(\\([^()]*\\))\\(.*\\)\\'" v))) (au (if m (match-string 1 v) (or v "??"))) (yr (if m (match-string 2 v) (or v "??"))) (link (lambda (s) (format "\\texit@reflink{label:bib@%s}{%s}" k s))))
        (unless e (cl-pushnew (concat "bib@" k) texit--undefined-refs :test #'equal))
        (push (pcase kind (?t (if m (format "%s %s%s%s%s%s" (funcall link au) o (if (equal pre "") "" (concat pre " ")) yr (if (or (equal post "") (not (eq k (car (last keys))))) "" (concat ", " post)) c) (format "%s%s%s" o (funcall link au) c))) (?u au) (?y yr) (_ (if (and m (not num)) (funcall link (format "%s, %s" au yr)) (funcall link yr)))) items)))
    (setq items (mapconcat #'identity (nreverse items) (concat (or (texit--macro-string "texit@nbsep") ";") " ")))
    (texit--insert "%s" (if (eq kind ?p) (format "%s%s%s%s%s" o (if (equal pre "") "" (concat pre " ")) items (if (equal post "") "" (concat ", " post)) c) items))))

(texit-defp "texit@hypersetup" (_)
  (dolist (k (texit--keyvals (texit--read-arg)))
    (pcase (car k)
      ("colorlinks" (texit--exec-toks (list (texit--cs (if (equal (cdr k) "false") "texit@hycolorfalse" "texit@hycolortrue")))))
      ("allcolors" (dolist (n '("link" "cite" "url")) (texit--defmacro (format "texit@hy@%scolor" n) (cdr k) t)) (texit--exec-toks (list (texit--cs "texit@hycolortrue"))))
      ((or "linkcolor" "citecolor" "urlcolor") (texit--defmacro (concat "texit@hy@" (car k)) (cdr k) t))
      ((or "pdftitle" "pdfauthor") (texit--defmacro (concat "texit@" (car k)) (cdr k) t)) ("hidelinks" (texit--exec-toks (list (texit--cs "texit@hycolorfalse")))))))

(texit-defp "texit@urltext" (_)
  (let ((s (texit--toks-string (texit--read-arg))) r)
    (dolist (c (append s nil))
      (push (texit--tok 12 c) r)
      (when (memq c '(?/ ?. ?- ?_ ?? ?& ?= ?: ?# ?% ?+ ?, ?\;)) (push (texit--cs "allowbreak") r)))
    (texit--insert-toks (nreverse r))))

;;;; Decorations

(texit-defp "texit@underline" (tok)
  (texit--hcmd tok
    (let* ((y (texit--eval-dimen (texit--toks-string (texit--read-arg)))) (list (texit--run-toks (texit--read-arg) (texit$ HMODE) t)) (th 26214) seg)
      (cl-flet ((flush () (when seg (let* ((l (nreverse seg)) (w (texit--list-width l))) (setq seg nil)
                                         (texit--tail-append (texit--hpack (append l (list (texit--kern-node (- w)) (vector (texit$ N-RULE) w (+ y th) (- y))))))))))
        (dolist (n list)
          (if (and (vectorp n) (= (aref n 0) 10)) (progn (flush) (texit--tail-append (vector (texit$ N-GLUE) (aref n 1) 'leaders (vector (texit$ N-RULE) 0 (+ y th) (- y)))))
            (push n seg)))
        (flush)))))

(texit-defp "texit@cancelbox" (_)
  (let* ((k (texit--arg-string)) (b (texit--eq BOX 0)))
    (when b
      (let ((w (/ (aref b 1) 65781.76)) (h (/ (aref b 2) 65781.76)) (d (/ (aref b 3) 65781.76)))
        (texit--append-box (texit--hpack (list (texit--whatsit 'literal (concat "q .4 w " (if (member k '("/" "x")) (format "0 %.3f m %.3f %.3f l S " (- d) w h) "") (if (member k '("b" "x")) (format "0 %.3f m %.3f %.3f l S " h w (- d)) "") "Q") 'origin) b)))))))

(texit-defx "texit@mdots" (_)
  (let* ((tk (texit--next-plain)) (m (if (< tk 0) nil (texit--meaning tk))) (name (and (>= tk (texit$ CS)) (texit--cs-name tk))) (code (cond ((null m) 0) ((vectorp m) 0) ((= (ash m -26) 4) (texit--val m)) ((and (= (ash m -26) 0) (memq (ash m -21) '(11 12)) (< (logand m (texit$ CHMASK)) 256)) (texit--eq MATHCODE (logand m (texit$ CHMASK)))) (t 0))))
    (when (>= tk 0) (texit--unread tk))
    (texit--unread (texit--cs (cond ((memq (logand 7 (ash code -12)) '(1 2 3)) "cdots") ((member name '("int" "sum" "prod" "to" "leq" "geq" "neq" "le" "ge" "ne" "iff" "implies" "cdot" "times" "oint" "iint")) "cdots") (t "ldots"))))))
(texit-defp "texit@binrel" (_)
  (let* ((a (texit--read-arg)) (b (texit--read-arg)) (tk (car a)) (m (and tk (texit--meaning tk))) (code (cond ((or (null m) (vectorp m)) (if (and tk (>= tk (texit$ CS)) (member (texit--cs-name tk) '("longrightarrow" "Longrightarrow" "mapsto" "neq" "cong" "longleftarrow"))) #x3000 0)) ((= (ash m -26) 4) (texit--val m)) ((and (= (ash m -26) 0) (< (logand m (texit$ CHMASK)) 256)) (texit--eq MATHCODE (logand m (texit$ CHMASK)))) (t 0))))
    (texit--insert-toks (append (pcase (logand 7 (ash code -12)) (2 (list (texit--cs "mathbin"))) (3 (list (texit--cs "mathrel"))) (_ nil)) (texit--braced b)))))

;;;; Numbers and units

(texit-defp "texit@number" (_)
  (let ((s (replace-regexp-in-string "[ {}]" "" (texit--toks-string (texit--expand-list (texit--read-arg))))))
    (cl-flet ((group (d rev) (if (< (length d) 5) d (let (r) (if rev (while (> (length d) 3) (setq r (cons (substring d -3) r) d (substring d 0 -3))) (while (> (length d) 3) (setq r (append r (list (substring d 0 3))) d (substring d 3))))
                                                       (mapconcat #'identity (if rev (cons d r) (append r (list d))) "\\,")))))
      (setq s (replace-regexp-in-string "[0-9]*\\.?[0-9]+\\(?:[eEdD][-+]?[0-9]+\\)?\\|[0-9]+\\.?"
                                        (lambda (m) (string-match "\\`\\([0-9]*\\)\\(?:\\.\\([0-9]*\\)\\)?\\(?:[eEdD]\\([-+]?[0-9]+\\)\\)?\\'" m)
                                          (let ((i (match-string 1 m)) (f (match-string 2 m)) (e (match-string 3 m)))
                                            (concat (group (if (equal i "") "0" i) t) (if (and f (not (equal f ""))) (concat "." (group f nil)) "") (if e (format "\\times10^{%d}" (string-to-number e)) ""))))
                                        s t t))
      (setq s (replace-regexp-in-string "\\+-\\|+/-" "\\pm " s t t))
      (texit--insert "%s" s))))
(defconst texit--si-units
  (let ((h (make-hash-table :test #'equal)))
    (cl-loop for (n s) on '("metre" "m" "meter" "m" "gram" "g" "second" "s" "ampere" "A" "kelvin" "K" "mole" "mol" "candela" "cd" "hertz" "Hz" "newton" "N" "pascal" "Pa" "joule" "J" "watt" "W" "coulomb" "C" "volt" "V" "farad" "F" "ohm" "\\Omega" "siemens" "S" "weber" "Wb" "tesla" "T" "henry" "H" "lumen" "lm" "lux" "lx" "becquerel" "Bq" "gray" "Gy" "sievert" "Sv" "radian" "rad" "steradian" "sr" "minute" "min" "hour" "h" "day" "d" "litre" "L" "liter" "L" "tonne" "t" "electronvolt" "eV" "bar" "bar" "percent" "\\%" "bit" "bit" "byte" "B" "decibel" "dB" "bel" "B" "degreeCelsius" "{}^\\circ C" "celsius" "{}^\\circ C" "degree" "{}^\\circ" "arcminute" "{}'" "arcsecond" "{}''" "angstrom" "\\mbox{\\AA}" "hectare" "ha" "dalton" "Da" "barn" "b" "clight" "c" "parsec" "pc" "neper" "Np" "astronomicalunit" "au" "m" "m" "s" "s" "g" "g" "A" "A" "K" "K" "mol" "mol" "cd" "cd" "N" "N" "J" "J" "W" "W" "V" "V" "Pa" "Pa" "C" "C" "F" "F" "kN" "kN" "kJ" "kJ" "kW" "kW" "MW" "MW" "mA" "mA" "mV" "mV" "kV" "kV" "kPa" "kPa" "MPa" "MPa" "bar" "bar" "eV" "eV" "meV" "meV" "mol" "mol" "kmol" "kmol" "mmol" "mmol" "mg" "mg" "ug" "\\mu g" "ps" "ps" "fs" "fs" "pm" "pm" "dm" "dm" "l" "l" "L" "L" "ml" "ml" "mL" "mL" "kg" "kg" "km" "km" "cm" "cm" "mm" "mm" "um" "\\mu m" "nm" "nm" "ms" "ms" "us" "\\mu s" "ns" "ns" "GeV" "GeV" "MeV" "MeV" "keV" "keV" "TeV" "TeV" "eV" "eV" "GHz" "GHz" "MHz" "MHz" "kHz" "kHz" "Hz" "Hz") by #'cddr do (puthash n s h)) h))
(defconst texit--si-prefixes '(("yocto" . "y") ("zepto" . "z") ("atto" . "a") ("femto" . "f") ("pico" . "p") ("nano" . "n") ("micro" . "\\mu ") ("milli" . "m") ("centi" . "c") ("deci" . "d") ("deca" . "da") ("hecto" . "h") ("kilo" . "k") ("mega" . "M") ("giga" . "G") ("tera" . "T") ("peta" . "P") ("exa" . "E") ("kibi" . "Ki") ("mebi" . "Mi") ("gibi" . "Gi") ("tebi" . "Ti")))
(texit-defp "texit@unit" (_)
  (let ((toks (texit--read-arg)) (out nil) (pre "") (per nil) (pow nil))
    (cl-labels ((emit (s) (push (cons (concat pre s) (cond (per (if pow (- pow) -1)) (pow pow) (t 1))) out) (setq pre "" per nil pow nil)) (arg () (let ((texit--toks (append toks (list -5)))) (prog1 (texit--read-arg) (setq toks (remq -5 texit--toks))))))
      (while toks
        (let* ((tk (pop toks)) (n (and (>= tk (texit$ CS)) (texit--cs-name tk))) (x nil))
          (cond
           ((null n)
            (let ((c (logand tk (texit$ CHMASK))))
              (cond ((= c 32)) ((memq c '(?. ?~)) (push (cons 'raw "\\,") out)) ((= c ?^) (let ((a (arg))) (when out (push (cons 'raw (format "^{%s}" (texit--toks-string a))) out)))) (t (push (cons 'raw (texit--toks-string (list tk))) out)))))
           ((setq x (cdr (assoc n texit--si-prefixes))) (setq pre x)) ((equal n "per") (setq per t)) ((equal n "square") (setq pow 2)) ((equal n "cubic") (setq pow 3)) ((equal n "squared") (when out (setcdr (car out) (* 2 (cdar out))))) ((equal n "cubed") (when out (setcdr (car out) (* 3 (cdar out)))))
           ((member n '("tothe" "raiseto")) (let ((a (string-to-number (texit--plain-string (arg))))) (when out (setcdr (car out) (* a (cdar out)))))) ((setq x (gethash n texit--si-units)) (emit x)) (t (emit (concat "\\" n " "))))))
      (setq out (nreverse out))
      (texit--insert "\\mathrm{%s}" (let ((first t)) (mapconcat (lambda (u) (prog1 (if (eq (car u) 'raw) (cdr u) (concat (if first "" "\\,") (car u) (if (= (cdr u) 1) "" (format "^{%d}" (cdr u))))) (setq first nil))) out ""))))))

;;;; Conditions of the ifthen package

(texit-defif "texit@iftest" ()
  (let ((toks (texit--read-arg)))
    (cl-labels ((pk () (while (eq (car toks) (texit--tok 10 32)) (pop toks)) (and toks (>= (car toks) (texit$ CS)) (texit--cs-name (car toks)))) (arg () (let ((texit--toks (append toks (list -5)))) (prog1 (texit--read-arg) (setq toks (remq -5 texit--toks))))) (str (l) (texit--toks-string (texit--expand-list l)))
                (disj () (let ((v (conj))) (while (member (pk) '("OR" "or")) (pop toks) (let ((w (conj))) (setq v (or v w)))) v)) (conj () (let ((v (prim))) (while (member (pk) '("AND" "and")) (pop toks) (let ((w (prim))) (setq v (and v w)))) v))
                (prim () (pcase (pk) ((or "NOT" "not") (pop toks) (not (prim))) ("(" (pop toks) (prog1 (disj) (when (equal (pk) ")") (pop toks)))) ("equal" (pop toks) (let ((a (str (arg))) (b (str (arg)))) (equal a b))) ("isodd" (pop toks) (cl-oddp (texit--eval-with (str (arg)) #'texit--scan-int))) ("isundefined" (pop toks) (null (texit--meaning (car (arg))))) ("boolean" (pop toks) (eq (aref texit--eqtb (texit--cs-index (concat "if" (str (arg))))) (texit--iftrue)))
                           ("lengthtest" (pop toks) (rel (arg) #'texit--scan-dimen)) (_ (let (l) (while (and toks (not (member (pk) '("AND" "OR" "and" "or" ")")))) (push (pop toks) l)) (rel (nreverse l) #'texit--scan-int)))))
                (rel (l fn) (let* ((s (str l)) (i (string-match "[<>=]" s))) (and i (let ((a (texit--eval-with (substring s 0 i) fn)) (b (texit--eval-with (substring s (1+ i)) fn))) (pcase (aref s i) (?< (< a b)) (?> (> a b)) (_ (= a b))))))))
      (disj))))

(texit-defp "texit@append" (_)
  (let* ((i (texit--scan-definable)) (x (texit--read-arg)) (m (aref texit--eqtb i))) (texit--lset i (if (vectorp m) (texit--with m 1 (texit--make-body (append (texit--body-params (aref m 1)) x))) (texit--make-macro x)))))
(texit-defp "texit@prepend" (_)
  (let* ((i (texit--scan-definable)) (x (texit--read-arg)) (m (aref texit--eqtb i))) (texit--lset i (if (vectorp m) (texit--with m 1 (append (aref m 1) (list x))) (texit--make-macro x)))))
(defun texit--body-params (body) "Tokens of BODY, which must have no parameters." (texit--body-toks body))

(texit-defp "texit@ding" (_) (let ((n (string-to-number (texit--arg-string)))) (texit--insert "\\texit@uchar{%d}" (if (<= 172 n 181) (+ #x2460 (- n 172)) (+ #x2701 (- n 33))))))

(defconst texit--lipsum
  ["Lorem ipsum dolor sit amet, consectetuer adipiscing elit. Ut purus elit, vestibulum ut, placerat ac, adipiscing vitae, felis. Curabitur dictum gravida mauris. Nam arcu libero, nonummy eget, consectetuer id, vulputate a, magna. Donec vehicula augue eu neque. Pellentesque habitant morbi tristique senectus et netus et malesuada fames ac turpis egestas. Mauris ut leo. Cras viverra metus rhoncus sem. Nulla et lectus vestibulum urna fringilla ultrices. Phasellus eu tellus sit amet tortor gravida placerat. Integer sapien est, iaculis in, pretium quis, viverra ac, nunc. Praesent eget sem vel leo ultrices bibendum. Aenean faucibus. Morbi dolor nulla, malesuada eu, pulvinar at, mollis ac, nulla. Curabitur auctor semper nulla. Donec varius orci eget risus. Duis nibh mi, congue eu, accumsan eleifend, sagittis quis, diam. Duis eget orci sit amet orci dignissim rutrum."
   "Nam dui ligula, fringilla a, euismod sodales, sollicitudin vel, wisi. Morbi auctor lorem non justo. Nam lacus libero, pretium at, lobortis vitae, ultricies et, tellus. Donec aliquet, tortor sed accumsan bibendum, erat ligula aliquet magna, vitae ornare odio metus a mi. Morbi ac orci et nisl hendrerit mollis. Suspendisse ut massa. Cras nec ante. Pellentesque a nulla. Cum sociis natoque penatibus et magnis dis parturient montes, nascetur ridiculus mus. Aliquam tincidunt urna. Nulla ullamcorper vestibulum turpis. Pellentesque cursus luctus mauris."
   "Nulla malesuada porttitor diam. Donec felis erat, congue non, volutpat at, tincidunt tristique, libero. Vivamus viverra fermentum felis. Donec nonummy pellentesque ante. Phasellus adipiscing semper elit. Proin fermentum massa ac quam. Sed diam turpis, molestie vitae, placerat a, molestie nec, leo. Maecenas lacinia. Nam ipsum ligula, eleifend at, accumsan nec, suscipit a, ipsum. Morbi blandit ligula feugiat magna. Nunc eleifend consequat lorem. Sed lacinia nulla vitae enim. Pellentesque tincidunt purus vel magna. Integer non enim. Praesent euismod nunc eu purus. Donec bibendum quam in tellus. Nullam cursus pulvinar lectus. Donec et mi. Nam vulputate metus eu enim. Vestibulum pellentesque felis eu massa."])
(texit-defp "texit@lipsum" (_)
  (let* ((s (texit--arg-string)) (a (max 1 (string-to-number s))) (b (if (string-match "-\\([0-9]+\\)" s) (string-to-number (match-string 1 s)) a)))
    (texit--insert "%s" (cl-loop for i from a to b concat (concat (aref texit--lipsum (% (1- i) (length texit--lipsum))) "\\par ")))))

(provide 'texit-packages)
;;; texit-packages.el ends here
