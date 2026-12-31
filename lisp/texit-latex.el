;;; texit-latex.el --- LaTeX support written in Lisp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The parts of a LaTeX kernel that are better written in Lisp than in TeX:
;; font selection, declaration of math symbols, colours, table preambles,
;; graphics, cross references and Unicode input.  The rest of the kernel is in
;; tex/texit-kernel.tex and tex/texit-packages.tex.

;;; Code:

(require 'texit-svg)
(require 'texit-symbols)

;; Slots of eqtb used by this file.
(texit-defconsts
 U-T1 26520 U-SYMFONTS 26521 U-MATHSIZE 26522 U-SHAPES 26523 U-ENC 26524 U-FAMILY 26525
 U-SERIES 26526 U-SHAPE 26527 U-SIZE 26528 U-BSKIP 26529 U-VERSION 26530 U-UNICODE 26531
 U-PKGS 26532 U-LINESTRETCH 26533 U-MATHSIZES 26534 U-ALPHABETS 26535 U-COLOR 26536
 U-LABELTYPE 26537 U-EXSCALE 26538 U-CRNAMES 26539 U-BIBSTYLE 26540)

(defmacro texit--u (slot) `(aref texit--eqtb (texit$ ,slot)))

(defun texit--arg-string (&optional raw)
  "Read a braced argument as a string, expanded unless RAW."
  (let ((a (texit--read-arg)))
    (string-trim (texit--plain-string (if raw a (texit--expand-list a))))))

(defun texit--protected-expand (toks)
  "Expand TOKS as \\protected@edef does."
  (let* ((i (texit--cs-index "protect")) (old (aref texit--eqtb i)))
    (texit--rawset i (gethash "noexpand" texit--prim-ids))
    (prog1 (texit--expand-list toks) (texit--rawset i old))))

(defun texit--opt-arg ()
  "Read an optional [..] argument; return its token list or `none'."
  (let ((tk (texit--next-plain)))
    (while (= tk (texit--tok 10 32)) (setq tk (texit--next-plain)))
    (if (= tk (texit--tok 12 ?\[))
        (texit--read-delimited (list (texit--tok 12 ?\])) nil)
      (when (>= tk 0) (texit--unread tk))
      'none)))

(defun texit--opt-string (&optional default)
  (let ((o (texit--opt-arg)))
    (if (eq o 'none) default (string-trim (texit--plain-string (texit--expand-list o))))))

(defun texit--star-p ()
  "Skip a * if it is next."
  (let ((tk (texit--next-plain)))
    (if (= tk (texit--tok 12 ?*)) t (when (>= tk 0) (texit--unread tk)) nil)))

(defun texit--eval-with (str fn)
  "Tokenize STR and call FN to scan it."
  (let ((saved texit--toks) v)
    (setq texit--toks (append (texit--tokenize-at str) (list (texit--cs* "relax") (texit--cs* "texit@endrun"))))
    (setq v (funcall fn))
    (setq texit--toks saved)
    v))

(defun texit--tokenize-at (str)
  "Tokenize STR with @ as a letter."
  (let ((i (+ (texit$ CATCODE) ?@)))
    (let ((old (aref texit--eqtb i)))
      (aset texit--eqtb i 11)
      (prog1 (texit--tokenize str) (aset texit--eqtb i old)))))

(defun texit--eval-dimen (str)
  "Evaluate STR as a dimension, in sp."
  (texit--eval-with (if (string-match-p "\\`[-+.0-9 ]*\\'" str) (concat str "bp") str) #'texit--scan-dimen))

(defun texit--exec (str)
  "Execute the TeX code STR now, in the current mode."
  (setq texit--toks (append (texit--tokenize-at str) texit--toks)))

(defun texit--defmacro (name str &optional global)
  "Define control sequence NAME as the parameterless macro with text STR."
  (let ((i (texit--cs-index name)) (m (texit--make-macro (if (string-search "\\" str) (texit--tokenize-at str) (texit--str-toks str)))))
    (if global (texit--gset i m) (texit--lset i m))))

(defun texit--dimreg (name)
  "Value of the dimension or glue register called NAME."
  (let ((m (aref texit--eqtb (texit--cs-index name))))
    (cond ((null m) 0)
          ((integerp m) (let ((v (texit--internal m))) (if (vectorp v) (aref v 0) (or v 0))))
          (t 0))))

;;;; Font selection

(defun texit--gen-size (pt)
  "File name suffix of the EC font for size PT (points, float)."
  (let ((sizes '((5 . "0500") (6 . "0600") (7 . "0700") (8 . "0800") (9 . "0900") (10 . "1000")
                 (10.95 . "1095") (12 . "1200") (14.4 . "1440") (17.28 . "1728") (20.74 . "2074")
                 (24.88 . "2488")))
        best)
    (dolist (s sizes) (when (or (null best) (< (abs (- (car s) pt)) (abs (- (car best) pt)))) (setq best s)))
    (cdr best)))

(defun texit--cm-name (family series shape pt)
  "Return the Computer Modern TFM name for these attributes at size PT."
  (let* ((bold (string-match-p "\\`[bs]" series))
         (pick (lambda (al) (let (r) (dolist (e al) (when (>= (+ pt 0.01) (car e)) (setq r (cdr e)))) (or r (cdar al)))))
         (gen (lambda (base sizes) (concat base (number-to-string (funcall pick (mapcar (lambda (s) (cons s s)) sizes)))))))
    (pcase family
      ((or "cmr" "lmr" "cmor")
       (cond
        (bold (pcase shape
                ((or "it" "scit") "cmbxti10") ("sl" "cmbxsl10")
                (_ (funcall gen "cmbx" '(5 6 7 8 9 10 12)))))
        (t (pcase shape
             ("it" (funcall gen "cmti" '(7 8 9 10 12)))
             ("sl" (funcall gen "cmsl" '(8 9 10 12)))
             ("sc" "cmcsc10") ("ui" "cmu10")
             (_ (if (>= pt 16.9) "cmr17" (funcall gen "cmr" '(5 6 7 8 9 10 12))))))))
      ((or "cmss" "lmss")
       (cond (bold (if (string-match-p "\\`sbc" series) "cmssdc10" "cmssbx10"))
             ((member shape '("it" "sl")) (funcall gen "cmssi" '(8 9 10 12 17)))
             (t (funcall gen "cmss" '(8 9 10 12 17)))))
      ((or "cmtt" "lmtt")
       (pcase shape
         ("it" "cmitt10") ("sl" "cmsltt10") ("sc" (if (texit--read-tfm "cmtcsc10") "cmtcsc10" "cmtt10"))
         (_ (funcall gen "cmtt" '(8 9 10 12)))))
      ((or "cmm" "lmm") (if bold (funcall gen "cmmib" '(5 6 7 8 9 10)) (funcall gen "cmmi" '(5 6 7 8 9 10 12))))
      ((or "cmsy" "lmsy") (funcall gen (if bold "cmbsy" "cmsy") '(5 6 7 8 9 10)))
      ((or "cmex" "lmex") "cmex10")
      ("msa" (if (< pt 5.9) "msam5" (if (< pt 7.9) "msam7" "msam10")))
      ("msb" (if (< pt 5.9) "msbm5" (if (< pt 7.9) "msbm7" "msbm10")))
      ("euf" (let ((b (if bold "eufb" "eufm"))) (concat b (if (< pt 5.9) "5" (if (< pt 7.9) "7" "10")))))
      ("eus" (let ((b (if bold "eusb" "eusm"))) (concat b (if (< pt 5.9) "5" (if (< pt 7.9) "7" "10")))))
      ("rsfs" (if (< pt 5.9) "rsfs5" (if (< pt 7.9) "rsfs7" "rsfs10")))
      ("lasy" (if bold "lasyb10" (funcall gen "lasy" '(5 6 7 8 9 10))))
      ("cmdh" "cmdunh10") ("cmfib" "cmfib8") ("cmfr" "cmff10"))))

(defun texit--ec-name (family series shape pt)
  "EC (T1 encoded) font name, or nil."
  (let* ((bold (string-match-p "\\`[bs]" series))
         (stem (pcase family
                 ("cmr" (pcase shape ("it" (if bold "ecbi" "ecti")) ("sl" (if bold "ecbl" "ecsl"))
                          ("sc" (if bold "ecxc" "eccc")) (_ (if bold "ecbx" "ecrm"))))
                 ("cmss" (pcase shape ((or "it" "sl") (if bold "ecso" "ecsi")) (_ (if bold "ecsx" "ecss"))))
                 ("cmtt" (pcase shape ("it" "ecit") ("sl" "ecst") ("sc" "ectc") (_ "ectt"))))))
    (and stem
         (concat stem (texit--gen-size (if (member stem '("ectt" "ecit" "ecst" "ectc")) (max pt 8) pt))))))

(defvar texit--ec-available 'unknown)
(defun texit--ec-available-p ()
  "Non-nil if T1 encoded EC fonts with outlines can be used."
  (when (eq texit--ec-available 'unknown)
    (setq texit--ec-available
          (and (texit--font-file "ecrm1000" ".tfm") (texit--map-entry "ecrm1000")
               (texit--find-in-trees "sfrm1000.pfb") t)))
  texit--ec-available)

(defun texit--parse-size-function (spec pt)
  "Find the font for size PT in NFSS size SPEC.
Return (NAME . SCALE), (sub . \"family/series/shape\") or nil."
  (let ((i 0) (r nil))
    (while (and (null r) (string-match "\\(\\(?:<[^>]*>\\s-*\\)+\\)\\([^<]*\\)" spec i))
      (let ((ranges (match-string 1 spec)) (fn (string-trim (match-string 2 spec))) (j 0) (hit nil))
        (setq i (match-end 0))
        (while (string-match "<\\([^>]*\\)>" ranges j)
          (let ((x (match-string 1 ranges)))
            (setq j (match-end 0))
            (when (cond ((string-match "\\`\\([.0-9]*\\)-\\([.0-9]*\\)\\'" x)
                         (let ((lo (match-string 1 x)) (hi (match-string 2 x)))
                           (and (or (equal lo "") (>= (+ pt 0.001) (string-to-number lo)))
                                (or (equal hi "") (< (+ pt 0.001) (string-to-number hi))))))
                        (t (< (abs (- pt (string-to-number x))) 0.06)))
              (setq hit t))))
        (when hit
          (save-match-data
            (setq r
                  (cond
                   ((string-match "\\`s?gen\\s-*\\*\\s-*\\(.*\\)" fn)
                    (cons (concat (match-string 1 fn) (number-to-string (truncate pt))) 1.0))
                   ((string-match "\\`s?genb\\s-*\\*\\s-*\\(.*\\)" fn)
                    (cons (concat (match-string 1 fn) (texit--gen-size pt)) 1.0))
                   ((string-match "\\`s?sub[f]?\\s-*\\*\\s-*\\(.*\\)" fn)
                    (if (string-match-p "/" fn) (cons 'sub (match-string 1 fn)) (cons (match-string 1 fn) 1.0)))
                   ((string-match "\\`s?fixed\\s-*\\*\\s-*\\(?:\\[[^]]*\\]\\)?\\s-*\\(.*\\)" fn)
                    (cons (match-string 1 fn) 'fixed))
                   ((string-match "\\`s?\\s-*\\*\\s-*\\(?:\\[\\([.0-9]*\\)\\]\\)?\\s-*\\(.*\\)" fn)
                    (cons (match-string 2 fn) (if (match-string 1 fn) (string-to-number (match-string 1 fn)) 1.0)))
                   ((string-match "\\`\\[\\([.0-9]*\\)\\]\\s-*\\(.*\\)" fn)
                    (cons (match-string 2 fn) (string-to-number (match-string 1 fn))))
                   ((equal fn "") nil)
                   (t (cons fn 1.0))))))))
    r))

(defvar texit--nfss-cache (make-hash-table :test #'equal) "Attributes to font number.")

(defun texit--shape-decl (enc fam ser sh)
  (cdr (assoc (list enc fam ser sh) (texit--u U-SHAPES))))

(defun texit--load-fd (enc fam)
  "Load the font definition file for ENC and FAM, if there is one."
  (let ((key (list enc fam 'loaded)))
    (unless (assoc key (texit--u U-SHAPES))
      (texit--gset (texit$ U-SHAPES) (cons (cons key t) (texit--u U-SHAPES)))
      (let ((f (texit--find-file (concat (downcase enc) (downcase fam) ".fd"))))
        (when f
          (let ((s (texit--file-string f)))
            (texit--run-code (concat "\\makeatletter\\catcode32=9 \\catcode10=9 \\catcode13=9 \\endlinechar-1 " s "\\relax"))))))))

(defun texit--run-code (str)
  "Execute the TeX code STR to completion, inside a group, discarding output."
  (let ((ck texit--checkpoint-function))
    (setq texit--checkpoint-function nil)
    (texit--begin-group 'code)
    (texit--open-source str)
    (let ((stack texit--input-stack) (stop texit--stop))
      (setq texit--stop nil texit--src-on-end (list (texit--cs* "texit@endrun")))
      (texit--main-loop)
      (when (eq stack texit--input-stack) (texit--close-source))
      (setq texit--stop stop))
    (texit--end-group)
    (setq texit--checkpoint-function ck)))

(defun texit--find-font (enc fam ser sh size)
  "Number of the font with these attributes at SIZE sp."
  (let ((key (list enc fam ser sh size)))
    (or (gethash key texit--nfss-cache)
        (let ((f (texit--find-font-1 enc fam ser sh size)))
          (puthash key f texit--nfss-cache)
          f))))

(defun texit--find-font-1 (enc fam ser sh size)
  (let* ((pt (/ size 65536.0)) (name nil) (sz size) (tt (string-match-p "tt\\'" fam)) id)
    (cond
     ((and (equal enc "T1") (member fam '("cmr" "cmss" "cmtt")) (texit--ec-available-p))
      (setq name (texit--ec-name fam ser sh pt))
      (unless (texit--read-tfm name) (setq name (texit--ec-name fam ser "n" pt))))
     ((and (equal enc "TS1") (member fam '("cmr" "cmss" "cmtt")) (texit--ec-available-p))
      (setq name (if tt (concat "tctt" (texit--gen-size (max pt 8))) (concat "tcrm" (texit--gen-size pt)))))
     ((and (member fam '("lmr" "lmss" "lmtt" "lmm" "lmsy" "lmex")) (null (texit--trees)))
      (setq name (texit--cm-name fam ser sh pt)))
     ((texit--shape-decl enc fam ser sh))
     (t (setq name (texit--cm-name fam ser sh pt))))
    (unless name
      (texit--load-fd enc fam)
      (let ((d (or (texit--shape-decl enc fam ser sh)
                   (texit--shape-decl enc fam (pcase ser ("bx" "b") ("b" "bx") ("sb" "b") (_ ser)) sh)
                   (texit--shape-decl enc fam ser (pcase sh ("it" "sl") ("sl" "it") (_ "n")))
                   (texit--shape-decl enc fam ser "n") (texit--shape-decl enc fam "m" sh)
                   (texit--shape-decl enc fam "m" "n"))))
        (when d
          (let ((r (texit--parse-size-function d pt)))
            (cond ((eq (car r) 'sub)
                   (let ((p (split-string (cdr r) "/")))
                     (setq id (texit--find-font enc (nth 0 p) (nth 1 p) (nth 2 p) size))))
                  (r (setq name (car r))
                     (setq sz (if (eq (cdr r) 'fixed) nil (round (* size (cdr r)))))))))))
    (or id
        (let ((f (and name (texit--load-font name sz))))
          (when f
            (when tt (aset (aref texit--fonts f) 10 -1))
            (when (equal enc "OML") (aset (aref texit--fonts f) 11 127))
            (when (and (equal enc "OMS") (not (string-match-p "zeu" fam))) (aset (aref texit--fonts f) 11 48)))
          f)
        (if (and (equal fam "cmr") (equal ser "m") (equal sh "n")) 0
          (texit--error "Font shape %s/%s/%s/%s undefined" enc fam ser sh)
          (cond ((not (equal sh "n")) (texit--find-font enc fam ser "n" size))
                ((not (equal ser "m")) (texit--find-font enc fam "m" "n" size))
                ((member enc '("OT1" "T1")) (texit--find-font enc "cmr" "m" "n" size))
                (t (texit--find-font "OT1" "cmr" "m" "n" size)))))))

(texit-defp "selectfont" (_)
  (let* ((enc (texit--u U-ENC)) (fam (texit--u U-FAMILY)) (size (texit--u U-SIZE))
         (emul (and (equal enc "T1") (not (texit--ec-available-p))))
         (f (texit--find-font (if emul "OT1" enc) fam (texit--u U-SERIES) (texit--u U-SHAPE) size)))
    (texit--lset (texit$ CURFONT) f)
    (let ((flag (and emul (not (string-match-p "tt" fam)))))
      (unless (eq flag (texit--u U-T1)) (texit--lset (texit$ U-T1) flag)))
    (let ((bs (texit--u U-BSKIP)))
      (when bs
        (let* ((st (or (texit--u U-LINESTRETCH) 1.0)) (g (if (= st 1.0) bs (texit--with bs 0 (round (* st (aref bs 0)))))))
          (texit--lset (texit--par "baselineskip") g)
          (texit--lset (texit--cs-index "texit@normalbs") (texit--make-macro (texit--str-toks (texit--dimen-string (aref g 0)))))
          (texit--lset (texit$ U-BSKIP) nil)
          (let ((h (round (* 0.7 (aref g 0)))) (i (+ (texit$ BOX) (texit--strutbox))))
            (texit--lset i (texit--hpack (list (vector (texit$ N-RULE) 0 h (round (* 0.3 (aref g 0)))))))))))))

(defun texit--strutbox ()
  "Register number of \\strutbox."
  (let ((m (aref texit--eqtb (texit--cs-index "strutbox")))) (if (integerp m) (texit--val m) 11)))

(defun texit--pt-size (str)
  "Convert the size STR (\"10\", \"10pt\", \"\\\\foo\") to sp."
  (cond ((string-match "\\`\\s-*\\([.0-9]+\\)\\s-*\\(pt\\)?\\s-*\\'" str) (round (* 65536 (string-to-number (match-string 1 str)))))
        (t (texit--eval-dimen str))))

(defun texit--size-arg ()
  "Read a font size argument, in sp."
  (let* ((a (texit--expand-list (texit--read-arg))) (s (string-trim (texit--toks-string a))))
    (if (string-match-p "\\`[.0-9]*\\'" s) (texit--pt-size s)
      (texit--eval-with s #'texit--scan-glue))))

(texit-defp "fontsize" (_)
  (let ((a (texit--size-arg)) (b (texit--size-arg)))
    (texit--lset (texit$ U-SIZE) (if (vectorp a) (aref a 0) a))
    (texit--lset (texit$ U-BSKIP) (if (vectorp b) b (vector b 0 0 0 0)))))
(texit-defp "fontencoding" (_) (texit--lset (texit$ U-ENC) (texit--arg-string)))
(texit-defp "fontfamily" (_) (texit--lset (texit$ U-FAMILY) (texit--arg-string)))
(texit-defp "fontseries" (_) (texit--lset (texit$ U-SERIES) (texit--arg-string)))
(texit-defp "fontshape" (_)
  (let ((n (texit--arg-string)) (o (texit--u U-SHAPE)))
    ;; Small caps combine with italics when such fonts exist; keep it simple.
    (ignore o)
    (texit--lset (texit$ U-SHAPE) n)))
(texit-defp "linespread" (_) (texit--lset (texit$ U-LINESTRETCH) (string-to-number (texit--arg-string)))
  (texit--lset (texit--cs-index "baselinestretch") (texit--make-macro (texit--str-toks (format "%s" (texit--u U-LINESTRETCH)))))
  (texit--reset-baseline))
(defun texit--reset-baseline ()
  "Make the next \\selectfont recompute \\baselineskip."
  (let ((m (aref texit--eqtb (texit--cs-index "texit@basebs"))))
    (when (vectorp m)
      (texit--lset (texit$ U-BSKIP) (vector (texit--pt-size (texit--macro-string "texit@basebs")) 0 0 0 0)))))

(defmacro texit--def-nfss-reader (name slot)
  `(texit-defx ,name (_tok)
     (setq texit--toks (texit--str-toks (let ((v (texit--u ,slot))) (if (integerp v) (texit--trim-size v) (or v ""))) texit--toks))))
(defun texit--trim-size (v)
  (let ((s (texit--dimen-string v ""))) (if (string-suffix-p ".0" s) (substring s 0 -2) s)))
(texit--def-nfss-reader "f@encoding" U-ENC)
(texit--def-nfss-reader "f@family" U-FAMILY)
(texit--def-nfss-reader "f@series" U-SERIES)
(texit--def-nfss-reader "f@shape" U-SHAPE)
(texit--def-nfss-reader "f@size" U-SIZE)
(texit-defx "f@baselineskip" (_) (setq texit--toks (append (texit--body-toks (aref (or (aref texit--eqtb (texit--cs-index "texit@normalbs")) [0 nil]) 1)) texit--toks)))

(texit-defp "DeclareFontFamily" (_)
  (let ((e (texit--arg-string)) (f (texit--arg-string))) (texit--read-arg) (ignore e f)))
(texit-defp "DeclareFontShape" (_)
  (let ((k (list (texit--arg-string) (texit--arg-string) (texit--arg-string) (texit--arg-string)))
        (s (texit--plain-string (texit--expand-list (texit--read-arg)))))
    (texit--read-arg)
    (texit--gset (texit$ U-SHAPES) (cons (cons k s) (texit--u U-SHAPES)))))
(texit-defp "DeclareFontEncoding" (_) (dotimes (_ 3) (texit--read-arg)))
(texit-defp "DeclareFontSubstitution" (_) (dotimes (_ 4) (texit--read-arg)))
(texit-defp "DeclareMathSizes" (_)
  (let ((l (list (texit--size-arg) (texit--size-arg) (texit--size-arg) (texit--size-arg))))
    (texit--gset (texit$ U-MATHSIZES) (cons l (texit--u U-MATHSIZES)))))

;;;;; Math fonts

(defconst texit--default-symfonts
  '((0 "operators" "OT1" "cmr" "m" "n") (1 "letters" "OML" "cmm" "m" "it")
    (2 "symbols" "OMS" "cmsy" "m" "n") (3 "largesymbols" "OMX" "cmex" "m" "n")
    (4 "texit@mathit" "OT1" "cmr" "m" "it") (5 "texit@mathbf" "OT1" "cmr" "bx" "n")
    (6 "AMSa" "U" "msa" "m" "n") (7 "AMSb" "U" "msb" "m" "n")
    (8 "texit@mathsf" "OT1" "cmss" "m" "n") (9 "texit@mathtt" "OT1" "cmtt" "m" "n")
    (10 "texit@mathfrak" "U" "euf" "m" "n") (11 "texit@mathscr" "U" "rsfs" "m" "n")
    (12 "texit@boldletters" "OML" "cmm" "b" "it") (13 "texit@boldsymbols" "OMS" "cmsy" "b" "n"))
  "Families of math fonts: (FAM NAME ENCODING FAMILY SERIES SHAPE).")

(defun texit--symfam (name)
  "Family number of symbol font NAME."
  (or (car (cl-find-if (lambda (e) (equal (nth 1 e) name)) (texit--u U-SYMFONTS)))
      (progn (texit--error "Symbol font %s not defined" name) 0)))

(defun texit--add-symfont (name attrs)
  "Declare symbol font NAME with ATTRS (ENC FAM SERIES SHAPE); return its number."
  (let* ((l (texit--u U-SYMFONTS)) (old (cl-find-if (lambda (e) (equal (nth 1 e) name)) l))
         (n (if old (car old)
              (or (cl-loop for i in '(14 15 12 13 11 10 9 8) unless (assq i l) return i)
                  ;; Out of families: take over one that is rarely used.
                  (progn (texit--error "Too many math alphabets") 15)))))
    (texit--gset (texit$ U-SYMFONTS) (cons (cons n (cons name attrs)) (cl-remove-if (lambda (e) (= (car e) n)) l)))
    (texit--gset (texit$ U-MATHSIZE) nil)
    n))

(defun texit--script-sizes (size)
  "Script and scriptscript sizes (sp) for text SIZE (sp)."
  (let* ((pt (/ size 65536.0))
         (u (cl-find-if (lambda (e) (< (abs (- (car e) size)) 700)) (texit--u U-MATHSIZES)))
         (r (cond ((< pt 5.5) '(5 5)) ((< pt 7.5) '(5 5)) ((< pt 9.5) '(6 5)) ((< pt 10.5) '(7 5))
                  ((< pt 13) '(8 6)) ((< pt 16) '(10 7)) ((< pt 19) '(12 10)) ((< pt 22) '(14.4 12)) (t '(20.74 17.28)))))
    (if u (list (nth 2 u) (nth 3 u)) (mapcar (lambda (x) (round (* 65536 x))) r))))

(texit-defp "texit@maybeic" (_)
  ;; Italic correction at the border of a font command, unless the font here
  ;; is slanted or a comma or period follows.
  (when (and (= texit--mode (texit$ HMODE)) (<= (texit--font-param (texit--eq CURFONT) 1) 0))
    (let* ((tk (texit--next)) (m (and (>= tk 0) (texit--meaning (if (>= tk (texit$ NOX)) (- tk (texit$ NOX)) tk)))) (saved nil))
      (when (>= tk 0) (texit--unread tk))
      (unless (or (eql m (texit--tok 12 ?,)) (eql m (texit--tok 12 ?.)) (eql m (texit--tok 2 ?})) (eql m (texit--val (texit--tok 2 ?}))))
        (while (let ((n (car texit--list))) (and (vectorp n) (< (length saved) 2) (memq (aref n 0) '(10 12))))
          (push (pop texit--list) saved))
        (let ((n (car texit--list)))
          (when (integerp n)
            (let ((ic (aref (aref (texit--char-font n) 5) (logand n 255))))
              (unless (eql ic 0) (push (texit--kern-node ic) texit--list)))))
        (dolist (n saved) (push n texit--list))))))
(texit-defx "texit@sfsize" (_)
  (setq texit--toks (texit--str-toks (texit--dimen-string-pt (car (texit--script-sizes (or (texit--u U-SIZE) 655360)))) texit--toks)))
(texit-defx "ssf@size" (_)
  (setq texit--toks (texit--str-toks (texit--dimen-string-pt (nth 1 (texit--script-sizes (or (texit--u U-SIZE) 655360)))) texit--toks)))
(defun texit--dimen-string-pt (sp) (string-remove-suffix "pt" (texit--dimen-string sp)))

(defun texit--setup-math-fonts ()
  "Make the math families fit the current font size and math version."
  (let* ((size (texit--u U-SIZE)) (ver (texit--u U-VERSION)) (key (cons size ver)))
    (when (and size (not (equal key (texit--u U-MATHSIZE))))
      (texit--lset (texit$ U-MATHSIZE) key)
      (let ((ss (cons size (texit--script-sizes size))) (off 0))
        (dolist (s ss)
          (dolist (e (texit--u U-SYMFONTS))
            (cl-destructuring-bind (n _name enc fam ser sh) e
              (when (and (equal ver "bold") (< n 5) (/= n 3)) (setq ser (if (= n 0) "bx" (if (= n 4) "bx" "b"))))
              (let ((f (if (equal fam "cmex")
                           (texit--cmex s)
                         (texit--find-font enc fam ser sh s))))
                (texit--lset (+ (texit$ FAM) off n) f))))
          (setq off (+ off 16)))))))

(defun texit--cmex (s)
  "Extension font at size S: fixed unless amsmath or exscale is loaded."
  (let ((pt (/ s 65536.0)))
    (if (not (texit--u U-EXSCALE)) (texit--load-font "cmex10" nil)
      (cond ((< pt 7.9) (texit--load-font "cmex7" s)) ((< pt 8.9) (texit--load-font "cmex8" s))
            ((< pt 9.9) (texit--load-font "cmex9" s)) (t (texit--load-font "cmex10" s))))))

(setq texit--math-start-function #'texit--setup-math-fonts)

(texit-defp "DeclareSymbolFont" (_)
  (let ((n (texit--arg-string)))
    (texit--add-symfont n (list (texit--arg-string) (texit--arg-string) (texit--arg-string) (texit--arg-string)))
    (texit--gset (texit--cs-index (concat "sym" n)) (+ (texit$ K-CHARDEF) (texit--symfam n)))))
(texit-defp "SetSymbolFont" (_)
  (let ((n (texit--arg-string)) (v (texit--arg-string)) (a (list (texit--arg-string) (texit--arg-string) (texit--arg-string) (texit--arg-string))))
    (when (equal v "normal") (texit--add-symfont n a))))
(texit-defp "DeclareMathVersion" (_) (texit--arg-string))
(texit-defp "mathversion" (_) (texit--lset (texit$ U-VERSION) (texit--arg-string)))

(defun texit--math-alphabet-macro (fam)
  "Macro of one argument that sets it in family FAM."
  (texit--make-macro (append (list (texit--cs "texit@mathalpha")) (texit--str-toks (format "{%d}" fam)) (list (texit--tok 1 ?{) (texit--tok 5 1) (texit--tok 2 ?}))) 1 5))

(texit-defp "texit@mathalpha" (_)
  ;; \texit@mathalpha{fam}{text}
  (let ((fam (string-to-number (texit--arg-string))) (toks (texit--read-arg)))
    (if (/= texit--mode (texit$ MMODE))
        (progn (texit--error "Math alphabet used outside math mode") (setq texit--toks (append toks texit--toks)))
      (setq texit--toks
            (append (list (texit--tok 1 ?{) (texit--cs "fam")) (texit--str-toks (number-to-string fam)) (list (texit--cs* "relax"))
                    toks (cons (texit--tok 2 ?}) texit--toks))))))

(texit-defp "DeclareMathAlphabet" (_)
  (let* ((i (texit--scan-definable-arg)) (a (list (texit--arg-string) (texit--arg-string) (texit--arg-string) (texit--arg-string)))
         (name (aref texit--cs-names i)) (std (assoc name '(("mathbf" . 5) ("mathit" . 4) ("mathsf" . 8) ("mathtt" . 9) ("mathfrak" . 10) ("mathscr" . 11)))))
    (texit--gset i (texit--math-alphabet-macro
                    (if std (progn (texit--add-symfont (nth 1 (assq (cdr std) texit--default-symfonts)) a) (cdr std))
                      (texit--add-symfont (concat "alph@" name) a))))))
(texit-defp "DeclareSymbolFontAlphabet" (_)
  (let* ((i (texit--scan-definable-arg)) (n (texit--arg-string)))
    (texit--gset i (texit--math-alphabet-macro (texit--symfam n)))))
(texit-defp "SetMathAlphabet" (_) (texit--scan-definable-arg) (dotimes (_ 5) (texit--read-arg)))

(defun texit--scan-definable-arg ()
  "Read a control sequence, possibly braced; return its index."
  (let* ((a (texit--read-arg)) (tk (car (cl-remove (texit--tok 10 32) a))))
    (if (and tk (>= tk (texit$ CS))) (- tk (texit$ CS))
      (texit--error "Missing control sequence") (texit--cs-index "inaccessible"))))

(defconst texit--class-names
  '(("mathord" . 0) ("mathop" . 1) ("mathbin" . 2) ("mathrel" . 3) ("mathopen" . 4)
    ("mathclose" . 5) ("mathpunct" . 6) ("mathalpha" . 7) ("mathinner" . 7)))

(defun texit--class-arg ()
  (let* ((a (texit--read-arg)) (tk (car a)))
    (or (and tk (>= tk (texit$ CS)) (cdr (assoc (texit--cs-name tk) texit--class-names)))
        (string-to-number (texit--plain-string a)))))

(defun texit--slot-arg ()
  (texit--eval-with (texit--toks-string (texit--read-arg)) #'texit--scan-int))

(texit-defp "DeclareMathSymbol" (_)
  (let* ((a (cl-remove (texit--tok 10 32) (texit--read-arg))) (tk (car a)) (cl (texit--class-arg)) (fam (texit--symfam (texit--arg-string)))
         (slot (texit--slot-arg)) (code (+ (ash cl 12) (ash fam 8) slot)))
    (cond ((null tk))
          ((< tk (texit$ CS)) (texit--gset (+ (texit$ MATHCODE) (logand 255 tk)) code))
          (t (texit--gset (- tk (texit$ CS)) (+ (texit$ K-MATHCHAR) code))))))

(defun texit--delimiter-macro (code)
  (texit--make-macro (append (list (texit--cs "delimiter")) (texit--str-toks (number-to-string code)) (list (texit--cs* "relax"))) 0 4))

(texit-defp "DeclareMathDelimiter" (_)
  (let* ((tk (car (cl-remove (texit--tok 10 32) (texit--read-arg)))) (cl (let ((nx (texit--next-plain))) (texit--unread nx) (texit--class-arg)))
         (f1 (texit--symfam (texit--arg-string))) (s1 (texit--slot-arg)) f2 s2 d)
    (setq f2 (texit--symfam (texit--arg-string)) s2 (texit--slot-arg)
          d (+ (ash f1 20) (ash s1 12) (ash f2 8) s2))
    (cond ((null tk))
          ((< tk (texit$ CS)) (texit--gset (+ (texit$ DELCODE) (logand 255 tk)) d))
          (t (texit--gset (- tk (texit$ CS)) (texit--delimiter-macro (+ (ash cl 24) d)))))))

(texit-defp "DeclareMathAccent" (_)
  (let* ((i (texit--scan-definable-arg)) (cl (texit--class-arg)) (fam (texit--symfam (texit--arg-string))) (slot (texit--slot-arg)))
    (texit--gset i (texit--accent-macro (+ (ash cl 12) (ash fam 8) slot)))))
(defun texit--accent-macro (code)
  (texit--make-macro (append (list (texit--cs "mathaccent")) (texit--str-toks (number-to-string code)) (list (texit--cs* "relax") (texit--tok 1 ?{) (texit--tok 5 1) (texit--tok 2 ?}))) 1 5))
(texit-defp "DeclareMathRadical" (_)
  (let* ((i (texit--scan-definable-arg)) (f1 (texit--symfam (texit--arg-string))) (s1 (texit--slot-arg))
         (f2 (texit--symfam (texit--arg-string))) (s2 (texit--slot-arg)))
    (texit--gset i (texit--make-macro (append (list (texit--cs "radical")) (texit--str-toks (number-to-string (+ (ash f1 20) (ash s1 12) (ash f2 8) s2)))
                                              (list (texit--cs* "relax"))) 0 4))))

(defun texit--install-symbols (table)
  (pcase-dolist (`(,n ,cl ,fam ,slot) table)
    (texit--gset (texit--cs-index n) (+ (texit$ K-MATHCHAR) (ash cl 12) (ash fam 8) slot))))
(texit-defp "texit@amssymbols" (_) (texit--install-symbols texit--ams-symbols))
(texit-defp "texit@exscale" (_) (texit--gset (texit$ U-EXSCALE) t) (texit--gset (texit$ U-MATHSIZE) nil))

(defun texit--install-math ()
  "Set up math codes, delimiters and symbols of a fresh state."
  (texit--gset (texit$ U-SYMFONTS) texit--default-symfonts)
  (texit--install-symbols texit--math-symbols)
  ;; \{ and \} are not among them: they are for text as well, see the kernel.
  (pcase-dolist (`(,n ,cl ,f1 ,s1 ,f2 ,s2)
                 (append texit--math-delimiters '(("|" 0 2 107 3 13)
                                                  ("ulcorner" 4 6 #x70 6 #x70) ("urcorner" 5 6 #x71 6 #x71)
                                                  ("llcorner" 4 6 #x78 6 #x78) ("lrcorner" 5 6 #x79 6 #x79))))
    (texit--gset (texit--cs-index n) (texit--delimiter-macro (+ (ash cl 24) (ash f1 20) (ash s1 12) (ash f2 8) s2))))
  (pcase-dolist (`(,c ,code)
                 '((?! #x5021) (?* #x2203) (?+ #x202B) (?, #x613B) (?- #x2200) (?. #x013A) (?: #x303A)
                   (?\; #x603B) (?= #x303D) (?? #x503F) (?\( #x4028) (?\) #x5029) (?\[ #x405B) (?\] #x505D)
                   (?< #x313C) (?> #x313E) (?/ #x013D) (?| #x026A) (?\\ #x026E) (32 #x8000) (?' #x8000)
                   (?_ #x8000) (?{ #x4266) (?} #x5267)))
    (texit--gset (+ (texit$ MATHCODE) c) code))
  (pcase-dolist (`(,c ,code)
                 '((?\( #x028300) (?\) #x029301) (?\[ #x05B302) (?\] #x05D303) (?< #x26830A) (?> #x26930B)
                   (?/ #x02F30E) (?| #x26A30C) (?\\ #x26E30F)))
    (texit--gset (+ (texit$ DELCODE) c) code))
  (pcase-dolist (`(,n ,code)
                 '(("acute" #x7013) ("grave" #x7012) ("ddot" #x707F) ("tilde" #x707E) ("bar" #x7016) ("breve" #x7015)
                   ("check" #x7014) ("hat" #x705E) ("vec" #x017E) ("dot" #x705F) ("widetilde" #x0365) ("widehat" #x0362)
                   ("mathring" #x7017)))
    (texit--gset (texit--cs-index n) (texit--accent-macro code))))
(texit-defp "texit@installmath" (_) (texit--install-math))

;;;;; Bold symbols

(defun texit--embolden (l)
  "Copy of math list L using bold families."
  (cl-labels ((fld (f) (cond ((null f) nil)
                             ((integerp f)
                              (let* ((fam (logand 15 (ash f -8))) (n (pcase fam (0 5) (1 12) (2 13) (_ fam))))
                                (+ (- f (ash fam 8)) (ash n 8))))
                             ((eq (car f) 'mlist) (cons 'mlist (mapcar #'node (cdr f))))
                             (t f)))
              (node (n) (if (integerp n) n
                          (let ((c (copy-sequence n)))
                            (pcase (aref n 0)
                              (16 (aset c 2 (fld (aref n 2))) (aset c 3 (fld (aref n 3))) (aset c 4 (fld (aref n 4)))
                                  (when (= (aref n 1) 11) (aset c 5 (fld (aref n 5)))))
                              (17 (aset c 2 (mapcar #'node (aref n 2))) (aset c 3 (mapcar #'node (aref n 3))))
                              (15 (cl-loop for i from 1 to 4 do (aset c i (mapcar #'node (aref n i))))))
                            c))))
    (mapcar #'node l)))
(texit-defp "texit@boldsymbol" (_)
  (texit--mcmd
   (texit--need-lbrace)
   (texit--push-nest (texit$ MMODE) t)
   (texit--begin-group 'math
                       (lambda ()
                         (let ((l (texit--embolden (texit--fin-mlist))))
                           (texit--end-group)
                           (if (and l (null (cdr l))) (texit--tail-append (car l))
                             (texit--tail-append (texit--noad 0 (cons 'mlist l)))))))))

;;;; Unicode input

(defconst texit--t1-high
  (concat "ĂĄĆČĎĚĘĞĹĽŁŃŇŊŐŔŘŚŠŞŤŢŰŮŸŹŽŻĲİđ§"
          "ăąćčďěęğĺľłńňŋőŕřśšşťţűůÿźžżĳ¡¿£"
          "ÀÁÂÃÄÅÆÇÈÉÊËÌÍÎÏÐÑÒÓÔÕÖŒØÙÚÛÜÝÞ\0"
          "àáâãäåæçèéêëìíîïðñòóôõöœøùúûüýþß")
  "Characters of T1 encoded fonts from slot 128.")
(defconst texit--t1-low
  '((?‚ . 13) (?‹ . 14) (?› . 15) (?“ . 16) (?” . 17) (?„ . 18) (?« . 19) (?» . 20) (?– . 21) (?— . 22)
    (?ı . 25) (?ȷ . 26) (?‘ . 96) (?’ . 39) (34 . 34)))

(defconst texit--unicode-text
  '((#xa0 . "~") (#xad . "\\-") (?– . "\\textendash ") (?— . "\\textemdash ") (?‐ . "-") (?‑ . "\\mbox{-}") (?‒ . "\\textendash ") (?― . "\\textemdash ")
    (?‘ . "\\textquoteleft ") (?’ . "\\textquoteright ") (?“ . "\\textquotedblleft ") (?” . "\\textquotedblright ")
    (?‚ . ",") (?„ . "\\quotedblbase ") (?… . "\\textellipsis ") (?• . "\\textbullet ") (?§ . "\\textsection ") (?¶ . "\\textparagraph ")
    (?† . "\\textdagger ") (?‡ . "\\textdaggerdbl ") (?© . "\\textcopyright ") (?® . "\\textregistered ") (?™ . "\\texttrademark ")
    (?° . "\\textdegree ") (?£ . "\\textsterling ") (?€ . "\\texteuro ") (?ß . "\\ss ") (?æ . "\\ae ") (?Æ . "\\AE ") (?œ . "\\oe ") (?Œ . "\\OE ")
    (?ø . "\\o ") (?Ø . "\\O ") (?å . "\\aa ") (?Å . "\\AA ") (?ł . "\\l ") (?Ł . "\\L ") (?ı . "\\i ") (?ȷ . "\\j ")
    (?¿ . "\\textquestiondown ") (?¡ . "\\textexclamdown ") (?« . "\\guillemotleft ") (?» . "\\guillemotright ") (?‹ . "\\guilsinglleft ") (?› . "\\guilsinglright ")
    (?ð . "\\ensuremath{\\eth}") (?đ . "\\dj ") (?þ . "\\texit@uchar{254}")
    (34 . "\\textquotedbl ") (?< . "\\textless ") (?> . "\\textgreater ") (?| . "\\textbar ")
    (#x2009 . "\\,") (#x202f . "\\,") (#x2002 . "\\enspace ") (#x2003 . "\\quad ") (#x200b . "\\hskip0pt ") (#xfeff . "") (#x2212 . "\\ensuremath{-}")
    (?¹ . "\\textsuperscript{1}") (?² . "\\textsuperscript{2}") (?³ . "\\textsuperscript{3}") (?ª . "\\textsuperscript{a}") (?º . "\\textsuperscript{o}")
    (?½ . "\\ensuremath{\\frac12}") (?¼ . "\\ensuremath{\\frac14}") (?¾ . "\\ensuremath{\\frac34}")
    (?ﬁ . "fi") (?ﬂ . "fl") (?ﬀ . "ff") (?ﬃ . "ffi") (?ﬄ . "ffl"))
  "TeX code for characters in text.")

(defconst texit--unicode-math
  '((?± . "pm") (?× . "times") (?÷ . "div") (?· . "cdot") (?¬ . "neg") (?µ . "mu")
    (?α . "alpha") (?β . "beta") (?γ . "gamma") (?δ . "delta") (?ε . "varepsilon") (?ϵ . "epsilon") (?ζ . "zeta") (?η . "eta")
    (?θ . "theta") (?ϑ . "vartheta") (?ι . "iota") (?κ . "kappa") (?λ . "lambda") (?μ . "mu") (?ν . "nu") (?ξ . "xi") (?π . "pi")
    (?ρ . "rho") (?σ . "sigma") (?ς . "varsigma") (?τ . "tau") (?υ . "upsilon") (?φ . "varphi") (?ϕ . "phi") (?χ . "chi") (?ψ . "psi") (?ω . "omega")
    (?Γ . "Gamma") (?Δ . "Delta") (?Θ . "Theta") (?Λ . "Lambda") (?Ξ . "Xi") (?Π . "Pi") (?Σ . "Sigma") (?Υ . "Upsilon") (?Φ . "Phi") (?Ψ . "Psi") (?Ω . "Omega")
    (?≤ . "leq") (?≥ . "geq") (?≠ . "neq") (?≈ . "approx") (?≡ . "equiv") (?∼ . "sim") (?≃ . "simeq") (?≅ . "cong") (?∝ . "propto") (?≪ . "ll") (?≫ . "gg")
    (?∞ . "infty") (?∂ . "partial") (?∇ . "nabla") (?∑ . "sum") (?∏ . "prod") (?∫ . "int") (?∮ . "oint") (?√ . "surd")
    (?∈ . "in") (?∉ . "notin") (?∋ . "ni") (?⊂ . "subset") (?⊆ . "subseteq") (?⊃ . "supset") (?⊇ . "supseteq") (?∪ . "cup") (?∩ . "cap") (?∅ . "emptyset")
    (?∀ . "forall") (?∃ . "exists") (?∧ . "wedge") (?∨ . "vee") (?⊕ . "oplus") (?⊗ . "otimes") (?⊥ . "perp") (?∥ . "parallel") (?∠ . "angle")
    (?→ . "rightarrow") (?← . "leftarrow") (?↑ . "uparrow") (?↓ . "downarrow") (?↔ . "leftrightarrow") (?⇒ . "Rightarrow") (?⇐ . "Leftarrow") (?⇔ . "Leftrightarrow")
    (?↦ . "mapsto") (?⟶ . "longrightarrow") (?⟵ . "longleftarrow") (?⟹ . "Longrightarrow") (?∘ . "circ") (?⋅ . "cdot") (?⋯ . "cdots") (?⋮ . "vdots") (?⋱ . "ddots")
    (?⟨ . "langle") (?⟩ . "rangle") (?ℓ . "ell") (?ℏ . "hbar") (?ℜ . "Re") (?ℑ . "Im") (?ℵ . "aleph") (?† . "dagger") (?‡ . "ddagger") (?′ . "prime") (?∗ . "ast") (?⋆ . "star")
    (?⌊ . "lfloor") (?⌋ . "rfloor") (?⌈ . "lceil") (?⌉ . "rceil") (?∣ . "mid") (?⊢ . "vdash") (?⊨ . "models") (?⊤ . "top") (?□ . "square") (?✓ . "checkmark") (?∴ . "therefore") (?∵ . "because")
    (?☐ . "square") (?☑ . "texit@boxcheck") (?☒ . "boxtimes") (?★ . "bigstar") (?■ . "blacksquare") (?▶ . "blacktriangleright") (?⊊ . "subsetneq") (?≺ . "prec") (?≻ . "succ") (?⊙ . "odot") (?∖ . "setminus"))
  "Names of math symbols for characters.")

(defconst texit--mathbb-chars '((?ℝ . ?R) (?ℕ . ?N) (?ℤ . ?Z) (?ℚ . ?Q) (?ℂ . ?C) (?ℙ . ?P) (?ℍ . ?H)))

(defconst texit--accent-chars
  '((#x300 . "grave") (#x301 . "acute") (#x302 . "circumflex") (#x303 . "tilde") (#x304 . "macron") (#x306 . "breve") (#x307 . "dot")
    (#x308 . "diaeresis") (#x30a . "ring") (#x30b . "hungarumlaut") (#x30c . "caron") (#x327 . "cedilla") (#x328 . "ogonek") (#x323 . "dotbelow") (#x331 . "macronbelow")))
(defconst texit--accent-info
  '(("grave" #x300 18) ("acute" #x301 19) ("circumflex" #x302 94) ("tilde" #x303 126) ("macron" #x304 22) ("breve" #x306 21) ("dot" #x307 95)
    ("diaeresis" #x308 127) ("ring" #x30a 23) ("hungarumlaut" #x30b 125) ("caron" #x30c 20) ("cedilla" #x327 24) ("ogonek" #x328 nil) ("dotbelow" #x323 nil) ("macronbelow" #x331 nil))
  "Accents: (NAME COMBINING OT1-SLOT).")
(defconst texit--t1-accents '(("grave" . 0) ("acute" . 1) ("circumflex" . 2) ("tilde" . 3) ("diaeresis" . 4) ("hungarumlaut" . 5) ("ring" . 6) ("caron" . 7) ("breve" . 8) ("macron" . 9) ("dot" . 10) ("cedilla" . 11) ("ogonek" . 12)))

(defun texit--real-t1-p ()
  (and (equal (texit--u U-ENC) "T1") (or (texit--ec-available-p) (not (member (texit--u U-FAMILY) '("cmr" "cmss" "cmtt"))))))

(defvar texit--decomp (make-hash-table) "Cache of decompositions.")
(defun texit--decompose (c)
  "Return (BASE . COMBINING) for character C, or nil."
  (let ((v (gethash c texit--decomp 'none)))
    (if (not (eq v 'none)) v
      (puthash c (let ((d (get-char-code-property c 'decomposition)))
                   (and (= (length d) 2) (integerp (car d)) (integerp (cadr d)) (cons (car d) (cadr d))))
               texit--decomp))))

(defvar texit--compose-table nil)
(defun texit--build-compose-table ()
  (setq texit--compose-table (make-hash-table :test #'equal))
  (cl-loop for c from #xc0 to #x17f do
           (let ((d (texit--decompose c))) (when d (puthash d c texit--compose-table)))))
(defun texit--compose-pair (base comb)
  (unless texit--compose-table (texit--build-compose-table))
  (gethash (cons base comb) texit--compose-table))

(defun texit--unicode-tokens (c)
  "Token list that typesets character C."
  (let* ((math (= texit--mode (texit$ MMODE))) x
         (user (cdr (assq c (texit--u U-UNICODE)))))
    (cond
     (user (copy-sequence user))
     ((and (not math) (texit--real-t1-p)
           (setq x (or (cdr (assq c texit--t1-low))
                       (let ((p (cl-position c texit--t1-high))) (and p (+ 128 p))))))
      (cl-list* (texit--cs "texit@slot") (texit--str-toks (format "%d." x))))
     ((and math (setq x (cdr (assq c texit--unicode-math)))) (list (texit--cs x)))
     ((setq x (cdr (assq c texit--mathbb-chars)))
      (texit--tokenize-at (format "\\ensuremath{\\mathbb{%c}}" x)))
     ((and (not math) (setq x (cdr (assq c texit--unicode-text)))) (texit--tokenize-at x))
     ((setq x (cdr (assq c texit--unicode-math))) (texit--tokenize-at (format "\\ensuremath{\\%s}" x)))
     ((setq x (cdr (assq c texit--unicode-text))) (texit--tokenize-at x))
     ((and (setq x (texit--decompose c)) (assq (cdr x) texit--accent-chars))
      (texit--tokenize-at (format (if math "\\mbox{\\texit@accent{%s}{%c}}" "\\texit@accent{%s}{%c}") (cdr (assq (cdr x) texit--accent-chars)) (car x))))
     (t (texit--tokenize-at (format "\\texit@uchar{%d}" c))))))
(setq texit--unicode-function #'texit--unicode-tokens)

(texit-defp "texit@slot" (tok)
  (texit--hcmd tok
    (let ((c (string-to-number (texit--plain-string (texit--read-delimited (list (texit--tok 12 ?.)) nil)))))
      (texit--kern-with-last c) (texit--do-char c) (setq texit--kern-next t))))

(texit-defp "texit@accent" (tok)
  (texit--hcmd tok
    (let* ((name (texit--arg-string)) (arg (texit--expand-list (texit--read-arg))) (info (assoc name texit--accent-info))
           (s (texit--plain-string arg)) (base (cond ((equal arg (list (texit--cs "i"))) ?i) ((equal arg (list (texit--cs "j"))) ?j)
                                                     ((= (length s) 1) (aref s 0))))
           (t1 (texit--real-t1-p)) (pre (and t1 base (texit--compose-pair base (nth 1 info))))
           (p (and pre (cl-position pre texit--t1-high))) (slot (if t1 (cdr (assoc name texit--t1-accents)) (nth 2 info))))
      (cond
       (p (texit--kern-with-last (+ 128 p)) (texit--do-char (+ 128 p)) (setq texit--kern-next t))
       ((null arg) (when slot (texit--do-char slot)))
       ((equal name "cedilla") (texit--exec "\\texit@cedilla") (setq texit--toks (append (texit--take-front 1) (list (texit--tok 1 ?{)) arg (list (texit--tok 2 ?})) texit--toks)))
       ((null slot) (setq texit--toks (append (list (texit--cs (concat "texit@" name)) (texit--tok 1 ?{)) arg (list (texit--tok 2 ?})) texit--toks)))
       (t (let ((b (if (and base (memq base '(?i ?j)) ) (list (texit--cs (char-to-string base))) arg)))
            (setq texit--toks (cons (texit--cs "accent") (append (texit--str-toks (number-to-string slot)) (list (texit--tok 10 32)) b texit--toks)))))))))

(defun texit--take-front (n)
  "Remove and return the first N pending tokens."
  (let (r) (dotimes (_ n) (push (pop texit--toks) r)) (nreverse r)))

(texit-defp "texit@uchar" (tok)
  ;; A character no TeX font has: leave it to the system's fonts.
  (texit--hcmd tok
    (let* ((c (string-to-number (texit--arg-string))) (sz (or (texit--u U-SIZE) 655360))
           (w (if (> (char-width c) 1) sz (/ (* sz 55) 100))))
      (texit--tail-append (texit--whatsit 'uchar c (list w (/ (* sz 7) 10) (/ (* sz 2) 10)) sz)))))
(texit-defp "DeclareUnicodeCharacter" (_)
  (let ((c (string-to-number (texit--arg-string) 16)) (b (texit--read-arg)))
    (texit--gset (texit$ U-UNICODE) (cons (cons c b) (texit--u U-UNICODE)))))
(texit-defp "newunicodechar" (_)
  (let ((c (texit--plain-string (texit--read-arg))) (b (texit--read-arg)))
    (when (> (length c) 0) (texit--gset (texit$ U-UNICODE) (cons (cons (aref c 0) b) (texit--u U-UNICODE))))))

;;;; Looking ahead

(texit-defx "@ifnextchar" (_)
  (let ((c (texit--next-plain)) (a (texit--read-arg)) (b (texit--read-arg)) nx)
    (while (= (setq nx (texit--next-plain)) (texit--tok 10 32)))
    (when (>= nx 0) (texit--unread nx))
    (setq texit--toks (append (if (and (>= nx 0) (or (= nx c) (let ((m (texit--meaning nx)) (n (texit--meaning c))) (and m (equal m n))))) a b)
                              texit--toks))))
(texit-defx "@ifstar" (_)
  (let ((a (texit--read-arg)) (b (texit--read-arg)) nx)
    (while (= (setq nx (texit--next-plain)) (texit--tok 10 32)))
    (if (= nx (texit--tok 12 ?*)) (setq texit--toks (append a texit--toks))
      (when (>= nx 0) (texit--unread nx))
      (setq texit--toks (append b texit--toks)))))
(texit-defx "@testopt" (_)
  ;; \@testopt\cmd{default}: supply [default] unless an option follows.
  (let ((a (texit--read-arg)) (d (texit--read-arg)) nx)
    (while (= (setq nx (texit--next-plain)) (texit--tok 10 32)))
    (when (>= nx 0) (texit--unread nx))
    (unless (= nx (texit--tok 12 ?\[))
      (setq texit--toks (cons (texit--tok 12 ?\[) (append d (cons (texit--tok 12 ?\]) texit--toks)))))
    (setq texit--toks (append a texit--toks))))
(texit-defx "@ifundefined" (_)
  (let* ((n (texit--plain-string (texit--expand-list (texit--read-arg)))) (a (texit--read-arg)) (b (texit--read-arg)) (i (gethash n texit--cs-table))
         (m (and i (aref texit--eqtb i))))
    (setq texit--toks (append (if (or (null m) (eq m (texit$ RELAX))) a b) texit--toks))))

;;;; \newcommand and relatives

(defun texit--do-newcommand (kind &optional protect)
  "Define a command as \\newcommand does.  KIND: new, renew, provide, robust."
  (let* ((star (texit--star-p)) (i (texit--scan-definable-arg)) (o1 (texit--opt-arg))
         (n (if (eq o1 'none) 0 (string-to-number (texit--plain-string (texit--expand-list o1))))) (o2 (if (eq o1 'none) 'none (texit--opt-arg)))
         (flags (logior (if star 0 1) (if protect 4 0))) body)
    (texit--need-lbrace)
    (setq body (texit--make-body (texit--scan-body n)))
    (cond
     ((and (eq kind 'provide) (aref texit--eqtb i) (not (eq (aref texit--eqtb i) (texit$ RELAX)))))
     ((eq o2 'none) (texit--lset i (vector n body flags nil)))
     (t (texit--define-optional i n o2 body flags)))
    (when (and (eq kind 'new) nil) (texit--error "Command already defined"))))

(defun texit--define-optional (i n default body flags)
  "Define slot I as a macro of N arguments, the first optional with DEFAULT."
  (let* ((name (concat "\\" (aref texit--cs-names i))) (j (texit--cs-index name)))
    (texit--lset j (vector n body (logior flags 1)
                           (cons (list (texit--tok 12 ?\[)) (cons (list (texit--tok 12 ?\])) (make-list (1- n) nil)))))
    (texit--lset i (texit--make-macro (append (list (texit--cs "@testopt") (texit--tok 1 ?{) (+ (texit$ CS) j) (texit--tok 2 ?}) (texit--tok 1 ?{))
                                              default (list (texit--tok 2 ?})))
                                      0 (logior 4 (logand flags 1))))))
(texit-defp "newcommand" (_) (texit--do-newcommand 'new))
(texit-defp "renewcommand" (_) (texit--do-newcommand 'renew))
(texit-defp "providecommand" (_) (texit--do-newcommand 'provide))
(texit-defp "DeclareRobustCommand" (_) (texit--do-newcommand 'robust t))

(defun texit--do-newenv ()
  (texit--star-p)
  (let* ((name (texit--arg-string)) (o1 (texit--opt-arg)) (n (if (eq o1 'none) 0 (string-to-number (texit--plain-string o1))))
         (o2 (if (eq o1 'none) 'none (texit--opt-arg))) (i (texit--cs-index name)) body)
    (texit--need-lbrace)
    (setq body (texit--make-body (texit--scan-body n)))
    (if (eq o2 'none) (texit--lset i (vector n body 1 nil)) (texit--define-optional i n o2 body 1))
    (texit--need-lbrace)
    (texit--lset (texit--cs-index (concat "end" name)) (vector 0 (texit--make-body (texit--scan-body 0)) 1 nil))))
(texit-defp "newenvironment" (_) (texit--do-newenv))
(texit-defp "renewenvironment" (_) (texit--do-newenv))

;; xparse-like commands, in the common cases.
(defun texit--parse-argspec (spec)
  "Parse the argument SPEC of \\NewDocumentCommand."
  (let ((i 0) r (n (length spec)))
    (cl-flet ((braced ()
                (while (and (< i n) (= (aref spec i) 32)) (setq i (1+ i)))
                (if (and (< i n) (= (aref spec i) ?{))
                    (let ((d 0) (b (1+ i)))
                      (while (progn (pcase (aref spec i) (?{ (setq d (1+ d))) (?} (setq d (1- d)))) (setq i (1+ i)) (and (> d 0) (< i n))))
                      (substring spec b (1- i)))
                  (prog1 (substring spec i (1+ i)) (setq i (1+ i))))))
      (while (< i n)
        (let ((c (aref spec i)))
          (setq i (1+ i))
          (pcase c
            (?m (push '(m) r)) (?v (push '(m) r)) (?b (push '(b) r)) (?s (push '(s) r)) (?o (push '(o) r))
            (?O (push (list 'O (braced)) r)) (?t (push (list 't (aref spec (1- (setq i (1+ i))))) r))
            (?d (push (list 'd (aref spec i) (aref spec (1+ i)) nil) r) (setq i (+ i 2)))
            (?D (let ((a (aref spec i)) (b (aref spec (1+ i)))) (setq i (+ i 2)) (push (list 'd a b (braced)) r)))
            (?r (push (list 'd (aref spec i) (aref spec (1+ i)) nil) r) (setq i (+ i 2)))
            (?> (braced)) (_ nil)))))
    (nreverse r)))
(defun texit--do-xparse (env)
  (let* ((i (if env (texit--cs-index (texit--arg-string)) (texit--scan-definable-arg)))
         (spec (texit--parse-argspec (texit--toks-string (texit--read-arg)))) (n (length spec)) (id (format "xp@%s" (aref texit--cs-names i))) b1)
    (texit--need-lbrace)
    (setq b1 (vector n (texit--make-body (texit--scan-body n)) 1 nil))
    (texit--lset (texit--cs-index id) b1)
    (texit--lset (texit--cs-index (concat id "@spec")) (texit--make-macro (texit--str-toks (prin1-to-string spec))))
    (texit--lset i (texit--make-macro (append (list (texit--cs "texit@xparse") (texit--tok 1 ?{)) (texit--str-toks id) (list (texit--tok 2 ?}))) 0 4))
    (when env
      (texit--need-lbrace)
      (let ((e (texit--make-body (texit--scan-body n))))
        (texit--lset (texit--cs-index (concat "end" (aref texit--cs-names i)))
                     (if (cl-some #'integerp e)
                         (texit--make-macro (list (texit--cs "texit@xpend")))
                       (vector 0 e 1 nil)))
        (when (cl-some #'integerp e) (texit--lset (texit--cs-index (concat id "@end")) (vector n e 1 nil)))))))
(dolist (n '("NewDocumentCommand" "RenewDocumentCommand" "ProvideDocumentCommand" "DeclareDocumentCommand" "NewExpandableDocumentCommand"))
  (texit--add-prim n (lambda (_) (texit--do-xparse nil))))
(dolist (n '("NewDocumentEnvironment" "RenewDocumentEnvironment" "DeclareDocumentEnvironment" "ProvideDocumentEnvironment"))
  (texit--add-prim n (lambda (_) (texit--do-xparse t))))
(texit-defp "texit@xparse" (_)
  (let* ((id (texit--arg-string)) (spec (car (read-from-string (texit--macro-string (concat id "@spec"))))) args
         (noval (list (texit--cs "NoValue"))))
    (dolist (s spec)
      (push (pcase (car s)
              ('m (texit--read-arg)) ('s (list (texit--cs (if (texit--star-p) "BooleanTrue" "BooleanFalse"))))
              ('o (let ((o (texit--opt-arg))) (if (eq o 'none) noval o)))
              ('O (let ((o (texit--opt-arg))) (if (eq o 'none) (texit--tokenize (nth 1 s)) o)))
              ('t (let ((k (texit--next-plain))) (if (= (logand k (texit$ CHMASK)) (nth 1 s)) (list (texit--cs "BooleanTrue")) (texit--unread k) (list (texit--cs "BooleanFalse")))))
              ('d (let ((k (texit--next-plain)))
                    (if (and (< k (texit$ CS)) (= (logand k (texit$ CHMASK)) (nth 1 s))) (texit--read-delimited (list (texit--tok 12 (nth 2 s))) nil)
                      (texit--unread k) (if (nth 3 s) (texit--tokenize (nth 3 s)) noval))))
              (_ nil))
            args))
    (setq args (nreverse args))
    (let ((tail texit--toks) (b (aref (aref texit--eqtb (texit--cs-index id)) 1)))
      (when (aref texit--eqtb (texit--cs-index (concat id "@end")))
        (let (tl) (dolist (seg (aref (aref texit--eqtb (texit--cs-index (concat id "@end"))) 1))
                    (setq tl (if (integerp seg) (append (nth (1- seg) args) tl) (append seg tl))))
             (texit--lset (texit--cs-index "texit@xpend") (texit--make-macro tl))))
      (dolist (seg b) (setq tail (if (integerp seg) (append (nth (1- seg) args) tail) (append seg tail))))
      (setq texit--toks tail))))

;;;; Colours

(defconst texit--base-colors
  '(("red" rgb 1 0 0) ("green" rgb 0 1 0) ("blue" rgb 0 0 1) ("brown" rgb 0.75 0.5 0.25) ("lime" rgb 0.75 1 0)
    ("orange" rgb 1 0.5 0) ("pink" rgb 1 0.75 0.75) ("purple" rgb 0.75 0 0.25) ("teal" rgb 0 0.5 0.5) ("violet" rgb 0.5 0 0.5)
    ("cyan" cmyk 1 0 0 0) ("magenta" cmyk 0 1 0 0) ("yellow" cmyk 0 0 1 0) ("olive" cmyk 0 0 1 0.5)
    ("black" gray 0) ("darkgray" gray 0.25) ("gray" gray 0.5) ("lightgray" gray 0.75) ("white" gray 1)))
(defconst texit--dvips-colors
  '(("GreenYellow" .15 0 .69 0) ("Yellow" 0 0 1 0) ("Goldenrod" 0 .10 .84 0) ("Dandelion" 0 .29 .84 0) ("Apricot" 0 .32 .52 0) ("Peach" 0 .50 .70 0)
    ("Melon" 0 .46 .50 0) ("YellowOrange" 0 .42 1 0) ("Orange" 0 .61 .87 0) ("BurntOrange" 0 .51 1 0) ("Bittersweet" 0 .75 1 .24) ("RedOrange" 0 .77 .87 0)
    ("Mahogany" 0 .85 .87 .35) ("Maroon" 0 .87 .68 .32) ("BrickRed" 0 .89 .94 .28) ("Red" 0 1 1 0) ("OrangeRed" 0 1 .50 0) ("RubineRed" 0 1 .13 0)
    ("WildStrawberry" 0 .96 .39 0) ("Salmon" 0 .53 .38 0) ("CarnationPink" 0 .63 0 0) ("Magenta" 0 1 0 0) ("VioletRed" 0 .81 0 0) ("Rhodamine" 0 .82 0 0)
    ("Mulberry" .34 .90 0 .02) ("RedViolet" .07 .90 0 .34) ("Fuchsia" .47 .91 0 .08) ("Lavender" 0 .48 0 0) ("Thistle" .12 .59 0 0) ("Orchid" .32 .64 0 0)
    ("DarkOrchid" .40 .80 .20 0) ("Purple" .45 .86 0 0) ("Plum" .50 1 0 0) ("Violet" .79 .88 0 0) ("RoyalPurple" .75 .90 0 0) ("BlueViolet" .86 .91 0 .04)
    ("Periwinkle" .57 .55 0 0) ("CadetBlue" .62 .57 .23 0) ("CornflowerBlue" .65 .13 0 0) ("MidnightBlue" .98 .13 0 .43) ("NavyBlue" .94 .54 0 0) ("RoyalBlue" 1 .50 0 0)
    ("Blue" 1 1 0 0) ("Cerulean" .94 .11 0 0) ("Cyan" 1 0 0 0) ("ProcessBlue" .96 0 0 0) ("SkyBlue" .62 0 .12 0) ("Turquoise" .85 0 .20 0) ("TealBlue" .86 0 .34 .02)
    ("Aquamarine" .82 0 .30 0) ("BlueGreen" .85 0 .33 0) ("Emerald" 1 0 .50 0) ("JungleGreen" .99 0 .52 0) ("SeaGreen" .69 0 .50 0) ("Green" 1 0 1 0)
    ("ForestGreen" .91 0 .88 .12) ("PineGreen" .92 0 .59 .25) ("LimeGreen" .50 0 1 0) ("YellowGreen" .44 0 .74 0) ("SpringGreen" .26 0 .76 0) ("OliveGreen" .64 0 .95 .40)
    ("RawSienna" 0 .72 1 .45) ("Sepia" 0 .83 1 .70) ("Brown" 0 .81 1 .60) ("Tan" .14 .42 .56 0) ("Gray" 0 0 0 .50) ("Black" 0 0 0 1) ("White" 0 0 0 0)))

(defun texit--color-parse (model spec)
  "Parse colour SPEC of MODEL into (MODEL NUMBERS...)."
  (let ((n (mapcar #'string-to-number (split-string spec "[ ,]+" t))))
    (pcase model
      ((or "rgb" "gray" "cmyk") (cons (intern model) n))
      ("RGB" (cons 'rgb (mapcar (lambda (x) (/ x 255.0)) n)))
      ("Gray" (list 'gray (/ (car n) 15.0)))
      ("HTML" (let ((s (string-trim spec))) (list 'rgb (/ (string-to-number (substring s 0 2) 16) 255.0) (/ (string-to-number (substring s 2 4) 16) 255.0) (/ (string-to-number (substring s 4 6) 16) 255.0))))
      ("cmy" (list 'rgb (- 1 (nth 0 n)) (- 1 (nth 1 n)) (- 1 (nth 2 n))))
      ((or "hsb" "HSB" "Hsb")
       (let* ((h (* 6.0 (pcase model ("HSB" (/ (nth 0 n) 240.0)) ("Hsb" (/ (nth 0 n) 360.0)) (_ (nth 0 n))))) (s (nth 1 n)) (b (nth 2 n))
              (i (mod (truncate h) 6)) (f (- h (truncate h))) (p (* b (- 1 s))) (q (* b (- 1 (* s f)))) (r (* b (- 1 (* s (- 1 f))))))
         (cons 'rgb (pcase i (0 (list b r p)) (1 (list q b p)) (2 (list p b r)) (3 (list p q b)) (4 (list r p b)) (_ (list b p q))))))
      ("named" (texit--color-expr spec))
      (_ (texit--error "Undefined color model %s" model) '(gray 0)))))

(defun texit--color-convert (c model)
  "Convert colour C to MODEL (rgb, gray, cmyk)."
  (if (eq (car c) model) c
    (let ((rgb (pcase (car c) ('rgb (cdr c)) ('gray (make-list 3 (nth 1 c)))
                 (_ (let ((k (nth 4 c))) (mapcar (lambda (x) (- 1.0 (min 1.0 (+ x k)))) (take 3 (cdr c))))))))
      (pcase model
        ('rgb (cons 'rgb rgb))
        ('gray (list 'gray (if (eq (car c) 'gray) (nth 1 c) (+ (* .3 (nth 0 rgb)) (* .59 (nth 1 rgb)) (* .11 (nth 2 rgb))))))
        (_ (if (eq (car c) 'gray) (list 'cmyk 0 0 0 (- 1.0 (nth 1 c)))
             (let* ((cmy (mapcar (lambda (x) (- 1.0 x)) rgb)) (k (apply #'min cmy))) (cons 'cmyk (append (mapcar (lambda (x) (- x k)) cmy) (list k))))))))))

(defun texit--color-lookup (name)
  "Colour called NAME, or nil."
  (cond
   ((equal name ".") (or (texit--u U-COLOR) '(gray 0)))
   (t (let* ((s (texit--macro-string (concat "\\color@" name))))
        (or (and s (string-match "\\\\?xcolor@ *{}{[^}]*}{\\([^}]*\\)}{\\([^}]*\\)}" s)
                 (texit--color-parse (match-string 1 s) (match-string 2 s)))
            ;; Fall back on names that Emacs knows (svgnames, x11names).
            (let ((e (assoc (downcase (replace-regexp-in-string "[^A-Za-z0-9]" "" name)) color-name-rgb-alist)))
              (and e (cons 'rgb (mapcar (lambda (x) (/ x 65535.0)) (cdr e))))))))))

(defun texit--color-expr (str)
  "Evaluate the xcolor expression STR."
  (setq str (string-trim str))
  (let ((neg nil))
    (while (string-prefix-p "-" str) (setq neg (not neg) str (substring str 1)))
    (let* ((parts (split-string str "!")) (c (texit--color-lookup (car parts))))
      (unless c (texit--error "Undefined color `%s'" (car parts)) (setq c '(gray 0)))
      (setq parts (cdr parts))
      (while (and parts (not (equal (car parts) "")))
        (let* ((p (/ (string-to-number (pop parts)) 100.0)) (n (if parts (pop parts) "white"))
               (d (texit--color-convert (or (texit--color-lookup n) '(gray 1)) (if (eq (car c) 'gray) (if (eq (car (texit--color-lookup n)) 'gray) 'gray 'rgb) (car c)))))
          (setq c (texit--color-convert c (car d)))
          (setq c (cons (car c) (cl-mapcar (lambda (a b) (+ (* p a) (* (- 1 p) b))) (cdr c) (cdr d))))))
      (if neg (let ((r (texit--color-convert c 'rgb))) (cons 'rgb (mapcar (lambda (x) (- 1.0 x)) (cdr r)))) c))))

(defun texit--fnum (x)
  (let ((s (format "%.5f" x)))
    (setq s (replace-regexp-in-string "\\.?0+\\'" "" s)) (if (member s '("" "-0" "-")) "0" s)))
(defun texit--color-literal (c)
  (let ((n (mapconcat #'texit--fnum (cdr c) " ")) (o (pcase (car c) ('rgb '("rg" . "RG")) ('gray '("g" . "G")) (_ '("k" . "K")))))
    (concat n " " (car o) " " n " " (cdr o))))
(defun texit--define-color (name c &optional global)
  (let ((i (texit--cs-index (concat "\\color@" name)))
        (m (texit--make-macro (append (list (texit--cs "xcolor@")) (texit--tokenize (format "{}{%s}{%s}{%s}" (texit--color-literal c) (car c) (mapconcat #'texit--fnum (cdr c) ",")))) 0 4)))
    (if (or global (/= 0 (texit-p "globaldefs"))) (texit--gset i m) (texit--lset i m))))

(texit-defp "definecolor" (_) (texit--opt-arg)
  (let ((n (texit--arg-string)) (m (texit--arg-string)) (s (texit--arg-string)))
    (texit--define-color n (texit--color-parse (car (last (split-string (car (split-string m "/")) ":"))) (car (split-string s "/"))))))
(texit-defp "providecolor" (_)
  (let ((n (texit--arg-string)) (m (texit--arg-string)) (s (texit--arg-string)))
    (unless (aref texit--eqtb (texit--cs-index (concat "\\color@" n))) (texit--define-color n (texit--color-parse m s)))))
(texit-defp "colorlet" (_) (texit--opt-arg)
  (let ((n (texit--arg-string)) (m (texit--opt-string)) (e (texit--arg-string)))
    (let ((c (texit--color-expr e)))
      (when (member m '("rgb" "gray" "cmyk")) (setq c (texit--color-convert c (intern m))))
      (texit--define-color n c))))
(defun texit--color-args ()
  (let ((m (texit--opt-string)) (s (texit--arg-string)))
    (if m (texit--color-parse m s) (texit--color-expr s))))
(texit-defp "color" (_)
  (let ((c (texit--color-args)))
    (texit--lset (texit$ U-COLOR) c)
    (texit--lset (texit--cs-index "current@color") (texit--make-macro (texit--str-toks (texit--color-literal c))))
    (texit--unread (texit--cs "set@color"))))
(texit-defp "texit@getcolor" (_)
  ;; \texit@getcolor\cs[model]{spec}: store the literal
  (let ((i (texit--scan-definable)) (c (texit--color-args)))
    (texit--lset i (texit--make-macro (texit--str-toks (texit--color-literal c))))))
(texit-defp "extractcolorspec" (_)
  (let ((c (texit--color-expr (texit--arg-string))) (i (texit--scan-definable-arg)))
    (texit--lset i (texit--make-macro (texit--tokenize (format "{%s}{%s}" (car c) (mapconcat #'texit--fnum (cdr c) ",")))))))
(texit-defp "convertcolorspec" (_)
  (let* ((c (texit--color-parse (texit--arg-string) (texit--arg-string))) (m (texit--arg-string)) (i (texit--scan-definable-arg))
         (r (texit--color-convert c (if (equal m "HTML") 'rgb (intern (downcase m))))))
    (texit--lset i (texit--make-macro (texit--str-toks (if (equal m "HTML") (upcase (substring (apply #'texit--hex (cdr r)) 1)) (mapconcat #'texit--fnum (cdr r) ",")))))))
(texit-defp "texit@dvipscolors" (_) (dolist (c texit--dvips-colors) (texit--define-color (car c) (cons 'cmyk (cdr c)) t)))
(texit-defp "texit@basecolors" (_) (dolist (c texit--base-colors) (texit--define-color (car c) (cdr c) t)))

;;;; Table preambles

(defun texit--split-toks (toks char)
  "Split TOKS at top level occurrences of character CHAR."
  (let (r cur (d 0))
    (dolist (tk toks)
      (cond ((and (= d 0) (< tk (texit$ CS)) (= (logand tk (texit$ CHMASK)) char) (memq (ash tk -21) '(4 11 12 13)))
             (push (nreverse cur) r) (setq cur nil))
            (t (when (< tk (texit$ CS)) (pcase (ash tk -21) (1 (cl-incf d)) (2 (cl-decf d))))
               (push tk cur))))
    (push (nreverse cur) r)
    (nreverse r)))

(defun texit--expand-colspec (toks)
  "Expand *{n}{..} and \\newcolumntype letters in TOKS; return items.
Items are (CHAR . ARGS) where args are token lists."
  (let (r tk (steps 0))
    (cl-flet ((arg () (while (eq (car toks) (texit--tok 10 32)) (pop toks))
                   (let ((x (pop toks)))
                     (if (and x (< x (texit$ CS)) (= (ash x -21) 1))
                         (let ((d 1) a)
                           (while (and toks (> d 0))
                             (setq x (pop toks))
                             (when (< x (texit$ CS)) (pcase (ash x -21) (1 (cl-incf d)) (2 (cl-decf d))))
                             (when (> d 0) (push x a)))
                           (nreverse a))
                       (and x (list x))))))
      (while toks
        (setq tk (pop toks) steps (1+ steps))
        (when (> steps 2000) (texit--error "This column specification does not end") (setq toks nil))
        (if (>= tk (texit$ CS))
            (let ((m (texit--meaning tk)))
              (if (vectorp m) (setq toks (append (texit--body-toks (aref m 1)) toks))
                (push (list 'cs tk) r)))
          (let ((c (logand tk (texit$ CHMASK))) nc)
            (cond
             ((= c 32))
             ((= c ?*) (let ((n (texit--eval-with (texit--toks-string (arg)) #'texit--scan-int)) (a (arg)))
                         (dotimes (_ (max 0 n)) (setq toks (append a toks)))))
             ((setq nc (aref texit--eqtb (texit--cs-index (format "NC@%c" c))))
              (let ((n (aref nc 0)) args tail)
                (dotimes (_ n) (push (arg) args)) (setq args (nreverse args))
                (dolist (seg (aref nc 1)) (setq tail (if (integerp seg) (append (nth (1- seg) args) tail) (append seg tail))))
                (setq toks (append tail toks))))
             ((memq c '(?p ?m ?b ?@ ?! ?> ?< ?w ?W ?X ?D))
              (let ((args (list (arg)))) (when (memq c '(?w ?W)) (setq args (append args (list (arg)))))
                   (when (eq c ?X) (setq toks (append (car args) toks) args nil))
                   (push (cons c args) r)))
             (t (push (list c) r)))))))
    (nreverse r)))

(texit-defp "newcolumntype" (_)
  (let* ((c (texit--plain-string (texit--read-arg))) (o (texit--opt-arg)) (n (if (eq o 'none) 0 (string-to-number (texit--plain-string o)))))
    (texit--need-lbrace)
    (texit--lset (texit--cs-index (concat "NC@" c)) (vector n (texit--make-body (texit--scan-body n)) 1 nil))))

(defun texit--colspec-preamble (toks math)
  "Convert column specification TOKS to an \\halign preamble.
MATH non-nil for array.  The result includes the final \\cr."
  (let* ((items (texit--expand-colspec toks)) (out nil) (cols nil) (ncols 0)
         (sep (texit--tokenize-at "\\hskip\\col@sep")) (arr (member "array" (texit--u U-PKGS)))
         (rule (texit--tokenize-at (if arr "\\vrule width\\arrayrulewidth\\relax" "\\hskip-.5\\arrayrulewidth\\vrule width\\arrayrulewidth\\hskip-.5\\arrayrulewidth\\relax")))
         (prefix nil) (pending-before nil) (skipsep nil) (last 'start))
    ;; COLS: list of [BEFORE U ALIGN V AFTER]; separators are attached to cells.
    (dolist (it items)
      (pcase (car it)
        (?| (let ((l (if (eq last ?|) (append (texit--tokenize-at "\\hskip\\doublerulesep") rule) rule)))
              (if (null cols) (setq pending-before (append pending-before l)) (setf (nth 4 (car cols)) (append (nth 4 (car cols)) l)))))
        ((or ?@ ?!)
         (let ((l (append (list (texit--tok 1 ?{)) (when math (list (texit--tok 3 ?$))) (cadr it) (when math (list (texit--tok 3 ?$))) (list (texit--tok 2 ?})))))
           (if (null cols) (progn (setq pending-before (append pending-before l)) (when (eq (car it) ?@) (setq skipsep t)))
             (setf (nth 4 (car cols)) (append (nth 4 (car cols)) l))
             (when (eq (car it) ?@) (setf (nth 5 (car cols)) t)
                   (setq skipsep t)))))
        (?> (setq prefix (append (cadr it) prefix)))
        (?< (when cols (setf (nth 3 (car cols)) (append (nth 3 (car cols)) (cadr it)))))
        ('cs nil)
        (c (push (list (prog1 (if skipsep (cons 'nosep pending-before) (cons 'sep pending-before)) (setq pending-before nil skipsep nil)) prefix (cons c (cdr it)) nil nil nil) cols)
           (setq prefix nil ncols (1+ ncols))))
      (setq last (car it)))
    (setq cols (nreverse cols))
    ;; Emit.
    (let ((first t) (hash (texit--tok 6 ?#)) (d (and math (list (texit--tok 3 ?$)))))
      (dolist (c cols)
        (unless first (push (list (texit--tok 4 ?&)) out))
        (let* ((before (nth 0 c)) (al (nth 2 c)) (u nil) (v nil) (pre (nth 1 c)) (post (nth 3 c)))
          (when first (setq u (list (texit--cs "@arstrut"))))
          (setq u (append u (cdr before) (unless (eq (car before) 'nosep) sep)))
          (cl-flet ((tk (s) (texit--tokenize-at s)))
            (pcase (car al)
              (?l (setq u (append u (tk "\\hskip1sp") d pre (unless math (tk "\\ignorespaces "))) v (append (unless math (tk "\\unskip")) post d (tk "\\hfil"))))
              (?c (setq u (append u (tk "\\hfil\\hskip1sp") d pre (unless math (tk "\\ignorespaces "))) v (append (unless math (tk "\\unskip")) post d (tk "\\hfil"))))
              (?r (setq u (append u (tk "\\hfil\\hskip1sp") d pre (unless math (tk "\\ignorespaces "))) v (append (unless math (tk "\\unskip")) post d)))
              ((or ?p ?m ?b)
               (setq u (append u (tk (pcase (car al) (?m "\\texit@mbox") (?b "\\texit@bbox") (_ "\\@startpbox"))) (list (texit--tok 1 ?{)) (cadr al) (list (texit--tok 2 ?})) pre (tk "\\ignorespaces "))
                     v (append (tk "\\unskip") post (tk (pcase (car al) (?m "\\texit@endmbox") (?b "\\texit@endbbox") (_ "\\@endpbox"))))))
              ((or ?w ?W)
               (let ((a (texit--plain-string (cadr al))))
                 (setq u (append u (tk "\\texit@wbox") (list (texit--tok 1 ?{)) (caddr al) (list (texit--tok 2 ?})) (tk (if (equal a "l") "" "\\hfil")) d pre (tk "\\ignorespaces "))
                       v (append (tk "\\unskip") post d (tk (if (equal a "r") "" "\\hfil")) (tk "\\texit@endwbox")))))
              (?X (setq u (append u (tk "\\@startpbox{\\TX@col@width}") pre (tk "\\ignorespaces ")) v (append (tk "\\unskip") post (tk "\\@endpbox"))))
              (?S (setq u (append u (tk "\\hfil") pre (tk "\\ignorespaces ")) v (append (tk "\\unskip") post (tk "\\hfil"))))
              (_ (texit--error "Illegal character in table preamble: %s" (car al))
                 (setq u (append u (tk "\\hfil") d pre) v (append post d (tk "\\hfil"))))))
          (setq v (append v (unless (nth 5 c) sep) (nth 4 c)))
          (push u out) (push (list hash) out) (push v out)
          (setq first nil))))
    (when (null cols) (push (append (list (texit--cs "@arstrut")) pending-before (list (texit--tok 6 ?#))) out))
    (texit--lset (texit--cs-index "texit@ncols") (texit--make-macro (texit--str-toks (number-to-string ncols))))
    (append (apply #'append (nreverse out)) (list (texit--cs* "cr")))))

;; \texit@halign{HALIGN SPEC}{COLSPEC}: starts \halign{preamble\cr
(texit-defp "texit@halign" (_)
  (let* ((spec (texit--read-arg)) (cs (texit--read-arg)) (math (= texit--mode (texit$ MMODE)))
         (pre (texit--colspec-preamble cs (vectorp (aref texit--eqtb (texit--cs-index "if@texit@arraymath"))))))
    (ignore math)
    (setq texit--toks (cons (texit--cs "halign") (append spec (list (texit--tok 1 ?{)) pre texit--toks)))))
(texit-defp "texit@multicol" (_)
  ;; \texit@multicol{n}{spec}: \multispan and the template, contents follow
  (let* ((n (string-to-number (texit--arg-string))) (cs (texit--read-arg)) (body (texit--read-arg))
         (pre (texit--colspec-preamble cs (vectorp (aref texit--eqtb (texit--cs-index "if@texit@arraymath")))))
         (h (cl-position (texit--tok 6 ?#) pre)))
    (setq pre (butlast pre))
    (setq texit--toks (append (cl-loop repeat (1- n) append (list (texit--cs "span") (texit--cs "omit")))
                              (take h pre) (list (texit--tok 1 ?{)) body (list (texit--tok 2 ?})) (nthcdr (1+ h) pre) texit--toks))))

;;;; Boxes with transformations, and graphics

(defun texit--transform-box (b m)
  "Box B transformed by matrix M = [a b c d] (PDF convention, y up)."
  (let* ((w (aref b 1)) (h (aref b 2)) (d (aref b 3))
         (pts (mapcar (lambda (p) (cons (+ (* (aref m 0) (car p)) (* (aref m 2) (cdr p))) (+ (* (aref m 1) (car p)) (* (aref m 3) (cdr p)))))
                      (list (cons 0 h) (cons w h) (cons 0 (- d)) (cons w (- d)))))
         (x0 (apply #'min (mapcar #'car pts))) (x1 (apply #'max (mapcar #'car pts)))
         (y0 (apply #'min (mapcar #'cdr pts))) (y1 (apply #'max (mapcar #'cdr pts)))
         (inner (texit--hpack (list (texit--whatsit 'literal (format "q %.6f %.6f %.6f %.6f 0 0 cm" (aref m 0) (aref m 1) (aref m 2) (aref m 3)) 'origin)
                                    (texit--with b 1 0) (texit--whatsit 'literal "Q" 'origin)))))
    (setq inner (texit--hpack (list (texit--kern-node (- (round x0))) inner)))
    (vector (texit$ N-HLIST) (round (- x1 x0)) (round y1) (- (round y0)) 0 (list inner) 0.0 0 0 nil)))

(defun texit--keyvals (toks)
  "Parse key=value list TOKS into an alist of strings."
  (let (r)
    (dolist (p (texit--split-toks toks ?,))
      (let* ((s (string-trim (texit--toks-string p))) (e (string-search "=" s)))
        (unless (equal s "")
          (push (if e (cons (string-trim (substring s 0 e)) (replace-regexp-in-string "\\`{\\(.*\\)}\\'" "\\1" (string-trim (substring s (1+ e))))) (cons s "true")) r))))
    (nreverse r)))

(texit-defp "texit@rotatebox" (_)
  ;; \texit@rotatebox{angle}: rotates \@tempboxa into the list
  (let* ((a (* float-pi (/ (string-to-number (texit--arg-string)) 180.0))) (i (+ (texit$ BOX) (texit--val (aref texit--eqtb (texit--cs-index "@tempboxa"))))) (b (aref texit--eqtb i)))
    (when b (texit--append-box (texit--transform-box b (vector (cos a) (sin a) (- (sin a)) (cos a)))))))
(texit-defp "texit@scalebox" (_)
  (let* ((sx (string-to-number (texit--arg-string))) (sy (string-to-number (texit--arg-string))) (b (aref texit--eqtb (+ (texit$ BOX) (texit--val (aref texit--eqtb (texit--cs-index "@tempboxa")))))))
    (when b (texit--append-box (texit--transform-box b (vector (float sx) 0.0 0.0 (float sy)))))))
(texit-defp "texit@resizebox" (_)
  (let* ((ws (texit--toks-string (texit--read-arg))) (hs (texit--toks-string (texit--read-arg))) (b (aref texit--eqtb (+ (texit$ BOX) (texit--val (aref texit--eqtb (texit--cs-index "@tempboxa")))))))
    (when b
      (let* ((sx (unless (string-match-p "\\`\\s-*!" ws) (/ (float (texit--eval-dimen ws)) (max 1 (aref b 1)))))
             (sy (unless (string-match-p "\\`\\s-*!" hs) (/ (float (texit--eval-dimen hs)) (max 1 (aref b 2))))))
        (texit--append-box (texit--transform-box b (vector (or sx sy 1.0) 0.0 0.0 (or sy sx 1.0))))))))

(defun texit--graphics-path (name)
  "Find image file NAME, also in \\graphicspath."
  (let* ((gp (texit--macro-string "Ginput@path")) (dirs (and gp (cl-remove-if #'string-empty-p (split-string gp "[{}]+")))) (exts '("" ".svg" ".png" ".jpg" ".jpeg" ".pdf")) r)
    (setq name (replace-regexp-in-string "\"" "" name))
    (or (texit--find-file name exts)
        (progn (dolist (d dirs) (unless r (setq r (texit--find-file (concat d name) exts)))) r))))

(texit-defp "texit@includegraphics" (tok)
  (texit--hcmd tok
    (let* ((opts (texit--keyvals (let ((o (texit--opt-arg))) (if (eq o 'none) nil o)))) (name (texit--arg-string)) (path (texit--graphics-path name))
           (size (if path (texit--image-size path) '(100.0 . 80.0))) (nw (round (* 65536 (car size)))) (nh (round (* 65536 (cdr size)))) (w nw) (h nh)
           (keep (equal "true" (cdr (assoc "keepaspectratio" opts)))) (angle nil) (scale nil) wset hset box)
      (dolist (o opts)
        (pcase (car o)
          ("width" (setq wset (texit--eval-dimen (cdr o)))) ((or "height" "totalheight") (setq hset (texit--eval-dimen (cdr o))))
          ("scale" (setq scale (string-to-number (cdr o)))) ("angle" (setq angle (string-to-number (cdr o))))))
      (cond ((and wset hset keep) (let ((s (min (/ (float wset) nw) (/ (float hset) nh)))) (setq w (round (* s nw)) h (round (* s nh)))))
            ((and wset hset) (setq w wset h hset))
            (wset (setq w wset h (round (/ (* (float nh) wset) nw)))) (hset (setq h hset w (round (/ (* (float nw) hset) nh)))))
      (when scale (setq w (round (* scale w)) h (round (* scale h))))
      (setq box (texit--hpack (list (if path (texit--whatsit 'image path (list w h 0) 1)
                                      (texit--error "File `%s' not found" name)
                                      (vector (texit$ N-HLIST) w h 0 0 (list (texit--whatsit 'literal (format "q .5 w .4 g .4 G 0 0 %.2f %.2f re S Q" (/ w 65781.76) (/ h 65781.76)) 'origin)) 0.0 0 0 nil)))))
      (when angle (let ((a (* float-pi (/ angle 180.0)))) (setq box (texit--transform-box box (vector (cos a) (sin a) (- (sin a)) (cos a))))))
      (texit--append-box box))))

;;;; Cross references

(defvar texit--labels (make-hash-table :test #'equal) "Labels: NAME to (TEXT PAGE TITLE TYPE).")
(defvar texit--labels-new (make-hash-table :test #'equal) "Labels defined in this run.")
(defvar texit--toc nil "Contents entries of the previous run: (FILE LEVEL TOKS PAGE), in order.")
(defvar texit--toc-new nil)
(defvar texit--refs-used nil "What was looked up: a list of (NAME FIELD VALUE POSITION).
NAME is a label, `toc' with FIELD the kind of contents, or `cites'.")
(defvar texit--undefined-refs nil)
(defvar texit--citations nil "Keys cited so far, most recent first.")

(texit-defp "texit@setlabel" (_)
  ;; \texit@setlabel{name}: value is \@currentlabel
  (let* ((n (texit--arg-string)) (v (texit--protected-expand (list (texit--cs "@currentlabel")))) (tt (and (aref texit--eqtb (texit--cs-index "@currentlabelname")) (texit--protected-expand (list (texit--cs "@currentlabelname")))))
         (ty (or (texit--u U-LABELTYPE) "")))
    (let ((e (list v nil tt ty)))
      (puthash n e texit--labels-new)
      (texit--tail-append (texit--whatsit 'label e))
      (texit--tail-append (texit--whatsit 'dest (concat "#label:" n))))))
(defun texit--lookup-label (n &optional field)
  "The entry of label N, of which FIELD is going to be used."
  (let ((e (if (eq field 1) (or (gethash n texit--labels) (gethash n texit--labels-new))
             (or (gethash n texit--labels-new) (gethash n texit--labels)))))
    (push (list n (or field 0) (if e (nth (or field 0) e) 'undefined) texit--src-beg) texit--refs-used)
    e))
(texit-defx "texit@refvalue" (_)
  ;; \texit@refvalue{index}{name}
  (let* ((k (string-to-number (texit--arg-string))) (n (texit--arg-string))
         (e (texit--lookup-label n k)) (v (nth k e)))
    (unless e (cl-pushnew n texit--undefined-refs :test #'equal))
    (setq texit--toks (append (cond ((and e (stringp v)) (texit--str-toks v)) ((and e v) v) (e (texit--str-toks "")) (t (texit--tokenize-at "\\texit@undefref"))) texit--toks))))
(texit-defp "texit@labeltype" (_) (texit--lset (texit$ U-LABELTYPE) (texit--arg-string)))
(defvar texit--toc-serial 0 "Number of the last contents entry made.")
(texit-defp "texit@tocentry" (_)
  ;; \texit@tocentry{file}{level}{text}
  (let* ((f (texit--arg-string)) (l (texit--arg-string)) (tx (texit--protected-expand (texit--read-arg))) (e (list f l tx nil (format "#toc:%d" (setq texit--toc-serial (1+ texit--toc-serial))))))
    (push e texit--toc-new)
    (texit--tail-append (texit--whatsit 'tocpage e))))
(declare-function texit--toc-value "texit-session")
(texit-defp "texit@starttoc" (_)
  (let ((f (texit--arg-string)) (i -1) r)
    (push (list 'toc f (texit--toc-value f) texit--src-beg) texit--refs-used)
    (dolist (e texit--toc)
      (when (equal (car e) f)
        (setq i (1+ i))
        (setq r (append r (list (texit--cs "contentsline") (texit--tok 1 ?{)) (texit--str-toks (nth 1 e)) (list (texit--tok 2 ?}) (texit--tok 1 ?{)) (nth 2 e)
                        (list (texit--tok 2 ?}) (texit--tok 1 ?{)) (texit--str-toks (or (nth 3 e) "0")) (list (texit--tok 2 ?}) (texit--tok 1 ?{)) (texit--str-toks (format "tocn:%s:%d" f i)) (list (texit--tok 2 ?}))))))
    (setq texit--toks (append r texit--toks))))

(texit-defp "bibliography" (_)
  (let* ((names (split-string (texit--arg-string) "," t "\\s-*"))
         (bbl (cl-some (lambda (n) (texit--find-local (concat n ".bbl"))) (append (list (or (bound-and-true-p texit--jobname) "texit")) names))))
    (push (list 'cites nil texit--citations texit--src-beg) texit--refs-used)
    (if bbl (texit--open-source (texit--file-source bbl) "bbl")
      (let ((code (texit--make-bbl (delq nil (mapcar (lambda (n) (texit--find-file n '(".bib" ""))) names)))))
        (texit--open-source code "bbl")))))
(defun texit--find-local (n)
  (let ((f (expand-file-name n (or texit--input-dir default-directory)))) (and (file-readable-p f) f)))
(declare-function texit--make-bbl "texit-bib")
(texit-defp "texit@citekey" (_) (dolist (k (split-string (texit--arg-string) "," t "\\s-*")) (cl-pushnew k texit--citations :test #'equal)))
(texit-defp "bibliographystyle" (_) (texit--gset (texit$ U-BIBSTYLE) (texit--arg-string)))

;;;; Verbatim material

(defun texit--read-verbatim (end)
  "Read source text up to the line containing string END; return its lines."
  (let* ((n (length end)) (p texit--pos) (found nil) (e (append end nil)) chars)
    (while (and (not found) (< p texit--len))
      (if (and (eq (aref texit--src p) (car e)) (<= (+ p n) texit--len)
               (let ((i 1) (ok t)) (while (and ok (< i n)) (if (eq (aref texit--src (+ p i)) (aref end i)) (setq i (1+ i)) (setq ok nil))) ok))
          (setq found t)
        (push (aref texit--src p) chars) (setq p (1+ p))))
    (setq texit--pos (if found (+ p n) p) texit--rstate 1)
    (let ((s (concat (nreverse chars))))
      ;; Text on the \begin line belongs to it.
      (when (string-match "\\`[ \t]*\n" s) (setq s (substring s (match-end 0))))
      (split-string (replace-regexp-in-string "\n[ \t]*\\'" "" s) "\n"))))

(defun texit--verb-toks (s)
  "Tokens for verbatim string S: other characters and fixed spaces."
  (let ((up (vectorp (aref texit--eqtb (texit--cs-index "texit@upquotes")))))
    (mapcar (lambda (c) (cond ((= c 32) (texit--cs "texit@vsp")) ((and up (= c ?')) (texit--cs "textquotesingle")) ((and up (= c ?`)) (texit--cs "textasciigrave"))
                              (t (texit--tok 12 c))))
            s)))

(defun texit--untabify (s)
  (if (not (string-search "\t" s)) s
    (let (r (col 0)) (mapc (lambda (c) (if (= c 9) (let ((k (- 8 (% col 8)))) (dotimes (_ k) (push 32 r)) (setq col (+ col k))) (push c r) (setq col (1+ col)))) s) (concat (nreverse r)))))

(texit-defp "texit@verbatim" (_)
  ;; \texit@verbatim{envname}{line macro}: each line becomes \macro{line}
  (let* ((env (texit--arg-string)) (mac (texit--read-arg)) (beg texit--src-beg) (lines (if (null texit--toks) (texit--read-verbatim (concat "\\end{" env "}")) (list "verbatim in argument"))) r)
    (setq texit--src-beg beg)
    (dolist (l lines)
      (setq r (nconc r (copy-sequence mac) (list (texit--tok 1 ?{)) (texit--verb-toks (texit--untabify l)) (list (texit--tok 2 ?})))))
    (setq texit--toks (nconc r (texit--tokenize (format "\\end{%s}" env)) texit--toks))))

(defvar texit-highlight-function nil
  "Function to colour program text for listings.
Called with (LANGUAGE CODE-STRING); returns CODE-STRING with TeX code that
sets the style of its parts in the text property `texit-style'.")

(texit-defp "texit@listing" (_)
  ;; \texit@listing{envname}{language}{line macro}
  (let* ((env (texit--arg-string)) (lang (texit--arg-string)) (mac (texit--read-arg)) (beg texit--src-beg)
         (lines (if (null texit--toks) (texit--read-verbatim (concat "\\end{" env "}")) '("")))
         (code (mapconcat #'texit--untabify lines "\n")) r)
    (setq texit--src-beg beg)
    (if-let* ((cmd (texit--command-chars)))
        (setq r (mapcan (lambda (l) (append mac (list (texit--tok 1 ?{) (texit--tok 1 ?{)) (texit--command-toks l cmd) (list (texit--tok 2 ?}) (texit--tok 2 ?})))) (split-string code "\n"))
              code nil))
    (when (and code texit-highlight-function (not (equal lang ""))) (setq code (or (ignore-errors (funcall texit-highlight-function lang code)) code)))
    (dolist (l (and code (split-string code "\n")))
      (setq r (nconc r (copy-sequence mac) (list (texit--tok 1 ?{)) (texit--propertized-toks l) (list (texit--tok 2 ?})))))
    (setq texit--toks (nconc r (texit--tokenize (format "\\end{%s}" env)) texit--toks))))

(defun texit--command-chars (&optional string)
  "The characters (ESCAPE BEGIN END) that fancyvrb's commandchars set, or nil.
STRING is the value of that key; by default it is that in effect."
  (let ((s (string-replace " " "" (or string (texit--macro-string "texit@lstcmd") ""))) (i 0) r)
    (unless (member s '("" "none"))
      (while (< i (length s))
        (when (and (eq (aref s i) ?\\) (< (1+ i) (length s))) (setq i (1+ i)))
        (push (aref s i) r) (setq i (1+ i)))
      (and (= (length r) 3) (nreverse r)))))

(defun texit--command-toks (s chars)
  "Tokens for the verbatim string S, where CHARS begin commands and groups."
  (let ((i 0) (n (length s)) (d 0) r)
    (while (< i n)
      (let ((c (aref s i)))
        (cond
         ((and (eq c (nth 0 chars)) (< (1+ i) n))
          (let ((e (if (eq (string-match "[a-zA-Z@]+" s (1+ i)) (1+ i)) (match-end 0) (+ i 2))))
            (push (texit--cs (substring s (1+ i) e)) r) (setq i e)))
         ((eq c (nth 1 chars)) (push (texit--tok 1 ?{) r) (setq d (1+ d) i (1+ i)))
         ;; Every line is on its own.
         ((eq c (nth 2 chars)) (when (> d 0) (push (texit--tok 2 ?}) r) (setq d (1- d))) (setq i (1+ i)))
         (t (push (car (texit--verb-toks (string c))) r) (setq i (1+ i))))))
    (dotimes (_ d) (push (texit--tok 2 ?}) r))
    (nreverse r)))

(defun texit--propertized-toks (s)
  "Tokens for S honouring the text properties made by `texit-highlight-function'."
  (let ((i 0) (n (length s)) r)
    (while (< i n)
      (let* ((j (next-property-change i s n)) (st (get-text-property i 'texit-style s))
             (ts (texit--verb-toks (substring-no-properties s i j))))
        (setq r (nconc r (if st (nconc (list (texit--tok 1 ?{)) (texit--tokenize-at (concat st "\\relax")) ts (list (texit--tok 2 ?}))) ts))
              i j)))
    r))

;;;; Miscellaneous helpers for the kernel

(texit-defp "texit@trimtoks" (_)
  ;; Strip spaces around, and one pair of braces from, \\toks@.
  (let* ((i (texit$ TOKS)) (l (aref texit--eqtb i)) (sp (texit--tok 10 32)))
    (while (eq (car l) sp) (setq l (cdr l)))
    (when (eq (car (last l)) sp)
      (setq l (reverse l)) (while (eq (car l) sp) (setq l (cdr l))) (setq l (nreverse l)))
    (when (and l (< (car l) (texit$ CS)) (= 1 (ash (car l) -21)))
      ;; Does the first brace match the last?
      (let ((d 0) (r l) (ok t))
        (while (and r ok)
          (when (< (car r) (texit$ CS)) (pcase (ash (car r) -21) (1 (setq d (1+ d))) (2 (setq d (1- d)))))
          (when (and (= d 0) (cdr r)) (setq ok nil))
          (setq r (cdr r)))
        (when ok (setq l (butlast (cdr l))))))
    (texit--lset i l)))

(texit-defp "texit@pagewhatsit" (_)
  ;; A command executed when the page is assembled.
  (texit--tail-append (texit--whatsit 'page (texit--read-arg))))
(texit-defp "texit@pagebreak" (_) (texit--tail-append (texit--whatsit 'clearpage)))
(texit-defp "texit@cleardouble" (_) (texit--tail-append (texit--whatsit 'cleardouble)))
(texit-defp "texit@float" (_)
  ;; \texit@float{type}{placement}{box register}
  (let* ((ty (texit--arg-string)) (pl (texit--arg-string)) (n (texit--eval-with (texit--toks-string (texit--read-arg)) #'texit--scan-int)) (b (texit--eq BOX n)))
    (when b
      (setq texit--has-migrating t)
      (texit--rawset (+ (texit$ BOX) n) nil)
      (let* ((i (texit--cs-index "texit@nfloat")) (reg (texit--val (aref texit--eqtb i))) (e (list nil nil)) (w (texit--whatsit 'float ty pl b e)))
        (texit--gset (+ (texit$ COUNT) reg) (1+ (texit--eq COUNT reg)))
        (puthash (format "@float:%d" (texit--eq COUNT reg)) e texit--labels-new)
        (if (= texit--mode (texit$ HMODE)) (texit--tail-append (vector (texit$ N-ADJUST) (list w)))
          (texit--tail-append w))))))
(defun texit--float-here (n)
  "Non-nil unless float number N was put somewhere else than in the text."
  (not (equal "" (car (gethash (format "@float:%d" n) texit--labels)))))
(texit-defif "texit@ifhere" ()
  ;; \texit@ifhere{placement}: is the float just made put here?
  (let ((h (string-search "h" (texit--arg-string))) (n (texit--eq COUNT (texit--val (aref texit--eqtb (texit--cs-index "texit@nfloat"))))))
    (when h
      (let ((v (texit--float-here n))) (push (list 'float n v texit--src-beg) texit--refs-used) v))))
(texit-defp "texit@addpackage" (_) (texit--gset (texit$ U-PKGS) (cons (texit--arg-string) (texit--u U-PKGS))))
(texit-defif "texit@ifpackage" () (member (texit--arg-string) (texit--u U-PKGS)))
(texit-defif "ifTeXiT" () t)
(texit-defif "texit@iffileexists" () (let ((n (texit--arg-string))) (or (gethash n texit--vfiles) (texit--find-file n '("" ".tex")))))
(texit-defif "texit@ifemptyarg" () (null (cl-remove (texit--tok 10 32) (texit--read-arg))))
;; Conditionals have to be primitive, and without a digit in the name: a macro
;; with one inside is not counted when TeX skips what is not to be done.
(texit-defif "texit@iftt" () (eql -1 (aref (aref texit--fonts (texit--eq CURFONT)) 10)))
;; In OT1, LaTeX takes some symbols from other fonts although cmtt has them.
(texit-defif "texit@ifttTone" () (and (equal (texit--u U-ENC) "T1") (eql -1 (aref (aref texit--fonts (texit--eq CURFONT)) 10))))
(texit-defif "texit@ifrealTone" () (texit--real-t1-p))
(texit-defx "texit@today" (_) (setq texit--toks (texit--str-toks (let ((system-time-locale "C")) (format-time-string "%B %-d, %Y")) texit--toks)))
(texit-defp "texit@settime" (_)
  (let ((d (decode-time)))
    (texit--gset (texit--par "year") (nth 5 d)) (texit--gset (texit--par "month") (nth 4 d)) (texit--gset (texit--par "day") (nth 3 d)) (texit--gset (texit--par "time") (+ (* 60 (nth 2 d)) (nth 1 d)))))

(texit-defx "texit@calc" (_)
  ;; \texit@calc{expr}: calc package style expression to \glueexpr form
  (let ((s (texit--toks-string (texit--read-arg))))
    (setq s (replace-regexp-in-string "\\\\real *{\\([^}]*\\)}" (lambda (m) (let ((v (string-to-number (match-string 1 m)))) (format "%d/65536" (round (* v 65536))))) s t))
    (setq texit--toks (append (texit--tokenize-at s) texit--toks))))

(provide 'texit-latex)
;;; texit-latex.el ends here
