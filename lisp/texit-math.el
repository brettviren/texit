;;; texit-math.el --- Math typesetting -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Math mode and the conversion of formulas to boxes, following Appendix G of
;; The TeXbook.
;;
;; Math list nodes:
;;   noad     [T class nucleus sup sub extra hlist]
;;   fraction [T thickness num den left right hlist]
;;   style    [T style]      choice [T d t s ss]
;; A field (nucleus etc.) is nil, a fixnum SOURCE<<20|FAM<<8|CHAR,
;; (box . BOX), (mlist . LIST) or (tchar . FIXNUM).
;; Classes: 0 ord 1 op 2 bin 3 rel 4 open 5 close 6 punct 7 inner 8 radical
;; 9 under 10 over 11 accent 12 vcenter 13 left 14 right 15 middle.

;;; Code:

(require 'texit-build)

(declare-function texit--align-tab "texit-align")

(defvar texit--mathml-hook nil
  "When non-nil, a function given (MLIST STYLE) that returns a node to use.")

(defmacro texit--noad (class &optional nuc sup sub extra)
  `(vector (texit$ N-NOAD) ,class ,nuc ,sup ,sub ,extra nil))

;;;; Entering and leaving math

(defun texit--math-group (cont)
  "Begin a math group; CONT is called with its (mlist . LIST) field."
  (texit--push-nest (texit$ MMODE) t)
  (texit--begin-group 'math
                      (lambda ()
                        (let ((l (texit--fin-mlist)))
                          (texit--end-group)
                          (funcall cont (texit--simplify-field l))))))

(defun texit--simplify-field (l)
  "Field for math list L, unwrapping a single plain ordinary atom."
  (if (and l (null (cdr l)) (vectorp (car l)) (= (aref (car l) 0) (texit$ N-NOAD))
           (= (aref (car l) 1) 0) (null (aref (car l) 3)) (null (aref (car l) 4))
           (aref (car l) 2))
      (aref (car l) 2)
    (cons 'mlist l)))

(defun texit--fin-mlist (&optional right)
  "Finish the current math list; RIGHT is a right delimiter noad."
  (let ((inc texit--incompleat))
    (when inc
      (let* ((den (reverse texit--list)) (num (aref inc 2)) (left nil))
        (when (and num (vectorp (car num)) (= (aref (car num) 0) 16) (= (aref (car num) 1) 13))
          (setq left (car num) num (cdr num)))
        (setq texit--incompleat nil)
        (aset inc 2 num) (aset inc 3 den)
        (setq texit--list (if left (list inc left) (list inc)))))
    (when right (push right texit--list))
    (texit--pop-nest)))

(defvar texit--math-start-function #'ignore
  "Function called before a formula begins, to select math fonts.")

(defun texit--math-shift (tok)
  "Handle math shift token TOK in horizontal mode."
  (funcall texit--math-start-function)
  (let ((nx (texit--next-plain)))
    (cond
     ((and (< nx (texit$ CS)) (>= nx 0) (= (ash nx -21) 3) (not texit--inner))
      (texit--begin-display))
     (t
      (when (>= nx 0) (texit--unread nx))
      (ignore tok)
      (texit--push-nest (texit$ MMODE) t)
      (texit--begin-group 'mshift)
      (texit--lset (texit--par "fam") -1)
      (let ((e (texit-p "everymath")))
        (when e (setq texit--toks (append e texit--toks))))))))

(defun texit--begin-display ()
  "Begin a displayed formula."
  (let ((w (- (texit$ MAXDIMEN))) dim)
    (if (null texit--list) (texit--pop-nest)
      (texit--line-break t)
      ;; Natural width of the last line.
      (let ((b (cl-find-if (lambda (n) (and (vectorp n) (= (aref n 0) 0))) texit--list)))
        (when b
          (let* ((l (aref b 5)) (f (texit--eq CURFONT)) (x 0) (vis 0) (stretched nil)
                 (sign (aref b 7)) (ord (aref b 8)))
            (dolist (n l)
              (if (integerp n) (setq x (+ x (texit--char-width n)) vis x)
                (let ((ty (aref n 0)))
                  (cond
                   ((or (<= ty 2)) (setq x (+ x (aref n 1)) vis x))
                   ((or (= ty 11) (= ty 9)) (setq x (+ x (aref n 1))))
                   ((= ty 7) (setq x (+ x (texit--list-width (aref n 3)))))
                   ((= ty 10)
                    (let ((g (aref n 1)))
                      (setq x (+ x (aref g 0)))
                      (when (or (and (= sign 1) (= ord (aref g 2)) (/= 0 (aref g 1)))
                                (and (= sign 2) (= ord (aref g 4)) (/= 0 (aref g 3))))
                        (setq stretched x))))))))
            ;; Glue set matters only if visible material follows it.
            (setq w (if (and stretched (> vis stretched)) (texit$ MAXDIMEN)
                      (+ vis (aref b 4) (* 2 (texit--font-param f 6)))))))))
    (setq dim (let ((texit--prev-graf (+ texit--prev-graf 1))) (texit--line-width 1)))
    (texit--push-nest (texit$ MMODE) nil)
    (texit--begin-group 'mshift)
    (texit--lset (texit--par "fam") -1)
    (texit--lset (texit--par "predisplaysize") w)
    (texit--lset (texit--par "displaywidth") (car dim))
    (texit--lset (texit--par "displayindent") (cdr dim))
    (let ((e (texit-p "everydisplay")))
      (when e (setq texit--toks (append e texit--toks))))))

(defvar texit--eqno nil "Equation number (BOX . LEFT-P) of the display being finished.")

(defun texit--math-end (_tok)
  "Handle a math shift in math mode."
  (cond
   ((not (memq texit--group-type '(mshift)))
    (texit--math-recover t))
   (texit--inner
    (if (eq (aref (car texit--nest) 1) 'eqno-pending)
        (texit--finish-eqno)
      (let* ((l (texit--fin-mlist)) (ms (texit-p "mathsurround"))
             (hl (if texit--mathml-hook (list (funcall texit--mathml-hook l 2))
                   (texit--mlist-to-hlist l 2 (not texit--inner)))))
        (texit--tail-append (vector (texit$ N-MATH) ms t))
        (dolist (n hl) (texit--tail-append n))
        (texit--tail-append (vector (texit$ N-MATH) ms nil))
        (setq texit--space-factor 1000)
        (texit--end-group))))
   (t
    ;; A display must end with two math shifts.
    (let ((nx (texit--get-x)))
      (unless (and (< texit--m (texit$ CS)) (>= nx 0) (= (ash texit--m -21) 3))
        (texit--error "Display math should end with $$")
        (texit--unread-x nx))
      (texit--finish-display)))))

(defun texit--finish-eqno ()
  "Finish an equation number and the display it belongs to."
  (let* ((l (texit--fin-mlist)) (left (eq texit--inner 'left)) box)
    (setq box (texit--hpack (if texit--mathml-hook (list (funcall texit--mathml-hook l 2))
                              (texit--mlist-to-hlist l 2 nil))))
    (texit--end-group)
    (setq texit--inner nil)
    (setq texit--eqno (cons box left))
    (let ((nx (texit--get-x)))
      (unless (and (< texit--m (texit$ CS)) (>= nx 0) (= (ash texit--m -21) 3))
        (texit--error "Display math should end with $$")
        (texit--unread-x nx)))
    (texit--finish-display)))

(defun texit--begin-eqno (left)
  (if (or texit--inner (/= texit--mode (texit$ MMODE)))
      (texit--error "You can't use \\eqno here")
    ;; Mark the display level so that its number is recognised when finished.
    (setq texit--inner 'eqno-pending)
    (texit--push-nest (texit$ MMODE) t)
    (aset (car texit--nest) 1 'eqno-pending)
    (setq texit--inner (if left 'left t))
    (texit--begin-group 'mshift)
    (texit--lset (texit--par "fam") -1)
    (let ((e (texit-p "everymath"))) (when e (setq texit--toks (append e texit--toks))))))
(texit-defp "eqno" (_) (texit--begin-eqno nil))
(texit-defp "leqno" (_) (texit--begin-eqno t))

(defun texit--finish-display ()
  "Append the current display to the enclosing vertical list."
  (let* ((eq texit--eqno) (a (car eq)) (left (cdr eq)) (mig nil)
         (l (texit--fin-mlist))
         (p (if texit--mathml-hook (list (funcall texit--mathml-hook l 0))
              (texit--mlist-to-hlist l 0 nil)))
         (b nil) w (z (texit-p "displaywidth")) (s (texit-p "displayindent"))
         (e (if a (aref a 1) 0))
         (q (if a (+ e (texit--font-param (texit--eq FAM 2) 6)) 0))
         (pre (texit-p "predisplaypenalty")) (post (texit-p "postdisplaypenalty"))
         (pds (texit-p "predisplaysize"))
         (as (texit-p "abovedisplayskip")) (bs (texit-p "belowdisplayskip"))
         (ass (texit-p "abovedisplayshortskip")) (bss (texit-p "belowdisplayshortskip"))
         d g1 g2)
    (setq texit--eqno nil)
    (when texit--has-migrating
      (let ((sp (texit--split-migrating p))) (setq p (car sp) mig (cdr sp))))
    (setq b (texit--hpack p) w (aref b 1))
    (when (> (+ w q) z)
      (let ((sh 0) (inf nil))
        (dolist (n p) (when (and (vectorp n) (= (aref n 0) 10))
                        (if (= 0 (aref (aref n 1) 4)) (setq sh (+ sh (aref (aref n 1) 3)))
                          (setq inf t))))
        (if (and (/= e 0) (or inf (<= (- (+ w q) sh) z)))
            (setq b (texit--hpack p (- z q)))
          (setq e 0)
          (when (> w z) (setq b (texit--hpack p z)))))
      (setq w (aref b 1)))
    (setq d (/ (- z w) 2))
    (when (and (> e 0) (< d (* 2 e)))
      (setq d (/ (- z w e) 2))
      (when (and p (vectorp (car p)) (= 10 (aref (car p) 0))) (setq d 0)))
    ;; The group is still open: \lineskip and so on set in the display count.
    (texit--tail-append (texit--penalty-node pre))
    (if (or (<= (+ d s) pds) left) (setq g1 as g2 bs) (setq g1 ass g2 bss))
    (if (and left (= e 0) a)
        (progn (texit--append-to-vlist (texit--with a 4 s))
               (texit--tail-append (texit--penalty-node 10000)))
      (texit--tail-append (texit--glue-node g1)))
    (when (/= e 0)
      (let ((r (texit--kern-node (- z w e d))))
        (if left (setq b (texit--hpack (list a r b)) d 0)
          (setq b (texit--hpack (list b r a))))))
    (setq b (texit--with b 4 (+ s d)))
    (aset b 9 'display)
    (texit--append-to-vlist b)
    (when (and a (= e 0) (not left))
      (texit--tail-append (texit--penalty-node 10000))
      (texit--append-to-vlist (texit--with a 4 (- (+ s z) (aref a 1))))
      (setq g2 nil))
    (dolist (m mig) (texit--tail-append m))
    (texit--tail-append (texit--penalty-node post))
    (when g2 (texit--tail-append (texit--glue-node g2)))
    (texit--end-group)
    (texit--resume-after-display)))

(defun texit--resume-after-display ()
  (setq texit--prev-graf (+ texit--prev-graf 3))
  (texit--push-nest (texit$ HMODE) nil)
  (let ((nx (texit--get-x)))
    (unless (texit--space-p texit--m) (texit--unread-x nx))))

(defun texit--math-recover (&optional shift)
  "Insert what is missing to close the innermost math group.
SHIFT non-nil when a math shift was seen, which is put back."
  (when shift (texit--unread (texit--tok 3 ?$)))
  (pcase texit--group-type
    ('mshift (unless texit--inner (texit--unread (texit--tok 3 ?$)))
             (when (eq (aref (car texit--nest) 1) 'eqno-pending) (texit--unread (texit--tok 3 ?$)))
             (texit--unread (texit--tok 3 ?$)))
    ('math (texit--error "Missing } inserted") (texit--unread (texit--tok 2 ?})))
    ('mleft (texit--error "Missing \\right. inserted")
            (setq texit--toks (cons (texit--cs* "right") (cons (texit--tok 12 ?.) texit--toks))))
    ('semi (texit--error "Missing \\endgroup inserted") (texit--unread (texit--cs "endgroup")))
    (_ (texit--error "Extra }, or forgotten $")
       (if texit--group-closer (texit--unread (texit--tok 2 ?}))
         (if (> texit--cur-level 0) (texit--end-group)
           (setq texit--stop 'eof))))))

;;;; Math characters

(defun texit--math-token (tok m)
  "Execute character token TOK with meaning M in math mode."
  (let ((cat (ash m -21)) (c (logand m (texit$ CHMASK))))
    (cond
     ((or (= cat 11) (= cat 12)) (texit--math-char-code c))
     ((= cat 10))
     ((= cat 1)
      (let ((n (texit--noad 0)))
        (texit--tail-append n)
        (texit--math-group (lambda (f)
                             (aset n 2 f)
                             ;; {\bar x} is an accent noad, for spacing.
                             (when (and (eq (car-safe f) 'mlist) (cdr f) (null (cddr f))
                                        (vectorp (cadr f)) (= (aref (cadr f) 0) 16)
                                        (= (aref (cadr f) 1) 11)
                                        (eq n (car texit--list)))
                               (setcar texit--list (copy-sequence (cadr f))))))))
     ((= cat 2) (texit--math-close-brace))
     ((= cat 3) (texit--math-end tok))
     ((= cat 4) (texit--align-tab tok))
     ((= cat 7) (texit--script 3))
     ((= cat 8) (texit--script 4))
     (t (texit--error "You can't use a macro parameter character in math mode")))))

(defun texit--math-close-brace ()
  (cond ((memq texit--group-type '(mshift mleft))
         ;; TeX inserts what is missing before the brace.
         (texit--unread (texit--tok 2 ?}))
         (texit--math-recover))
        (t (texit--right-brace))))

(defun texit--mathcode-of (c)
  "Mathcode of character C, or nil after inserting tokens to be used instead."
  (if (>= c 128)
      (progn (setq texit--toks (append (funcall texit--unicode-function c) texit--toks)) nil)
    (let ((code (texit--eq MATHCODE c)))
      (if (>= code #x8000)
          (progn (texit--unread (+ (texit$ CS) (texit$ ACTIVE) c)) nil)
        code))))

(defun texit--mathchar-parts (code)
  "Return (CLASS . FIELD) for mathchar CODE."
  (let* ((class (ash code -12)) (fam (logand 15 (ash code -8))) (cf (texit-p "fam")))
    (when (>= class 7)
      (setq class 0)
      (when (and (>= cf 0) (< cf 16)) (setq fam cf)))
    (cons class (+ (* texit--src-beg 1048576) (ash fam 8) (logand code 255)))))

(defun texit--do-mathchar (code)
  (if (= texit--mode (texit$ MMODE))
      (let ((p (texit--mathchar-parts code)))
        (texit--tail-append (texit--noad (car p) (cdr p))))
    ;; As TeX: insert the missing $ .
    (texit--error "Missing $ inserted")
    (if (= texit--mode (texit$ VMODE))
        (progn (setq texit--toks (cons (texit--cs "mathchar") (texit--str-toks (number-to-string code) (cons (texit--cs* "relax") texit--toks))))
               (texit--new-graf t))
      (let ((l (texit--mlist-to-hlist (list (texit--noad 0 (cdr (texit--mathchar-parts code)))) 2 nil)))
        (dolist (n l) (texit--tail-append n))))))

(defun texit--math-char-code (c)
  (let ((code (texit--mathcode-of c)))
    (when code (texit--do-mathchar code))))
(texit-defp "mathchar" (_) (texit--do-mathchar (texit--scan-int)))

(defun texit--scan-math (cont)
  "Scan a math field and pass it to CONT."
  (let (again tok m)
    (while
        (progn
          (setq again nil)
          (while (progn (setq tok (texit--get-x) m texit--m)
                        (or (texit--space-p m) (eq m (texit$ RELAX)))))
          (cond
           ((< tok 0) (funcall cont nil))
           ((< m (texit$ CS))
            (let ((cat (ash m -21)))
              (cond
               ((or (= cat 11) (= cat 12))
                (let ((code (texit--mathcode-of (logand m (texit$ CHMASK)))))
                  (if code (funcall cont (cdr (texit--mathchar-parts code))) (setq again t))))
               ((= cat 1) (texit--math-group cont))
               (t (texit--error "Missing { inserted")
                  (texit--unread tok) (funcall cont nil)))))
           ((= (ash m -26) 4) (funcall cont (cdr (texit--mathchar-parts (texit--val m)))))
           ((= (ash m -26) 3)
            (let ((code (texit--mathcode-of (texit--val m))))
              (if code (funcall cont (cdr (texit--mathchar-parts code))) (setq again t))))
           ((and (= (ash m -26) 2) (member (aref texit--prim-names (texit--val m)) '("mathchar" "delimiter" "char")))
            (let* ((nm (aref texit--prim-names (texit--val m))) (n (texit--scan-int))
                   (code (cond ((equal nm "mathchar") n) ((equal nm "delimiter") (ash n -12))
                               (t (texit--mathcode-of n)))))
              (if code (funcall cont (cdr (texit--mathchar-parts code))) (setq again t))))
           (t
            ;; Be lenient: x^\frac12 works when the command makes one atom.
            (texit--unread-x tok)
            (texit--push-nest (texit$ MMODE) t)
            (texit--begin-group 'math)
            (let ((l0 texit--group-closer) (nest texit--nest) (lev texit--cur-level) (stop texit--stop))
              (ignore l0)
              (setq texit--stop nil)
              ;; Execute commands until one atom has been completed.
              (let ((guard 0))
                (while (and (not texit--stop) (< guard 100000)
                            (not (and texit--list (eq nest texit--nest) (= lev texit--cur-level))))
                  (setq guard (1+ guard))
                  (setq tok (texit--get-x))
                  (cond ((< tok 0) (setq texit--stop 'eof))
                        ((< texit--m (texit$ CS)) (texit--math-token tok texit--m))
                        (t (texit--execute tok texit--m)))))
              (unless texit--stop (setq texit--stop stop))
              (let ((l (texit--fin-mlist)))
                (texit--end-group)
                (funcall cont (texit--simplify-field l))))))
          again))))

(defun texit--script (slot)
  "Scan a superscript (SLOT 3) or subscript (SLOT 4)."
  (let ((n (car texit--list)))
    (unless (and (vectorp n) (= (aref n 0) 16) (< (aref n 1) 13))
      (setq n (texit--noad 0))
      (texit--tail-append n))
    (when (aref n slot)
      (texit--error (if (= slot 3) "Double superscript" "Double subscript"))
      (setq n (texit--noad 0))
      (texit--tail-append n))
    (texit--scan-math (lambda (f) (aset n slot (or f '(mlist)))))))

(defmacro texit--mcmd (&rest body)
  "Execute BODY if in math mode, else complain."
  `(if (= texit--mode (texit$ MMODE)) (progn ,@body)
     (texit--error "Missing $ inserted")))

(cl-loop for (name . class) in '(("mathord" . 0) ("mathop" . 1) ("mathbin" . 2) ("mathrel" . 3)
                                 ("mathopen" . 4) ("mathclose" . 5) ("mathpunct" . 6) ("mathinner" . 7)
                                 ("underline" . 9) ("overline" . 10))
         do (let ((class class) (name name))
              (texit--add-prim name
                               (lambda (_)
                                 (texit--mcmd
                                  (let ((n (texit--noad class)))
                                    (texit--tail-append n)
                                    (texit--scan-math (lambda (f) (aset n 2 f)))))))))

(cl-loop for (name . s) in '(("displaystyle" . 0) ("textstyle" . 2) ("scriptstyle" . 4) ("scriptscriptstyle" . 6))
         do (let ((s s)) (texit--add-prim name (lambda (_) (texit--mcmd (texit--tail-append (vector (texit$ N-STYLE) s)))))))

(cl-loop for (name . v) in '(("limits" . limits) ("nolimits" . nolimits) ("displaylimits" . nil))
         do (let ((v v))
              (texit--add-prim name
                               (lambda (_)
                                 (let ((n (car texit--list)))
                                   (if (and (vectorp n) (= (aref n 0) 16) (= (aref n 1) 1)) (aset n 5 v)
                                     (texit--error "Limit controls must follow a math operator")))))))

(texit-defp "nonscript" (_) (texit--mcmd (texit--tail-append (vector (texit$ N-GLUE) texit--zero-glue 'nonscript nil))))
(texit-defp "mkern" (_) (texit--mcmd (texit--tail-append (texit--kern-node (texit--scan-dimen t) 'mu))))
(texit-defp "mskip" (_) (texit--mcmd (texit--tail-append (texit--glue-node (texit--scan-glue t) 'mu))))

(texit-defp "mathchoice" (_)
  (texit--mcmd
   (let ((c (vector (texit$ N-CHOICE) nil nil nil nil)) (i 1))
     (texit--tail-append c)
     (letrec ((next (lambda ()
                      (texit--need-lbrace)
                      (texit--push-nest (texit$ MMODE) t)
                      (texit--begin-group 'math
                                          (lambda ()
                                            (let ((l (texit--fin-mlist)))
                                              (texit--end-group)
                                              (aset c i l) (setq i (1+ i))
                                              (when (<= i 4) (funcall next))))))))
       (funcall next)))))

(texit-defp "vcenter" (_)
  (texit--mcmd
   (let ((spec (texit--scan-spec)))
     (texit--box-start (texit$ VMODE) 'vcenter (texit-p "everyvbox")
                       (lambda ()
                         (texit--end-graf)
                         (texit--end-group)
                         (let ((b (texit--vpack (texit--pop-nest) (car spec) (cdr spec))))
                           (texit--tail-append (texit--noad 12 (cons 'box b)))))))))

(defun texit--scan-delim ()
  "Scan a delimiter code."
  (let (tok)
    (while (progn (setq tok (texit--get-x))
                  (or (texit--space-p texit--m) (eq texit--m (texit$ RELAX)))))
    (let* ((m texit--m)
           (v (cond ((and (< m (texit$ CS)) (>= tok 0) (memq (ash m -21) '(11 12)))
                     (let ((c (logand m (texit$ CHMASK))))
                       (if (< c 128) (texit--eq DELCODE c)
                         (setq texit--toks (append (funcall texit--unicode-function c) texit--toks))
                         (texit--scan-delim))))
                    ((and (= (ash m -26) 2) (equal "delimiter" (aref texit--prim-names (texit--val m))))
                     (texit--scan-int))
                    (t -1))))
      (when (< v 0)
        (texit--error "Missing delimiter (. inserted)")
        (texit--unread-x tok) (setq v 0))
      (logand v #xffffff))))

(texit-defp "delimiter" (_) (texit--mcmd (texit--do-mathchar (ash (texit--scan-int) -12))))
(texit-defp "radical" (_)
  (texit--mcmd
   (let ((n (texit--noad 8 nil nil nil (texit--scan-int))))
     (texit--tail-append n)
     (texit--scan-math (lambda (f) (aset n 2 f))))))
(texit-defp "mathaccent" (_)
  (texit--mcmd
   (let ((n (texit--noad 11 nil nil nil (cdr (texit--mathchar-parts (texit--scan-int))))))
     (texit--tail-append n)
     (texit--scan-math (lambda (f) (aset n 2 f))))))

(texit-defp "left" (_)
  (texit--mcmd
   (let ((d (texit--scan-delim)))
     (texit--push-nest (texit$ MMODE) t)
     (texit--begin-group 'mleft)
     (texit--tail-append (texit--noad 13 nil nil nil d)))))
(texit-defp "middle" (_)
  (texit--mcmd
   (let ((d (texit--scan-delim)))
     (if (eq texit--group-type 'mleft) (texit--tail-append (texit--noad 15 nil nil nil d))
       (texit--error "Extra \\middle")))))
(texit-defp "right" (_)
  (texit--mcmd
   (if (not (eq texit--group-type 'mleft))
       (if (memq texit--group-type '(math semi))
           (progn (texit--unread (texit--cs* "right")) (texit--math-recover))
         (texit--scan-delim) (texit--error "Extra \\right"))
     (let ((d (texit--scan-delim)) l)
       (setq l (texit--fin-mlist (texit--noad 14 nil nil nil d)))
       (texit--end-group)
       (texit--tail-append (texit--noad 7 (cons 'mlist l)))))))

(defun texit--do-over (thick left right)
  "Begin the denominator of a fraction."
  (texit--mcmd
   (if texit--incompleat (texit--error "Ambiguous; you need another { and }")
     (setq texit--incompleat (vector (texit$ N-FRAC) thick (reverse texit--list) nil left right nil)
           texit--list nil))))
(texit-defp "over" (_) (texit--do-over nil 0 0))
(texit-defp "atop" (_) (texit--do-over 0 0 0))
(texit-defp "above" (_) (texit--do-over (texit--scan-dimen) 0 0))
(texit-defp "overwithdelims" (_)
  (let* ((l (texit--scan-delim)) (r (texit--scan-delim))) (texit--do-over nil l r)))
(texit-defp "atopwithdelims" (_)
  (let* ((l (texit--scan-delim)) (r (texit--scan-delim))) (texit--do-over 0 l r)))
(texit-defp "abovewithdelims" (_)
  (let* ((l (texit--scan-delim)) (r (texit--scan-delim))) (texit--do-over (texit--scan-dimen) l r)))

;;;; Math list to horizontal list

(defvar texit--style 0)
(defvar texit--size 0 "Offset of the current size in the family table: 0, 16 or 32.")
(defvar texit--cur-mu 0)

(defsubst texit--mathsy (n size) (texit--font-param (texit--eq FAM (+ size 2)) n))
(defsubst texit--mathex (n) (texit--font-param (texit--eq FAM (+ texit--size 3)) n))
(defsubst texit--half (x) (if (= 0 (logand x 1)) (/ x 2) (/ (1+ x) 2)))
(defsubst texit--axis () (texit--mathsy 22 texit--size))
(defsubst texit--drt () (texit--mathex 8))

(defun texit--set-style (s)
  (setq texit--style s
        texit--size (if (< s 4) 0 (* 16 (/ (- s 2) 2)))
        texit--cur-mu (/ (texit--mathsy 6 texit--size) 18)))

(defsubst texit--cramped (s) (logior s 1))
(defsubst texit--sub-style (s) (+ (* 2 (/ s 4)) 5))
(defsubst texit--sup-style (s) (+ (* 2 (/ s 4)) 4 (logand s 1)))
(defsubst texit--num-style (s) (- (+ s 2) (* 2 (/ s 6))))
(defsubst texit--denom-style (s) (- (+ (* 2 (/ s 2)) 3) (* 2 (/ s 6))))

(defun texit--mu-glue (g mu)
  (let ((f (lambda (w) (/ (* w mu) 65536))))
    (vector (funcall f (aref g 0))
            (if (= 0 (aref g 2)) (funcall f (aref g 1)) (aref g 1)) (aref g 2)
            (if (= 0 (aref g 4)) (funcall f (aref g 3)) (aref g 3)) (aref g 4))))

(defun texit--fetch (field)
  "Return the character node for math character FIELD, or nil."
  (let* ((fam (logand 15 (ash field -8))) (c (logand field 255))
         (f (texit--eq FAM (+ texit--size fam))) (font (aref texit--fonts f)))
    (if (aref (aref font 2) c)
        (+ (- field (logand field 1048575)) (ash f 8) c)
      (when (> f 0) (texit--missing-char font c))
      nil)))

(defun texit--null-box ()
  (vector (texit$ N-HLIST) 0 0 0 0 nil 0.0 0 0 nil))

(defun texit--clean-box (field style)
  "Box containing FIELD set in STYLE."
  (let ((os texit--style) q)
    (setq q
          (cond
           ((null field) nil)
           ((integerp field) (texit--mlist-to-hlist (list (texit--noad 0 field)) style nil))
           ((eq (car field) 'box) (list (cdr field)))
           ((eq (car field) 'mlist) (texit--mlist-to-hlist (cdr field) style nil))
           (t (texit--mlist-to-hlist (list (texit--noad 0 (cdr field))) style nil))))
    (texit--set-style os)
    (cond
     ((null q) (texit--null-box))
     ((and (null (cdr q)) (vectorp (car q)) (<= (aref (car q) 0) 1) (= 0 (aref (car q) 4)))
      (car q))
     (t
      ;; Remove a trailing italic correction from a single character.
      (let ((b (texit--hpack q)))
        (when (and (integerp (car q)) (cdr q) (null (cddr q)) (vectorp (cadr q))
                   (= 11 (aref (cadr q) 0)))
          (aset b 5 (list (car q))))
        b)))))

(defun texit--char-box (node)
  (let* ((font (texit--char-font node)) (c (logand node 255)))
    (vector (texit$ N-HLIST) (+ (aref (aref font 2) c) (aref (aref font 5) c))
            (aref (aref font 3) c) (aref (aref font 4) c) 0 (list node) 0.0 0 0 nil)))

(defun texit--var-delimiter (d size v)
  "Box for delimiter D (24 bits) at SIZE of at least total height V."
  (let ((best nil) (w 0) (found nil)
        (tries (list (cons (logand 15 (ash d -20)) (logand 255 (ash d -12)))
                     (cons (logand 15 (ash d -8)) (logand 255 d))))
        (src (* texit--src-beg 0)))
    (dolist (e tries)
      (when (and (not found) (or (/= 0 (car e)) (/= 0 (cdr e))))
        (let ((z size))
          (while (and (not found) (>= z 0))
            (let* ((f (texit--eq FAM (+ z (car e)))) (font (aref texit--fonts f)) (y (cdr e)))
              (when (> f 0)
                (while (and y (not found) (aref (aref font 2) y))
                  (let ((big (aref (aref font 6) y)) (u (+ (aref (aref font 3) y) (aref (aref font 4) y))))
                    (if (vectorp big) (setq best (cons f y) found t)
                      (when (> u w) (setq best (cons f y) w u)
                            (when (>= u v) (setq found t)))
                      (setq y big))))))
            (setq z (- z 16))))))
    (let ((b (if (null best)
                 (let ((n (texit--null-box))) (aset n 1 (texit-p "nulldelimiterspace")) n)
               (let* ((f (car best)) (font (aref texit--fonts f)) (big (aref (aref font 6) (cdr best))))
                 (if (vectorp big) (texit--extensible f big v src)
                   (texit--char-box (+ src (ash f 8) (cdr best))))))))
      (aset b 4 (- (texit--half (- (aref b 2) (aref b 3))) (texit--mathsy 22 size)))
      b)))

(defun texit--extensible (f recipe v src)
  "Build an extensible character from RECIPE [TOP MID BOT REP] of font F."
  (let* ((font (aref texit--fonts f)) (top (aref recipe 0)) (mid (aref recipe 1))
         (bot (aref recipe 2)) (rep (aref recipe 3))
         (hd (lambda (c) (+ (aref (aref font 3) c) (aref (aref font 4) c))))
         (cb (lambda (c) (texit--char-box (+ src (ash f 8) c))))
         (u (funcall hd rep)) (w 0) (n 0) l)
    (unless (= bot 0) (setq w (+ w (funcall hd bot))))
    (unless (= mid 0) (setq w (+ w (funcall hd mid))))
    (unless (= top 0) (setq w (+ w (funcall hd top))))
    (when (> u 0)
      (while (< w v) (setq w (+ w u) n (1+ n)) (unless (= mid 0) (setq w (+ w u)))))
    (unless (= bot 0) (push (funcall cb bot) l))
    (dotimes (_ n) (push (funcall cb rep) l))
    (unless (= mid 0) (push (funcall cb mid) l) (dotimes (_ n) (push (funcall cb rep) l)))
    (unless (= top 0) (push (funcall cb top) l))
    (let ((h (if l (aref (car l) 2) 0)))
      (vector (texit$ N-VLIST) (+ (aref (aref font 2) rep) (aref (aref font 5) rep)) h (- w h) 0 l 0.0 0 0 nil))))

(defun texit--rebox (b w)
  "Box B centred in width W."
  (if (and (/= (aref b 1) w) (aref b 5))
      (let* ((b (if (= (aref b 0) 1) (texit--hpack (list b)) b)) (l (aref b 5)))
        (when (and (integerp (car l)) (null (cdr l)))
          (let ((v (texit--char-width (car l))))
            (when (/= v (aref b 1)) (setq l (list (car l) (texit--kern-node (- (aref b 1) v)))))))
        (texit--hpack (cons (texit--glue-node texit--ss) (append l (list (texit--glue-node texit--ss)))) w))
    (texit--with b 1 w)))

(defun texit--overbar (b k th)
  (texit--vpack (list (texit--kern-node th) (vector (texit$ N-RULE) (texit$ RUNNING) th 0)
                      (texit--kern-node k) b)))

(defun texit--make-radical (n)
  (let* ((x (texit--clean-box (aref n 2) (texit--cramped texit--style))) (drt (texit--drt))
         (clr (if (< texit--style 2) (+ drt (/ (abs (texit--mathsy 5 texit--size)) 4))
                (+ drt (/ (abs drt) 4))))
         (y (texit--var-delimiter (logand (aref n 5) #xffffff) texit--size
                                  (+ (aref x 2) (aref x 3) clr drt)))
         (delta (- (aref y 3) (+ (aref x 2) (aref x 3) clr))))
    (when (> delta 0) (setq clr (+ clr (texit--half delta))))
    (aset y 4 (- (+ (aref x 2) clr)))
    (texit--hpack (list y (texit--overbar x clr (aref y 2))))))

(defun texit--make-accent (n)
  "Return the nucleus field for accent noad N."
  (let ((ac (texit--fetch (aref n 5))))
    (if (null ac) (aref n 2)
      (let* ((nuc (aref n 2)) (s 0) x w h (font (texit--char-font ac)) (c (logand ac 255))
             (f (logand (ash ac -8) 4095)) delta y)
        (when (and nuc (integerp nuc))
          (let ((nc (texit--fetch nuc)))
            (when nc
              (let* ((nf (texit--char-font nc)) (sk (aref nf 11))
                     (e (and (>= sk 0) (assq sk (aref (aref nf 7) (logand nc 255))))))
                (when (and e (vectorp (cdr e))) (setq s (aref (cdr e) 1)))))))
        (setq x (texit--clean-box nuc (texit--cramped texit--style)) w (aref x 1) h (aref x 2))
        (let (nx)
          (while (and (integerp (setq nx (aref (aref font 6) c))) (aref (aref font 2) nx)
                      (<= (aref (aref font 2) nx) w))
            (setq c nx)))
        (setq delta (min h (aref (aref font 9) 4)))
        (when (and (or (aref n 3) (aref n 4)) nuc (integerp nuc))
          (setq x (texit--clean-box (cons 'mlist (list (texit--noad 0 nuc (aref n 3) (aref n 4)))) texit--style))
          (aset n 3 nil) (aset n 4 nil)
          (setq delta (+ delta (- (aref x 2) h)) h (aref x 2)))
        (setq y (texit--char-box (+ (- ac (logand ac 1048575)) (ash f 8) c)))
        (aset y 4 (+ s (texit--half (- w (aref y 1)))))
        (aset y 1 0)
        (let ((b (texit--vpack (list y (texit--kern-node (- delta)) x))))
          (aset b 1 (aref x 1))
          (when (< (aref b 2) h)
            (setq b (texit--with b 5 (cons (texit--kern-node (- h (aref b 2))) (aref b 5))))
            (aset b 2 h))
          (cons 'box b))))))

(defun texit--make-fraction (q)
  (let* ((drt (texit--drt)) (th (or (aref q 1) drt)) (disp (< texit--style 2)) (sz texit--size)
         (st texit--style)
         (x (texit--clean-box (cons 'mlist (aref q 2)) (texit--num-style st)))
         (z (texit--clean-box (cons 'mlist (aref q 3)) (texit--denom-style st)))
         up down (axis (texit--axis)) v)
    (if (< (aref x 1) (aref z 1)) (setq x (texit--rebox x (aref z 1))) (setq z (texit--rebox z (aref x 1))))
    (if disp (setq up (texit--mathsy 8 sz) down (texit--mathsy 11 sz))
      (setq down (texit--mathsy 12 sz) up (if (/= th 0) (texit--mathsy 9 sz) (texit--mathsy 10 sz))))
    (setq v (vector (texit$ N-VLIST) (aref x 1) 0 0 0 nil 0.0 0 0 nil))
    (if (= th 0)
        (let* ((clr (if disp (* 7 drt) (* 3 drt)))
               (delta (texit--half (- clr (- (- up (aref x 3)) (- (aref z 2) down))))))
          (when (> delta 0) (setq up (+ up delta) down (+ down delta)))
          (aset v 5 (list x (texit--kern-node (- (- up (aref x 3)) (- (aref z 2) down))) z)))
      (let* ((clr (if disp (* 3 th) th)) (delta (texit--half th))
             (d1 (- clr (- (- up (aref x 3)) (+ axis delta))))
             (d2 (- clr (- (- axis delta) (- (aref z 2) down)))))
        (when (> d1 0) (setq up (+ up d1)))
        (when (> d2 0) (setq down (+ down d2)))
        (aset v 5 (list x (texit--kern-node (- (- up (aref x 3)) (+ axis delta)))
                        (vector (texit$ N-RULE) (texit$ RUNNING) th 0)
                        (texit--kern-node (- (- axis delta) (- (aref z 2) down))) z))))
    (aset v 2 (+ up (aref x 2)))
    (aset v 3 (+ down (aref z 3)))
    (let ((delta (texit--mathsy (if disp 20 21) sz)))
      (texit--hpack (list (texit--var-delimiter (aref q 4) sz delta) v
                          (texit--var-delimiter (aref q 5) sz delta))))))

(defun texit--make-op (q)
  "Set operator noad Q.  Return (DELTA . LIMITS-P); its hlist slot is set."
  (let* ((lim (aref q 5)) (nuc (aref q 2)) (delta 0) x)
    (when (and (null lim) (< texit--style 2)) (setq lim 'limits))
    (when (and nuc (integerp nuc))
      (let ((n (texit--fetch nuc)))
        (when n
          (let* ((font (texit--char-font n)) (c (logand n 255)) (big (aref (aref font 6) c)))
            (when (and (< texit--style 2) (integerp big) (aref (aref font 2) big)) (setq c big))
            (setq delta (aref (aref font 5) c))
            (setq x (texit--char-box (+ (- n (logand n 255)) c)))
            (when (and (aref q 4) (not (eq lim 'limits))) (aset x 1 (- (aref x 1) delta)))
            (aset x 4 (- (texit--half (- (aref x 2) (aref x 3))) (texit--axis)))
            (setq nuc (cons 'box x))
            (aset q 2 nuc)))))
    (when (eq lim 'limits)
      (let* ((st texit--style)
             (x (texit--clean-box (aref q 3) (texit--sup-style st)))
             (y (texit--clean-box nuc st))
             (z (texit--clean-box (aref q 4) (texit--sub-style st)))
             (w (max (aref x 1) (aref y 1) (aref z 1))) l h d)
        (setq x (copy-sequence (texit--rebox x w)) y (texit--rebox y w) z (copy-sequence (texit--rebox z w)))
        (aset x 4 (texit--half delta)) (aset z 4 (- (texit--half delta)))
        (setq h (aref y 2) d (aref y 3) l (list y))
        (when (aref q 3)
          (let ((up (max (texit--mathex 9) (- (texit--mathex 11) (aref x 3)))) (b5 (texit--mathex 13)))
            (setq l (append (list (texit--kern-node b5) x (texit--kern-node up)) l)
                  h (+ h b5 (aref x 2) (aref x 3) up))))
        (when (aref q 4)
          (let ((down (max (texit--mathex 10) (- (texit--mathex 12) (aref z 2)))) (b5 (texit--mathex 13)))
            (setq l (append l (list (texit--kern-node down) z (texit--kern-node b5)))
                  d (+ d b5 (aref z 2) (aref z 3) down))))
        (aset q 6 (list (vector (texit$ N-VLIST) w h d 0 l 0.0 0 0 nil)))))
    (cons delta (eq lim 'limits))))

(defun texit--make-scripts (hl sup sub delta)
  "Attach SUP and SUB fields to the horizontal list HL; return the new list."
  (let* ((st texit--style) (sz texit--size) up down x y (xh (abs (texit--mathsy 5 sz))) clr
         (ssp (texit-p "scriptspace")))
    (if (integerp (car hl)) (setq up 0 down 0)
      (let ((z (texit--hpack hl)) (tt (if (< st 4) 16 32)))
        (setq up (- (aref z 2) (texit--mathsy 18 tt)) down (+ (aref z 3) (texit--mathsy 19 tt)))))
    (if (null sup)
        (progn
          (setq x (copy-sequence (texit--clean-box sub (texit--sub-style st))))
          (aset x 1 (+ (aref x 1) ssp))
          (setq down (max down (texit--mathsy 16 sz) (- (aref x 2) (/ (* xh 4) 5))))
          (aset x 4 down))
      (setq x (copy-sequence (texit--clean-box sup (texit--sup-style st))))
      (aset x 1 (+ (aref x 1) ssp))
      (setq clr (cond ((= 1 (logand st 1)) (texit--mathsy 15 sz)) ((< st 2) (texit--mathsy 13 sz))
                      (t (texit--mathsy 14 sz))))
      (setq up (max up clr (+ (aref x 3) (/ xh 4))))
      (if (null sub) (aset x 4 (- up))
        (setq y (copy-sequence (texit--clean-box sub (texit--sub-style st))))
        (aset y 1 (+ (aref y 1) ssp))
        (setq down (max down (texit--mathsy 17 sz)))
        (setq clr (- (* 4 (texit--drt)) (- (- up (aref x 3)) (- (aref y 2) down))))
        (when (> clr 0)
          (setq down (+ down clr))
          (setq clr (- (/ (* xh 4) 5) (- up (aref x 3))))
          (when (> clr 0) (setq up (+ up clr) down (- down clr))))
        (aset x 4 delta)
        (setq x (texit--vpack (list x (texit--kern-node (- (- up (aref x 3)) (- (aref y 2) down))) y)))
        (aset x 4 down)))
    (append hl (list x))))

(eval-and-compile
  (defconst texit--math-spacing
    "0234000122*4000133**3**344*0400400*000000234000111*1111112341011"))

(defun texit--mlist-to-hlist (mlist style penalties)
  "Convert MLIST to a horizontal list in STYLE.
PENALTIES non-nil allows line breaks after relations and binary operators."
  (let ((out nil) (rtype 1) (r nil) (maxh 0) (maxd 0) (l mlist) (nonscript nil) q)
    ;; First pass: OUT collects converted noads in reverse.
    (texit--set-style style)
    (setq rtype 'start)
    (while l
      (setq q (car l) l (cdr l))
      (if (integerp q) (push q out)
        (let ((ty (aref q 0)))
          (cond
           ((= ty 16)
            (setq q (copy-sequence q))
            (let ((cl (aref q 1)) (delta 0) (done nil) hl)
              (cond
               ((= cl 2) (when (memq rtype '(start 1 2 3 4 6 13)) (setq cl 0) (aset q 1 0)))
               ((memq cl '(3 5 6 14 15)) (when (eq rtype 2) (aset r 1 0))))
              (cond
               ((= cl 0) (setq l (texit--make-ord q l)))
               ((= cl 1) (let ((e (texit--make-op q)))
                           (setq delta (car e))
                           (when (cdr e) (setq done t))))
               ((= cl 8) (aset q 2 (cons 'box (texit--make-radical q))))
               ((= cl 9)
                (let* ((x (texit--clean-box (aref q 2) texit--style)) (drt (texit--drt))
                       (y (texit--vpack (list x (texit--kern-node (* 3 drt))
                                              (vector (texit$ N-RULE) (texit$ RUNNING) drt 0))))
                       (dd (+ (aref y 2) (aref y 3) drt)))
                  (aset y 2 (aref x 2)) (aset y 3 (- dd (aref x 2)))
                  (aset q 2 (cons 'box y))))
               ((= cl 10)
                (aset q 2 (cons 'box (texit--overbar (texit--clean-box (aref q 2) (texit--cramped texit--style))
                                                     (* 3 (texit--drt)) (texit--drt)))))
               ((= cl 11) (aset q 2 (texit--make-accent q)))
               ((= cl 12)
                (let* ((v (copy-sequence (cdr (aref q 2)))) (dd (+ (aref v 2) (aref v 3))))
                  (aset v 2 (+ (texit--axis) (texit--half dd))) (aset v 3 (- dd (aref v 2)))
                  (aset q 2 (cons 'box v))))
               ((>= cl 13) (setq done t)))
              (unless done
                (let ((nuc (aref q 2)))
                  (setq hl
                        (cond
                         ((null nuc) nil)
                         ((or (integerp nuc) (eq (car nuc) 'tchar))
                          (let* ((tc (consp nuc)) (n (texit--fetch (if tc (cdr nuc) nuc))))
                            (when n
                              (let ((font (texit--char-font n)))
                                (setq delta (aref (aref font 5) (logand n 255)))
                                (when (and tc (/= 0 (aref (aref font 9) 1))) (setq delta 0))
                                (if (and (null (aref q 4)) (/= delta 0))
                                    (prog1 (list n (vector (texit$ N-KERN) delta 0)) (setq delta 0))
                                  (list n))))))
                         ((eq (car nuc) 'box) (list (cdr nuc)))
                         (t (let ((os texit--style))
                              (prog1 (list (texit--hpack (texit--mlist-to-hlist (cdr nuc) os nil)))
                                (texit--set-style os))))))
                  (when (or (aref q 3) (aref q 4))
                    (setq hl (texit--make-scripts hl (aref q 3) (aref q 4) delta)))
                  (aset q 6 hl)))
              (when (and (< cl 13) (aref q 6))
                (dolist (n (aref q 6))
                  (if (integerp n)
                      (let ((font (texit--char-font n)))
                        (setq maxh (max maxh (aref (aref font 3) (logand n 255)))
                              maxd (max maxd (aref (aref font 4) (logand n 255)))))
                    (when (<= (aref n 0) 1)
                      (setq maxh (max maxh (- (aref n 2) (aref n 4)))
                            maxd (max maxd (+ (aref n 3) (aref n 4))))))))
              (setq r q rtype (aref q 1))
              (push q out)))
           ((= ty 17)
            (let ((b (texit--make-fraction q)) (st texit--style))
              (texit--set-style st)
              (setq q (copy-sequence q))
              (aset q 6 (list b))
              (setq maxh (max maxh (aref b 2)) maxd (max maxd (aref b 3)))
              (setq r q rtype 7)
              (push q out)))
           ((= ty 14) (texit--set-style (aref q 1)) (push q out))
           ((= ty 15)
            (setq l (append (aref q (1+ (/ texit--style 2))) l)))
           ((= ty 10)
            (cond
             ((eq (aref q 2) 'nonscript)
              (when (and (>= texit--style 4) l (vectorp (car l)) (memq (aref (car l) 0) '(10 11)))
                (setq l (cdr l))))
             ((eq (aref q 2) 'mu) (push (texit--glue-node (texit--mu-glue (aref q 1) texit--cur-mu)) out))
             (t (push q out))))
           ((= ty 11)
            (push (if (eq (aref q 2) 'mu)
                      (texit--kern-node (/ (* (aref q 1) texit--cur-mu) 65536)) q)
                  out))
           (t
            (when (<= ty 2)
              (setq maxh (max maxh (aref q 2)) maxd (max maxd (aref q 3))))
            (push q out))))))
    (ignore nonscript)
    (when (eq rtype 2) (aset r 1 0))
    ;; Second pass: spacing, penalties, and delimiters.
    (let ((res nil) (prev nil) (l (nreverse out)))
      (texit--set-style style)
      (while l
        (setq q (car l) l (cdr l))
        (if (integerp q) (push q res)
          (let ((ty (aref q 0)) (tt nil) (pen 10000) hl)
            (cond
             ((= ty 14) (texit--set-style (aref q 1)))
             ((= ty 17) (setq tt 7 hl (aref q 6)))
             ((= ty 16)
              (let ((cl (aref q 1)))
                (setq hl (aref q 6))
                (cond
                 ((<= cl 7) (setq tt cl)
                  (when (= cl 2) (setq pen (texit-p "binoppenalty")))
                  (when (= cl 3) (setq pen (texit-p "relpenalty"))))
                 ((<= cl 12) (setq tt 0))
                 (t
                  (let* ((ax (texit--axis)) (d2 (+ maxd ax)) (d1 (- (+ maxh maxd) d2)) delta)
                    (when (> d2 d1) (setq d1 d2))
                    (setq delta (* (/ d1 500) (texit-p "delimiterfactor")))
                    (setq d2 (- (+ d1 d1) (texit-p "delimitershortfall")))
                    (when (< delta d2) (setq delta d2))
                    (setq hl (list (texit--var-delimiter (aref q 5) texit--size delta)))
                    (setq tt (if (= cl 13) 4 5)))))))
             (t (push q res)))
            (when tt
              (when prev
                (let* ((c (aref texit--math-spacing (+ (* 8 prev) tt)))
                       (g (cond ((= c ?0) nil)
                                ((= c ?1) (and (< texit--style 4) (texit-p "thinmuskip")))
                                ((= c ?2) (texit-p "thinmuskip"))
                                ((= c ?3) (and (< texit--style 4) (texit-p "medmuskip")))
                                ((= c ?4) (and (< texit--style 4) (texit-p "thickmuskip"))))))
                  (when g
                    (push (texit--glue-node (texit--mu-glue g texit--cur-mu)) res))))
              (dolist (n hl) (push n res))
              (setq prev (if (and (= ty 16) (= (aref q 1) 15)) 4 tt))
              (when (and penalties l (< pen 10000))
                (let ((nx (car l)))
                  (unless (and (vectorp nx)
                               (or (= (aref nx 0) 12) (and (= (aref nx 0) 16) (= (aref nx 1) 3))))
                    (push (texit--penalty-node pen) res))))))))
      (nreverse res))))

(defun texit--make-ord (q l)
  "Handle kerns and ligatures between ordinary atom Q and the list L after it.
Return the list to continue with."
  (let ((go t))
    (while go
      (setq go nil)
      (let ((nuc (aref q 2)) (nx (car l)))
        (when (and nuc (integerp nuc) (null (aref q 3)) (null (aref q 4))
                   (vectorp nx) (= (aref nx 0) 16) (<= (aref nx 1) 6)
                   (aref nx 2) (integerp (aref nx 2))
                   (= (logand (aref nx 2) 3840) (logand nuc 3840)))
          (let* ((n (texit--fetch nuc)) (c2 (logand (aref nx 2) 255))
                 (e (and n (assq c2 (aref (aref (texit--char-font n) 7) (logand n 255))))))
            (aset q 2 (cons 'tchar nuc))
            (cond ((null e))
                  ((vectorp (cdr e)) (setq l (cons (texit--kern-node (aref (cdr e) 1) 0) l)))
                  ((and (= 0 (cadr e)) (= (aref nx 1) 0))
                   (aset q 2 (+ (- nuc (logand nuc 255)) (cddr e)))
                   (aset q 3 (aref nx 3)) (aset q 4 (aref nx 4))
                   (setq l (cdr l) go t)))))))
    l))

(provide 'texit-math)
;;; texit-math.el ends here
