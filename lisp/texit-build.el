;;; texit-build.el --- TeX's stomach: boxes, lists, paragraphs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Nodes.  A character is the fixnum SOURCE<<20 | FONT<<8 | CHAR, SOURCE being
;; its position in the main source.  Others are vectors with the type first:
;;
;;   hlist, vlist [T w h d shift list ratio sign order tag]
;;   rule    [T w h d]          (RUNNING for a running dimension)
;;   glue    [T spec kind leader]
;;   kern    [T w kind]         kind 0 font, 1 explicit, 2 accent
;;   penalty [T p]
;;   disc    [T pre post replace]
;;   math    [T w on]
;;   ins     [T class height list depth]
;;   mark    [T class toks]     adjust [T list]
;;   whatsit [T kind data...]
;;
;; Nodes are never modified once they are part of a list.

;;; Code:

(require 'texit-core)
(require 'texit-fonts)

(defvar texit--nest nil "Stack of suspended semantic states.")
(defvar texit--prev-depth -65536000)
(defvar texit--space-factor 1000)
(defvar texit--prev-graf 0)
(defvar texit--stop nil "Non-nil makes the main loop return.")
(defvar texit--has-migrating nil "Non-nil once inserts, marks or adjusts exist.")
(defvar texit--incompleat nil "Pending fraction noad in math mode.")
(defvar texit--checkpoint-function nil
  "Function called between paragraphs of the main source, or nil.")
(defvar texit--at-boundary nil "Non-nil when a checkpoint may be possible.")
(defvar texit--pages nil "Pages shipped out so far, most recent first.")
(defvar texit--page-count 0)

(defconst texit--ignore-depth -65536000)

(defmacro texit--glue-node (spec &optional kind leader)
  `(vector (texit$ N-GLUE) ,spec ,(or kind 0) ,leader))
(defmacro texit--kern-node (w &optional kind) `(vector (texit$ N-KERN) ,w ,(or kind 1)))
(defmacro texit--penalty-node (p) `(vector (texit$ N-PENALTY) ,p))
(defmacro texit--tail-append (n) `(push ,n texit--list))
(defmacro texit--spec (w &optional st sto sh sho)
  `(vector ,w ,(or st 0) ,(or sto 0) ,(or sh 0) ,(or sho 0)))

(defun texit--whatsit (&rest data) (apply #'vector (texit$ N-WHATSIT) data))

(defun texit--push-nest (mode inner)
  (push (vector texit--mode texit--inner texit--list texit--prev-depth
                texit--space-factor texit--prev-graf texit--incompleat)
        texit--nest)
  (setq texit--mode mode texit--inner inner texit--list nil
        texit--incompleat nil
        texit--prev-depth texit--ignore-depth texit--space-factor 1000
        texit--prev-graf 0))

(defun texit--pop-nest ()
  "Leave the current semantic level; return its list in order."
  (prog1 (nreverse texit--list)
    (let ((e (pop texit--nest)))
      (setq texit--mode (aref e 0) texit--inner (aref e 1) texit--list (aref e 2)
            texit--prev-depth (aref e 3) texit--space-factor (aref e 4)
            texit--prev-graf (aref e 5) texit--incompleat (aref e 6)))))

;;;; Measuring and packing

(defmacro texit--char-font (n) `(aref texit--fonts (logand (ash ,n -8) 4095)))
(defmacro texit--char-code (n) `(logand ,n 255))
(defmacro texit--char-width (n)
  `(or (aref (aref (texit--char-font ,n) 2) (texit--char-code ,n)) 0))

(defun texit--badness (tt s)
  "TeX's badness for excess TT and stretchability S."
  (cond ((= tt 0) 0)
        ((<= s 0) 10000)
        (t (let ((r (cond ((<= tt 7230584) (/ (* tt 297) s))
                          ((>= s 1663497) (/ tt (/ s 297)))
                          (t tt))))
             (if (> r 1290) 10000 (/ (+ (* r r r) 131072) 262144))))))

(defun texit--list-width (list)
  "Natural width of horizontal LIST."
  (let ((w 0))
    (dolist (n list)
      (if (integerp n) (setq w (+ w (texit--char-width n)))
        (let ((ty (aref n 0)))
          (cond ((or (<= ty 2) (= ty 9) (= ty 11)) (setq w (+ w (max (aref n 1) -1073741823))))
                ((= ty 10) (setq w (+ w (aref (aref n 1) 0))))
                ((= ty 7) (setq w (+ w (texit--list-width (aref n 3)))))))))
    w))

(defun texit--hpack (list &optional target spread)
  "Pack horizontal LIST to width TARGET, or its natural width.
With SPREAD, TARGET is added to the natural width."
  (let ((w 0) (h 0) (d 0) (st0 0) (st1 0) (st2 0) (st3 0) (sh0 0) (shi nil)
        (lastf -1) wd ht dp font (l list) n)
    (while l
      (setq n (car l) l (cdr l))
      (if (integerp n)
          (let ((f (logand n 1048320)) (c (logand n 255)))
            (unless (eq f lastf)
              (setq lastf f font (aref texit--fonts (ash f -8))
                    wd (aref font 2) ht (aref font 3) dp (aref font 4)))
            (setq w (+ w (or (aref wd c) 0)))
            (when (> (aref ht c) h) (setq h (aref ht c)))
            (when (> (aref dp c) d) (setq d (aref dp c))))
        (let ((ty (aref n 0)))
          (cond
           ((= ty 10)
            (let ((g (aref n 1)))
              (setq w (+ w (aref g 0)))
              (unless (eq 0 (aref g 1))
                (let ((o (aref g 2)) (s (aref g 1)))
                  (cond ((= o 0) (setq st0 (+ st0 s))) ((= o 1) (setq st1 (+ st1 s)))
                        ((= o 2) (setq st2 (+ st2 s))) (t (setq st3 (+ st3 s))))))
              (unless (eq 0 (aref g 3))
                (if (= 0 (aref g 4)) (setq sh0 (+ sh0 (aref g 3)))
                  (setq shi (or shi (make-vector 4 0)))
                  (aset shi (aref g 4) (+ (aref shi (aref g 4)) (aref g 3)))))
              (let ((ld (aref n 3)))
                (when ld
                  (when (> (aref ld 2) h) (setq h (aref ld 2)))
                  (when (> (aref ld 3) d) (setq d (aref ld 3)))))))
           ((or (= ty 11) (= ty 9)) (setq w (+ w (aref n 1))))
           ((or (<= ty 1) (= ty 13))
            (setq w (+ w (aref n 1)))
            (let ((s (if (= ty 13) 0 (aref n 4))))
              (when (> (- (aref n 2) s) h) (setq h (- (aref n 2) s)))
              (when (> (+ (aref n 3) s) d) (setq d (+ (aref n 3) s)))))
           ((= ty 2)
            (setq w (+ w (aref n 1)))
            (when (> (aref n 2) h) (setq h (aref n 2)))
            (when (> (aref n 3) d) (setq d (aref n 3))))
           ((= ty 7) (when (aref n 3) (setq l (append (aref n 3) l))))
           ((= ty 8)
            (let ((dim (texit--whatsit-dim n)))
              (when dim
                (setq w (+ w (nth 0 dim)))
                (when (> (nth 1 dim) h) (setq h (nth 1 dim)))
                (when (> (nth 2 dim) d) (setq d (nth 2 dim))))))))))
    (let* ((width (cond ((null target) w) (spread (+ w target)) (t target)))
           (x (- width w)))
      (texit--set-glue (vector (texit$ N-HLIST) width h d 0 list 0.0 0 0 nil)
                       x st0 st1 st2 st3 sh0 shi))))

(defun texit--whatsit-dim (n)
  "Dimensions (W H D) of whatsit N if it occupies space."
  (when (memq (aref n 1) '(image xform uchar)) (aref n 3)))

(defun texit--set-glue (box x st0 st1 st2 st3 sh0 shi)
  "Distribute excess X over the glue of BOX."
  (cond
   ((= x 0))
   ((> x 0)
    (let* ((o (cond ((/= st3 0) 3) ((/= st2 0) 2) ((/= st1 0) 1) (t 0)))
           (s (cond ((= o 3) st3) ((= o 2) st2) ((= o 1) st1) (t st0))))
      (unless (= s 0)
        (aset box 6 (/ (float x) s)) (aset box 7 1) (aset box 8 o))))
   (t
    (let* ((o (cond ((null shi) 0) ((/= 0 (aref shi 3)) 3) ((/= 0 (aref shi 2)) 2)
                    ((/= 0 (aref shi 1)) 1) (t 0)))
           (s (if (= o 0) sh0 (aref shi o))))
      (unless (= s 0)
        (aset box 6 (/ (float (- x)) s)) (aset box 7 2) (aset box 8 o)
        (when (and (= o 0) (< s (- x)))
          (aset box 6 1.0))))))
  box)

(defun texit--vpack (list &optional target spread maxd)
  "Pack vertical LIST to height TARGET (see `texit--hpack') and depth MAXD."
  (let ((w 0) (h 0) (d 0) (st0 0) (st1 0) (st2 0) (st3 0) (sh0 0) (shi nil)
        (maxd (or maxd (texit$ MAXDIMEN))))
    (dolist (n list)
      (unless (integerp n)
        (let ((ty (aref n 0)))
          (cond
           ((= ty 10)
            (let ((g (aref n 1)))
              (setq h (+ h d (aref g 0)) d 0)
              (unless (eq 0 (aref g 1))
                (let ((o (aref g 2)) (s (aref g 1)))
                  (cond ((= o 0) (setq st0 (+ st0 s))) ((= o 1) (setq st1 (+ st1 s)))
                        ((= o 2) (setq st2 (+ st2 s))) (t (setq st3 (+ st3 s))))))
              (unless (eq 0 (aref g 3))
                (if (= 0 (aref g 4)) (setq sh0 (+ sh0 (aref g 3)))
                  (setq shi (or shi (make-vector 4 0)))
                  (aset shi (aref g 4) (+ (aref shi (aref g 4)) (aref g 3)))))
              (let ((ld (aref n 3)))
                (when (and ld (> (aref ld 1) w)) (setq w (aref ld 1))))))
           ((= ty 11) (setq h (+ h d (aref n 1)) d 0))
           ((or (<= ty 1) (= ty 13))
            (setq h (+ h d (aref n 2)) d (aref n 3))
            (let ((ww (+ (aref n 1) (if (= ty 13) 0 (aref n 4))))) (when (> ww w) (setq w ww))))
           ((= ty 2)
            (setq h (+ h d (aref n 2)) d (aref n 3))
            (when (> (aref n 1) w) (setq w (aref n 1))))
           ((= ty 8)
            (let ((dim (texit--whatsit-dim n)))
              (when dim
                (setq h (+ h d (nth 1 dim)) d (nth 2 dim))
                (when (> (nth 0 dim) w) (setq w (nth 0 dim))))))))))
    (when (> d maxd) (setq h (+ h (- d maxd)) d maxd))
    (let* ((height (cond ((null target) h) (spread (+ h target)) (t target))))
      (texit--set-glue (vector (texit$ N-VLIST) w height d 0 list 0.0 0 0 nil)
                       (- height h) st0 st1 st2 st3 sh0 shi))))

(defun texit--glue-size (box spec)
  "Actual size of glue SPEC inside BOX."
  (let ((sign (aref box 7)))
    (cond ((and (= sign 1) (= (aref spec 2) (aref box 8)))
           (+ (aref spec 0) (round (* (aref box 6) (aref spec 1)))))
          ((and (= sign 2) (= (aref spec 4) (aref box 8)))
           (- (aref spec 0) (round (* (aref box 6) (aref spec 3)))))
          (t (aref spec 0)))))

(defun texit--with (node i v)
  "Copy of NODE with element I replaced by V."
  (let ((c (copy-sequence node))) (aset c i v) c))

(defun texit--append-to-vlist (box)
  "Append BOX to the current vertical list with interline glue."
  (when (> texit--prev-depth texit--ignore-depth)
    (let* ((bs (texit-p "baselineskip"))
           (d (- (aref bs 0) texit--prev-depth (aref box 2))))
      (texit--tail-append
       (texit--glue-node (if (< d (texit-p "lineskiplimit")) (texit-p "lineskip")
                           (vector d (aref bs 1) (aref bs 2) (aref bs 3) (aref bs 4)))
                         'baseline))))
  (texit--tail-append box)
  (setq texit--prev-depth (aref box 3)))

(defun texit--split-migrating (list)
  "Return (KEPT . MIGRATING) for horizontal LIST."
  (let (keep mig)
    (dolist (n list)
      (if (and (vectorp n) (<= 3 (aref n 0) 5))
          (if (= (aref n 0) 5) (setq mig (append (reverse (aref n 1)) mig)) (push n mig))
        (push n keep)))
    (cons (nreverse keep) (nreverse mig))))

;;;; Boxes as commands
;;
;; Every box-making primitive has a function that takes a continuation, which
;; is called with the finished box.

(defvar texit--prim-box (make-vector 2048 nil)
  "Functions of box-making primitives, by primitive number.")

(defmacro texit-defbox (name args &rest body)
  "Define box-making primitive NAME; ARGS holds the continuation."
  (declare (indent 2))
  (let ((fn (intern (concat "texit--b/" name))))
    `(progn (defun ,fn ,args ,@body)
            (texit--add-prim ,name (lambda (_) (,fn #'texit--append-box)))
            (aset texit--prim-box (texit--val (gethash ,name texit--prim-ids)) #',fn))))

(defun texit--scan-box (cont)
  "Scan a box and pass it to CONT."
  (let (tok)
    (while (progn (setq tok (texit--get-x))
                  (or (texit--space-p texit--m) (eq texit--m (texit$ RELAX)))))
    (let ((f (and (= (ash texit--m -26) 2) (aref texit--prim-box (texit--val texit--m)))))
      (if f (funcall f cont)
        (texit--error "A <box> was supposed to be here")
        (texit--unread-x tok)))))

(defun texit--append-box (box)
  "Append BOX to the current list."
  (when box
    (cond
     ((= texit--mode (texit$ VMODE))
      (if (and texit--has-migrating (= (aref box 0) 0))
          (let ((s (texit--split-migrating (aref box 5))))
            (if (null (cdr s)) (texit--append-to-vlist box)
              (texit--append-to-vlist (texit--with box 5 (car s)))
              (dolist (n (cdr s)) (texit--tail-append n))))
        (texit--append-to-vlist box)))
     ((= texit--mode (texit$ HMODE))
      (texit--tail-append box)
      (setq texit--space-factor 1000))
     (t (texit--tail-append (vector (texit$ N-NOAD) 0 (cons 'box box) nil nil nil nil))))))

(defun texit--scan-spec ()
  "Scan \"to\"/\"spread\" and the left brace; return (TARGET . SPREAD)."
  (let ((r (cond ((texit--scan-keyword "to") (cons (texit--scan-dimen) nil))
                 ((texit--scan-keyword "spread") (cons (texit--scan-dimen) t))
                 (t '(nil . nil)))))
    (texit--need-lbrace)
    r))

(defun texit--box-start (mode type every closer)
  "Begin a box in MODE with group TYPE; insert token list EVERY."
  (texit--push-nest mode t)
  (texit--begin-group type closer)
  (when (= mode (texit$ VMODE)) (texit--normal-paragraph))
  (when every (setq texit--toks (append every texit--toks))))

(texit-defbox "hbox" (cont)
  (let ((spec (texit--scan-spec)))
    (texit--box-start (texit$ HMODE) 'hbox (texit-p "everyhbox")
                      (lambda ()
                        (texit--end-group)
                        (funcall cont (texit--hpack (texit--pop-nest) (car spec) (cdr spec)))))))

(texit-defbox "vbox" (cont)
  (let ((spec (texit--scan-spec)))
    (texit--box-start (texit$ VMODE) 'vbox (texit-p "everyvbox")
                      (lambda ()
                        (texit--end-graf)
                        (let ((md (texit-p "boxmaxdepth")))
                          (texit--end-group)
                          (funcall cont (texit--vpack (texit--pop-nest) (car spec) (cdr spec) md)))))))

(defun texit--make-vtop (box)
  "Convert vbox BOX to a vtop."
  (let* ((first (car (aref box 5)))
         (h (if (and (vectorp first) (<= (aref first 0) 2)) (aref first 2) 0))
         (b (copy-sequence box)))
    (aset b 3 (- (+ (aref b 2) (aref b 3)) h))
    (aset b 2 h)
    b))

(texit-defbox "vtop" (cont)
  (let ((spec (texit--scan-spec)))
    (texit--box-start (texit$ VMODE) 'vbox (texit-p "everyvbox")
                      (lambda ()
                        (texit--end-graf)
                        (let ((md (texit-p "boxmaxdepth")))
                          (texit--end-group)
                          (funcall cont (texit--make-vtop
                                         (texit--vpack (texit--pop-nest) (car spec) (cdr spec) md))))))))

(texit-defbox "box" (cont)
  (let* ((i (+ (texit$ BOX) (texit--scan-reg))) (b (aref texit--eqtb i)))
    (when b (texit--rawset i nil))
    (funcall cont b)))
(texit-defbox "copy" (cont)
  (funcall cont (texit--eq BOX (texit--scan-reg))))
(texit-defbox "lastbox" (cont)
  (let ((b (car texit--list)) (r nil))
    (cond ((= texit--mode (texit$ MMODE))
           (when (and (vectorp b) (= (aref b 0) 16) (consp (aref b 2)) (eq (car (aref b 2)) 'box))
             (pop texit--list) (setq r (cdr (aref b 2)))))
          ((and (= texit--mode (texit$ VMODE)) (null texit--nest))
           ;; TeX has already contributed these to the page.
           nil)
          ((and (vectorp b) (<= (aref b 0) 1))
           (pop texit--list)
           (setq r (texit--with b 4 0))))
    (funcall cont r)))

(texit-defbox "vsplit" (cont)
  (let* ((n (texit--scan-reg)) (i (+ (texit$ BOX) n)))
    (unless (texit--scan-keyword "to") (texit--error "Missing `to' inserted"))
    (let* ((h (texit--scan-dimen)) (b (aref texit--eqtb i)))
      (if (null b) (funcall cont nil)
        (let* ((r (texit--vert-break (aref b 5) h (texit-p "splitmaxdepth")))
               (rest (texit--prune-page-top (cdr r) (texit-p "splittopskip"))))
          (texit--rawset i (and rest (texit--vpack rest)))
          (funcall cont (texit--vpack (car r) h nil (texit-p "splitmaxdepth"))))))))

(defun texit--prune-page-top (list topskip)
  "Remove discardable items from the top of LIST and insert TOPSKIP glue."
  (let (keep)
    (while (and list (or (integerp (car list)) (not (<= (aref (car list) 0) 2))))
      (let ((n (pop list)))
        (when (and (vectorp n) (memq (aref n 0) '(3 4 8))) (push n keep))))
    (when list
      (push (texit--glue-node (texit--with topskip 0 (max 0 (- (aref topskip 0) (aref (car list) 2)))))
            keep))
    (nconc (nreverse keep) list)))

(defvar texit--vb-size 0 "Height plus depth of the part before the last `texit--vert-break'.")
(defvar texit--vb-penalty 0 "Penalty at that break.")

(defun texit--vert-break (list h maxd)
  "Break vertical LIST at the best place for height H.
Return (BEFORE . AFTER)."
  (let ((cur 0) (dep 0) (st 0) (sti nil) (sh 0) (best nil) (least 100000000)
        (i 0) (prev nil) (l list) (go t) n)
    (while go
      (setq n (car l))
      (let ((pi nil))
        (cond
         ((null l) (setq pi -10000))
         ((integerp n))
         (t
          (let ((ty (aref n 0)))
            (cond
             ((or (<= ty 2))
              (setq cur (+ cur dep (aref n 2)) dep (aref n 3)))
             ((= ty 10) (when (and prev (< prev 9)) (setq pi 0)))
             ((= ty 11) (when (and (cdr l) (vectorp (cadr l)) (= (aref (cadr l) 0) 10)) (setq pi 0)))
             ((= ty 12) (setq pi (aref n 1)))))))
        (when (and pi (< pi 10000))
          (let* ((b (cond ((< cur h) (if sti 0 (texit--badness (- h cur) st)))
                          ((> (- cur h) sh) 100000000)
                          (t (texit--badness (- cur h) sh))))
                 (c (cond ((>= b 100000000) b) ((<= pi -10000) pi)
                          ((< b 10000) (+ b pi)) (t 100000))))
            (when (<= c least)
              (setq best i least c texit--vb-size (+ cur dep) texit--vb-penalty (if l (if (and (vectorp n) (= (aref n 0) 12)) pi 0) -10000)))
            (when (or (>= b 100000000) (<= pi -10000)) (setq go nil)))))
      (when go
        (when (vectorp n)
          (let ((ty (aref n 0)))
            (cond
             ((= ty 10)
              (let ((g (aref n 1)))
                (if (= 0 (aref g 2)) (setq st (+ st (aref g 1))) (setq sti t))
                (setq sh (+ sh (aref g 3)) cur (+ cur dep (aref g 0)) dep 0)))
             ((= ty 11) (setq cur (+ cur dep (aref n 1)) dep 0)))
            (setq prev ty)))
        (when (> dep maxd) (setq cur (+ cur (- dep maxd)) dep maxd))
        (setq l (cdr l) i (1+ i))))
    (let ((best (or best (length list))))
      (cons (take best list) (nthcdr best list)))))

(texit-defp "setbox" (_)
  (let ((g texit--global) (i (+ (texit$ BOX) (texit--scan-reg))))
    (texit--scan-optional-equals)
    (texit--scan-box (lambda (b) (setq texit--global g) (texit--set i b)
                       (setq texit--global nil)))
    (texit--after-assignment)))

(defun texit--shifted (neg)
  (let ((d (texit--scan-dimen)))
    (when neg (setq d (- d)))
    (texit--scan-box (lambda (b) (when b (texit--append-box (texit--with b 4 (+ d (if nil (aref b 4) 0)))))))))
(texit-defp "raise" (_) (texit--shifted t))
(texit-defp "lower" (_) (texit--shifted nil))
(texit-defp "moveleft" (_) (texit--shifted t))
(texit-defp "moveright" (_) (texit--shifted nil))

(defmacro texit--def-box-dim (name slot)
  `(texit-defq ,name dim
     (let ((b (texit--eq BOX (texit--scan-reg)))) (setq texit--vtype 'dim) (if b (aref b ,slot) 0))
     (let ((i (+ (texit$ BOX) (texit--scan-reg))))
       (texit--scan-optional-equals)
       (let ((v (texit--scan-dimen)))
         (when (aref texit--eqtb i)
           (texit--rawset i (texit--with (aref texit--eqtb i) ,slot v))))
       (texit--after-assignment))))
(texit--def-box-dim "wd" 1)
(texit--def-box-dim "ht" 2)
(texit--def-box-dim "dp" 3)

(defun texit--unpackage (vert copy)
  (let* ((i (+ (texit$ BOX) (texit--scan-reg))) (b (aref texit--eqtb i)))
    (when b
      (if (/= (aref b 0) (if vert 1 0))
          (texit--error "Incompatible list can't be unboxed")
        (dolist (n (aref b 5)) (texit--tail-append n))
        (unless copy (texit--rawset i nil))))))

(defmacro texit--hcmd (tok &rest body)
  "Execute BODY in horizontal mode, starting a paragraph for TOK if needed."
  (declare (indent 1))
  `(if (= texit--mode (texit$ VMODE))
       (progn (texit--unread ,tok) (texit--new-graf t))
     ,@body))
(defmacro texit--vcmd (tok &rest body)
  "Execute BODY in vertical mode, ending the paragraph for TOK if needed."
  (declare (indent 1))
  `(cond ((= texit--mode (texit$ VMODE)) ,@body)
         ((and (= texit--mode (texit$ HMODE)) (not texit--inner))
          (texit--unread ,tok) (texit--unread (texit--cs* "par")))
         (t (texit--error "You can't use a vertical command in this mode"))))

(texit-defp "unhbox" (tok) (texit--hcmd tok (texit--unpackage nil nil)))
(texit-defp "unhcopy" (tok) (texit--hcmd tok (texit--unpackage nil t)))
(texit-defp "unvbox" (tok) (texit--vcmd tok (texit--unpackage t nil)))
(texit-defp "unvcopy" (tok) (texit--vcmd tok (texit--unpackage t t)))

;;;; Paragraphs

(defun texit--normal-paragraph ()
  (unless (= 0 (texit-p "looseness")) (texit--lset (texit--par "looseness") 0))
  (unless (= 0 (texit-p "hangindent")) (texit--lset (texit--par "hangindent") 0))
  (unless (= 1 (texit-p "hangafter")) (texit--lset (texit--par "hangafter") 1))
  (when (texit--eq PARSHAPE) (texit--lset (texit$ PARSHAPE) nil))
  (when (texit--eq ILPEN) (texit--lset (texit$ ILPEN) nil)))

(defun texit--new-graf (indent)
  "Begin a paragraph, with an indentation box if INDENT."
  (setq texit--prev-graf 0)
  (when (or (not texit--inner) texit--list)
    (texit--tail-append (texit--glue-node (texit-p "parskip") 'parskip)))
  (texit--push-nest (texit$ HMODE) nil)
  (when indent
    (texit--tail-append (vector (texit$ N-HLIST) (texit-p "parindent") 0 0 0 nil 0.0 0 0 'indent)))
  (let ((e (texit-p "everypar")))
    (when e (setq texit--toks (append e texit--toks)))))

(defun texit--end-graf ()
  "Finish the current paragraph, if any."
  (when (and (= texit--mode (texit$ HMODE)) (not texit--inner))
    (if (null texit--list) (texit--pop-nest)
      (texit--line-break nil))
    (texit--normal-paragraph)))

(texit-defp "par" (_)
  (cond
   ((= texit--mode (texit$ VMODE))
    (texit--normal-paragraph))
   ((= texit--mode (texit$ HMODE)) (texit--end-graf))
   (t (texit--error "Missing $ inserted")
      (texit--unread (texit--cs* "par"))
      (texit--math-recover)))
  (setq texit--at-boundary t))
(declare-function texit--math-recover "texit-math")

(texit-defp "indent" (_)
  (if (= texit--mode (texit$ VMODE)) (texit--new-graf t)
    (let ((b (vector (texit$ N-HLIST) (texit-p "parindent") 0 0 0 nil 0.0 0 0 'indent)))
      (setq texit--space-factor 1000)
      (if (= texit--mode (texit$ MMODE)) (texit--append-box b) (texit--tail-append b)))))
(texit-defp "noindent" (_)
  (when (= texit--mode (texit$ VMODE)) (texit--new-graf nil)))

(texit-defq "parshape" int (prog1 (length (texit--eq PARSHAPE)) (setq texit--vtype 'int))
  (let ((g texit--global) (n (progn (texit--scan-optional-equals) (texit--scan-int))) l)
    (dotimes (_ n) (let ((a (texit--scan-dimen))) (push (cons a (texit--scan-dimen)) l)))
    (setq texit--global g)
    (texit--set (texit$ PARSHAPE) (nreverse l))
    (texit--after-assignment)))
(defmacro texit--def-penalties (name slot)
  `(texit-defq ,name int
     (let* ((n (texit--scan-int)) (l (texit--eq ,slot)))
       (setq texit--vtype 'int)
       (if (= n 0) (length l) (or (nth (1- (min n (length l))) l) 0)))
     (let ((g texit--global) (n (progn (texit--scan-optional-equals) (texit--scan-int))) l)
       (dotimes (_ n) (push (texit--scan-int) l))
       (setq texit--global g)
       (texit--set (texit$ ,slot) (nreverse l))
       (texit--after-assignment))))
(texit--def-penalties "interlinepenalties" ILPEN)
(texit--def-penalties "clubpenalties" CLPEN)
(texit--def-penalties "widowpenalties" WPEN)
(texit--def-penalties "displaywidowpenalties" DWPEN)

(texit-defq "prevdepth" dim texit--prev-depth
  (progn (texit--scan-optional-equals) (setq texit--prev-depth (texit--scan-dimen))
         (texit--after-assignment)))
(texit-defq "spacefactor" int texit--space-factor
  (progn (texit--scan-optional-equals) (setq texit--space-factor (texit--scan-int))
         (texit--after-assignment)))
(texit-defq "prevgraf" int texit--prev-graf
  (progn (texit--scan-optional-equals) (setq texit--prev-graf (texit--scan-int))
         (texit--after-assignment)))
(defvar texit--page-dims (list 0 0 0 0 0 0 0 0) "Dummies for \\pagetotal etc.")
(cl-loop for n in '("pagetotal" "pagestretch" "pagefilstretch" "pagefillstretch"
                    "pagefilllstretch" "pageshrink" "pagedepth")
         do (texit--add-prim n (lambda (_) (texit--scan-optional-equals) (texit--scan-dimen))
                             (lambda () (setq texit--vtype 'dim) 0)))
(texit-defq "pagegoal" dim (texit$ MAXDIMEN) (progn (texit--scan-optional-equals) (texit--scan-dimen)))

;;;;; Line breaking

(defun texit--line-width (k)
  "Return (WIDTH . INDENT) of line K (1-based) of the current paragraph."
  (let ((ps (texit--eq PARSHAPE)) (hi (texit-p "hangindent")) (hs (texit-p "hsize"))
        (ha (texit-p "hangafter")))
    (setq k (+ k texit--prev-graf))
    (cond
     (ps (let ((e (or (nth (1- k) ps) (car (last ps))))) (cons (cdr e) (car e))))
     ((and (/= hi 0) (if (>= ha 0) (> k ha) (<= k (- ha))))
      (cons (- hs (abs hi)) (max hi 0)))
     (t (cons hs 0)))))

(defun texit--line-break (display)
  "Break the current horizontal list into lines and append them.
DISPLAY non-nil when a displayed formula follows."
  (let* ((l texit--list) (tol2 (texit-p "tolerance")) (tol1 (texit-p "pretolerance"))
         items breaks)
    ;; Remove a final glue; append \parfillskip.
    (when (and (vectorp (car l)) (= (aref (car l) 0) 10)) (pop l))
    (push (texit--penalty-node 10000) l)
    (push (texit--glue-node (texit-p "parfillskip") 'parfill) l)
    (setq texit--list l)
    (setq l (texit--pop-nest))
    (setq items (vconcat l))
    (setq breaks
          (or (and (>= tol1 0) (texit--try-breaks items tol1 nil 0))
              (let ((em (texit-p "emergencystretch")))
                (setq items (vconcat (texit--hyphenate-list l)))
                (or (and (> em 0) (texit--try-breaks items tol2 nil 0))
                    (texit--try-breaks items tol2 t em)))))
    (texit--post-line-break items breaks display)))

(defun texit--try-breaks (items threshold final emstretch)
  "Find optimal breakpoints for the vector ITEMS, or nil.
Return a list of indices; the last is (length ITEMS)."
  (let* ((n (length items)) (w (make-vector (1+ n) 0)) (st (make-vector (1+ n) 0))
         (sh (make-vector (1+ n) 0)) (fil nil)
         (ls (texit-p "leftskip")) (rs (texit-p "rightskip"))
         (bgw (+ (aref ls 0) (aref rs 0)))
         (bgst (+ emstretch (if (= 0 (aref ls 2)) (aref ls 1) 0) (if (= 0 (aref rs 2)) (aref rs 1) 0)))
         (bgsh (+ (aref ls 3) (aref rs 3)))
         (bgfil (or (and (/= 0 (aref ls 2)) (/= 0 (aref ls 1))) (and (/= 0 (aref rs 2)) (/= 0 (aref rs 1)))))
         (linepen (texit-p "linepenalty")) (hpen (texit-p "hyphenpenalty"))
         (expen (texit-p "exhyphenpenalty")) (adj (texit-p "adjdemerits"))
         (dhd (texit-p "doublehyphendemerits")) (fhd (texit-p "finalhyphendemerits"))
         (varying (or (texit--eq PARSHAPE) (/= 0 (texit-p "hangindent"))))
         (lw0 (car (texit--line-width 1))) (lwcache nil)
         (math nil) (i 0) (cw 0) (cs 0) (ch 0) node ty
         ;; Active node: [BREAK LINE FIT DEMERITS PREV HYPH WSTART SSTART HSTART FSTART]
         (active (list (vector -1 0 2 0 nil nil 0 0 0 0))) (fcount 0) (fvec (make-vector (1+ n) 0)))
    ;; Prefix sums.
    (while (< i n)
      (aset w i cw) (aset st i cs) (aset sh i ch) (aset fvec i fcount)
      (setq node (aref items i))
      (if (integerp node) (setq cw (+ cw (texit--char-width node)))
        (setq ty (aref node 0))
        (cond ((= ty 10)
               (let ((g (aref node 1)))
                 (setq cw (+ cw (aref g 0)) ch (+ ch (aref g 3)))
                 (if (= 0 (aref g 2)) (setq cs (+ cs (aref g 1)))
                   (setq fil t fcount (1+ fcount)))))
              ((or (<= ty 2) (= ty 9) (= ty 11)) (setq cw (+ cw (aref node 1))))
              ((= ty 7) (when (aref node 3) (setq cw (+ cw (texit--list-width (aref node 3))))))
              ((= ty 8) (let ((dm (texit--whatsit-dim node))) (when dm (setq cw (+ cw (car dm))))))))
      (setq i (1+ i)))
    (aset w n cw) (aset st n cs) (aset sh n ch) (aset fvec n fcount)
    (ignore fil)
    (setq i 0)
    (let ((prev-ok nil) (pi nil) (hyph nil) (pw 0) (failed nil))
      (while (and (<= i n) (not failed))
        (setq pi nil hyph nil pw 0)
        (if (= i n) (setq pi -10000 hyph t)
          (setq node (aref items i))
          (if (integerp node) (setq prev-ok t)
            (setq ty (aref node 0))
            (cond
             ((= ty 10) (when (and prev-ok (not math)) (setq pi 0)) (setq prev-ok nil))
             ((= ty 11)
              (when (and (= 1 (aref node 2)) (not math) (< (1+ i) n)
                         (vectorp (aref items (1+ i))) (= 10 (aref (aref items (1+ i)) 0)))
                (setq pi 0))
              (setq prev-ok (and (/= 1 (aref node 2)) prev-ok))
              (when (= 0 (aref node 2)) (setq prev-ok t)))
             ((= ty 9)
              (setq math (aref node 2))
              (when (and (not math) (< (1+ i) n)
                         (vectorp (aref items (1+ i))) (= 10 (aref (aref items (1+ i)) 0)))
                (setq pi 0))
              (setq prev-ok nil))
             ((= ty 12) (setq pi (aref node 1) prev-ok nil))
             ((= ty 7)
              (setq hyph t prev-ok t
                    pw (if (aref node 1) (texit--list-width (aref node 1)) 0)
                    pi (if (aref node 1) hpen expen)))
             (t (setq prev-ok t)))))
        (when (and pi (< pi 10000))
          (when (< pi -10000) (setq pi -10000))
          ;; Try a break at I.
          (let ((cwi (+ (aref w i) pw bgw)) (csi (+ (aref st i) bgst)) (chi (+ (aref sh i) bgsh))
                (fi (aref fvec i))
                (keep nil) (l active) (min0 nil) (min1 nil) (min2 nil) (min3 nil) (least nil)
                (cur-line nil) (new nil) a)
            (cl-flet
                ((flush ()
                   ;; Create active nodes for the best way to end line CUR-LINE.
                   (when least
                     (let ((lim (+ least (abs adj))) (start i) ws ss hs fs)
                       ;; Skip discardable items after the break.
                       (let ((j i) (go t) nd)
                         (when (and (< j n) (vectorp (aref items j)) (= 7 (aref (aref items j) 0)))
                           (setq j (1+ j))
                           (when (aref (aref items i) 2) (setq go nil)))
                         (while (and go (< j n))
                           (setq nd (aref items j))
                           (if (and (vectorp nd)
                                    (let ((tt (aref nd 0)))
                                      (or (= tt 10) (= tt 12) (= tt 9)
                                          (and (= tt 11) (= 1 (aref nd 2))))))
                               (setq j (1+ j))
                             (setq go nil)))
                         (setq start j))
                       (setq ws (- (aref w start)
                                   (if (and (< i n) (vectorp (aref items i)) (= 7 (aref (aref items i) 0))
                                            (aref (aref items i) 2))
                                       (texit--list-width (aref (aref items i) 2)) 0))
                             ss (aref st start) hs (aref sh start) fs (aref fvec start))
                       (dolist (m (list min0 min1 min2 min3))
                         (when (and m (<= (car m) lim))
                           (push (vector i (1+ (aref (cadr m) 1)) (cddr m) (car m) (cadr m)
                                         hyph ws ss hs fs)
                                 new))))
                     (setq min0 nil min1 nil min2 nil min3 nil least nil))))
              (while l
                (setq a (car l) l (cdr l))
                (when (and varying (not (eq cur-line (aref a 1))))
                  (flush)
                  (setq cur-line (aref a 1)
                        lw0 (or (cdr (assq cur-line lwcache))
                                (let ((v (car (texit--line-width (1+ cur-line)))))
                                  (push (cons cur-line v) lwcache) v))))
                (let* ((short (- lw0 (- cwi (aref a 6)))) (b 0) (fit 2) (stays t) (ok t))
                  (cond
                   ((> short 0)
                    (if (or bgfil (/= fi (aref a 9))) (setq b 0 fit 2)
                      (let ((s (- csi (aref a 7))))
                        (if (and (> short 7230584) (< s 1663497)) (setq b 10000 fit 0)
                          (setq b (texit--badness short s))
                          (setq fit (cond ((<= b 12) 2) ((<= b 99) 1) (t 0)))))))
                   (t
                    (let ((s (- chi (aref a 8))))
                      (setq b (if (> (- short) s) 10001 (texit--badness (- short) s))
                            fit (if (> b 12) 3 2)))))
                  (let ((d nil))
                    (if (or (> b 10000) (= pi -10000))
                        (progn
                          (setq stays nil)
                          (cond
                           ((and final (null least) (null keep) (null new) (null l) (> b threshold))
                            (setq d 0))
                           ((> b threshold) (setq ok nil))))
                      (when (> b threshold) (setq ok nil)))
                    (when ok
                      (unless d
                        (setq d (+ linepen b))
                        (setq d (if (>= (abs d) 10000) 100000000 (* d d)))
                        (cond ((= pi 0)) ((> pi 0) (setq d (+ d (* pi pi))))
                              ((> pi -10000) (setq d (- d (* pi pi)))))
                        (when (and hyph (aref a 5))
                          (setq d (+ d (if (= i n) fhd dhd))))
                        (when (> (abs (- fit (aref a 2))) 1) (setq d (+ d adj))))
                      (setq d (+ d (aref a 3)))
                      (let ((cell (cons d (cons a fit))))
                        (cond ((= fit 0) (when (or (null min0) (<= d (car min0))) (setq min0 cell)))
                              ((= fit 1) (when (or (null min1) (<= d (car min1))) (setq min1 cell)))
                              ((= fit 2) (when (or (null min2) (<= d (car min2))) (setq min2 cell)))
                              (t (when (or (null min3) (<= d (car min3))) (setq min3 cell)))))
                      (when (or (null least) (<= d least)) (setq least d))))
                  (when stays (push a keep))))
              (flush))
            (setq active (nconc (nreverse keep) (nreverse new)))
            (when varying (setq active (sort active (lambda (p q) (< (aref p 1) (aref q 1))))))
            (when (null active) (setq failed t))))
        (setq i (1+ i)))
      (unless failed
        ;; All remaining active nodes are final; choose the best.
        (let ((best nil) (loose (texit-p "looseness")))
          (dolist (a active)
            (when (and (= (aref a 0) n) (or (null best) (< (aref a 3) (aref best 3)))) (setq best a)))
          (when (and best (/= loose 0))
            (let ((want (+ (aref best 1) loose)) (b2 best))
              (dolist (a active)
                (when (and (= (aref a 0) n)
                           (or (< (abs (- (aref a 1) want)) (abs (- (aref b2 1) want)))
                               (and (= (aref a 1) (aref b2 1)) (< (aref a 3) (aref b2 3)))))
                  (setq b2 a)))
              (setq best b2)))
          (when best
            (let (r)
              (while (aref best 4) (push (aref best 0) r) (setq best (aref best 4)))
              r)))))))

(defun texit--post-line-break (items breaks display)
  "Append the lines of ITEMS, broken at BREAKS, to the enclosing list."
  (let* ((start 0) (n (length items)) (nlines (length breaks)) (k 0)
         (ls (texit-p "leftskip")) (rs (texit-p "rightskip"))
         (lsn (and (not (equal ls texit--zero-glue)) (texit--glue-node ls 'leftskip)))
         (rsn (texit--glue-node rs 'rightskip))
         (ilp (texit-p "interlinepenalty")) (club (texit-p "clubpenalty"))
         (widow (if display (texit-p "displaywidowpenalty") (texit-p "widowpenalty")))
         (broken (texit-p "brokenpenalty")) (post nil) (ilps (texit--eq ILPEN)) (clubs (texit--eq CLPEN))
         (widows (if display (texit--eq DWPEN) (texit--eq WPEN)))
         (pen nil))
    (dolist (b breaks)
      (setq k (1+ k))
      (let ((line (and post (reverse post))) (dim (texit--line-width k)) (i start) node hy)
        (setq post nil)
        (when lsn (setq line (append line (list lsn))))
        (while (< i b) (push (aref items i) line) (setq i (1+ i)))
        ;; The item at the break itself.
        (when (< b n)
          (setq node (aref items b))
          (let ((ty (aref node 0)))
            (cond ((= ty 7) (setq hy t)
                   (dolist (x (aref node 1)) (push x line))
                   (setq post (aref node 2)))
                  ((= ty 9) (push (vector (texit$ N-MATH) 0 nil) line))
                  ((= ty 11) nil)
                  ((= ty 12) (push node line)))))
        (when (and lsn (not (eq lsn (car (last line)))))
          ;; Post-break text comes after \leftskip.
          (setq line (append (delq lsn line) (list lsn))))
        (push rsn line)
        ;; Where the next line starts.
        (setq i b)
        (when (< b n)
          (when (= (aref (aref items b) 0) 7) (setq i (1+ b)))
          (unless post
            (let ((go t))
              (while (and go (< i n))
                (setq node (aref items i))
                (if (and (vectorp node)
                         (memq (aref node 0) '(9 10 11 12))
                         (not (and (= (aref node 0) 11) (/= 1 (aref node 2)))))
                    (progn
                      ;; Keep math-on nodes so that spacing state survives.
                      (setq i (1+ i)))
                  (setq go nil))))))
        (setq start i)
        (let* ((lst (nreverse line)) mig box)
          (when texit--has-migrating
            (let ((s (texit--split-migrating lst))) (setq lst (car s) mig (cdr s))))
          (setq box (texit--hpack lst (car dim)))
          (aset box 4 (cdr dim))
          (aset box 9 'line)
          (texit--append-to-vlist box)
          (dolist (m mig) (texit--tail-append m)))
        (when (< k nlines)
          (setq pen (if ilps (nth (1- (min k (length ilps))) ilps) ilp))
          (cond (clubs (setq pen (+ pen (nth (1- (min k (length clubs))) clubs))))
                ((= k 1) (setq pen (+ pen club))))
          (cond (widows (setq pen (+ pen (nth (1- (min (- nlines k) (length widows))) widows))))
                ((= k (1- nlines)) (setq pen (+ pen widow))))
          (when hy (setq pen (+ pen broken)))
          (unless (= pen 0) (texit--tail-append (texit--penalty-node pen))))))
    (setq texit--prev-graf (+ texit--prev-graf nlines))))

;;;;; Hyphenation

(defvar texit--patterns nil "Hash from pattern letters to vector of digits.")
(defvar texit--hyph-exceptions (make-hash-table :test #'equal))
(defvar texit--hyph-cache (make-hash-table :test #'equal))
(defvar texit--pattern-max 0)

(defun texit--add-pattern (p)
  "Add pattern string P such as \".ach4\"."
  (let (letters digits (d 0) (i 0))
    (while (< i (length p))
      (let ((c (aref p i)))
        (if (and (>= c ?0) (<= c ?9)) (setq d (- c ?0))
          (push d digits) (push c letters) (setq d 0)))
      (setq i (1+ i)))
    (push d digits)
    (setq texit--pattern-max (max texit--pattern-max (length letters)))
    (puthash (concat (nreverse letters)) (vconcat (nreverse digits)) texit--patterns)))

(defun texit--load-patterns ()
  "Load the bundled US English hyphenation patterns."
  (setq texit--patterns (make-hash-table :test #'equal :size 5000))
  (clrhash texit--hyph-cache)
  (with-temp-buffer
    (insert-file-contents (expand-file-name "tex/hyphen.tex" texit-directory))
    (goto-char (point-min))
    (search-forward "\\patterns{")
    (let (done)
      (while (and (not done) (re-search-forward "%.*\n\\|\\([.0-9a-z]+\\)\\|}" nil t))
        (cond ((match-beginning 1) (texit--add-pattern (match-string 1)))
              ((eq (char-before) ?}) (setq done t)))))
    (when (search-forward "\\hyphenation{" nil t)
      (let ((end (save-excursion (search-forward "}") (point))))
        (while (re-search-forward "\\([a-z-]+\\)" end t)
          (texit--add-exception (match-string 1)))))))

(defun texit--add-exception (w)
  (let ((parts (split-string (downcase w) "-")) (pos 0) r)
    (dolist (p (butlast parts)) (setq pos (+ pos (length p))) (push pos r))
    (remhash (apply #'concat parts) texit--hyph-cache)
    (puthash (apply #'concat parts) (nreverse r) texit--hyph-exceptions)))

(defun texit--hyphen-positions (word)
  "Positions in lower case WORD after which a hyphen may be put."
  (let ((c (gethash word texit--hyph-cache 'none)))
    (if (not (eq c 'none)) c
      (unless texit--patterns (texit--load-patterns))
      (puthash
       word
       (let ((ex (gethash word texit--hyph-exceptions 'none)))
         (if (listp ex) ex
           (let* ((s (concat "." word ".")) (n (length s)) (v (make-vector (1+ n) 0)) r)
             (dotimes (i n)
               (let ((len 1) (mx (min texit--pattern-max (- n i))))
                 (while (<= len mx)
                   (let ((p (gethash (substring s i (+ i len)) texit--patterns)))
                     (when p
                       (dotimes (k (1+ len))
                         (when (> (aref p k) (aref v (+ i k))) (aset v (+ i k) (aref p k))))))
                   (setq len (1+ len)))))
             ;; v[k] is the value before s[k]; word letter j is s[j+1].
             (cl-loop for j from 1 below (length word)
                      when (= 1 (logand 1 (aref v (1+ j)))) do (push j r))
             (nreverse r))))
       texit--hyph-cache))))

(defun texit--lig-inverse (font)
  "Alist from ligature character of FONT to the list of its letters."
  (or (aref font 14)
      (let ((al nil) (lk (aref font 7)))
        (dotimes (c 256)
          (dolist (e (aref lk c))
            (when (and (consp (cdr e)) (= 0 (cadr e))
                       (or (> c 127) (<= ?a (downcase c) ?z) (< c 32)) (<= ?a (car e) ?z))
              (unless (assq (cddr e) al)
                (push (cons (cddr e) (append (or (cdr (assq c al)) (list c)) (list (car e)))) al)))))
        (aset font 14 (or al '((-1))))
        (aref font 14))))

(defun texit--lig-chars (font chars tag)
  "Set the string CHARS (a list) in FONT with ligatures and kerns.
TAG is added to each character node.  Return a list of nodes."
  (let ((lk (aref font 7)) r c)
    (while chars
      (setq c (pop chars))
      (let (e)
        (while (and chars (setq e (assq (car chars) (aref lk c))) (consp (cdr e)) (= 0 (cadr e)))
          (setq c (cddr e)) (pop chars))
        (push (+ tag c) r)
        (when (and chars (setq e (assq (car chars) (aref lk c))) (vectorp (cdr e)))
          (push (cdr e) r))))
    (nreverse r)))

(defun texit--hyphenate-list (list)
  "Insert discretionary hyphens in LIST; return the new list."
  (let ((out nil) (l list) (lmin (max 1 (texit-p "lefthyphenmin")))
        (rmin (max 1 (texit-p "righthyphenmin"))) (after-glue nil) (uchyph (texit-p "uchyph")) n)
    (while l
      (setq n (car l))
      (cond
       ((and after-glue (integerp n))
        ;; Find the first letter.
        (let* ((fbits (logand n 1048320)) (font (aref texit--fonts (ash fbits -8)))
               (hc (aref font 10)) (inv (texit--lig-inverse font)) (c (logand n 255))
               (first (or (cadr (assq c inv)) c)))
          (cond
           ((or (= 0 (texit--eq LCCODE first)))
            (push n out) (setq l (cdr l)))
           ((or (< hc 0) (and (= uchyph 0) (/= first (texit--eq LCCODE first))))
            (push n out) (setq l (cdr l) after-glue nil))
           (t
            ;; Collect the word: nodes with their letters.
            (let (nodes letters (go t) x)
              (while (and go l)
                (setq x (car l))
                (cond
                 ((and (integerp x) (= fbits (logand x 1048320)))
                  (let* ((c (logand x 255)) (ls (or (cdr (assq c inv)) (list c))))
                    (if (cl-every (lambda (a) (/= 0 (texit--eq LCCODE a))) ls)
                        (progn (push (cons x ls) nodes)
                               (dolist (a ls) (push (texit--eq LCCODE a) letters))
                               (setq l (cdr l)))
                      (setq go nil))))
                 ((and (vectorp x) (= (aref x 0) 11) (= 0 (aref x 2)))
                  (push (list x) nodes) (setq l (cdr l)))
                 (t (setq go nil))))
              (setq nodes (nreverse nodes))
              (let* ((nl (length letters))
                     (ok (and (>= nl (+ lmin rmin)) (< nl 64)
                              ;; What follows must permit hyphenation.
                              (let ((f l) (res t) (go t))
                                (while (and go f)
                                  (let ((y (car f)))
                                    (cond ((integerp y) (setq f (cdr f)))
                                          ((and (= (aref y 0) 11) (= 0 (aref y 2))) (setq f (cdr f)))
                                          (t (setq go nil res (memq (aref y 0) '(3 4 5 8 10 11 12)))))))
                                res)))
                     (pos (and ok
                               (cl-remove-if (lambda (p) (or (< p lmin) (> p (- nl rmin))))
                                             (texit--hyphen-positions (concat (nreverse letters)))))))
                (if (null pos)
                    (dolist (nd nodes) (push (car nd) out))
                  (let ((at 0) (rest nodes) (lasttag fbits) nd)
                    (while rest
                      (setq nd (pop rest))
                      (cond
                       ((null (cdr nd))   ; kern
                        (if (memq at pos)
                            (push (vector (texit$ N-DISC)
                                          (list (+ lasttag hc))
                                          nil (list (car nd)))
                                  out)
                          (push (car nd) out)))
                       (t
                        (let* ((k (length (cdr nd))) (tag (- (car nd) (logand (car nd) 255)))
                               (inside (cl-find-if (lambda (p) (and (> p at) (< p (+ at k)))) pos)))
                          (setq lasttag tag)
                          (when (and (> at 0) (memq at pos)
                                     (not (and (vectorp (car out)) (= 7 (aref (car out) 0)))))
                            (push (vector (texit$ N-DISC) (list (+ tag hc)) nil nil) out))
                          (if (not inside) (push (car nd) out)
                            (push (vector (texit$ N-DISC)
                                          (texit--lig-chars font (append (take (- inside at) (cdr nd)) (list hc)) tag)
                                          (texit--lig-chars font (nthcdr (- inside at) (cdr nd)) tag)
                                          (list (car nd)))
                                  out))
                          (setq at (+ at k)))))))))
              (setq after-glue nil))))))
       (t
        (when (vectorp n)
          (let ((ty (aref n 0)))
            (cond ((= ty 10) (setq after-glue t))
                  ((or (= ty 8) (and (= ty 11) (= 0 (aref n 2)))))
                  ((memq ty '(0 1 2 9)) (setq after-glue nil)))
            (when (= ty 9)
              ;; Skip formulas.
              (when (aref n 2)
                (push n out) (setq l (cdr l))
                (while (and l (not (and (vectorp (car l)) (= 9 (aref (car l) 0)))))
                  (push (car l) out) (setq l (cdr l)))
                (setq n (car l))))))
        (when l (push n out))
        (setq l (cdr l)))))
    (nreverse out)))

(texit-defp "hyphenation" (_)
  (dolist (w (split-string (texit--toks-string (texit--scan-text t)) "[ \n]+" t))
    (texit--add-exception w)))
(texit-defp "patterns" (_) (texit--scan-text))

;;;; Characters and spaces

(defun texit--space-glue (font sf)
  "Interword glue node of FONT at space factor SF."
  (let ((x (texit-p "xspaceskip")) (s (texit-p "spaceskip")))
    (cond
     ((and (>= sf 2000) (not (equal x texit--zero-glue))) (texit--glue-node x))
     ((and (= sf 1000) (eq s texit--zero-glue))
      (or (aref font 12)
          (let ((p (aref font 9)))
            (aset font 12 (texit--glue-node (vector (aref p 1) (aref p 2) 0 (aref p 3) 0) 'space)))))
     ((and (= sf 1000) (not (equal s texit--zero-glue))) (texit--glue-node s 'space))
     (t (let* ((p (aref font 9))
               (g (if (equal s texit--zero-glue) (vector (aref p 1) (aref p 2) 0 (aref p 3) 0) s)))
          (texit--glue-node
           (vector (+ (aref g 0) (if (and (>= sf 2000) (> (length p) 6)) (aref p 6) 0))
                   (/ (* (aref g 1) sf) 1000) (aref g 2)
                   (/ (* (aref g 3) 1000) (max 1 sf)) (aref g 4))
           'space))))))

(defsubst texit--next-sf (sf s)
  "New space factor from old SF after a character of code S."
  (cond ((= s 1000) 1000) ((= s 0) sf) ((< s 1000) s) ((< sf 1000) 1000) (t s)))

(defvar texit--unicode-function #'ignore
  "Function from a non-ASCII character to the token list that sets it.")

(defvar texit--kern-next nil "Non-nil if the next character is to be kerned with the last one.")

(defun texit--kern-with-last (c)
  "Append the kern between the last character and C, if there is one."
  (let ((n (car texit--list)) (fn (texit--eq CURFONT)))
    (when (and (integerp n) (= fn (logand (ash n -8) 4095)))
      (let ((e (cdr (assq c (aref (aref (aref texit--fonts fn) 7) (logand n 255))))))
        (when (vectorp e) (push e texit--list))))))

(defun texit--hmode-run (c)
  "Set text beginning with character code C in horizontal mode.
Return the first token that is not a plain character or space, with
`texit--m' set."
  (let* ((fn (texit--eq CURFONT)) (font (aref texit--fonts fn)) (lk (aref font 7))
         (wd (aref font 2)) (hy (aref font 10)) (fbits (ash fn 8)) (eqtb texit--eqtb)
         (t1 (and (aref eqtb (texit$ USERSLOT)) (aref font 6) (not (eq -1 hy))))
         tok m e typed src)
    (when texit--kern-next
      (setq texit--kern-next nil) (when (< c 128) (texit--kern-with-last c)))
    (while c
      (cond
       ((or (>= c 128) (and t1 (memq c '(34 60 62 124))))
        (let ((ts (funcall texit--unicode-function c)))
          (setq texit--toks (append ts texit--toks)
                c nil tok (texit--get-x))))
       (t
        (setq typed c src (+ fbits (* texit--src-beg 1048576)))
        (setq texit--space-factor (texit--next-sf texit--space-factor (aref eqtb (+ (texit$ SFCODE) c))))
        (setq tok (texit--get-x) m texit--m)
        ;; Ligatures.
        (while (and (< m (texit$ CS)) (>= m (texit--tok 11 0)) (< m (texit--tok 13 0))
                    (setq e (assq (logand m (texit$ CHMASK)) (aref lk c)))
                    (consp (cdr e)))
          (setq typed (car e))
          (setq texit--space-factor (texit--next-sf texit--space-factor (aref eqtb (+ (texit$ SFCODE) typed))))
          (if (= 0 (cadr e)) (setq c (cddr e))
            ;; Other ligature operations keep a character; approximate.
            (setq c (cddr e)))
          (setq tok (texit--get-x) m texit--m))
        (if (aref wd c) (push (+ src c) texit--list)
          (texit--missing-char font c))
        (when (eq typed hy) (push (vector (texit$ N-DISC) nil nil nil) texit--list))
        (cond
         ((>= m (texit$ CS)) (setq c nil))
         ((and (>= m (texit--tok 11 0)) (< m (texit--tok 13 0)))
          (setq m (logand m (texit$ CHMASK)))
          (when (setq e (cdr (assq m (aref lk c)))) (push e texit--list))
          (setq c m))
         ((= (ash m -21) 10)
          (push (texit--space-glue font texit--space-factor) texit--list)
          (setq tok (texit--get-x) m texit--m)
          (setq c (and (>= m (texit--tok 11 0)) (< m (texit--tok 13 0))
                       (logand m (texit$ CHMASK)))))
         (t (setq c nil))))))
    tok))

(defvar texit--missing nil "Characters that no font could provide.")
(defun texit--missing-char (font c)
  (cl-pushnew (cons (aref font 0) c) texit--missing :test #'equal))

(defun texit--do-char (c)
  "Append character C of the current font, as \\char does."
  (cond
   ((= texit--mode (texit$ VMODE))
    (setq texit--toks (cons (texit--cs* "char") (texit--str-toks (number-to-string c)
                                                                 (cons (texit--cs* "relax") texit--toks))))
    (texit--new-graf t))
   ((= texit--mode (texit$ MMODE)) (texit--math-char-code c))
   ((> c 255)
    (setq texit--toks (append (funcall texit--unicode-function c) texit--toks)))
   (t (let* ((fn (texit--eq CURFONT)) (font (aref texit--fonts fn)))
        (setq texit--space-factor (texit--next-sf texit--space-factor (texit--eq SFCODE c)))
        (if (aref (aref font 2) c)
            (push (+ (* texit--src-beg 1048576) (ash fn 8) c) texit--list)
          (texit--missing-char font c))))))
(declare-function texit--math-char-code "texit-math")

(texit-defp "char" (_) (texit--do-char (texit--scan-int)))
;; Draws nothing, but the typeset views find the place: it stands where Org has
;; a headline or an item without text yet.
(texit-defp "texithere" (tok)
  (texit--hcmd tok (texit--tail-append (texit--whatsit 'here (+ (* texit--src-beg 1048576) (ash (texit--eq CURFONT) 8))))))
(texit-defp " " (tok)
  (if (= texit--mode (texit$ MMODE))
      (texit--tail-append (texit--space-glue (aref texit--fonts (texit--eq CURFONT)) 1000))
    (texit--hcmd tok (texit--tail-append (texit--space-glue (aref texit--fonts (texit--eq CURFONT)) 1000)))))
(texit-defp "-" (tok)
  (texit--hcmd tok
    (let* ((fn (texit--eq CURFONT)) (hc (aref (aref texit--fonts fn) 10)))
      (texit--tail-append (vector (texit$ N-DISC)
                                  (and (>= hc 0) (< hc 256) (list (+ (* texit--src-beg 1048576) (ash fn 8) hc)))
                                  nil nil)))))
(texit-defp "/" (_)
  (if (= texit--mode (texit$ MMODE))
      (texit--tail-append (texit--kern-node 0))
    (let ((n (car texit--list)))
      (when (integerp n)
        (texit--tail-append (texit--kern-node (aref (aref (texit--char-font n) 5) (logand n 255))))))))
(texit-defp "discretionary" (tok)
  (texit--hcmd tok
    (let ((parts nil))
      (letrec ((next (lambda ()
                       (texit--need-lbrace)
                       (texit--box-start
                        (texit$ HMODE) 'disc nil
                        (lambda ()
                          (texit--end-group)
                          (push (texit--pop-nest) parts)
                          (if (< (length parts) 3) (funcall next)
                            (texit--tail-append
                             (vector (texit$ N-DISC) (nth 2 parts) (nth 1 parts) (nth 0 parts)))))))))
        (funcall next)))))

(texit-defp "accent" (tok)
  (texit--hcmd tok
    (let* ((c (texit--scan-int)) (f (texit--eq CURFONT)) (font (aref texit--fonts f)))
      (when (and (< c 256) (aref (aref font 2) c))
        (let* ((p (aref font 9)) (x (aref p 4)) (s (/ (aref p 0) 65536.0))
               (a (aref (aref font 2) c)) (anode (+ (* texit--src-beg 1048576) (ash f 8) c)) tk m base)
          ;; Do assignments, then look for the accentee.
          (while (progn (setq tk (texit--next-nonspace) m texit--m)
                        (or (memq (ash m -26) '(5 6 7 8 9 10)) (eq m (texit$ RELAX))))
            (texit--execute tk m))
          (setq base (cond ((and (< m (texit$ CS)) (memq (ash m -21) '(11 12))) (logand m (texit$ CHMASK)))
                           ((= (ash m -26) 3) (texit--val m))
                           ((and (= (ash m -26) 2) (equal "char" (aref texit--prim-names (texit--val m))))
                            (texit--scan-int))))
          (cond
           ((or (null base) (> base 255))
            (texit--unread-x tk) (texit--tail-append anode))
           (t
            (let* ((f2 (texit--eq CURFONT)) (font2 (aref texit--fonts f2)) (p2 (aref font2 9))
                   (tt (/ (aref p2 0) 65536.0)) (w (or (aref (aref font2 2) base) 0)) (h (aref (aref font2 3) base))
                   (cn (+ (* texit--src-beg 1048576) (ash f2 8) base)) (box anode)
                   (delta (round (+ (/ (- w a) 2.0) (- (* h tt) (* x s))))))
              (when (/= h x)
                (setq box (texit--with (texit--hpack (list anode)) 4 (- x h))))
              (texit--tail-append (texit--kern-node delta 2))
              (texit--tail-append box)
              (texit--tail-append (texit--kern-node (- (+ a delta)) 2))
              (texit--tail-append cn))))
          (setq texit--space-factor 1000))))))

;;;; Glue, kerns, penalties

(defconst texit--fil [0 65536 1 0 0])
(defconst texit--fill [0 65536 2 0 0])
(defconst texit--ss [0 65536 1 65536 1])
(defconst texit--filneg [0 -65536 1 0 0])

(defun texit--append-hglue (tok spec)
  (texit--hcmd tok (texit--tail-append (texit--glue-node spec))))
(texit-defp "hskip" (tok)
  (texit--hcmd tok (texit--tail-append (texit--glue-node (texit--scan-glue)))))
(texit-defp "hfil" (tok) (texit--append-hglue tok texit--fil))
(texit-defp "hfill" (tok) (texit--append-hglue tok texit--fill))
(texit-defp "hss" (tok) (texit--append-hglue tok texit--ss))
(texit-defp "hfilneg" (tok) (texit--append-hglue tok texit--filneg))
(texit-defp "vskip" (tok) (texit--vcmd tok (texit--tail-append (texit--glue-node (texit--scan-glue)))))
(texit-defp "vfil" (tok) (texit--vcmd tok (texit--tail-append (texit--glue-node texit--fil))))
(texit-defp "vfill" (tok) (texit--vcmd tok (texit--tail-append (texit--glue-node texit--fill))))
(texit-defp "vss" (tok) (texit--vcmd tok (texit--tail-append (texit--glue-node texit--ss))))
(texit-defp "vfilneg" (tok) (texit--vcmd tok (texit--tail-append (texit--glue-node texit--filneg))))
(texit-defp "kern" (_) (texit--tail-append (texit--kern-node (texit--scan-dimen))))
(texit-defp "penalty" (_) (texit--tail-append (texit--penalty-node (texit--scan-int))))

(defun texit--tail-type () (and (vectorp (car texit--list)) (aref (car texit--list) 0)))
(texit-defp "unskip" (_) (when (eq (texit--tail-type) 10) (pop texit--list)))
(texit-defp "unkern" (_) (when (eq (texit--tail-type) 11) (pop texit--list)))
(texit-defp "unpenalty" (_) (when (eq (texit--tail-type) 12) (pop texit--list)))
(texit-defq "lastskip" glue
  (let ((l texit--list))
    ;; Page commands leave no node in LaTeX.
    (while (let ((n (car l))) (and (vectorp n) (eq (aref n 0) 8) (eq (aref n 1) 'page))) (setq l (cdr l)))
    (let ((n (car l))) (if (and (vectorp n) (eq (aref n 0) 10)) (aref n 1) texit--zero-glue))))
(texit-defq "lastkern" dim (if (eq (texit--tail-type) 11) (aref (car texit--list) 1) 0))
(texit-defq "lastpenalty" int (if (eq (texit--tail-type) 12) (aref (car texit--list) 1) 0))
(texit-defq "lastnodetype" int
  (cond ((null texit--list) -1) ((integerp (car texit--list)) 0)
        (t (+ 1 (texit--tail-type)))))

(defun texit--scan-rule (w h d)
  "Scan a rule specification with defaults W, H, D."
  (while (cond ((texit--scan-keyword "width") (setq w (texit--scan-dimen)) t)
               ((texit--scan-keyword "height") (setq h (texit--scan-dimen)) t)
               ((texit--scan-keyword "depth") (setq d (texit--scan-dimen)) t)))
  (vector (texit$ N-RULE) w h d))
(texit-defp "hrule" (tok)
  (texit--vcmd tok
    (texit--tail-append (texit--scan-rule (texit$ RUNNING) 26214 0))
    (setq texit--prev-depth texit--ignore-depth)))
(texit-defp "vrule" (tok)
  (texit--hcmd tok
    (let ((r (texit--scan-rule 26214 (texit$ RUNNING) (texit$ RUNNING))))
      (if (= texit--mode (texit$ MMODE)) (texit--tail-append r)
        (texit--tail-append r) (setq texit--space-factor 1000)))))

(defun texit--do-leaders (kind)
  (let (tok)
    (while (progn (setq tok (texit--get-x))
                  (or (texit--space-p texit--m) (eq texit--m (texit$ RELAX)))))
    (let ((name (and (= 2 (ash texit--m -26)) (aref texit--prim-names (texit--val texit--m))))
          (finish (lambda (b)
                    (let ((tk (texit--next-nonspace)) spec)
                      (setq spec
                            (pcase (and (= 2 (ash texit--m -26)) (aref texit--prim-names (texit--val texit--m)))
                              ((or "hskip" "vskip") (texit--scan-glue))
                              ((or "hfil" "vfil") texit--fil) ((or "hfill" "vfill") texit--fill)
                              ((or "hss" "vss") texit--ss)
                              (_ (texit--error "Leaders not followed by proper glue") (texit--unread-x tk) nil)))
                      (when spec (texit--tail-append (texit--glue-node spec kind b)))))))
      (cond
       ((equal name "hrule") (funcall finish (texit--scan-rule (texit$ RUNNING) 26214 0)))
       ((equal name "vrule") (funcall finish (texit--scan-rule 26214 (texit$ RUNNING) (texit$ RUNNING))))
       (t (texit--unread-x tok) (texit--scan-box finish))))))
(texit-defp "leaders" (_) (texit--do-leaders 'leaders))
(texit-defp "cleaders" (_) (texit--do-leaders 'cleaders))
(texit-defp "xleaders" (_) (texit--do-leaders 'xleaders))

;;;; Inserts, marks, adjusts

(texit-defp "insert" (_)
  (let ((n (texit--scan-int)))
    (texit--need-lbrace)
    (texit--box-start (texit$ VMODE) 'insert nil
                      (lambda ()
                        (texit--end-graf)
                        (let ((smd (texit-p "splitmaxdepth")) b)
                          (texit--end-group)
                          (setq b (texit--vpack (texit--pop-nest)))
                          (setq texit--has-migrating t)
                          (texit--tail-append
                           (vector (texit$ N-INS) n (+ (aref b 2) (aref b 3)) (aref b 5) smd)))))))
(texit-defp "vadjust" (_)
  (texit--scan-keyword "pre")
  (texit--need-lbrace)
  (texit--box-start (texit$ VMODE) 'insert nil
                    (lambda ()
                      (texit--end-graf)
                      (texit--end-group)
                      (setq texit--has-migrating t)
                      (texit--tail-append (vector (texit$ N-ADJUST) (texit--pop-nest))))))
(defun texit--do-mark (class)
  (setq texit--has-migrating t)
  (texit--tail-append (vector (texit$ N-MARK) class (texit--scan-text t))))
(texit-defp "mark" (_) (texit--do-mark 0))
(texit-defp "marks" (_) (texit--do-mark (texit--scan-int)))
(defvar texit--marks nil "Alist of (NAME . TOKS) for \\botmark etc.")
(dolist (n '("topmark" "firstmark" "botmark" "splitfirstmark" "splitbotmark"))
  (texit--add-xprim n (lambda (_) (setq texit--toks (append (cdr (assoc n texit--marks)) texit--toks))))
  (texit--add-xprim (concat n "s")
                    (lambda (_) (texit--scan-int)
                      (setq texit--toks (append (cdr (assoc n texit--marks)) texit--toks)))))

;;;; Fonts as commands

(defun texit--scan-font ()
  "Scan a font identifier; return its number."
  (let ((tok (texit--next-nonspace)))
    (cond ((= (ash texit--m -26) 10) (texit--val texit--m))
          ((and (= (ash texit--m -26) 2)
                (pcase (aref texit--prim-names (texit--val texit--m))
                  ("font" (texit--eq CURFONT))
                  ("textfont" (texit--eq FAM (logand 15 (texit--scan-int))))
                  ("scriptfont" (texit--eq FAM (+ 16 (logand 15 (texit--scan-int)))))
                  ("scriptscriptfont" (texit--eq FAM (+ 32 (logand 15 (texit--scan-int))))))))
          (t (texit--error "Missing font identifier") (texit--unread-x tok) 0))))

(texit-defq "font" font (texit--eq CURFONT)
  (let* ((g texit--global) (i (texit--scan-definable)) name size id)
    (setq texit--global g)
    (texit--set i (texit$ K-FONT))
    (texit--scan-optional-equals)
    (setq name (texit--scan-file-name))
    (cond ((texit--scan-keyword "at") (setq size (texit--scan-dimen)))
          ((texit--scan-keyword "scaled") (setq size (- (texit--scan-int)))))
    (setq id (texit--load-font name size))
    (unless id (texit--error "Font %s not loadable: metric file not found" name))
    (setq texit--global g)
    (texit--set i (+ (texit$ K-FONT) (or id 0)))
    (texit--after-assignment)))
(texit--initially (texit--cs-index "nullfont") (texit$ K-FONT))

(defmacro texit--def-famfont (name off)
  `(texit-defq ,name font (prog1 (texit--eq FAM (+ ,off (logand 15 (texit--scan-int)))) (setq texit--vtype 'font))
     (let ((g texit--global) (n (logand 15 (texit--scan-int))))
       (texit--scan-optional-equals)
       (let ((f (texit--scan-font)))
         (setq texit--global g)
         (texit--set (+ (texit$ FAM) ,off n) f)
         (texit--after-assignment)))))
(texit--def-famfont "textfont" 0)
(texit--def-famfont "scriptfont" 16)
(texit--def-famfont "scriptscriptfont" 32)

(texit-defq "fontdimen" dim
  (let* ((n (texit--scan-int)) (f (texit--scan-font))) (setq texit--vtype 'dim) (texit--font-param f n))
  (let* ((n (texit--scan-int)) (font (aref texit--fonts (texit--scan-font))))
    (texit--scan-optional-equals)
    (let ((v (texit--scan-dimen)))
      (when (and (> n 0) (< n 60))
        (when (> n (length (aref font 9)))
          (aset font 9 (vconcat (aref font 9) (make-vector (- n (length (aref font 9))) 0))))
        (aset (aref font 9) (1- n) v)
        (aset font 12 nil)))
    (texit--after-assignment)))
(texit-defq "hyphenchar" int
  (prog1 (aref (aref texit--fonts (texit--scan-font)) 10) (setq texit--vtype 'int))
  (let ((font (aref texit--fonts (texit--scan-font))))
    (texit--scan-optional-equals) (aset font 10 (texit--scan-int)) (texit--after-assignment)))
(texit-defq "skewchar" int
  (prog1 (aref (aref texit--fonts (texit--scan-font)) 11) (setq texit--vtype 'int))
  (let ((font (aref texit--fonts (texit--scan-font))))
    (texit--scan-optional-equals) (aset font 11 (texit--scan-int)) (texit--after-assignment)))
(defmacro texit--def-fontchar (name slot)
  `(texit-defq ,name dim
     (let* ((f (aref texit--fonts (texit--scan-font))) (c (texit--scan-int)))
       (setq texit--vtype 'dim)
       (or (and (< c 256) (aref (aref f 2) c) (aref (aref f ,slot) c)) 0))))
(texit--def-fontchar "fontcharwd" 2)
(texit--def-fontchar "fontcharht" 3)
(texit--def-fontchar "fontchardp" 4)
(texit--def-fontchar "fontcharic" 5)
(dolist (n '("lpcode" "rpcode" "efcode" "tagcode" "knbscode" "stbscode" "shbscode" "knbccode" "knaccode"))
  (texit--add-prim n (lambda (_) (texit--scan-font) (texit--scan-int) (texit--scan-optional-equals) (texit--scan-int))
                   (lambda () (texit--scan-font) (texit--scan-int) (setq texit--vtype 'int) 0)))
(dolist (n '("pdffontexpand"))
  (texit--add-prim n (lambda (_) (texit--scan-font) (texit--scan-int) (texit--scan-int) (texit--scan-int)
                       (texit--scan-keyword "autoexpand"))))
(texit--add-prim "pdfglyphtounicode" (lambda (_) (texit--scan-text) (texit--scan-text)))
(texit--add-prim "pdfmapfile" (lambda (_) (texit--scan-text)))
(texit--add-prim "pdfmapline" (lambda (_) (texit--scan-text)))
(texit--add-prim "pdfnoligatures" (lambda (_) (texit--scan-font)))
(texit--add-prim "pdfinfo" (lambda (_) (texit--scan-text)))
(texit--add-prim "pdfcatalog" (lambda (_) (texit--scan-text)))
(texit--add-prim "pdfnames" (lambda (_) (texit--scan-text)))
(texit--add-prim "pdftrailer" (lambda (_) (texit--scan-text)))

;;;; Files and whatsits

(defvar texit--immediate nil)
(defvar texit--streams-out (make-vector 256 nil))

(texit-defp "immediate" (_)
  (let* ((tok (texit--get-x)) (m texit--m) (texit--immediate t))
    (cond ((< tok 0))
          ((>= m (texit$ CS)) (texit--execute tok m))
          (t (texit--unread tok)))))

(defun texit--write-out (n toks)
  "Write expanded TOKS to stream N."
  (let ((s (texit--toks-string (texit--expand-list toks)))
        (st (and (>= n 0) (< n 256) (aref texit--streams-out n))))
    (if st (puthash st (concat (gethash st texit--vfiles "") s "\n") texit--vfiles)
      (push s texit--messages))))

(texit-defp "write" (_)
  (let ((imm texit--immediate) (n (texit--scan-int)) (toks (texit--scan-text)))
    (if imm (texit--write-out n toks)
      (texit--tail-append (texit--whatsit 'write n toks)))))
(texit-defp "openout" (_)
  (let ((n (texit--scan-int)))
    (texit--scan-optional-equals)
    (let ((name (texit--scan-file-name)))
      (when (and (>= n 0) (< n 256))
        (aset texit--streams-out n name)
        (puthash name "" texit--vfiles)))))
(texit-defp "closeout" (_)
  (let ((n (texit--scan-int))) (when (and (>= n 0) (< n 256)) (aset texit--streams-out n nil))))
(texit-defp "special" (_)
  (texit--tail-append (texit--whatsit 'special (texit--toks-string (texit--scan-text t)))))

;;;;; pdfTeX

(defvar texit--pdf-objs (make-vector 64 nil) "Objects made by \\pdfobj, \\pdfxform, \\pdfximage.")
(defvar texit--pdf-nobjs 0)
(defvar texit--pdf-last-obj 0)
(defvar texit--pdf-last-xform 0)
(defvar texit--pdf-last-ximage 0)
(defvar texit--last-pos '(0 . 0))

(defun texit--new-obj (v)
  (setq texit--pdf-nobjs (1+ texit--pdf-nobjs))
  (setq texit--pdf-objs (texit--grow texit--pdf-objs texit--pdf-nobjs))
  (aset texit--pdf-objs texit--pdf-nobjs v)
  texit--pdf-nobjs)

(texit-defp "pdfliteral" (_)
  (let ((kind (cond ((texit--scan-keyword "direct") 'direct) ((texit--scan-keyword "page") 'page) (t 'origin))))
    (texit--scan-keyword "shipout")
    (texit--tail-append (texit--whatsit 'literal (texit--toks-string (texit--scan-text t)) kind))))
(texit-defp "pdfsave" (_) (texit--tail-append (texit--whatsit 'literal "q" 'origin)))
(texit-defp "pdfrestore" (_) (texit--tail-append (texit--whatsit 'literal "Q" 'origin)))
(texit-defp "pdfsetmatrix" (_)
  (texit--tail-append (texit--whatsit 'literal (concat (texit--toks-string (texit--scan-text t)) " 0 0 cm") 'origin)))
(texit-defp "pdfcolorstack" (_)
  (let* ((n (texit--scan-int))
         (op (cond ((texit--scan-keyword "set") 'set) ((texit--scan-keyword "push") 'push)
                   ((texit--scan-keyword "pop") 'pop) (t (texit--scan-keyword "current") 'current)))
         (s (and (memq op '(set push)) (texit--toks-string (texit--scan-text t)))))
    (texit--tail-append (texit--whatsit 'color op s n))))
(texit-defx "pdfcolorstackinit" (_)
  (texit--scan-keyword "page") (texit--scan-keyword "direct") (texit--scan-text t)
  (setq texit--toks (texit--str-toks "1" texit--toks)))
(texit-defp "pdfobj" (_)
  (if (texit--scan-keyword "reserveobjnum")
      (setq texit--pdf-last-obj (texit--new-obj (list 'obj nil nil)))
    (let ((num (and (texit--scan-keyword "useobjnum") (texit--scan-int)))
          (stream (texit--scan-keyword "stream")) attr)
      (when (and stream (texit--scan-keyword "attr"))
        (setq attr (texit--toks-string (texit--scan-text t))))
      (texit--scan-keyword "file")
      (let ((v (list 'obj (texit--toks-string (texit--scan-text t)) (and stream (or attr "")))))
        (if num (aset texit--pdf-objs num v)
          (setq texit--pdf-last-obj (texit--new-obj v)))))))
(texit-defp "pdfrefobj" (_) (texit--scan-int))
(texit-defq "pdflastobj" int texit--pdf-last-obj)
(texit-defq "pdflastxform" int texit--pdf-last-xform)
(texit-defq "pdflastximage" int texit--pdf-last-ximage)
(texit-defq "pdflastximagepages" int 1)
(texit-defq "pdflastxpos" int (car texit--last-pos))
(texit-defq "pdflastypos" int (cdr texit--last-pos))
(texit-defq "pdflastannot" int 0)
(texit-defq "pdflastlink" int 0)
(texit-defp "pdfsavepos" (_) (texit--tail-append (texit--whatsit 'savepos)))
(texit-defp "pdfxform" (_)
  (let (attr res)
    (when (texit--scan-keyword "attr") (setq attr (texit--toks-string (texit--scan-text t))))
    (when (texit--scan-keyword "resources") (setq res (texit--toks-string (texit--scan-text t))))
    (let* ((i (+ (texit$ BOX) (texit--scan-reg))) (b (aref texit--eqtb i)))
      (texit--rawset i nil)
      (setq texit--pdf-last-xform (texit--new-obj (list 'xform b attr res))))))
(texit-defp "pdfrefxform" (_)
  (let* ((n (texit--scan-int)) (o (and (<= n texit--pdf-nobjs) (aref texit--pdf-objs n))) (b (nth 1 o)))
    (when (and (eq (car o) 'xform) b)
      (texit--tail-append (texit--whatsit 'xform n (list (aref b 1) (aref b 2) (aref b 3)))))))
(declare-function texit--image-size "texit-out")
(texit-defp "pdfximage" (_)
  (let (w h d page)
    (while (cond ((texit--scan-keyword "width") (setq w (texit--scan-dimen)) t)
                 ((texit--scan-keyword "height") (setq h (texit--scan-dimen)) t)
                 ((texit--scan-keyword "depth") (setq d (texit--scan-dimen)) t)))
    (when (texit--scan-keyword "attr") (texit--scan-text t))
    (while (cond ((texit--scan-keyword "named") (texit--scan-text t) t)
                 ((texit--scan-keyword "page") (setq page (texit--scan-int)) t)
                 ((texit--scan-keyword "colorspace") (texit--scan-int) t)
                 ((texit--scan-keyword "mediabox")) ((texit--scan-keyword "cropbox"))
                 ((texit--scan-keyword "bleedbox")) ((texit--scan-keyword "trimbox"))
                 ((texit--scan-keyword "artbox"))))
    (let* ((name (texit--plain-string (texit--scan-text t)))
           (path (texit--find-file name '("" ".png" ".jpg" ".pdf")))
           (size (if path (texit--image-size path) '(100.0 . 100.0)))
           (nw (round (* 65536 (car size)))) (nh (round (* 65536 (cdr size)))))
      (cond ((and w h)) (w (setq h (round (/ (* (float w) nh) nw))))
            (h (setq w (round (/ (* (float h) nw) nh)))) (t (setq w nw h nh)))
      (setq texit--pdf-last-ximage
            (texit--new-obj (list 'image path w h (or d 0) (or page 1)))))))
(texit-defp "pdfrefximage" (_)
  (let* ((n (texit--scan-int)) (o (and (<= n texit--pdf-nobjs) (aref texit--pdf-objs n))))
    (when (eq (car o) 'image)
      (texit--tail-append (texit--whatsit 'image (nth 1 o) (list (nth 2 o) (nth 3 o) (nth 4 o)) (nth 5 o))))))

(defun texit--scan-action ()
  "Scan a pdfTeX action or destination; return its description string."
  (while (or (texit--scan-keyword "user") (texit--scan-keyword "goto") (texit--scan-keyword "thread")))
  (cond ((texit--scan-keyword "name") (concat "#" (texit--toks-string (texit--scan-text t))))
        ((texit--scan-keyword "num") (format "#%d" (texit--scan-int)))
        ((texit--scan-keyword "file") (texit--toks-string (texit--scan-text t)))
        ((texit--scan-keyword "page") (texit--scan-int) (texit--scan-text t) "")
        (t (let ((s (texit--toks-string (texit--scan-text t))))
             (if (string-match "/URI *(\\(.*?\\))" s) (match-string 1 s) s)))))
(defun texit--skip-rule-attr ()
  (while (cond ((texit--scan-keyword "width") (texit--scan-dimen) t)
               ((texit--scan-keyword "height") (texit--scan-dimen) t)
               ((texit--scan-keyword "depth") (texit--scan-dimen) t)))
  (when (texit--scan-keyword "attr") (texit--scan-text t)))
(texit-defp "pdfstartlink" (_)
  (texit--skip-rule-attr)
  (texit--tail-append (texit--whatsit 'link (texit--scan-action))))
(texit-defp "pdfendlink" (_) (texit--tail-append (texit--whatsit 'endlink)))
(texit-defp "pdfannot" (_) (texit--skip-rule-attr) (texit--scan-text t))
(texit-defp "pdfoutline" (_)
  (when (texit--scan-keyword "attr") (texit--scan-text t))
  (let ((a (texit--scan-action)) (n (if (texit--scan-keyword "count") (texit--scan-int) 0)))
    (texit--tail-append (texit--whatsit 'outline a n (texit--toks-string (texit--scan-text t))))))
(texit-defp "pdfdest" (_)
  (let ((a (texit--scan-action)))
    (cond ((texit--scan-keyword "xyz") (when (texit--scan-keyword "zoom") (texit--scan-int)))
          ((texit--scan-keyword "fitbh")) ((texit--scan-keyword "fitbv")) ((texit--scan-keyword "fitb"))
          ((texit--scan-keyword "fith")) ((texit--scan-keyword "fitv"))
          ((texit--scan-keyword "fitr") (texit--skip-rule-attr)) ((texit--scan-keyword "fit")))
    (texit--tail-append (texit--whatsit 'dest a))))

(defun texit--ship (box)
  "Add BOX as a finished page."
  (when box
    (setq texit--page-count (1+ texit--page-count))
    (push box texit--pages)))
(texit-defp "shipout" (_) (texit--scan-box #'texit--ship))
(texit-defp "end" (tok)
  (if (and (= texit--mode (texit$ HMODE)) (not texit--inner))
      (progn (texit--unread tok) (texit--unread (texit--cs* "par")))
    (setq texit--stop 'end)))
(texit-defp "dump" (_) (setq texit--stop 'end))

;;;; The main loop

(declare-function texit--math-shift "texit-math")
(declare-function texit--math-token "texit-math")
(declare-function texit--align-tab "texit-align")

(defun texit--main-loop ()
  "Execute tokens until `texit--stop' becomes non-nil or input ends."
  (let ((tok nil) (m 0) (have nil))
    (while (not texit--stop)
      ;; Between paragraphs, once the macro that ended the last one is done.
      (when texit--at-boundary
        (cond ((not (and texit--checkpoint-function (eq texit--mode (texit$ VMODE)) (null texit--nest) texit--src-main))
               (setq texit--at-boundary nil))
              ((and (not have) (null texit--toks) (eq texit--cur-level 0) (null texit--cond-stack))
               (setq texit--at-boundary nil)
               (funcall texit--checkpoint-function))))
      (cond (have (setq have nil))
            ((not texit--stop) (setq tok (texit--get-x))))
      (setq m texit--m)
      (cond
       ((and texit--stop (not have) (eq texit--stop 'checkpoint)))
       ((< tok 0) (setq texit--stop 'eof))
       ((< m (texit$ CS))
        (if (= texit--mode (texit$ MMODE)) (texit--math-token tok m)
          (let ((cat (ash m -21)))
            (cond
             ((or (= cat 11) (= cat 12))
              (if (= texit--mode (texit$ HMODE))
                  (setq tok (texit--hmode-run (logand m (texit$ CHMASK))) have t)
                (texit--unread tok) (texit--new-graf t)))
             ((= cat 10)
              (when (= texit--mode (texit$ HMODE))
                (texit--tail-append
                 (texit--space-glue (aref texit--fonts (texit--eq CURFONT)) texit--space-factor))))
             ((= cat 1) (texit--begin-group 'simple))
             ((= cat 2) (texit--right-brace))
             ((= cat 3) (texit--hcmd tok (texit--math-shift tok)))
             ((= cat 4) (texit--align-tab tok))
             ((= cat 6) (texit--error "You can't use a macro parameter character here"))
             (t (texit--error "Missing $ inserted")
                (texit--unread tok)
                (texit--unread (texit--tok 3 ?$)))))))
       (t (texit--execute tok m))))))

(defun texit--right-brace ()
  "Handle an unmatched right brace."
  (cond
   ((eq texit--group-type 'simple) (texit--end-group))
   (texit--group-closer (funcall texit--group-closer))
   ((eq texit--group-type 'semi) (texit--error "Extra }, or forgotten \\endgroup"))
   (t (texit--error "Too many }'s"))))

(texit-defp "texit@endrun" (_) (setq texit--stop 'run))

(defun texit--run-toks (toks mode &optional grouped)
  "Typeset TOKS to completion in internal MODE and return the list of nodes.
GROUPED non-nil encloses them in a group."
  (let ((saved texit--toks) (stop texit--stop) (level (+ texit--cur-level (if grouped 1 0)))
        (boundary texit--at-boundary) (beg texit--src-beg)
        (cond-stack texit--cond-stack))
    (setq texit--stop nil texit--toks (append toks (list (texit--cs* "texit@endrun"))))
    (texit--push-nest mode t)
    (let ((depth (length texit--nest)))
      (when grouped (texit--begin-group 'run))
      (when (= mode (texit$ VMODE)) (when grouped (texit--normal-paragraph)))
      (texit--main-loop)
      (texit--close-groups level)
      (while (> (length texit--nest) depth)
        (if (and (= texit--mode (texit$ HMODE)) (not texit--inner)) (texit--end-graf)
          (let ((l (texit--pop-nest))) (setq texit--list (append (reverse l) texit--list)))))
      (when grouped (texit--end-group)))
    (setq texit--toks saved texit--stop stop texit--at-boundary boundary texit--src-beg beg
          texit--cond-stack cond-stack)
    (texit--pop-nest)))

(defun texit--close-groups (level)
  "Close groups that were left open above LEVEL."
  (let ((guard 0))
    (while (and (> texit--cur-level level) (< guard 1000))
      (setq guard (1+ guard))
      (texit--error "Missing } or \\endgroup inserted")
      (let ((lv texit--cur-level))
        (if texit--group-closer (funcall texit--group-closer) (texit--end-group))
        ;; Tokens inserted by closers must run too.
        (when (and texit--toks (not (eq texit--stop 'eof)))
          (ignore lv))))))

(provide 'texit-build)
;;; texit-build.el ends here
