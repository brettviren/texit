;;; texit-page.el --- Page building -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; TeX builds pages while it typesets.  Here the main vertical list is
;; completed first and cut into pages afterwards, which lets an edited
;; document reuse all of the list that did not change.  The rules for breaks,
;; footnotes and floats follow TeX's page builder and LaTeX's output routine.
;;
;; Commands that LaTeX runs in the output routine travel in the list as
;; whatsits:
;;
;;   page TOKS                run TOKS when the page is made (page styles...)
;;   clearpage                end the page and flush floats
;;   float TYPE PLACEMENT BOX
;;   head HEAD FOOT / endhead rows repeated at page breaks (longtable)
;;   columns N NODES          balanced columns (multicols)
;;   label ENTRY, tocpage ENTRY  store the page number in ENTRY

;;; Code:

(require 'texit-latex)

(defmacro texit--dimcs (name)
  "Current value of the register called NAME."
  `(texit--dimreg ,name))

(defun texit--macro-number (name default)
  "Value of macro NAME as a number."
  (let ((s (texit--macro-string name))) (if s (string-to-number s) default)))

(defun texit--glue-reg (name)
  "Glue in register NAME."
  (let* ((m (aref texit--eqtb (texit--cs-index name))) (v (and (integerp m) (texit--internal m))))
    (cond ((vectorp v) v) ((integerp v) (vector v 0 0 0 0)) (t texit--zero-glue))))

(defun texit--expand-string (cs)
  "Full expansion of control sequence CS as a string."
  (string-trim (texit--plain-string (texit--expand-list (list (texit--cs cs))))))

(defun texit--exec-toks (toks)
  "Execute TOKS for their effect on the state."
  (when toks (texit--run-toks toks (texit$ VMODE))))

(defun texit--box-height (b) (+ (aref b 2) (aref b 3)))

;; State of the page builder, bound in `texit--build-pages'.
(defvar texit--pb-rest nil "Nodes not yet put on a page.")
(defvar texit--pb-deferred nil "Floats waiting for a page: list of whatsits in order.")
(defvar texit--pb-held nil "Footnote material held over to the next page.")
(defvar texit--pb-colors nil "Color stack at the top of the next page, innermost first.")
(defvar texit--pb-head nil "Longtable head and foot in effect: (HEAD . FOOT).")
(defvar texit--pb-span nil "Boxes that span all columns at the top of the page.")
(defvar texit--pb-queue nil "Page commands to run when the current page is finished.")

(defun texit--float-ok-p (f letter)
  "Non-nil if placement of float F allows LETTER."
  (let ((p (aref f 3))) (or (string-search letter p) (and (equal letter "t") (equal (replace-regexp-in-string "!" "" p) "h")))))

(defun texit--build-column (height)
  "Fill one column of HEIGHT from `texit--pb-rest'.
Return (BODY-NODES . EMPTY) where EMPTY is non-nil if there is nothing in it."
  (let* ((maxdepth (texit-p "maxdepth")) (topskip (texit-p "topskip"))
         (footskip (texit--eq SKIP (texit--footins))) (floatsep (texit--glue-reg "floatsep"))
         (textfloatsep (texit--glue-reg "textfloatsep")) (intextsep (texit--glue-reg "intextsep"))
         (goal height) (h 0) (d 0) (st 0) (sti nil) (sh 0) (page nil) (boxes nil) (prev nil)
         (notes texit--pb-held) (top nil) (bot nil) (ntop 0) (nbot 0) (inspen 0)
         (least 100000001) (best nil) (done nil) (forced nil) (fp nil))
    (setq texit--pb-held nil)
    (cl-labels
        ((add-size (n)
           (let ((ty (aref n 0)))
             (cond ((<= ty 2) (setq h (+ h d (aref n 2)) d (aref n 3)))
                   ((= ty 10) (let ((g (aref n 1)))
                                (if (= 0 (aref g 2)) (setq st (+ st (aref g 1))) (setq sti t))
                                (setq sh (+ sh (aref g 3)) h (+ h d (aref g 0)) d 0)))
                   ((= ty 11) (setq h (+ h d (aref n 1)) d 0))))
           (when (> d maxdepth) (setq h (+ h (- d maxdepth)) d maxdepth)))
         (begin-notes ()
           (setq goal (- goal (aref footskip 0)) st (+ st (aref footskip 1)) sh (+ sh (aref footskip 3))))
         (reserve (f first) (setq goal (- goal (texit--box-height (aref f 4)) (aref (if first textfloatsep floatsep) 0))))
         (size-ok (f n max frac)
           (or (string-search "!" (aref f 3))
               (and (< n max) (<= (cl-reduce #'+ (mapcar (lambda (x) (texit--box-height (aref x 4))) (cons f (if (eq frac 'bot) bot top))))
                                  (* height (texit--macro-number (if (eq frac 'bot) "bottomfraction" "topfraction") .7))))))
         (place (f)
           (setcar (aref f 5) "")
           (let* ((fh (texit--box-height (aref f 4))) (ty (aref f 2))
                  (blocked (cl-find ty texit--pb-deferred :key (lambda (x) (aref x 2)) :test #'equal)))
             (cond
              ((equal ty "texit@span") (push (aref f 4) texit--pb-span)
               (setq goal (- goal fh) height (- height fh)))
              ((and (not blocked) (texit--float-ok-p f "h") (<= (+ h d fh (aref intextsep 0)) goal) (or boxes (not top)))
               (setcar (aref f 5) "h")
               (when (and boxes prev) (try-break 0 nil))
               (dolist (n (list (texit--glue-node intextsep) (aref f 4) (texit--penalty-node 0) (texit--glue-node intextsep)))
                 (unless (and (not boxes) (= (aref n 0) 10))
                   (when (and (= (aref n 0) 1) (not boxes)) (first-box n))
                   (add-size n) (push n page)))
               (setq prev 10))
              ((and (not blocked) (texit--float-ok-p f "t")
                    (size-ok f ntop (texit--counter "topnumber") 'top)
                    (<= (+ h d fh (aref (if top floatsep textfloatsep) 0)) goal))
               (reserve f (null top)) (setq top (append top (list f)) ntop (1+ ntop)))
              ((and (not blocked) (texit--float-ok-p f "b")
                    (size-ok f nbot (texit--counter "bottomnumber") 'bot)
                    (<= (+ h d fh (aref (if bot floatsep textfloatsep) 0)) goal))
               (reserve f (null bot)) (setq bot (append bot (list f)) nbot (1+ nbot)))
              (t (setq texit--pb-deferred (append texit--pb-deferred (list f)))))))
         (first-box (n)
           (setq boxes t)
           (let ((g (texit--glue-node (texit--with topskip 0 (max 0 (- (aref topskip 0) (aref n 2)))))))
             (push g page) (add-size g)
             (when texit--pb-head
               (dolist (r (car texit--pb-head)) (push r page) (add-size r))
               (dolist (r (cdr texit--pb-head)) (setq goal (- goal (texit--box-height r)))))))
         (try-break (p rest)
           (let* ((b (cond ((< h goal) (if sti 0 (texit--badness (- goal h) st)))
                           ((> (- h goal) sh) 100000000) (t (texit--badness (- h goal) sh))))
                  (c (cond ((>= b 100000000) b) ((<= p -10000) p) ((< b 10000) (+ b p inspen)) (t 100000))))
             (when (and (>= inspen 10000) (> p -10000)) (setq c 100000000))
             (when (<= c least)
               (setq least c best (list page rest notes texit--pb-held)))
             (when (or (>= c 100000000) (<= p -10000)) (setq done t forced (<= p -10000))))))
      ;; Floats from earlier pages: a page of floats, or some at the top.
      (when texit--pb-deferred
        (let ((sum 0) take (min (* height (texit--macro-number "floatpagefraction" .5))))
          (dolist (f texit--pb-deferred)
            (let ((fh (texit--box-height (aref f 4))))
              (when (and (string-match-p "[p!]" (aref f 3)) (<= (+ sum fh) height))
                (setq sum (+ sum fh (aref (texit--glue-reg "@fpsep") 0))) (push f take))))
          (if (and take (>= sum min)) (setq fp (nreverse take))
            (dolist (f texit--pb-deferred)
              (when (and (texit--float-ok-p f "t") (size-ok f ntop (texit--counter "topnumber") 'top))
                (reserve f (null top)) (setq ntop (1+ ntop) top (append top (list f)) texit--pb-deferred (remq f texit--pb-deferred)))))))
      (if fp
          (progn
            (setq texit--pb-deferred (cl-set-difference texit--pb-deferred fp) texit--pb-held notes)
            (setq texit--pb-deferred (sort texit--pb-deferred (lambda (a b) (< (aref a 6) (aref b 6)))))
            (list (append (list (texit--glue-node (texit--glue-reg "@fptop")))
                          (cdr (cl-loop for f in fp append (list (texit--glue-node (texit--glue-reg "@fpsep")) (aref f 4))))
                          (list (texit--glue-node (texit--glue-reg "@fpbot"))))))
        (when notes (begin-notes) (dolist (n notes) (setq goal (- goal (aref n 2)))))
        (while (not done)
          (let ((n (car texit--pb-rest)))
            (cond
             ((and best (> (- h goal) sh)) (setq done t)) ; the last line did not fit
             ((null texit--pb-rest) (setq best (list page nil notes nil) done t))
             ((integerp n) (pop texit--pb-rest))
             (t
              (let ((ty (aref n 0)) (skip nil))
                (cond
                 ((<= ty 2) (unless boxes (first-box n)))
                 ((= ty 10) (cond ((not boxes) (setq skip t)) ((and prev (< prev 9)) (try-break 0 texit--pb-rest))))
                 ((= ty 11) (cond ((not boxes) (setq skip t))
                                  ((let ((x (cadr texit--pb-rest))) (and (vectorp x) (= (aref x 0) 10))) (try-break 0 texit--pb-rest))))
                 ((= ty 12) (cond ((not boxes) (setq skip t)) ((< (aref n 1) 10000) (try-break (aref n 1) (cdr texit--pb-rest)))))
                 ((= ty 3)
                  (when (= (aref n 1) (texit--footins))
                    (unless notes (begin-notes))
                    (let ((ih (aref n 2)))
                      (cond
                       ;; Only one note may be split on a page: \floatingpenalty.
                       (texit--pb-held (setq texit--pb-held (append texit--pb-held (list n)) inspen (+ inspen 20000)))
                       ((<= ih (- (+ goal sh) h d)) (setq goal (- goal ih) notes (append notes (list n))))
                       (t
                        ;; Split the note between this page and the next.
                        (let* ((r (texit--vert-break (aref n 3) (- goal h d) (aref n 4))) (size texit--vb-size)
                               (rest (texit--prune-page-top (cdr r) (texit--spec (texit--dimreg "footnotesep")))))
                          (setq inspen (+ inspen texit--vb-penalty) goal (- goal size))
                          (when (car r) (setq notes (append notes (list (vector 3 (aref n 1) size (car r) (aref n 4))))))
                          (when rest
                            (let ((b (texit--vpack rest))) (setq texit--pb-held (list (vector 3 (aref n 1) (texit--box-height b) rest (aref n 4))))))))))
                    (setq skip t)))
                 ((= ty 8)
                  (pcase (aref n 1)
                    ('float (setq skip t) (place n))
                    ('mpar (unless boxes (first-box [2 0 0 0])))
                    ('clearpage
                     (pop texit--pb-rest)
                     (setq skip 'done)
                     (cond ((or boxes top bot notes)
                            (push (texit--glue-node [0 65536 1 0 0]) page)
                            (setq best (list page (if (or texit--pb-deferred texit--pb-held) (cons n texit--pb-rest) texit--pb-rest) notes texit--pb-held) done t))
                           (texit--pb-deferred
                            ;; Force the rest out, whatever its placement says.
                            (setq texit--pb-deferred (mapcar (lambda (f) (texit--with f 3 "!p")) texit--pb-deferred))
                            (push n texit--pb-rest)
                            (let ((sum 0) take)
                              (dolist (f texit--pb-deferred)
                                (let ((fh (texit--box-height (aref f 4))))
                                  (when (or (null take) (<= (+ sum fh) height)) (setq sum (+ sum fh (aref (texit--glue-reg "@fpsep") 0))) (push f take))))
                              (setq take (nreverse take) texit--pb-deferred (cl-set-difference texit--pb-deferred take))
                              (setq best (list (reverse (append (list (texit--glue-node (texit--glue-reg "@fptop")))
                                                                (cdr (cl-loop for f in take append (list (texit--glue-node (texit--glue-reg "@fpsep")) (aref f 4))))
                                                                (list (texit--glue-node (texit--glue-reg "@fpbot"))))) texit--pb-rest nil nil)
                                    boxes t done t)))))
                    ('cleardouble
                     ;; At the top of an even page: leave it empty.
                     (setq skip t)
                     (when (and (not (or boxes top bot page)) (cl-evenp (texit--counter "page")))
                       (setq skip 'done)
                       (pop texit--pb-rest)
                       (setq texit--pb-rest (cons (texit--hpack nil) (cons (texit--whatsit 'clearpage) texit--pb-rest)))))
                    ('page (if (or boxes top bot page) nil
                             (let ((cols (texit--columns)))
                               (texit--exec-toks (aref n 2)) (setq skip t)
                               (unless (= cols (texit--columns)) (pop texit--pb-rest) (throw 'texit-relayout t)))))
                    ('head (setq texit--pb-head (cons (aref n 2) (aref n 3)))
                           (dolist (r (aref n 3)) (setq goal (- goal (texit--box-height r)))))
                    ('endhead (dolist (r (cdr texit--pb-head)) (setq goal (+ goal (texit--box-height r)))) (setq texit--pb-head nil))
                    ('columns (setq skip 'done)
                              (pop texit--pb-rest)
                              (setq texit--pb-rest (append (texit--balance n (- goal h d) height) texit--pb-rest))))))
                (cond (done) ((eq skip 'done)) (skip (pop texit--pb-rest))
                      (t (add-size n) (push n page) (setq prev ty) (pop texit--pb-rest))))))))
        (let* ((pg (nth 0 best)) (r (nth 1 best)) (notes (nth 2 best)))
          (when (and (null pg) (null r) (not forced)) (setq r nil))
          ;; Nothing fits: take one item, or we never finish.
          (when (and (null (cl-find-if (lambda (n) (and (vectorp n) (<= (aref n 0) 2))) pg)) r (not (nth 0 best)) (not top))
            (let (x) (while (and r (progn (setq x (pop r)) (push x pg) (not (and (vectorp x) (<= (aref x 0) 2))))))))
          (setq texit--pb-rest r texit--pb-held (nth 3 best))
          (when (and texit--pb-head r) (setq pg (append (reverse (cdr texit--pb-head)) pg)))
          (cons (append
                 (cl-loop for (f . more) on top append (list (aref f 4) (texit--glue-node (if more floatsep textfloatsep))))
                 (reverse pg)
                 (when notes
                   (append (list (texit--glue-node footskip)) (texit--footnote-rule) (cl-loop for n in notes append (aref n 3))))
                 (cl-loop for f in bot for i from 0 append (list (texit--glue-node (if (= i 0) textfloatsep floatsep)) (aref f 4))))
                (not (or boxes top bot notes))))))))

(defun texit--footins () (texit--val (or (aref texit--eqtb (texit--cs-index "footins")) 0)))
(defun texit--counter (n) (let ((m (aref texit--eqtb (texit--cs-index (concat "c@" n))))) (if m (texit--internal m) 0)))
(defun texit--columns () (max 1 (truncate (texit--macro-number "texit@columns" 1))))
(defvar texit--footrule-cache nil)
(defun texit--footnote-rule ()
  "Nodes made by \\footnoterule."
  (or texit--footrule-cache
      (setq texit--footrule-cache (texit--run-toks (list (texit--cs "normalcolor") (texit--cs "footnoterule")) (texit$ VMODE) t))))

(defun texit--balance (n room height)
  "Set the `columns' whatsit N where ROOM is left on a page of HEIGHT.
Return nodes for the vertical list."
  (let* ((k (aref n 2)) (nodes (aref n 3)) (sep (aref n 4)) (width (aref n 5)) (rule (aref n 6))
         (all (texit--vpack nodes)) (total (texit--box-height all)) (topskip (texit-p "topskip")) (h (max (/ total k) (aref topskip 0))) cols rest)
    (when (< room (* 3 (aref (texit-p "baselineskip") 0))) (setq room height))
    (cl-flet ((cut (h) (let ((l nodes) r)
                         (dotimes (_ k)
                           (setq l (texit--prune-page-top l topskip))
                           (let ((b (texit--vert-break l h (texit-p "maxdepth"))))
                             (push (car b) r) (setq l (cdr b))))
                         (while (and l (not (and (vectorp (car l)) (<= (aref (car l) 0) 2)))) (pop l))
                         (cons (nreverse r) l))))
      (let ((c (cut h)))
        (while (and (cdr c) (< h room)) (setq h (+ h 65536) c (cut h)))
        (when (> h room) (setq h room c (cut h)))
        (setq cols (car c) rest (cdr c))
        (when (and rest (equal rest nodes)) (setq rest nil))
        ;; The search for a height went in steps: keep only what the columns need.
        (setq h (cl-loop for c in cols maximize (aref (texit--vpack c) 2)))))
    (append
     (list (texit--hpack
            (cdr (cl-loop for c in cols append
                          (list (if (> rule 0) (texit--hpack (list (texit--kern-node (/ (- sep rule) 2)) (vector (texit$ N-RULE) rule h 0) (texit--kern-node (/ (- sep rule) 2))))
                                  (texit--kern-node sep))
                                (let ((b (texit--vpack (append c (list (texit--glue-node [0 7 1 0 0]))) h nil 0))) (aset b 1 width) b))))))
     (when rest (list (texit--penalty-node -10000) (let ((m (copy-sequence n))) (aset m 3 rest) m))))))

(defun texit--colors-at-end (nodes stack)
  "Color stack after NODES when it is STACK before."
  (dolist (n nodes)
    (when (and (vectorp n) (= (aref n 0) 8) (eq (aref n 1) 'color))
      (pcase (aref n 2)
        ('push (push n stack)) ('pop (pop stack)) (_ nil))))
  stack)

(defun texit--walk-labels (box page)
  "Store PAGE in the label and contents entries inside BOX."
  (dolist (n (aref box 5))
    (when (vectorp n)
      (let ((ty (aref n 0)))
        (cond ((<= ty 1) (texit--walk-labels n page))
              ((= ty 8) (pcase (aref n 1)
                          ('label (setf (nth 1 (aref n 2)) page))
                          ('tocpage (setf (nth 3 (aref n 2)) page)))))))))

(defun texit--shift-box (box dx)
  "BOX moved DX to the right inside a vertical list."
  (texit--with box 4 (+ dx (aref box 4))))

(defvar texit--topmark nil)

(defun texit--finish-page (body queue)
  "Assemble a page around BODY, a box.  Run the commands in QUEUE first."
  (dolist (q queue) (texit--exec-toks q))
  (let* ((one 4736286) (texit--epoch texit--epoch) (page (texit--counter "page")) (odd (cl-oddp page)) (two (eq (aref texit--eqtb (texit--cs-index "if@twoside")) (texit--iftrue)))
         (x (+ one (texit-p "hoffset") (texit--dimcs (if (and two (not odd)) "evensidemargin" "oddsidemargin"))))
         (y (+ one (texit-p "voffset") (texit--dimcs "topmargin"))) (hh (texit--dimcs "headheight")) (hs (texit--dimcs "headsep"))
         (fs (texit--dimcs "footskip")) (pw (texit--dimcs "paperwidth")) (ph (texit--dimcs "paperheight"))
         (hf (texit--run-toks (append (texit--tokenize-at (if (and two (not odd)) "\\texit@headfoot\\@evenhead\\@evenfoot" "\\texit@headfoot\\@oddhead\\@oddfoot"))) (texit$ VMODE) t))
         (boxes (cl-remove-if-not (lambda (n) (and (vectorp n) (<= (aref n 0) 1))) hf)) (head (nth 0 boxes)) (foot (nth 1 boxes))
         (num (texit--expand-string "thepage")) (th (aref body 2)))
    (let ((pg (texit--vpack
               (append (list (texit--kern-node (- (+ y hh) (if head (aref head 2) 0))))
                       (list (if head (texit--shift-box (texit--with head 3 0) x) (vector (texit$ N-RULE) 0 0 0)))
                       (list (texit--kern-node hs) (texit--shift-box (texit--with body 3 0) x))
                       (when foot (list (texit--kern-node (- fs (aref foot 2))) (texit--shift-box foot x)))))))
      (ignore th)
      (aset pg 1 pw) (aset pg 2 ph) (aset pg 3 0)
      (texit--walk-labels body num)
      (setq texit--page-count (1+ texit--page-count))
      (push (list 'page pg num x y) texit--pages)
      (texit--gset (texit--val (or (aref texit--eqtb (texit--cs-index "c@page")) 0)) (1+ page)))
    ;; \c@page is a count register: its slot is COUNT + number.
    ))

(defun texit--iftrue () (gethash "iftrue" texit--prim-ids))

(defun texit--set-marks (nodes)
  "Update the page marks for a page consisting of NODES."
  (let ((bot (cdr (assoc "botmark" texit--marks))) first last)
    (cl-labels ((scan (l) (dolist (n l) (when (and (vectorp n) (= (aref n 0) 4) (eq 0 (aref n 1))) (unless first (setq first n)) (setq last n)))))
      (scan nodes))
    (setq texit--marks (list (cons "topmark" bot) (cons "firstmark" (if first (aref first 2) bot)) (cons "botmark" (if last (aref last 2) bot))))))

(defun texit--build-pages (nodes)
  "Cut the vertical list NODES into pages and push them on `texit--pages'."
  (let ((texit--pb-rest nodes) (texit--pb-deferred nil) (texit--pb-held nil) (texit--pb-colors nil) (texit--pb-head nil)
        (texit--footrule-cache nil) (texit--marks nil) (fn 0) (guard 0))
    ;; Number the floats so that their order can be restored.
    (setq texit--pb-rest (mapcar (lambda (n) (if (and (vectorp n) (= (aref n 0) 8) (eq (aref n 1) 'float)) (vconcat n (list (setq fn (1+ fn)))) n)) nodes))
    (while (and (or texit--pb-rest texit--pb-deferred texit--pb-held) (< guard 20000))
      (setq guard (1+ guard))
      (unless texit--pb-rest (setq texit--pb-rest (list (texit--whatsit 'clearpage))))
      (catch 'texit-relayout
        (let* ((texit--pb-span nil) (n (texit--columns)) (height (texit--dimcs "textheight")) (extra (texit--macro-number "texit@extraheight" 0)) (cw (texit--dimcs "columnwidth")) (sep (texit--dimcs "columnsep"))
               flush cols (empty t) (all nil))
          (setq height (+ height (round (* 65536 extra))))
          (when (<= height 0) (setq height (* 65536 600)))
          (dotimes (i n)
            (when (or (= i 0) texit--pb-rest texit--pb-deferred texit--pb-held)
              (let* ((h (- height (if (= i 0) 0 (cl-reduce #'+ (mapcar #'texit--box-height texit--pb-span))))) (r (texit--build-column h)))
                (setq h (- height (cl-reduce #'+ (mapcar #'texit--box-height texit--pb-span))))
                (unless (cdr r) (setq empty nil))
                (setq all (append all (car r)))
                (push (cons h (car r)) cols))))
          ;; Page commands at the top of the page have now been run.
          (setq flush (eq (aref texit--eqtb (texit--cs-index "texit@flush")) (texit--iftrue)))
          (unless empty
            (let* ((colors (reverse texit--pb-colors))
                   (boxes (mapcar (lambda (c)
                                    (let* ((l (append colors (texit--place-marginpars (cdr c)))) (nat (texit--vpack l nil nil (texit-p "maxdepth"))))
                                      (setq l (append l (list (texit--glue-node (vector (- (aref nat 3)) 0 0 0 0))) (unless flush (list (texit--glue-node [0 7 1 0 0])))))
                                      (texit--vpack l (car c))))
                                  (nreverse cols)))
                   (body (if (and (= n 1) (null texit--pb-span)) (car boxes)
                           (let ((row (texit--hpack (cl-loop for b in boxes for i from 0 append
                                                             (append (when (> i 0) (texit--column-gap sep (aref b 2)))
                                                                     (list (texit--with b 1 cw)))))))
                             (texit--vpack (append (nreverse texit--pb-span) (list row)))))) queue)
              (setq texit--pb-colors (texit--colors-at-end all texit--pb-colors))
              (dolist (x all) (when (and (vectorp x) (= (aref x 0) 8) (eq (aref x 1) 'page)) (push (aref x 2) queue)))
              (texit--set-marks all)
              (texit--finish-page body (nreverse queue)))))))))

(defun texit--place-marginpars (nodes)
  "Replace the `mpar' whatsits in the column NODES by boxes in the margin.
As in LaTeX, a note is level with its line unless the one before is in the way."
  (if (not (cl-find-if (lambda (n) (and (vectorp n) (= (aref n 0) 8) (eq (aref n 1) 'mpar))) nodes)) nodes
    (let* ((h 0) (d 0) (seen nil) (bottom 0) (maxd (texit-p "maxdepth")) (w (texit--dimcs "marginparwidth")) (sep (texit--dimcs "marginparsep")) (push (texit--dimcs "marginparpush"))
           (left (and (eq (aref texit--eqtb (texit--cs-index "if@twoside")) (texit--iftrue)) (cl-evenp (texit--counter "page")))) r)
      (when (eq (aref texit--eqtb (texit--cs-index "if@reversemargin")) (texit--iftrue)) (setq left (not left)))
      (dolist (n nodes)
        (let ((ty (if (vectorp n) (aref n 0) -1)))
          (if (and (= ty 8) (eq (aref n 1) 'mpar))
              (let* ((b (aref n 2)) (x (max 0 (+ (- bottom (if seen h 0)) (aref b 2)))))
                (setq bottom (+ h x (aref b 3) push))
                (push (texit--kern-node (- d)) r)
                (push (vector (texit$ N-HLIST) (texit--dimcs "columnwidth") 0 0 0
                              (list (texit--kern-node (if left (- (+ sep w)) (+ (texit--dimcs "columnwidth") sep))) (texit--with (texit--with (texit--with b 4 x) 2 0) 3 0))
                              0.0 0 0 nil)
                      r)
                (push (texit--kern-node d) r))
            (cond ((<= 0 ty 2) (setq h (+ h d (aref n 2)) d (aref n 3) seen t))
                  ((= ty 10) (setq h (+ h d (aref (aref n 1) 0)) d 0)) ((= ty 11) (setq h (+ h d (aref n 1)) d 0)))
            (when (> d maxd) (setq h (+ h (- d maxd)) d maxd))
            (push n r))))
      (nreverse r))))

(texit-defp "texit@mpar" (_)
  ;; \texit@mpar REGISTER: the box is a marginal note for the line above.
  (let* ((i (+ (texit$ BOX) (texit--scan-reg))) (b (aref texit--eqtb i)))
    (when b (texit--rawset i nil) (texit--tail-append (texit--whatsit 'mpar b)))))

(defun texit--column-gap (sep h)
  (let ((r (texit--dimcs "columnseprule")))
    (if (<= r 0) (list (texit--kern-node sep))
      (list (texit--kern-node (/ (- sep r) 2)) (vector (texit$ N-RULE) r h 0) (texit--kern-node (- sep r (/ (- sep r) 2)))))))

(provide 'texit-page)
;;; texit-page.el ends here
