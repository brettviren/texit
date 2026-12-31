;;; texit-out.el --- From boxes to drawing operations -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Walks a box and produces a flat list of drawing operations, positioned in
;; TeX coordinates (y downward), for the SVG and PNG writers.  PDF literals,
;; as produced by the pdfTeX drivers of TikZ, xcolor and graphics, are
;; interpreted here, so that those packages work with every output format.
;;
;; Operations:
;;   [char STATE x y NODE]          sp
;;   [rule STATE x y w h]           sp, y at the top
;;   [path STATE OPS FILL STROKE]   pt; FILL is nil, t or evenodd
;;   [image STATE x y w h FILE PAGE]
;;   [shade STATE TYPE COORDS STOPS ox oy EXTEND BBOX]
;;   [link URI x y w h]  [dest NAME y]
;;   [here STATE x y NODE]          not drawn; NODE has a font and a source
;; A graphics state is an immutable vector:
;;   0 matrix or nil  1 fill  2 stroke  3 line width(pt) 4 cap 5 join 6 miter
;;   7 dash  8 fill opacity  9 stroke opacity  10 clip list

;;; Code:

(require 'texit-align)

(defconst texit--gs0 [nil "#000000" "#000000" 1.00375 0 0 10.0 nil 1.0 1.0 nil])
(defconst texit--bp 1.00375 "TeX points per PostScript point.")

(defvar texit--gs texit--gs0)
(defvar texit--gs-stack nil)
(defvar texit--ops nil)
(defvar texit--opath nil "Path under construction by literals, reversed.")
(defvar texit--opoint nil "Current point of the path under construction, in bp.")
(defvar texit--pending-clip nil)
(defvar texit--resources nil "Resource string of the form being drawn.")
(defvar texit--color-stack nil "Colors in effect, innermost first.  Bind it for those at the start of a box.")
(defvar texit--colors-after nil "What `texit--color-stack' was at the end of the last box drawn.")
(defvar texit--fill-space nil)
(defvar texit--link nil "Open link (URI X Y).")
(defvar texit--write-whatsits nil "Non-nil to execute \\write when walking.")
(defvar texit--page-height 0)

(defun texit--mat* (m a)
  "Product of matrices M and A (A applied first); either may be nil."
  (cond ((null m) a) ((null a) m)
        (t (vector (+ (* (aref m 0) (aref a 0)) (* (aref m 2) (aref a 1)))
                   (+ (* (aref m 1) (aref a 0)) (* (aref m 3) (aref a 1)))
                   (+ (* (aref m 0) (aref a 2)) (* (aref m 2) (aref a 3)))
                   (+ (* (aref m 1) (aref a 2)) (* (aref m 3) (aref a 3)))
                   (+ (* (aref m 0) (aref a 4)) (* (aref m 2) (aref a 5)) (aref m 4))
                   (+ (* (aref m 1) (aref a 4)) (* (aref m 3) (aref a 5)) (aref m 5))))))

(defun texit--gs-set (i v)
  (unless (equal (aref texit--gs i) v)
    (setq texit--gs (texit--with texit--gs i v))))

(defun texit--hex (r g b)
  (cl-flet ((c (x) (max 0 (min 255 (round (* 255 x))))))
    (format "#%02x%02x%02x" (c r) (c g) (c b))))

(defun texit--cmyk-hex (c m y k)
  (texit--hex (- 1 (min 1 (+ c k))) (- 1 (min 1 (+ m k))) (- 1 (min 1 (+ y k)))))

(defun texit--color-hex (args)
  (pcase (length args)
    (1 (texit--hex (car args) (car args) (car args)))
    (3 (apply #'texit--hex args))
    (4 (apply #'texit--cmyk-hex args))
    (_ "#000000")))

(defun texit--macro-string (name)
  "String form of the replacement text of parameterless macro NAME, or nil."
  (let* ((i (gethash name texit--cs-table)) (m (and i (aref texit--eqtb i))))
    (and (vectorp m) (texit--toks-string (texit--body-toks (aref m 1))))))

(defun texit--pdf-name-object (name list)
  "Find the dictionary or reference text for /NAME in resource string LIST."
  (when (and list (string-match (concat "/" (regexp-quote name) "\\s-*\\(<<\\|[0-9]+\\s-+0\\s-+R\\)") list))
    (let ((b (match-beginning 1)))
      (if (/= (aref list b) ?<) (match-string 1 list)
        (let ((depth 0) (i b))
          (while (progn
                   (cond ((and (eq (aref list i) ?<) (eq (aref list (1+ i)) ?<)) (setq depth (1+ depth) i (+ i 2)))
                         ((and (eq (aref list i) ?>) (eq (aref list (1+ i)) ?>)) (setq depth (1- depth) i (+ i 2)))
                         (t (setq i (1+ i))))
                   (and (> depth 0) (< (1+ i) (length list)))))
          (substring list b (min (length list) i)))))))

(defun texit--pdf-tokens (s)
  "Split PDF content string S into numbers, strings (operators) and lists."
  (let ((i 0) (n (length s)) r stack)
    (while (< i n)
      (let ((c (aref s i)))
        (cond
         ((memq c '(32 10 13 9)) (setq i (1+ i)))
         ((or (and (>= c ?0) (<= c ?9)) (memq c '(?- ?+ ?.)))
          (let ((j (1+ i)))
            (while (and (< j n) (let ((d (aref s j))) (or (and (>= d ?0) (<= d ?9)) (= d ?.) (= d ?-)))) (setq j (1+ j)))
            (push (string-to-number (substring s i j)) r)
            (setq i j)))
         ((= c ?\[) (push r stack) (setq r nil i (1+ i)))
         ((= c ?\]) (let ((l (cons 'array (nreverse r)))) (setq r (pop stack)) (push l r)) (setq i (1+ i)))
         ((= c ?\()
          (let ((j (1+ i))) (while (and (< j n) (/= (aref s j) ?\))) (setq j (1+ j)))
               (push (cons 'string (substring s (1+ i) j)) r) (setq i (1+ j))))
         (t (let ((j (1+ i)))
              (while (and (< j n) (not (memq (aref s j) '(32 10 13 9 ?\[ ?\] ?\( ?/ ?<)))) (setq j (1+ j)))
              (push (substring s i j) r) (setq i j))))))
    (nreverse r)))

(defun texit--literal (s ox oy)
  "Interpret PDF operators S with the origin at OX, OY (pt)."
  (let ((args nil) (k texit--bp))
    (cl-labels
        ((px (x) (+ ox (* k x))) (py (y) (- oy (* k y)))
         (pt (op &rest xy)
           (let ((v (make-vector (1+ (length xy)) op)) (i 1))
             (setq texit--opoint (last xy 2))
             (while xy (aset v i (px (pop xy))) (aset v (1+ i) (py (pop xy))) (setq i (+ i 2)))
             (push v texit--opath)))
         (finish (fill stroke)
           (when (and texit--opath (or fill stroke))
             (push (vector 'path texit--gs (reverse texit--opath) fill stroke) texit--ops))
           (when (and texit--pending-clip texit--opath)
             (texit--gs-set 10 (cons (list (reverse texit--opath) (aref texit--gs 0) (eq texit--pending-clip 'evenodd))
                                     (aref texit--gs 10))))
           (setq texit--opath nil texit--pending-clip nil)))
      (dolist (tk (texit--pdf-tokens s))
        (if (or (not (stringp tk)) (eq (aref tk 0) ?/)) (push tk args)
          (let ((a (nreverse args)))
            (setq args nil)
            (pcase tk
              ("m" (pt 'M (nth 0 a) (nth 1 a)))
              ("l" (pt 'L (nth 0 a) (nth 1 a)))
              ("c" (apply #'pt 'C a))
              ("v" (apply #'pt 'C (append texit--opoint a)))
              ("y" (apply #'pt 'C (append a (last a 2))))
              ("h" (push [Z] texit--opath))
              ("re" (cl-destructuring-bind (x y w h) a
                      (pt 'M x y) (pt 'L (+ x w) y) (pt 'L (+ x w) (+ y h)) (pt 'L x (+ y h))
                      (push [Z] texit--opath)))
              ("S" (finish nil t))
              ("s" (push [Z] texit--opath) (finish nil t))
              ((or "f" "F") (finish t nil))
              ("f*" (finish 'evenodd nil))
              ("B" (finish t t)) ("B*" (finish 'evenodd t))
              ("b" (push [Z] texit--opath) (finish t t))
              ("b*" (push [Z] texit--opath) (finish 'evenodd t))
              ("n" (finish nil nil))
              ("W" (setq texit--pending-clip t))
              ("W*" (setq texit--pending-clip 'evenodd))
              ("q" (push (cons texit--gs texit--fill-space) texit--gs-stack))
              ("Q" (when texit--gs-stack
                     (let ((e (pop texit--gs-stack))) (setq texit--gs (car e) texit--fill-space (cdr e)))))
              ("cm" (when (= (length a) 6)
                      (cl-destructuring-bind (m0 m1 m2 m3 m4 m5) (mapcar #'float a)
                        (unless (and (= m0 1) (= m1 0) (= m2 0) (= m3 1) (= m4 0) (= m5 0))
                          (let* ((aa m0) (b (- m1)) (c (- m2)) (d m3)
                                 (e (- (+ (* k m4) ox) (+ (* aa ox) (* c oy))))
                                 (f (- (+ (- (* k m5)) oy) (+ (* b ox) (* d oy)))))
                            (texit--gs-set 0 (texit--mat* (aref texit--gs 0) (vector aa b c d e f))))))))
              ("w" (texit--gs-set 3 (* k (car a))))
              ("J" (texit--gs-set 4 (car a))) ("j" (texit--gs-set 5 (car a))) ("M" (texit--gs-set 6 (float (car a))))
              ("d" (texit--gs-set 7 (let ((l (cdr (car a)))) (and l (cons (* k (or (nth 1 a) 0)) (mapcar (lambda (x) (* k x)) l))))))
              ((or "rg" "g" "k") (setq texit--fill-space nil) (texit--gs-set 1 (texit--color-hex a)))
              ((or "RG" "G" "K") (texit--gs-set 2 (texit--color-hex a)))
              ("cs" (setq texit--fill-space (car a)))
              ("CS" nil)
              ((or "sc" "scn")
               (let ((p (car (last a))))
                 (if (stringp p) (texit--gs-set 1 (texit--pattern (substring p 1) (butlast a)))
                   (texit--gs-set 1 (texit--color-hex a)))))
              ((or "SC" "SCN") (when (numberp (car a)) (texit--gs-set 2 (texit--color-hex a))))
              ("gs" (texit--ext-gstate (substring (car a) 1)))
              ("sh" (texit--do-shading (substring (car a) 1) ox oy))
              (_ nil))))))))

(defun texit--ext-gstate (name)
  (let ((d (or (texit--pdf-name-object name (texit--macro-string "pgf@sys@pgf@resource@list@extgs"))
               (texit--pdf-name-object name texit--resources))))
    (when d
      (when (string-match "/ca \\([.0-9]+\\)" d)
        (texit--gs-set 8 (float (string-to-number (match-string 1 d)))))
      (let ((case-fold-search nil))
        (when (string-match "/CA \\([.0-9]+\\)" d)
          (texit--gs-set 9 (float (string-to-number (match-string 1 d)))))))))

(defun texit--pattern (name args)
  "Fill value for pattern NAME with colour ARGS: (pattern OBJ COLOR)."
  (let ((d (texit--pdf-name-object name (texit--macro-string "pgf@sys@pgf@resource@list@patterns"))))
    (if (and d (string-match "\\`\\([0-9]+\\)" d))
        (list 'pattern (string-to-number (match-string 1 d)) (if args (texit--color-hex args) "#000000"))
      "#808080")))

(defun texit--pdf-nums (key s)
  (and (string-match (concat "/" key "\\s-*\\[\\([^]]*\\)\\]") s)
       (mapcar #'string-to-number (split-string (match-string 1 s) nil t))))

(defun texit--do-shading (name ox oy)
  (let ((d (texit--pdf-name-object name texit--resources)))
    (when (and d (string-match "/ShadingType\\s-*\\([0-9]\\)" d))
      (let* ((type (string-to-number (match-string 1 d)))
             (coords (texit--pdf-nums "Coords" d)) (dom (or (texit--pdf-nums "Domain" d) '(0 1)))
             (ext (string-match-p "/Extend\\s-*\\[true" d))
             (stops nil) (d0 (float (nth 0 dom))) (d1 (float (nth 1 dom)))
             (fstart (string-match "/Function " d)))
        (when (and coords fstart (memq type '(2 3)))
          (let* ((f (substring d fstart)) (bounds (texit--pdf-nums "Bounds" f)) (c0s nil) (i 0))
            ;; Collect the C0/C1 pairs of the exponential pieces in order.
            (while (string-match "/C0\\s-*\\[\\([^]]*\\)\\]\\s-*/C1\\s-*\\[\\([^]]*\\)\\]" f i)
              (setq i (match-end 0))
              (let ((a (match-string 1 f)) (b (match-string 2 f)))
                (push (cons (mapcar #'string-to-number (split-string a)) (mapcar #'string-to-number (split-string b))) c0s)))
            (setq c0s (nreverse c0s))
            (let ((edges (append (list d0) bounds (list d1))))
              (cl-loop for (a b) in (mapcar (lambda (c) (list (car c) (cdr c))) c0s)
                       for e0 in edges for e1 in (cdr edges) do
                       (push (cons (/ (- e0 d0) (max 1e-9 (- d1 d0))) (texit--color-hex a)) stops)
                       (push (cons (/ (- e1 d0) (max 1e-9 (- d1 d0))) (texit--color-hex b)) stops))))
          (push (vector 'shade texit--gs type coords (nreverse stops) ox oy ext) texit--ops))))))

;;;; Walking boxes

(defun texit--walk-hlist (box x y)
  "Output hlist BOX with its reference point at X, Y."
  (let ((l (aref box 5)) (ratio (aref box 6)) (sign (aref box 7)) (ord (aref box 8))
        (left x) (cg 0.0) (cgi 0) (link0 texit--link) n)
    (while l
      (setq n (car l) l (cdr l))
      (if (integerp n)
          (progn (push (vector 'char texit--gs x y n) texit--ops)
                 (setq x (+ x (texit--char-width n))))
        (let ((ty (aref n 0)))
          (cond
           ((= ty 10)
            (let* ((g (aref n 1)) (w (aref g 0)))
              (cond ((= sign 0))
                    ((= sign 1) (when (= (aref g 2) ord)
                                  (setq cg (+ cg (* ratio (aref g 1))))
                                  (let ((r (round cg))) (setq w (+ w (- r cgi)) cgi r))))
                    ((= (aref g 4) ord)
                     (setq cg (- cg (* ratio (aref g 3))))
                     (let ((r (round cg))) (setq w (+ w (- r cgi)) cgi r))))
              (when (aref n 3) (texit--walk-hleaders n x y w left box))
              (setq x (+ x w))))
           ((or (= ty 11) (= ty 9)) (setq x (+ x (aref n 1))))
           ((<= ty 1)
            (let ((ys (+ y (aref n 4))))
              (if (= ty 0) (texit--walk-hlist n x ys) (texit--walk-vlist n x ys))
              (setq x (+ x (aref n 1)))))
           ((= ty 2)
            (let ((h (if (= (aref n 2) (texit$ RUNNING)) (aref box 2) (aref n 2)))
                  (d (if (= (aref n 3) (texit$ RUNNING)) (aref box 3) (aref n 3))))
              (when (and (> (+ h d) 0) (> (aref n 1) 0))
                (push (vector 'rule texit--gs x (- y h) (aref n 1) (+ h d)) texit--ops))
              (setq x (+ x (aref n 1)))))
           ((= ty 7) (when (aref n 3) (setq l (append (aref n 3) l))))
           ((= ty 8) (texit--walk-whatsit n x y box)
            (let ((dm (texit--whatsit-dim n))) (when dm (setq x (+ x (car dm))))))))))
    ;; A link that is still open continues on the next line.
    (when (and texit--link (not (eq texit--link link0)))
      (texit--end-link x (- y (aref box 2)) (+ (aref box 2) (aref box 3)) t))))

(defun texit--walk-hleaders (n x y w left box)
  (let ((ld (aref n 3)) (kind (aref n 2)))
    (if (= (aref ld 0) 2)
        (let ((h (if (= (aref ld 2) (texit$ RUNNING)) (aref box 2) (aref ld 2)))
              (d (if (= (aref ld 3) (texit$ RUNNING)) (aref box 3) (aref ld 3))))
          (when (and (> w 0) (> (+ h d) 0))
            (push (vector 'rule texit--gs x (- y h) w (+ h d)) texit--ops)))
      (let ((bw (aref ld 1)) (edge (+ x w 10)) (sp 0))
        (when (and (> bw 0) (> w 0))
          (cond ((eq kind 'leaders)
                 (let ((q (* bw (/ (- x left) bw))))
                   (setq q (+ left q)) (when (< q x) (setq q (+ q bw))) (setq x q)))
                ((eq kind 'cleaders) (setq x (+ x (/ (% (+ w 10) bw) 2))))
                (t (let* ((wt (+ w 10)) (lq (/ wt bw)) (lr (% wt bw)))
                     (setq sp (/ lr (1+ lq)) x (+ x (/ (- lr (* (1- lq) sp)) 2))))))
          (while (<= (+ x bw) edge)
            (if (= (aref ld 0) 0) (texit--walk-hlist ld x (+ y (aref ld 4)))
              (texit--walk-vlist ld x (+ y (aref ld 4))))
            (setq x (+ x bw sp))))))))

(defun texit--walk-vlist (box x y)
  "Output vlist BOX with its reference point at X, Y."
  (let ((l (aref box 5)) (ratio (aref box 6)) (sign (aref box 7)) (ord (aref box 8))
        (yy (- y (aref box 2))) (cg 0.0) (cgi 0) n)
    (while l
      (setq n (car l) l (cdr l))
      (unless (integerp n)
        (let ((ty (aref n 0)))
          (cond
           ((= ty 10)
            (let* ((g (aref n 1)) (w (aref g 0)))
              (cond ((= sign 0))
                    ((= sign 1) (when (= (aref g 2) ord)
                                  (setq cg (+ cg (* ratio (aref g 1))))
                                  (let ((r (round cg))) (setq w (+ w (- r cgi)) cgi r))))
                    ((= (aref g 4) ord)
                     (setq cg (- cg (* ratio (aref g 3))))
                     (let ((r (round cg))) (setq w (+ w (- r cgi)) cgi r))))
              (when (and (aref n 3) (> w 0))
                (let ((ld (aref n 3)))
                  (if (= (aref ld 0) 2)
                      (let ((rw (if (= (aref ld 1) (texit$ RUNNING)) (aref box 1) (aref ld 1))))
                        (push (vector 'rule texit--gs x yy rw w) texit--ops))
                    (let ((bh (+ (aref ld 2) (aref ld 3))) (q yy) (e (+ yy w 10)))
                      (when (> bh 0)
                        (while (<= (+ q bh) e)
                          (funcall (if (= (aref ld 0) 0) #'texit--walk-hlist #'texit--walk-vlist)
                                   ld (+ x (aref ld 4)) (+ q (aref ld 2)))
                          (setq q (+ q bh))))))))
              (setq yy (+ yy w))))
           ((= ty 11) (setq yy (+ yy (aref n 1))))
           ((<= ty 1)
            (setq yy (+ yy (aref n 2)))
            (if (= ty 0) (texit--walk-hlist n (+ x (aref n 4)) yy) (texit--walk-vlist n (+ x (aref n 4)) yy))
            (setq yy (+ yy (aref n 3))))
           ((= ty 2)
            (let ((w (if (= (aref n 1) (texit$ RUNNING)) (aref box 1) (aref n 1))) (h (+ (aref n 2) (aref n 3))))
              (when (and (> h 0) (> w 0)) (push (vector 'rule texit--gs x yy w h) texit--ops))
              (setq yy (+ yy h))))
           ((= ty 8)
            (let ((dm (texit--whatsit-dim n)))
              (when dm (setq yy (+ yy (nth 1 dm))))
              (texit--walk-whatsit n x yy box)
              (when dm (setq yy (+ yy (nth 2 dm))))))))))))

(defun texit--end-link (x top h continue)
  (when texit--link
    (cl-destructuring-bind (uri x0 _y) texit--link
      (when (> x x0) (push (vector 'link uri x0 top (- x x0) h) texit--ops)))
    (setq texit--link (and continue (list (car texit--link) 'resume 0)))
    (when continue (setq texit--link nil))))

(defvar texit--whatsit-function nil
  "Function called with unknown whatsits (NODE X Y) while walking.")

(defun texit--walk-whatsit (n x y box)
  (pcase (aref n 1)
    ('literal
     (let ((ox (/ x 65536.0)) (oy (/ y 65536.0)))
       (texit--literal (aref n 2) (if (eq (aref n 3) 'origin) ox 0.0)
                       (if (eq (aref n 3) 'origin) oy (/ texit--page-height 65536.0)))))
    ('color
     (pcase (aref n 2)
       ('push (push (aref n 3) texit--color-stack) (texit--literal (aref n 3) 0.0 0.0))
       ('set (setq texit--color-stack (cons (aref n 3) (cdr texit--color-stack)))
             (texit--literal (aref n 3) 0.0 0.0))
       ('pop (pop texit--color-stack) (texit--literal (or (car texit--color-stack) "0 g 0 G") 0.0 0.0))
       (_ (texit--literal (or (car texit--color-stack) "0 g 0 G") 0.0 0.0))))
    ('image
     (let ((d (aref n 3)))
       (push (vector 'image texit--gs x (- y (nth 1 d)) (nth 0 d) (+ (nth 1 d) (nth 2 d)) (aref n 2) (aref n 4)) texit--ops)))
    ('xform
     (let* ((o (aref texit--pdf-objs (aref n 2))) (b (nth 1 o)) (gs texit--gs) (st texit--gs-stack)
            (texit--resources (nth 3 o)))
       (when b
         (if (= (aref b 0) 0) (texit--walk-hlist b x y) (texit--walk-vlist b x y)))
       (setq texit--gs gs texit--gs-stack st)))
    ('savepos (setq texit--last-pos (cons x (- texit--page-height y))))
    ('write (when texit--write-whatsits (texit--write-out (aref n 2) (aref n 3))))
    ('link (setq texit--link (list (aref n 2) x y)))
    ('endlink (texit--end-link x (- y (aref box 2)) (+ (aref box 2) (aref box 3)) nil))
    ('tocpage (push (vector 'dest (nth 4 (aref n 2)) x (max 0 (- (if (= (aref box 0) 1) y (- y (aref box 2))) (* 20 65536)))) texit--ops))
    ('dest (push (vector 'dest (aref n 2) x (if (= (aref box 0) 1) y (- y (aref box 2)))) texit--ops))
    ('here (push (vector 'here texit--gs x y (aref n 2)) texit--ops))
    ('special nil)
    (_ (when texit--whatsit-function (funcall texit--whatsit-function n x y)))))

(defun texit--box-ops (box &optional x y)
  "Return the drawing operations for BOX, reference point X, Y (default 0, height)."
  ;; All that drawing changes is local: it may be interrupted by a key, or
  ;; end within a color that goes on in the next page.
  (let ((texit--color-stack texit--color-stack) (texit--opoint nil) (texit--pending-clip nil) (texit--fill-space nil)
        (texit--ops nil) (texit--gs texit--gs0) (texit--gs-stack nil) (texit--opath nil)
        (texit--link nil) (x (or x 0)) (y (or y (aref box 2))))
    (when texit--color-stack (texit--literal (car texit--color-stack) 0.0 0.0))
    (if (= (aref box 0) 0) (texit--walk-hlist box x y) (texit--walk-vlist box x y))
    (setq texit--colors-after texit--color-stack)
    (nreverse texit--ops)))

;;;; Images

(defun texit--image-size (path)
  "Natural (WIDTH . HEIGHT) of image file PATH in pt."
  (let ((s (with-temp-buffer (set-buffer-multibyte nil)
                             (insert-file-contents-literally path nil 0 300000) (buffer-string))))
    (cl-flet ((be32 (i) (+ (ash (aref s i) 24) (ash (aref s (+ i 1)) 16) (ash (aref s (+ i 2)) 8) (aref s (+ i 3))))
              (be16 (i) (+ (ash (aref s i) 8) (aref s (1+ i)))))
      (cond
       ((string-prefix-p "\211PNG" s)
        (let* ((w (be32 16)) (h (be32 20)) (dpi 72.0) (case-fold-search nil)
               (p (string-match "pHYs" s)))
          (when (and p (= 1 (aref s (+ p 12)))) (setq dpi (* 0.0254 (be32 (+ p 4)))))
          (cons (/ (* 72.27 w) dpi) (/ (* 72.27 h) dpi))))
       ((and (> (length s) 3) (= (aref s 0) #xff) (= (aref s 1) #xd8))
        (let ((i 2) (dpi 72.0) r)
          (while (and (null r) (< (+ i 9) (length s)))
            (let ((mk (aref s (1+ i))) (len (be16 (+ i 2))))
              (cond ((and (= mk #xe0) (memq (aref s (+ i 11)) '(1 2)))
                     (let ((d (be16 (+ i 12)))) (when (> d 1) (setq dpi (* 1.0 d (if (= 2 (aref s (+ i 11))) 2.54 1))))))
                    ((memq mk '(#xc0 #xc1 #xc2)) (setq r (cons (be16 (+ i 7)) (be16 (+ i 5))))))
              (setq i (+ i 2 len))))
          (if r (cons (/ (* 72.27 (car r)) dpi) (/ (* 72.27 (cdr r)) dpi)) '(100.0 . 100.0))))
       ((string-match "/MediaBox\\s-*\\[\\s-*\\([-.0-9]+\\)\\s-+\\([-.0-9]+\\)\\s-+\\([-.0-9]+\\)\\s-+\\([-.0-9]+\\)" s)
        (let ((n (mapcar (lambda (i) (string-to-number (match-string i s))) '(1 2 3 4))))
          (cons (* texit--bp (- (nth 2 n) (nth 0 n))) (* texit--bp (- (nth 3 n) (nth 1 n))))))
       ((string-match "<svg[^>]*" s)
        (let* ((tag (match-string 0 s))
               (dim (lambda (a) (and (string-match (concat "\\_<" a "=[\"']\\([.0-9]+\\)\\([a-z]*\\)") tag)
                                     (* (string-to-number (match-string 1 tag))
                                        (pcase (match-string 2 tag) ("pt" texit--bp) ("in" 72.27) ("cm" 28.45) ("mm" 2.845) (_ (* 0.75 texit--bp))))))))
          (cons (or (funcall dim "width") 100.0) (or (funcall dim "height") 100.0))))
       (t '(100.0 . 100.0))))))

(provide 'texit-out)
;;; texit-out.el ends here
