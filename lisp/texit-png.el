;;; texit-png.el --- PNG output -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Draws the operations of `texit-out' into a bitmap with antialiasing.
;;
;; An outline is turned into coverage by summing signed areas: each edge adds
;; its area and height to the cells it crosses, and a running sum along each
;; row then gives the coverage.

;;; Code:

(require 'texit-pdf)

(defvar texit--png-w 0) (defvar texit--png-h 0)
(defvar texit--png-buf nil "Unibyte string with RGB samples.")

(defun texit--cover-line (acc w h x0 y0 x1 y1)
  "Add the edge from X0,Y0 to X1,Y1 to accumulator ACC of size W by H."
  (unless (= y0 y1)
    (let* ((dir (if (< y0 y1) 1.0 -1.0)) (xa (if (< y0 y1) x0 x1)) (ya (if (< y0 y1) y0 y1)) (xb (if (< y0 y1) x1 x0)) (yb (if (< y0 y1) y1 y0))
           (dxdy (/ (- xb xa) (- yb ya))) (x xa) (y ya))
      (when (< y 0.0) (setq x (- x (* y dxdy)) y 0.0))
      (let ((r (truncate y)) (ye (min yb (float h))))
        (while (and (< r h) (< r ye))
          (let* ((row (* r (1+ w))) (yn (min (float (1+ r)) ye)) (dy (- yn y)) (xn (+ x (* dxdy dy))) (d (* dy dir))
                 (l (max 0.0 (min (float w) (if (< x xn) x xn)))) (rr (max 0.0 (min (float w) (if (< x xn) xn x)))) (li (truncate l)) (re (ceiling rr)))
            (if (<= re (1+ li))
                (let ((xm (- (* 0.5 (+ l rr)) li)))
                  (when (< li w)
                    (aset acc (+ row li) (+ (aref acc (+ row li)) (- d (* d xm))))
                    (aset acc (+ row li 1) (+ (aref acc (+ row li 1)) (* d xm)))))
              ;; The edge crosses several cells of this row.
              (let* ((s (/ 1.0 (- rr l))) (x0f (- l li)) (a0 (* 0.5 s (- 1.0 x0f) (- 1.0 x0f))) (x1f (+ (- rr re) 1.0)) (am (* 0.5 s x1f x1f)))
                (aset acc (+ row li) (+ (aref acc (+ row li)) (* d a0)))
                (if (= re (+ li 2))
                    (aset acc (+ row li 1) (+ (aref acc (+ row li 1)) (* d (- 1.0 a0 am))))
                  (let ((a1 (* s (- 1.5 x0f))))
                    (aset acc (+ row li 1) (+ (aref acc (+ row li 1)) (* d (- a1 a0))))
                    (cl-loop for xi from (+ li 2) below (1- re) do (aset acc (+ row xi) (+ (aref acc (+ row xi)) (* d s))))
                    (let ((a2 (+ a1 (* s (- re li 3)))))
                      (aset acc (+ row (1- re)) (+ (aref acc (+ row (1- re))) (* d (- 1.0 a2 am)))))))
                (aset acc (+ row re) (+ (aref acc (+ row re)) (* d am)))))
            (setq x xn y yn r (1+ r))))))))

(defun texit--flatten (ops m)
  "Flatten path OPS, transformed by matrix M (a vector), to polylines.
Each is (CLOSED . POINTS) with points (X . Y)."
  (let ((a (aref m 0)) (b (aref m 1)) (c (aref m 2)) (d (aref m 3)) (e (aref m 4)) (f (aref m 5)) r cur x y sx sy)
    (cl-flet ((tx (x y) (+ (* a x) (* c y) e)) (ty (x y) (+ (* b x) (* d y) f)))
      (dolist (op ops)
        (pcase (aref op 0)
          ('M (when (cdr cur) (push (cons nil (nreverse cur)) r))
              (setq x (tx (aref op 1) (aref op 2)) y (ty (aref op 1) (aref op 2)) sx x sy y cur (list (cons x y))))
          ('L (let ((nx (tx (aref op 1) (aref op 2))) (ny (ty (aref op 1) (aref op 2)))) (push (cons nx ny) cur) (setq x nx y ny)))
          ('C (let* ((x1 (tx (aref op 1) (aref op 2))) (y1 (ty (aref op 1) (aref op 2))) (x2 (tx (aref op 3) (aref op 4))) (y2 (ty (aref op 3) (aref op 4)))
                     (x3 (tx (aref op 5) (aref op 6))) (y3 (ty (aref op 5) (aref op 6)))
                     (len (+ (abs (- x1 x)) (abs (- y1 y)) (abs (- x2 x1)) (abs (- y2 y1)) (abs (- x3 x2)) (abs (- y3 y2))))
                     (n (max 1 (min 64 (ceiling (sqrt (* 0.9 len)))))))
                (cl-loop for i from 1 to n do
                         (let* ((q (/ (float i) n)) (p (- 1.0 q)) (k0 (* p p p)) (k1 (* 3 p p q)) (k2 (* 3 p q q)) (k3 (* q q q)))
                           (push (cons (+ (* k0 x) (* k1 x1) (* k2 x2) (* k3 x3)) (+ (* k0 y) (* k1 y1) (* k2 y2) (* k3 y3))) cur)))
                (setq x x3 y y3)))
          ('Z (when cur (push (cons t (nreverse cur)) r)) (setq x sx y sy cur (and sx (list (cons x y)))))))
      (when (cdr cur) (push (cons nil (nreverse cur)) r)))
    (nreverse r)))

(defun texit--coverage (polys &optional evenodd)
  "Coverage of the polygons POLYS: (X Y W H . ALPHA) with ALPHA a string, or nil."
  (let ((x0 1.0e9) (y0 1.0e9) (x1 -1.0e9) (y1 -1.0e9))
    (dolist (p polys) (dolist (q p) (let ((x (car q)) (y (cdr q))) (when (< x x0) (setq x0 x)) (when (> x x1) (setq x1 x)) (when (< y y0) (setq y0 y)) (when (> y y1) (setq y1 y)))))
    (setq x0 (max 0 (floor x0)) y0 (max 0 (floor y0)) x1 (min texit--png-w (1+ (ceiling x1))) y1 (min texit--png-h (1+ (ceiling y1))))
    (when (and (< x0 x1) (< y0 y1))
      (let* ((w (- x1 x0)) (h (- y1 y0)) (acc (make-vector (+ 2 (* (1+ w) h)) 0.0)) (al (texit--bytes-of (* w h) 0)) (fx (float x0)) (fy (float y0)))
        (dolist (p polys)
          (when (cdr p)
            (let ((prev (car (last p))))
              (dolist (q p) (texit--cover-line acc w h (- (car prev) fx) (- (cdr prev) fy) (- (car q) fx) (- (cdr q) fy)) (setq prev q)))))
        (dotimes (r h)
          (let ((s 0.0) (i (* r (1+ w))) (o (* r w)))
            (dotimes (c w)
              (setq s (+ s (aref acc (+ i c))))
              (let ((v (abs s)))
                (when evenodd (setq v (mod v 2.0)) (when (> v 1.0) (setq v (- 2.0 v))))
                (when (> v 0.002) (aset al (+ o c) (if (>= v 1.0) 255 (round (* 255 v)))))))))
        (cons x0 (cons y0 (cons w (cons h al))))))))

(defun texit--blend (cov color opacity mask)
  "Paint coverage COV with COLOR, a vector (R G B) or a function of X and Y."
  (when cov
    (cl-destructuring-bind (x0 y0 w h . al) cov
      (let* ((buf texit--png-buf) (pw texit--png-w) (op (round (* 256 opacity))) (fn (functionp color)) (r 0) (g 0) (b 0))
        (unless fn (setq r (aref color 0) g (aref color 1) b (aref color 2)))
        (dotimes (y h)
          (let ((o (* 3 (+ x0 (* (+ y0 y) pw)))) (i (* y w)))
            (dotimes (x w)
              (let ((a (aref al (+ i x))))
                (when (> a 0)
                  (when mask (setq a (/ (* a (aref mask (+ x0 x (* (+ y0 y) pw)))) 255)))
                  (when (< op 256) (setq a (ash (* a op) -8)))
                  (when (> a 0)
                    (when fn (let ((c (funcall color (+ x0 x) (+ y0 y)))) (setq r (aref c 0) g (aref c 1) b (aref c 2))))
                    (if (= a 255) (progn (aset buf o r) (aset buf (+ o 1) g) (aset buf (+ o 2) b))
                      (let ((na (- 255 a)))
                        (aset buf o (/ (+ (* a r) (* na (aref buf o)) 127) 255))
                        (aset buf (+ o 1) (/ (+ (* a g) (* na (aref buf (+ o 1))) 127) 255))
                        (aset buf (+ o 2) (/ (+ (* a b) (* na (aref buf (+ o 2))) 127) 255)))))))
              (setq o (+ o 3)))))))))

(defun texit--stroke-polys (lines hw cap join miter dash)
  "Polygons for LINES stroked with half width HW; all have the same orientation."
  (let (r)
    (cl-labels ((quad (a b c d) (let* ((ar (+ (- (* (car a) (cdr b)) (* (car b) (cdr a))) (- (* (car b) (cdr c)) (* (car c) (cdr b))) (- (* (car c) (cdr d)) (* (car d) (cdr c))) (- (* (car d) (cdr a)) (* (car a) (cdr d))))))
                                  (push (if (< ar 0) (list d c b a) (list a b c d)) r)))
                (disc (p) (push (cl-loop for i below 12 for an = (* i (/ float-pi 6)) collect (cons (+ (car p) (* hw (cos an))) (+ (cdr p) (* hw (sin an))))) r))
                (seg (a b e0 e1)
                  (let* ((dx (- (car b) (car a))) (dy (- (cdr b) (cdr a))) (l (sqrt (+ (* dx dx) (* dy dy)))))
                    (when (> l 1e-6)
                      (let* ((ux (* hw (/ dx l))) (uy (* hw (/ dy l))) (ax (- (car a) (if e0 ux 0))) (ay (- (cdr a) (if e0 uy 0))) (bx (+ (car b) (if e1 ux 0))) (by (+ (cdr b) (if e1 uy 0))))
                        (quad (cons (- ax uy) (+ ay ux)) (cons (- bx uy) (+ by ux)) (cons (+ bx uy) (- by ux)) (cons (+ ax uy) (- ay ux)))))))
                (corner (a p b)
                  (if (= join 1) (when (> hw 0.6) (disc p))
                    (let* ((d1x (- (car p) (car a))) (d1y (- (cdr p) (cdr a))) (d2x (- (car b) (car p))) (d2y (- (cdr b) (cdr p)))
                           (l1 (sqrt (+ (* d1x d1x) (* d1y d1y)))) (l2 (sqrt (+ (* d2x d2x) (* d2y d2y)))))
                      (when (and (> l1 1e-6) (> l2 1e-6))
                        (let* ((u1x (/ d1x l1)) (u1y (/ d1y l1)) (u2x (/ d2x l2)) (u2y (/ d2y l2)) (cr (- (* u1x u2y) (* u1y u2x))) (co (+ (* u1x u2x) (* u1y u2y))) (s (if (> cr 0) -1.0 1.0))
                               (p1 (cons (- (car p) (* s hw u1y)) (+ (cdr p) (* s hw u1x)))) (p2 (cons (- (car p) (* s hw u2y)) (+ (cdr p) (* s hw u2x)))))
                          (when (> (abs cr) 1e-4)
                            (let ((k (/ 1.0 (sqrt (max 1e-9 (/ (+ 1.0 co) 2.0)))))) ; miter ratio
                              (if (and (= join 0) (<= k miter))
                                  (let* ((mx (- (+ (car p1) (car p2)) (* 2 (car p)))) (my (- (+ (cdr p1) (cdr p2)) (* 2 (cdr p)))) (ml (sqrt (+ (* mx mx) (* my my)))))
                                    (if (> ml 1e-9) (quad p p1 (cons (+ (car p) (* (/ mx ml) hw k)) (+ (cdr p) (* (/ my ml) hw k))) p2) (quad p p1 p2 p)))
                                (quad p p1 p2 p)))))))))
                (line (closed pts)
                  (let* ((pts (let (o) (dolist (p pts) (unless (and o (< (+ (abs (- (car p) (caar o))) (abs (- (cdr p) (cdar o)))) 1e-6)) (push p o))) (nreverse o))) (n (length pts)))
                    (if (< n 2) (when (and pts (= cap 1)) (disc (car pts)))
                      (when (and closed (not (equal (car pts) (car (last pts))))) (setq pts (append pts (list (car pts))) n (1+ n)))
                      (let ((v (vconcat pts)))
                        (dotimes (i (1- n)) (seg (aref v i) (aref v (1+ i)) (and (not closed) (= cap 2) (= i 0)) (and (not closed) (= cap 2) (= i (- n 2)))))
                        (cl-loop for i from 1 below (1- n) do (corner (aref v (1- i)) (aref v i) (aref v (1+ i))))
                        (if closed (corner (aref v (- n 2)) (aref v 0) (aref v 1)) (when (= cap 1) (disc (aref v 0)) (disc (aref v (1- n)))))))))
                (dashed (pts)
                  (let* ((ds (vconcat (cdr dash))) (i 0) (left (aref ds 0)) (on t) cur prev)
                    (when (> (cl-reduce #'+ ds) 0.01)
                      (let ((o (car dash))) (while (> o 0) (if (>= o left) (setq o (- o left) i (% (1+ i) (length ds)) left (aref ds i) on (not on)) (setq left (- left o) o 0))))
                      (dolist (p pts)
                        (if (null prev) (setq cur (and on (list p)))
                          (let* ((dx (- (car p) (car prev))) (dy (- (cdr p) (cdr prev))) (l (sqrt (+ (* dx dx) (* dy dy)))) (pos 0.0))
                            (while (> (- l pos) left)
                              (setq pos (+ pos left))
                              (let ((q (cons (+ (car prev) (* dx (/ pos l))) (+ (cdr prev) (* dy (/ pos l))))))
                                (if on (progn (line nil (nreverse (cons q cur))) (setq cur nil)) (setq cur (list q))))
                              (setq on (not on) i (% (1+ i) (length ds)) left (max 0.001 (aref ds i))))
                            (setq left (- left (- l pos))) (when on (push p cur))))
                        (setq prev p))
                      (when (and on (cdr cur)) (line nil (nreverse cur)))))))
      (dolist (l lines)
        (if dash (dashed (if (car l) (append (cdr l) (list (cadr l))) (cdr l))) (line (car l) (cdr l)))))
    r))

(defun texit--rgb (c)
  (if (stringp c) (vector (string-to-number (substring c 1 3) 16) (string-to-number (substring c 3 5) 16) (string-to-number (substring c 5 7) 16)) [0 0 0]))

(defun texit--shade-function (op s x0 y0 m)
  "Color as a function of device position for shading OP."
  (let* ((k texit--bp) (stops (mapcar (lambda (e) (cons (car e) (texit--rgb (cdr e)))) (aref op 4))) (table (make-vector 257 [0 0 0])) (c (aref op 3)) (ox (aref op 5)) (oy (aref op 6))
         (inv (let* ((a (aref m 0)) (b (aref m 1)) (cc (aref m 2)) (d (aref m 3)) (e (aref m 4)) (f (aref m 5)) (det (- (* a d) (* b cc)))) (vector (/ d det) (/ (- b) det) (/ (- cc) det) (/ a det) (/ (- (* cc f) (* d e)) det) (/ (- (* b e) (* a f)) det)))))
    (ignore s x0 y0)
    (dotimes (i 257)
      (let ((q (/ i 256.0)) (l stops)) (while (and (cddr l) (> q (car (cadr l)))) (setq l (cddr l)))
           (let* ((e0 (car l)) (e1 (or (cadr l) e0)) (sp (- (car e1) (car e0))) (u (if (> sp 0) (max 0.0 (min 1.0 (/ (- q (car e0)) sp))) 0.0)))
             (aset table i (vconcat (cl-mapcar (lambda (a b) (round (+ (* (- 1 u) a) (* u b)))) (cdr e0) (cdr e1)))))))
    (lambda (px py)
      (let* ((px (+ px 0.5)) (py (+ py 0.5)) (tx (+ (* (aref inv 0) px) (* (aref inv 2) py) (aref inv 4))) (ty (+ (* (aref inv 1) px) (* (aref inv 3) py) (aref inv 5)))
             (x (/ (- tx ox) k)) (y (/ (- oy ty) k)) q)
        (if (= (aref op 2) 2)
            (let* ((dx (- (nth 2 c) (nth 0 c))) (dy (- (nth 3 c) (nth 1 c))) (l (float (+ (* dx dx) (* dy dy))))) (setq q (if (= l 0) 0 (/ (+ (* (- x (nth 0 c)) dx) (* (- y (nth 1 c)) dy)) l))))
          ;; The larger of the solutions for the circle through the point.
          (cl-destructuring-bind (cx0 cy0 r0 cx1 cy1 r1) c
            (let* ((cdx (- cx1 cx0)) (cdy (- cy1 cy0)) (dr (- r1 r0)) (pdx (- x cx0)) (pdy (- y cy0)) (a (float (- (+ (* cdx cdx) (* cdy cdy)) (* dr dr)))) (b (+ (* pdx cdx) (* pdy cdy) (* r0 dr))) (cc (- (+ (* pdx pdx) (* pdy pdy)) (* r0 r0))) (di (- (* b b) (* a cc))))
              (setq q (if (or (= a 0) (< di 0)) 1.0 (max (/ (+ b (sqrt di)) a) (/ (- b (sqrt di)) a)))))))
        (aref table (max 0 (min 256 (round (* 256 q)))))))))

(defun texit--draw (ops scale x0 y0)
  "Draw OPS with SCALE pixels per point; X0, Y0 (sp) is the top left corner."
  (let* ((spx (/ scale 65536.0)) (glyphs (make-hash-table)) (masks nil) (base (vector (float scale) 0.0 0.0 (float scale) (* -1 spx x0) (* -1 spx y0))) (cache-m nil) (cache-v base))
    (cl-labels
        ((matrix (gs) (if (eq (aref gs 0) cache-m) cache-v (setq cache-m (aref gs 0) cache-v (texit--mat* base (aref gs 0)))))
         (mask (cl)
           (when cl
             (or (cdr (assq cl masks))
                 (let* ((e (car cl)) (outer (mask (cdr cl))) (cov (texit--coverage (mapcar #'cdr (texit--flatten (car e) (if (nth 1 e) (texit--mat* base (nth 1 e)) base))) (nth 2 e)))
                        (m (texit--bytes-of (* texit--png-w texit--png-h) 0)))
                   (when cov (cl-destructuring-bind (cx cy w h . al) cov
                               (dotimes (y h) (let ((o (+ cx (* (+ cy y) texit--png-w))) (i (* y w))) (dotimes (x w) (aset m (+ o x) (if outer (/ (* (aref al (+ i x)) (aref outer (+ o x))) 255) (aref al (+ i x)))))))))
                   (push (cons cl m) masks) m))))
         (paint (cov c opacity cl) (texit--blend cov (if (functionp c) c (texit--rgb c)) opacity (mask cl)))
         (fill-pattern (op gs)          ; draw the cells one by one, clipped to the path
           (let* ((c (aref gs 1)) (o (aref texit--pdf-objs (nth 1 c))) (attr (or (nth 2 o) "")) (mt (texit--pdf-nums "Matrix" attr)) (k texit--bp)
                  (xs (* k (if (string-match "/XStep\\s-*\\([-.0-9]+\\)" attr) (string-to-number (match-string 1 attr)) 1))) (ys (* k (if (string-match "/YStep\\s-*\\([-.0-9]+\\)" attr) (string-to-number (match-string 1 attr)) 1)))
                  (pts (apply #'append (mapcar #'cdr (texit--flatten (aref op 2) [1.0 0.0 0.0 1.0 0.0 0.0])))) (xl (apply #'min (mapcar #'car pts))) (xr (apply #'max (mapcar #'car pts))) (yt (apply #'min (mapcar #'cdr pts))) (yb (apply #'max (mapcar #'cdr pts)))
                  (px (* k (or (nth 4 mt) 0))) (py (- (* k (or (nth 5 mt) 0)))) (gs2 (texit--with (texit--with (texit--with texit--gs0 1 (nth 2 c)) 2 (nth 2 c)) 10 (cons (list (aref op 2) (aref gs 0) (eq (aref op 3) 'evenodd)) (aref gs 10)))))
             (when (< (/ (* (- xr xl) (- yb yt)) (* xs ys)) 20000)
               (cl-loop for i from (1- (floor (- xl px) xs)) to (1+ (ceiling (- xr px) xs)) do
                        (cl-loop for j from (1- (floor (- yt py) ys)) to (1+ (ceiling (- yb py) ys)) do
                                 (let ((texit--ops nil) (texit--gs gs2) (texit--gs-stack nil) (texit--opath nil))
                                   (texit--literal (or (nth 1 o) "") (+ px (* i xs)) (+ py (* j ys))) (mapc #'draw (nreverse texit--ops))))))))
         (draw (op)
           (pcase (aref op 0)
             ('char
              (let* ((gs (aref op 1)) (nd (aref op 4)) (key (logand nd 1048575)) (f (aref texit--fonts (ash key -8))) (o (texit--char-outline f (logand key 255))))
                (when o
                  (let* ((e (texit--font-outlines f)) (s (/ (aref f 1) 65536000.0)) (sl (or (nth 2 e) 0)) (ex (or (nth 3 e) 1.0)) (x (aref op 2)) (y (aref op 3)))
                    (if (aref gs 0)
                        (let ((m (texit--mat* (matrix gs) (vector (* s ex) 0.0 (* s sl) (- s) (/ x 65536.0) (/ y 65536.0)))))
                          (paint (texit--coverage (mapcar #'cdr (texit--flatten o m))) (aref gs 1) (aref gs 8) (aref gs 10)))
                      ;; Glyphs are drawn at quarter pixel positions and kept.
                      (let* ((dx (* spx (- x x0))) (dy (* spx (- y y0))) (qx (round (* 4 dx))) (qy (round (* 4 dy))) (ix (floor qx 4)) (iy (floor qy 4)) (gk (+ (* key 16) (* 4 (mod qx 4)) (mod qy 4))) (g (gethash gk glyphs 'none)))
                        (when (eq g 'none)
                          (setq g (let ((texit--png-w 4000) (texit--png-h 4000))
                                    (texit--coverage (mapcar #'cdr (texit--flatten o (vector (* scale s ex) 0.0 (* scale s sl) (- (* scale s)) (+ 1000 (* 0.25 (mod qx 4))) (+ 1000 (* 0.25 (mod qy 4)))))))))
                          (puthash gk g glyphs))
                        (when g
                          (let ((gx (+ ix (- (nth 0 g) 1000))) (gy (+ iy (- (nth 1 g) 1000))))
                            (if (and (>= gx 0) (>= gy 0) (<= (+ gx (nth 2 g)) texit--png-w) (<= (+ gy (nth 3 g)) texit--png-h))
                                (paint (cons gx (cons gy (nthcdr 2 g))) (aref gs 1) (aref gs 8) (aref gs 10))
                              (paint (texit--coverage (mapcar #'cdr (texit--flatten o (vector (* scale s ex) 0.0 (* scale s sl) (- (* scale s)) dx dy)))) (aref gs 1) (aref gs 8) (aref gs 10)))))))))))
             ('rule
              (let* ((gs (aref op 1)) (x (/ (aref op 2) 65536.0)) (y (/ (aref op 3) 65536.0)) (w (/ (aref op 4) 65536.0)) (h (/ (aref op 5) 65536.0)))
                ;; Upright rules cover whole pixels, as in the usual viewers.
                (if (aref gs 0) (paint (texit--coverage (mapcar #'cdr (texit--flatten (list (vector 'M x y) (vector 'L (+ x w) y) (vector 'L (+ x w) (+ y h)) (vector 'L x (+ y h)) [Z]) (matrix gs)))) (aref gs 1) (aref gs 8) (aref gs 10))
                  (let* ((xa (max 0 (round (* spx (- (aref op 2) x0))))) (ya (max 0 (round (* spx (- (aref op 3) y0))))) (pw (max 1 (round (* scale w)))) (ph (max 1 (round (* scale h)))) (pw (min pw (- texit--png-w xa))) (ph (min ph (- texit--png-h ya))))
                    (when (and (> pw 0) (> ph 0)) (paint (cons xa (cons ya (cons pw (cons ph (texit--bytes-of (* pw ph) 255))))) (aref gs 1) (aref gs 8) (aref gs 10)))))))
             ('path
              (let* ((gs (aref op 1)) (m (matrix gs)) (l (texit--flatten (aref op 2) m)) (k (sqrt (abs (- (* (aref m 0) (aref m 3)) (* (aref m 1) (aref m 2)))))))
                (when (aref op 3)
                  (if (consp (aref gs 1)) (fill-pattern op gs) (paint (texit--coverage (mapcar #'cdr l) (eq (aref op 3) 'evenodd)) (aref gs 1) (aref gs 8) (aref gs 10))))
                (when (aref op 4)
                  (paint (texit--coverage (texit--stroke-polys l (max 0.35 (* 0.5 k (aref gs 3))) (aref gs 4) (aref gs 5) (aref gs 6) (and (aref gs 7) (mapcar (lambda (v) (* k v)) (aref gs 7)))))
                         (if (consp (aref gs 2)) "#000000" (aref gs 2)) (aref gs 9) (aref gs 10)))))
             ('shade
              (let* ((gs (aref op 1)) (k texit--bp) (c (aref op 3)) (ox (aref op 5)) (oy (aref op 6)) (m (matrix gs)) (big 2000.0)
                     (box (if (= (aref op 2) 2) (cl-destructuring-bind (x1 y1 x2 y2) c (if (= x1 x2) (list (- big) (min y1 y2) big (max y1 y2)) (if (= y1 y2) (list (min x1 x2) (- big) (max x1 x2) big) (list (- big) (- big) big big))))
                            (let ((r (nth 5 c)) (cx (nth 3 c)) (cy (nth 4 c))) (list (- cx r) (- cy r) (+ cx r) (+ cy r)))))
                     (path (if (= (aref op 2) 2) (cl-destructuring-bind (a b cc d) box (mapcar (lambda (p) (vector (nth 2 p) (+ ox (* k (nth 0 p))) (- oy (* k (nth 1 p))))) (list (list a b 'M) (list cc b 'L) (list cc d 'L) (list a d 'L))))
                             (cl-loop for i below 72 for an = (* i (/ float-pi 36)) collect (vector (if (= i 0) 'M 'L) (+ ox (* k (+ (nth 3 c) (* (nth 5 c) (cos an))))) (- oy (* k (+ (nth 4 c) (* (nth 5 c) (sin an))))))))))
                (paint (texit--coverage (mapcar #'cdr (texit--flatten path m))) (texit--shade-function op scale x0 y0 m) (aref gs 8) (aref gs 10))))
             ('image
              (condition-case err
                  (when (aref op 6)
                    (let* ((gs (aref op 1)) (m (matrix gs)) (x (/ (aref op 2) 65536.0)) (y (/ (aref op 3) 65536.0)) (w (/ (aref op 4) 65536.0)) (h (/ (aref op 5) 65536.0))
                           (png (texit--read-png (or (texit--raster-image (aref op 6) (aref op 7)) (error "No converter for %s" (aref op 6))))) (s (texit--png-samples png)) (iw (nth 0 png)) (ih (nth 1 png)) (bits (nth 2 png)) (ty (nth 3 png)) (pal (nth 4 png))
                           (nc (pcase ty (2 3) (4 2) (6 4) (_ 1))) (row (/ (+ 7 (* iw nc bits)) 8)) (by (max 1 (/ bits 8))) (det (- (* (aref m 0) (aref m 3)) (* (aref m 1) (aref m 2))))
                           (color (lambda (px py)
                                    (let* ((ux (- (+ px 0.5) (aref m 4))) (uy (- (+ py 0.5) (aref m 5))) (tx (/ (- (* (aref m 3) ux) (* (aref m 2) uy)) det)) (ty2 (/ (- (* (aref m 0) uy) (* (aref m 1) ux)) det))
                                           (ii (max 0 (min (1- iw) (floor (* iw (/ (- tx x) w)))))) (jj (max 0 (min (1- ih) (floor (* ih (/ (- ty2 y) h)))))) (o (+ (* jj row) (* ii nc by))))
                                      (pcase ty
                                        ((or 2 6) (let ((a (if (= ty 6) (aref s (+ o (* 3 by))) 255))) (vconcat (mapcar (lambda (q) (/ (+ (* a (aref s (+ o (* q by)))) (* 255 (- 255 a))) 255)) '(0 1 2)))))
                                        (_ (let ((v (if (< bits 8) (logand (ash (aref s (+ (* jj row) (/ (* ii bits) 8))) (- (- 8 bits (% (* ii bits) 8)))) (1- (ash 1 bits))) (aref s o))))
                                             (if (= ty 3) (vector (aref pal (* 3 v)) (aref pal (+ 1 (* 3 v))) (aref pal (+ 2 (* 3 v)))) (let ((g (if (< bits 8) (/ (* 255 v) (1- (ash 1 bits))) v))) (vector g g g))))))))))
                      (paint (texit--coverage (mapcar #'cdr (texit--flatten (list (vector 'M x y) (vector 'L (+ x w) y) (vector 'L (+ x w) (+ y h)) (vector 'L x (+ y h)) [Z]) m))) color (aref gs 8) (aref gs 10))))
                (error (message "texit: %s" (error-message-string err))))))))
      (mapc #'draw ops))))

(cl-defun texit-png-write (session box file &key (dpi 150) (x0 0) (y0 0) width height)
  "Draw BOX, which belongs to SESSION, to FILE as PNG with DPI dots per inch.
X0, Y0, WIDTH and HEIGHT (sp) select a part of it."
  (texit--with-session session
    (let* ((scale (/ dpi 72.27)) (w (max 1 (ceiling (* scale (/ (or width (aref box 1)) 65536.0))))) (h (max 1 (ceiling (* scale (/ (or height (texit--box-height box)) 65536.0)))))
           (texit--png-w w) (texit--png-h h) (texit--png-buf (texit--bytes-of (* w h 3) 255)) (gray t))
      (texit--draw (texit--box-ops box) scale x0 y0)
      (let ((b texit--png-buf) (i 0) (n (* 3 w h))) (while (and gray (< i n)) (let ((v (aref b i))) (unless (and (= v (aref b (+ i 1))) (= v (aref b (+ i 2)))) (setq gray nil))) (setq i (+ i 3))))
      (let* ((nc (if gray 1 3)) (raw (texit--bytes-of (* h (1+ (* w nc))) 0)) (o 0) (i 0) (coding-system-for-write 'binary)
             (chunk (lambda (ty d) (let ((x (concat ty d))) (concat (texit--be32 (length d)) x (texit--be32 (texit--crc32 x)))))))
        (dotimes (_ h) (setq o (1+ o)) (if gray (dotimes (_ w) (aset raw o (aref texit--png-buf i)) (setq o (1+ o) i (+ i 3))) (dotimes (_ (* 3 w)) (aset raw o (aref texit--png-buf i)) (setq o (1+ o) i (1+ i)))))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert "\211PNG\r\n\032\n" (funcall chunk "IHDR" (concat (texit--be32 w) (texit--be32 h) (unibyte-string 8 (if gray 0 2) 0 0 0)))
                  (funcall chunk "pHYs" (let ((r (round (/ dpi 0.0254)))) (concat (texit--be32 r) (texit--be32 r) (unibyte-string 1))))
                  (funcall chunk "IDAT" (texit--zlib raw)) (funcall chunk "IEND" ""))
          (write-region (point-min) (point-max) file nil 'silent)))
      file)))

(provide 'texit-png)
;;; texit-png.el ends here
