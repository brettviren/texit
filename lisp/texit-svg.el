;;; texit-svg.el --- SVG output -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Writes drawing operations as SVG.  User units are 1/100 TeX point, so that
;; coordinates are short integers.  Glyphs are outlines defined once per
;; document and referenced with <use>.

;;; Code:

(require 'texit-out)

(defvar texit--svg-glyphs (make-hash-table) "Cache of glyph path data by FONT<<8|CHAR.")

(defun texit--num (x)
  "Compact decimal form of X."
  (let ((r (round (* 10 x))))
    (if (= 0 (% r 10)) (number-to-string (/ r 10))
      (number-to-string (/ r 10.0)))))

(defun texit--svg-glyph-data (key)
  "SVG path data, in 1/100 pt, for glyph KEY (FONT<<8|CHAR)."
  (let ((c (gethash key texit--svg-glyphs 'none)))
    (if (not (eq c 'none)) c
      (puthash key
               (let* ((font (aref texit--fonts (ash key -8)))
                      (o (texit--char-outline font (logand key 255)))
                      (e (texit--font-outlines font))
                      (s (/ (aref font 1) 655360.0)) (sl (or (nth 2 e) 0)) (ex (or (nth 3 e) 1.0)))
                 (and o
                      (mapconcat
                       (lambda (op)
                         (let ((r (symbol-name (aref op 0))) (i 1))
                           (when (eq (aref op 0) 'Z) (setq r "z"))
                           (while (< i (length op))
                             (let ((x (aref op i)) (y (aref op (1+ i))))
                               (setq r (concat r (if (> i 1) " " "")
                                               (texit--num (* s (+ (* ex x) (* sl y)))) " "
                                               (texit--num (- (* s y))))))
                             (setq i (+ i 2)))
                           r))
                       o "")))
               texit--svg-glyphs))))

(defsubst texit--c100 (sp) (number-to-string (/ (+ (* sp 100) 32768) 65536)))
(defun texit--f100 (pt) (texit--num (* 100 pt)))

(defun texit--svg-path (ops)
  (mapconcat (lambda (op)
               (if (eq (aref op 0) 'Z) "z"
                 (concat (symbol-name (aref op 0))
                         (mapconcat #'texit--f100 (cdr (append op nil)) " "))))
             ops ""))

(defun texit--svg-matrix (m)
  (format "matrix(%s %s %s %s %s %s)" (texit--g (aref m 0)) (texit--g (aref m 1)) (texit--g (aref m 2))
          (texit--g (aref m 3)) (texit--f100 (aref m 4)) (texit--f100 (aref m 5))))
(defun texit--g (x) (format "%.5g" x))

(defun texit--xml-escape (s)
  (replace-regexp-in-string "[&<>\"]" (lambda (m) (pcase m ("&" "&amp;") ("<" "&lt;") (">" "&gt;") (_ "&quot;"))) s t t))

(defvar texit--svg-id 0)

(defun texit--data-uri (path)
  "Data URI for image file PATH, converting nothing."
  (concat "data:" (pcase (downcase (or (file-name-extension path) ""))
                    ("png" "image/png") ((or "jpg" "jpeg") "image/jpeg") ("svg" "image/svg+xml") (_ "application/octet-stream"))
          ";base64," (base64-encode-string (texit--bytes path) t)))

(cl-defun texit--svg (ops width height &key (scale 1.0) (x0 0) (y0 0) fg bg (unit "pt") links)
  "Return an SVG document string for OPS.
WIDTH and HEIGHT are in sp, as is the origin X0, Y0.  SCALE multiplies the
nominal size; UNIT is \"pt\", or \"px\" for display.  FG replaces black; BG
fills the background.  LINKS non-nil makes hyperlinks active."
  (let ((defs nil) (body nil) (seen (make-hash-table)) (state nil) (open nil)
        (fg (or fg "#000000")) (clips nil) (pats nil))
    (cl-labels
        ((col (c) (cond ((equal c "#000000") fg)
                        ((consp c) (or (cdr (assoc c pats)) (pattern c)))
                        (t c)))
         (pattern (c)
           (let* ((o (aref texit--pdf-objs (nth 1 c))) (attr (or (nth 2 o) "")) (id (format "p%d" (cl-incf texit--svg-id)))
                  (bb (texit--pdf-nums "BBox" attr)) (mt (texit--pdf-nums "Matrix" attr))
                  (xs (if (string-match "/XStep\\s-*\\([-.0-9]+\\)" attr) (string-to-number (match-string 1 attr)) 1))
                  (ys (if (string-match "/YStep\\s-*\\([-.0-9]+\\)" attr) (string-to-number (match-string 1 attr)) 1))
                  (k texit--bp)
                  (sub (let ((texit--ops nil) (texit--gs (texit--with (texit--with texit--gs0 1 (nth 2 c)) 2 (nth 2 c)))
                             (texit--gs-stack nil) (texit--opath nil))
                         (texit--literal (or (nth 1 o) "") 0.0 0.0) (nreverse texit--ops))))
             (push (format "<pattern id=\"%s\" patternUnits=\"userSpaceOnUse\" x=\"0\" y=\"0\" width=\"%s\" height=\"%s\" patternTransform=\"translate(%s %s)\"><g transform=\"translate(%s %s)\">%s</g></pattern>"
                           id
                           (texit--f100 (* k xs)) (texit--f100 (* k ys))
                           (texit--f100 (* k (+ (or (nth 4 mt) 0) (nth 0 bb)))) (texit--f100 (- (* k (+ (or (nth 5 mt) 0) (nth 3 bb)))))
                           (texit--f100 (- (* k (nth 0 bb)))) (texit--f100 (* k (nth 3 bb)))
                           ;; The cell may be larger than the step: repeat it so that the overlaps show.
                           (let ((cell (mapconcat (lambda (op) (if (eq (aref op 0) 'path) (path-elt op t) "")) sub ""))
                                 (nx (min 8 (max 1 (ceiling (- (nth 2 bb) (nth 0 bb) 0.01) xs))))
                                 (ny (min 8 (max 1 (ceiling (- (nth 3 bb) (nth 1 bb) 0.01) ys)))))
                             (cl-loop for i below nx concat
                                      (cl-loop for j below ny concat
                                               (if (= 0 i j) cell
                                                 (format "<g transform=\"translate(%s %s)\">%s</g>"
                                                         (texit--f100 (- (* i k xs))) (texit--f100 (- (* j k ys))) cell))))))
                   defs)
             (push (cons c (format "url(#%s)" id)) pats)
             (format "url(#%s)" id)))
         (clip (cl)
           ;; Return the id for clip list CL.
           (or (cdr (assq cl clips))
               (let* ((e (car cl)) (outer (and (cdr cl) (clip (cdr cl)))) (id (format "c%d" (cl-incf texit--svg-id))))
                 (push (format "<clipPath id=\"%s\"%s><path%s%s d=\"%s\"/></clipPath>" id
                               (if outer (format " clip-path=\"url(#%s)\"" outer) "")
                               (if (nth 1 e) (format " transform=\"%s\"" (texit--svg-matrix (nth 1 e))) "")
                               (if (nth 2 e) " clip-rule=\"evenodd\"" "")
                               (texit--svg-path (nth 0 e)))
                       defs)
                 (push (cons cl id) clips) id)))
         (set-state (gs)
           (unless (eq gs state)
             (unless (and state (equal gs state))
               (when open (push (make-string 0 ?x) body) (push open body))
               (let ((m (aref gs 0)) (cl (aref gs 10)))
                 (push (concat (if cl (format "<g clip-path=\"url(#%s)\">" (clip cl)) "")
                               "<g fill=\"" (col (aref gs 1)) "\""
                               (if m (format " transform=\"%s\"" (texit--svg-matrix m)) "")
                               (if (< (aref gs 8) 1.0) (format " fill-opacity=\"%s\"" (texit--g (aref gs 8))) "")
                               ">")
                       body)
                 (setq open (if cl "</g></g>" "</g>"))))
             (setq state gs)))
         (path-elt (op &optional nofg)
           (let* ((gs (aref op 1)) (fill (aref op 3)) (stroke (aref op 4)))
             (concat "<path"
                     (cond ((null fill) " fill=\"none\"") ((eq fill 'evenodd) " fill-rule=\"evenodd\"") (t ""))
                     (if (and fill nofg) (format " fill=\"%s\"" (aref gs 1)) "")
                     (if stroke
                         (concat (format " stroke=\"%s\" stroke-width=\"%s\"" (if nofg (aref gs 2) (col (aref gs 2)))
                                         (texit--f100 (max 0.05 (aref gs 3))))
                                 (pcase (aref gs 4) (1 " stroke-linecap=\"round\"") (2 " stroke-linecap=\"square\"") (_ ""))
                                 (pcase (aref gs 5) (1 " stroke-linejoin=\"round\"") (2 " stroke-linejoin=\"bevel\"") (_ ""))
                                 (if (/= (aref gs 6) 4.0) (format " stroke-miterlimit=\"%s\"" (texit--g (aref gs 6))) "")
                                 (if (aref gs 7) (format " stroke-dasharray=\"%s\" stroke-dashoffset=\"%s\""
                                                         (mapconcat #'texit--f100 (cdr (aref gs 7)) ",")
                                                         (texit--f100 (car (aref gs 7))))
                                   "")
                                 (if (< (aref gs 9) 1.0) (format " stroke-opacity=\"%s\"" (texit--g (aref gs 9))) ""))
                       "")
                     " d=\"" (texit--svg-path (aref op 2)) "\"/>"))))
      (dolist (op ops)
        (pcase (aref op 0)
          ('char
           (let* ((n (aref op 4)) (key (logand n 1048575)))
             (set-state (aref op 1))
             (when (texit--svg-glyph-data key)
               (puthash key t seen)
               (push (concat "<use xlink:href=\"#g" (number-to-string key) "\" x=\"" (texit--c100 (aref op 2))
                             "\" y=\"" (texit--c100 (aref op 3)) "\"/>")
                     body))))
          ('rule
           (set-state (aref op 1))
           (push (format "<path d=\"M%s %sh%sv%sh-%sz\"/>" (texit--c100 (aref op 2)) (texit--c100 (aref op 3))
                         (texit--c100 (aref op 4)) (texit--c100 (aref op 5)) (texit--c100 (aref op 4)))
                 body))
          ('path (set-state (aref op 1)) (push (path-elt op) body))
          ('image
           (set-state (aref op 1))
           (when (aref op 6)
             (push (format "<image x=\"%s\" y=\"%s\" width=\"%s\" height=\"%s\" preserveAspectRatio=\"none\" xlink:href=\"%s\"/>"
                           (texit--c100 (aref op 2)) (texit--c100 (aref op 3)) (texit--c100 (aref op 4)) (texit--c100 (aref op 5))
                           (texit--data-uri (texit--displayable-image (aref op 6) (aref op 7))))
                   body)))
          ('shade
           (set-state (aref op 1))
           (let* ((id (format "s%d" (cl-incf texit--svg-id))) (c (aref op 3)) (k texit--bp) (ox (aref op 5)) (oy (aref op 6))
                  (sx (lambda (v) (texit--f100 (+ ox (* k v))))) (sy (lambda (v) (texit--f100 (- oy (* k v)))))
                  (stops (mapconcat (lambda (s) (format "<stop offset=\"%.4f\" stop-color=\"%s\"/>" (car s) (cdr s))) (aref op 4) "")))
             (if (= (aref op 2) 2)
                 (let ((x1 (nth 0 c)) (y1 (nth 1 c)) (x2 (nth 2 c)) (y2 (nth 3 c)))
                   (push (format "<linearGradient id=\"%s\" gradientUnits=\"userSpaceOnUse\" x1=\"%s\" y1=\"%s\" x2=\"%s\" y2=\"%s\">%s</linearGradient>"
                                 id (funcall sx x1) (funcall sy y1) (funcall sx x2) (funcall sy y2) stops) defs)
                   (let* ((big 2000) (a (if (= x1 x2) (list (- big) (min y1 y2) big (max y1 y2)) (list (min x1 x2) (- big) (max x1 x2) big))))
                     (push (format "<path fill=\"url(#%s)\" d=\"M%s %sL%s %sL%s %sL%s %sz\"/>" id
                                   (funcall sx (nth 0 a)) (funcall sy (nth 1 a)) (funcall sx (nth 2 a)) (funcall sy (nth 1 a))
                                   (funcall sx (nth 2 a)) (funcall sy (nth 3 a)) (funcall sx (nth 0 a)) (funcall sy (nth 3 a)))
                           body)))
               (push (format "<radialGradient id=\"%s\" gradientUnits=\"userSpaceOnUse\" fx=\"%s\" fy=\"%s\" cx=\"%s\" cy=\"%s\" r=\"%s\">%s</radialGradient>"
                             id (funcall sx (nth 0 c)) (funcall sy (nth 1 c)) (funcall sx (nth 3 c)) (funcall sy (nth 4 c))
                             (texit--f100 (* k (nth 5 c))) stops) defs)
               (push (format "<circle fill=\"url(#%s)\" cx=\"%s\" cy=\"%s\" r=\"%s\"/>" id (funcall sx (nth 3 c)) (funcall sy (nth 4 c))
                             (texit--f100 (* k (nth 5 c)))) body))))
          ('link
           (when links
             (when open (push open body) (setq open nil state nil))
             (push (format "<a xlink:href=\"%s\"><path fill=\"#fff\" fill-opacity=\"0\" d=\"M%s %sh%sv%sh-%sz\"/></a>"
                           (texit--xml-escape (aref op 1)) (texit--c100 (aref op 2)) (texit--c100 (aref op 3))
                           (texit--c100 (aref op 4)) (texit--c100 (aref op 5)) (texit--c100 (aref op 4)))
                   body)))))
      (when open (push open body))
      (maphash (lambda (key _)
                 (push (concat "<path id=\"g" (number-to-string key) "\" d=\"" (texit--svg-glyph-data key) "\"/>") defs))
               seen)
      (let ((w (/ (* scale width) 65536.0)) (h (/ (* scale height) 65536.0)))
        ;; SVG's pt is the big point.
        (when (equal unit "pt") (setq w (/ w texit--bp) h (/ h texit--bp)))
        (concat (format "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%.3f%s\" height=\"%.3f%s\" viewBox=\"%s %s %s %s\">"
                        w unit h unit (texit--c100 x0) (texit--c100 y0) (texit--c100 width) (texit--c100 height))
                (if defs (concat "<defs>" (mapconcat #'identity (nreverse defs) "") "</defs>") "")
                (if bg (format "<rect x=\"%s\" y=\"%s\" width=\"100%%\" height=\"100%%\" fill=\"%s\"/>" (texit--c100 x0) (texit--c100 y0) bg) "")
                (mapconcat #'identity (nreverse body) "")
                "</svg>")))))

(declare-function texit--raster-image "texit-pdf")
(defun texit--displayable-image (path page)
  "Return a file for PATH, or its PAGE, that SVG can embed."
  (if (member (downcase (or (file-name-extension path) "")) '("png" "jpg" "jpeg" "gif")) path
    (or (texit--raster-image path page) path)))

(provide 'texit-svg)
;;; texit-svg.el ends here
