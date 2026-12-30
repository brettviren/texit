;;; texit-dvi.el --- Compare texit's output with DVI files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Reads the DVI file that LaTeX makes of a document and compares the position
;; of every character with where texit puts it.  This is a stricter test than
;; comparing images: any difference in line breaking, spacing or font choice
;; shows up as a number.

;;; Code:

(require 'texit)

(defun texit-dvi-read (file)
  "Return the pages of DVI FILE, each a list of (X Y CHAR FONT) in sp."
  (let* ((s (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file) (buffer-string)))
         (p 0) (fonts (make-hash-table)) pages page (h 0) (v 0) (w 0) (x 0) (y 0) (z 0) stack (f nil) (done nil))
    (cl-labels ((u (n) (let ((r 0)) (dotimes (_ n) (setq r (+ (ash r 8) (aref s p)) p (1+ p))) r))
                (i (n) (let ((r (u n))) (if (>= r (ash 1 (1- (* 8 n)))) (- r (ash 1 (* 8 n))) r)))
                (put (c) (push (list h v c (car f)) page))
                (width (c) (let* ((tfm (nth 2 f)) (wd (aref (aref texit--fonts tfm) 2))) (or (aref wd c) 0))))
      (while (not done)
        (let ((op (u 1)))
          (cond
           ((< op 128) (put op) (setq h (+ h (width op))))
           ((<= 128 op 131) (let ((c (u (- op 127)))) (put c) (setq h (+ h (width c)))))
           ((= op 132) (let ((a (i 4)) (b (i 4))) (when (and (> a 0) (> b 0)) (push (list h v 'rule (cons a b)) page)) (setq h (+ h b))))
           ((<= 133 op 136) (put (u (- op 132))))
           ((= op 137) (let ((a (i 4)) (b (i 4))) (when (and (> a 0) (> b 0)) (push (list h v 'rule (cons a b)) page))))
           ((= op 138)) ((= op 139) (setq p (+ p 44) h 0 v 0 w 0 x 0 y 0 z 0 stack nil page nil f nil))
           ((= op 140) (push (nreverse page) pages))
           ((= op 141) (push (list h v w x y z) stack))
           ((= op 142) (pcase-let ((`(,a ,b ,c ,d ,e ,g) (pop stack))) (setq h a v b w c x d y e z g)))
           ((<= 143 op 146) (setq h (+ h (i (- op 142)))))
           ((= op 147) (setq h (+ h w))) ((<= 148 op 151) (setq w (i (- op 147)) h (+ h w)))
           ((= op 152) (setq h (+ h x))) ((<= 153 op 156) (setq x (i (- op 152)) h (+ h x)))
           ((<= 157 op 160) (setq v (+ v (i (- op 156)))))
           ((= op 161) (setq v (+ v y))) ((<= 162 op 165) (setq y (i (- op 161)) v (+ v y)))
           ((= op 166) (setq v (+ v z))) ((<= 167 op 170) (setq z (i (- op 166)) v (+ v z)))
           ((<= 171 op 234) (setq f (gethash (- op 171) fonts)))
           ((<= 235 op 238) (setq f (gethash (u (- op 234)) fonts)))
           ((<= 239 op 242) (let ((n (u (- op 238)))) (setq p (+ p n))))
           ((<= 243 op 246)
            (let* ((k (u (- op 242))) (_c (u 4)) (size (u 4)) (_d (u 4)) (a (u 1)) (l (u 1)) (name (substring s p (+ p a l))))
              (setq p (+ p a l))
              (puthash k (list name size (texit--load-font name size)) fonts)))
           ((= op 247) (setq p (+ p 13 (aref s (+ p 13)) 1)))
           ((= op 248) (setq done t))
           (t (error "Bad DVI opcode %d" op))))))
    (nreverse pages)))

(defun texit-dvi-ops (box)
  "Characters and rules of page BOX in the form of `texit-dvi-read'."
  (let ((one 4736286) r)
    (dolist (o (texit--box-ops box))
      (pcase (aref o 0)
        ('char (push (list (- (aref o 2) one) (- (aref o 3) one) (logand 255 (aref o 4)) (aref (texit--char-font (aref o 4)) 0)) r))
        ('rule (push (list (- (aref o 2) one) (- (+ (aref o 3) (aref o 5)) one) 'rule (cons (aref o 5) (aref o 4))) r))))
    (nreverse r)))

(defun texit-dvi-text (chars)
  "Readable form of CHARS, items of a page."
  (mapconcat (lambda (c) (let ((k (nth 2 c))) (cond ((eq k 'rule) "|") ((<= 33 k 126) (string k)) (t (pcase k (11 "ff") (12 "fi") (13 "fl") (14 "ffi") (_ "?")))))) chars ""))

(defun texit-dvi-same (p q)
  "Non-nil if P and Q are the same character.
Symbols that LaTeX takes from text companion fonts come from math fonts here."
  (or (eq (nth 2 p) (nth 2 q)) (string-match-p "\\`t[cs]" (nth 3 p))))

(defun texit-dvi-compare (ref new)
  "Compare page lists REF and NEW.
Return a list per page of (PAGE STATUS MAX-DX MAX-DY N DETAIL), in points."
  (cl-loop
   for i from 1 to (max (length ref) (length new))
   for a = (cl-remove 'rule (nth (1- i) ref) :key #'caddr) for b = (cl-remove 'rule (nth (1- i) new) :key #'caddr)
   collect
   (let ((n 0) (dx 0) (dy 0) (bad nil) where)
     ;; Order may differ between macro packages: sort by line, then position.
     (cl-flet ((order (l) (sort (copy-sequence l) (lambda (p q) (if (> (abs (- (nth 1 p) (nth 1 q))) 90000) (< (nth 1 p) (nth 1 q)) (< (nth 0 p) (nth 0 q)))))))
       (unless (and (= (length a) (length b)) (cl-every (lambda (p q) (texit-dvi-same p q)) a b))
         (setq a (order a) b (order b))))
     (while (and a b (not bad))
       (let ((p (pop a)) (q (pop b)))
         (if (not (texit-dvi-same p q))
             (setq bad (format "at %d: ref %S new %S" n (texit-dvi-text (cons p (take 40 a))) (texit-dvi-text (cons q (take 40 b)))))
           (let* ((tc (string-match-p "\\`t[cs]" (nth 3 p))) (ex (if tc 0 (abs (- (nth 0 p) (nth 0 q))))) (ey (if tc 0 (abs (- (nth 1 p) (nth 1 q))))))
             (when (and (null where) (or (> ex 6554) (> ey 6554)))
               (setq where (format "first at %d dx %.2f dy %.2f %S %s/%s" n (/ (- (nth 0 q) (nth 0 p)) 65536.0) (/ (- (nth 1 q) (nth 1 p)) 65536.0) (texit-dvi-text (cons p (take 30 a))) (nth 3 p) (nth 3 q))))
             (setq dx (max dx ex) dy (max dy ey))))
         (setq n (1+ n))))
     (when (and (not bad) (or a b)) (setq bad (format "%s extra: %S" (if a "ref" "new") (texit-dvi-text (take 60 (or a b))))))
     (list i (if bad 'differ (if (or (> dx 6554) (> dy 6554)) 'moved 'same)) (/ dx 65536.0) (/ dy 65536.0) n (if (and bad where) (concat where "; " bad) (or bad where))))))

(defun texit-dvi-reference (file)
  "Run LaTeX on FILE unless its DVI file is newer; return the DVI file."
  (let* ((dvi (concat (file-name-sans-extension file) ".dvi")) (default-directory (file-name-directory (expand-file-name file))))
    (when (file-newer-than-file-p file dvi)
      (dotimes (_ 3) (call-process "latex" nil nil nil "-interaction=batchmode" (file-name-nondirectory file))))
    dvi))

(defun texit-dvi-check (file)
  "Typeset FILE with texit and LaTeX; return (DOC . COMPARISON)."
  (let ((doc (texit-typeset (with-temp-buffer (insert-file-contents file) (buffer-string)) :file file)))
    (cons doc (texit-dvi-compare (texit-dvi-read (texit-dvi-reference file))
                                 (mapcar (lambda (p) (texit-dvi-ops (nth 1 p))) (texit-doc-pages doc))))))

(provide 'texit-dvi)
;;; texit-dvi.el ends here
