;;; texit-fonts.el --- TeX fonts: metrics, outlines, files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Reads TFM metrics and Type 1 (PFB) outlines.  Common fonts are bundled in
;; the "fonts" directory; others are found in an installed TeX tree, by
;; reading its ls-R file databases.  No TeX program is run.
;;
;; A loaded font is a vector:
;;  0 name  1 size(sp)  2 widths  3 heights  4 depths  5 italics
;;  6 next-larger/extensible  7 lig/kern  8 design size  9 params
;;  10 hyphenchar  11 skewchar  12 space glue node  13 outline font (lazy)
;;  14 inverse ligature map (lazy)

;;; Code:

(require 'texit-core)

(defconst texit-lisp-directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory of texit's Lisp files.")

(defconst texit-directory
  (if (file-directory-p (expand-file-name "tex" texit-lisp-directory))
      texit-lisp-directory
    (file-name-directory (directory-file-name texit-lisp-directory)))
  "Directory that has texit's \"tex\" and \"fonts\" directories.
In an installed package they are beside the Lisp files, in the source tree
one level up.")

(defcustom texit-texmf-trees nil
  "TeX trees (texmf directories) to search for packages and fonts.
When nil, the usual places are searched.  Only files are read; no TeX
program is ever run."
  :type (quote (repeat directory)) :group (quote texit))

(defvar texit--trees 'unset)

(defun texit--trees ()
  "Existing TeX trees."
  (when (eq texit--trees 'unset)
    (setq texit--trees
          (cl-remove-if-not
           #'file-directory-p
           (delete-dups
            (or (mapcar #'expand-file-name texit-texmf-trees)
                (append
                 (list (expand-file-name "~/texmf") "/usr/local/share/texmf")
                 (when-let* ((d (getenv "TEXMFDIST"))) (list d))
                 '("/usr/share/texmf" "/usr/share/texlive/texmf-dist"
                   "/usr/share/texmf-dist")
                 (reverse (file-expand-wildcards "/usr/local/texlive/*/texmf-dist"))
                 (file-expand-wildcards "/usr/local/texlive/texmf-local")
                 (file-expand-wildcards "/Library/TeX/Root/texmf-dist")
                 (list (expand-file-name "~/Library/texmf"))
                 '("/var/lib/texmf")))))))
  texit--trees)

(defvar texit--tree-files (make-hash-table :test #'equal)
  "Cache of file name to path (or `none').")

(defun texit--lsr-buffer ()
  "Buffer holding the concatenated ls-R databases, with absolute directories."
  (or (get-buffer " *texit-ls-R*")
      (with-current-buffer (get-buffer-create " *texit-ls-R*" t)
        (set-buffer-multibyte nil)
        (dolist (tree (texit--trees))
          (let ((f (expand-file-name "ls-R" tree)))
            (goto-char (point-max))
            (cond
             ((file-readable-p f)
              (insert "\n%%TREE " tree "\n")
              (insert-file-contents-literally f)
              (goto-char (point-max)))
             (t
              ;; No database, eg a personal tree: make the listing ourselves.
              (insert "\n%%TREE " tree "\n")
              (dolist (p (ignore-errors
                           (directory-files-recursively tree "\\.\\(sty\\|tex\\|cls\\|def\\|tfm\\|pfb\\|enc\\|clo\\|cfg\\|ltx\\|map\\)\\'")))
                (insert "./" (file-name-directory (file-relative-name p tree)) ":\n"
                        (file-name-nondirectory p) "\n"))))))
        (current-buffer))))

(defun texit--find-in-trees (name)
  "Find the file called NAME in the TeX trees."
  (let ((c (gethash name texit--tree-files)))
    (cond
     ((eq c 'none) nil)
     (c c)
     (t
      (let ((best nil) (best-score -1) (case-fold-search nil))
        (when (texit--trees)
          (with-current-buffer (texit--lsr-buffer)
            (goto-char (point-min))
            (while (search-forward (concat "\n" name "\n") nil t)
              (save-excursion
                (forward-line -1)
                (let* ((tree (save-excursion
                               (when (re-search-backward "^%%TREE \\(.*\\)$" nil t)
                                 (match-string 1))))
                       (dir (when (re-search-backward "^\\(?:\\./\\)?\\(.*?\\)/?:$" nil t)
                              (match-string 1)))
                       (path (and tree dir (concat tree "/" dir "/" name)))
                       (score (cond ((null path) -1)
                                    ((string-match-p "/\\(doc\\|source\\)/" path) 0)
                                    ((string-match-p "/tex/latex/" path) 5)
                                    ((string-match-p "/tex/generic/" path) 4)
                                    ((string-match-p "/tex/plain/" path) 3)
                                    ((string-match-p "/tex/" path) 1)
                                    ((string-match-p "/pdftex/" path) 4)
                                    (t 3))))
                  (when (> score best-score)
                    (setq best path best-score score))))
              (forward-char -1))))
        (when best
          (setq best (decode-coding-string best 'utf-8))
          (unless (file-readable-p best) (setq best nil)))
        (puthash name (or best 'none) texit--tree-files)
        best)))))

(defun texit--find-file (name &optional exts)
  "Find input file NAME, trying each extension of EXTS.
Looks in the document's directory, the bundled files, and the TeX trees."
  (let (r)
    (dolist (e (or exts '("")))
      (unless r
        (let* ((n (concat name e))
               (local (expand-file-name n (or texit--input-dir default-directory))))
          (setq r (cond ((string-match-p "\\`\\'" name) nil)
                        ((and (file-regular-p local) (file-readable-p local)) local)
                        ((let ((b (expand-file-name n (expand-file-name "tex" texit-directory))))
                           (and (file-regular-p b) b)))
                        ((file-name-absolute-p n) nil)
                        (t (let ((p (texit--find-in-trees (file-name-nondirectory n))))
                             (and p
                                  (or (not (file-name-directory n))
                                      (string-suffix-p (concat "/" n) p))
                                  p))))))))
    r))

(defvar texit--file-cache (make-hash-table :test #'equal)
  "Map from path to (MTIME . CHARS).")

(defun texit--file-string (path)
  "Contents of PATH, decoded."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-auto-unix))
      (insert-file-contents path)
      (goto-char (point-min))
      (while (search-forward "\r" nil t)
        (replace-match (if (eq (char-after) ?\n) "" "\n") t t))
      (buffer-string))))

(defvar texit--files-read nil "Files read so far that may change.")

(defun texit--file-source (path)
  "Characters of file PATH as a vector."
  (unless (string-prefix-p "/usr" path) (cl-pushnew path texit--files-read :test #'equal))
  (let ((c (gethash path texit--file-cache))
        (mt (file-attribute-modification-time (file-attributes path))))
    (if (and c (equal (car c) mt)) (cdr c)
      (let ((v (vconcat (texit--file-string path))))
        (when (string-prefix-p "/usr" path) (puthash path (cons mt v) texit--file-cache))
        v))))

(defun texit--font-file (name ext)
  "Find font file NAME with extension EXT."
  (let ((b (expand-file-name (concat "fonts/" name ext) texit-directory)))
    (if (file-readable-p b) b
      (texit--find-in-trees (concat name ext)))))

(defun texit--bytes (path)
  "Contents of file PATH as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

;;;; TFM

(defvar texit--tfm-cache (make-hash-table :test #'equal))

(defun texit--read-tfm (name)
  "Read and parse the metrics of font NAME; nil if missing.
Values are unscaled fixwords."
  (let ((c (gethash name texit--tfm-cache 'none)))
    (if (not (eq c 'none)) c
      (puthash name
               (let ((f (texit--font-file name ".tfm")))
                 (and f (texit--parse-tfm (texit--bytes f))))
               texit--tfm-cache))))

(defun texit--parse-tfm (s)
  (cl-flet* ((u16 (i) (+ (* 256 (aref s i)) (aref s (1+ i))))
             (fix (i) (let ((v (+ (ash (aref s i) 24) (ash (aref s (+ i 1)) 16)
                                  (ash (aref s (+ i 2)) 8) (aref s (+ i 3)))))
                        (if (>= v #x80000000) (- v #x100000000) v))))
    (let* ((lh (u16 2)) (bc (u16 4)) (ec (u16 6)) (nw (u16 8)) (nh (u16 10))
           (nd (u16 12)) (ni (u16 14)) (nl (u16 16)) (nk (u16 18)) (ne (u16 20))
           (np (u16 22))
           (char (+ 24 (* 4 lh))) (width (+ char (* 4 (1+ (- ec bc)))))
           (height (+ width (* 4 nw))) (depth (+ height (* 4 nh)))
           (ital (+ depth (* 4 nd))) (lig (+ ital (* 4 ni))) (kern (+ lig (* 4 nl)))
           (ext (+ kern (* 4 nk))) (par (+ ext (* 4 ne)))
           (w (make-vector 256 nil)) (h (make-vector 256 0)) (d (make-vector 256 0))
           (ic (make-vector 256 0)) (big (make-vector 256 nil)) (lk (make-vector 256 nil))
           (params (make-vector (max np 7) 0)))
      (cl-loop
       for c from bc to ec
       for i = (+ char (* 4 (- c bc)))
       for wi = (aref s i)
       unless (= wi 0) do
       (let* ((hd (aref s (+ i 1))) (it (aref s (+ i 2))) (tag (logand it 3))
              (rem (aref s (+ i 3))))
         (aset w c (fix (+ width (* 4 wi))))
         (aset h c (fix (+ height (* 4 (ash hd -4)))))
         (aset d c (fix (+ depth (* 4 (logand hd 15)))))
         (aset ic c (fix (+ ital (* 4 (ash it -2)))))
         (pcase tag
           (1 (let ((k rem) (go t) al)
                (let ((j (+ lig (* 4 k))))
                  (when (> (aref s j) 128)
                    (setq k (+ (* 256 (aref s (+ j 2))) (aref s (+ j 3))))))
                (while (and go (< k nl))
                  (let* ((j (+ lig (* 4 k))) (skip (aref s j)) (nxt (aref s (+ j 1)))
                         (op (aref s (+ j 2))) (r (aref s (+ j 3))))
                    (unless (or (> skip 128) (assq nxt al))
                      (push (cons nxt (if (>= op 128)
                                          (fix (+ kern (* 4 (+ (* 256 (- op 128)) r))))
                                        (cons op r)))
                            al))
                    (if (>= skip 128) (setq go nil) (setq k (+ k 1 skip)))))
                (aset lk c (nreverse al))))
           (2 (aset big c rem))
           (3 (let ((j (+ ext (* 4 rem))))
                (aset big c (vector (aref s j) (aref s (+ j 1)) (aref s (+ j 2)) (aref s (+ j 3)))))))))
      (dotimes (i np) (aset params i (fix (+ par (* 4 i)))))
      (vector w h d ic big lk params (fix 28)))))

(defun texit--scale-fix (v size)
  "Scale fixword V (2^20 units) to font SIZE exactly as TeX does."
  (let ((z size) (alpha 16))
    (while (>= z 8388608) (setq z (/ z 2) alpha (* 2 alpha)))
    (let* ((beta (/ 256 alpha)) (u (logand v #xffffffff))
           (b (logand (ash u -16) 255)) (c (logand (ash u -8) 255)) (d (logand u 255))
           (sw (/ (+ (/ (+ (/ (* d z) 256) (* c z)) 256) (* b z)) beta)))
      (if (< v 0) (- sw (* alpha z)) sw))))

(defvar texit--font-ids (make-hash-table :test #'equal))

(defconst texit--font-substitutes
  '(("cmmi" . "cmmi") ("cmsy" . "cmsy"))
  "Unused; reserved for font name aliases.")

(defun texit--load-font (name size)
  "Load font NAME at SIZE sp (negative: -SIZE/1000 of its design size).
Return the font number, or nil when its metrics are missing."
  (let* ((tfm (texit--read-tfm name))
         (ds (and tfm (/ (aref tfm 7) 16)))
         (size (and tfm (cond ((null size) ds)
                              ((< size 0) (/ (+ (* ds (- size)) 500) 1000)) (t size))))
         (key (cons name size)))
    (when tfm
      (or (gethash key texit--font-ids)
          (let* ((sc (lambda (v) (and v (texit--scale-fix v size))))
                 (id texit--nfonts)
                 (font (vector
                        name size
                        (vconcat (mapcar sc (aref tfm 0))) (vconcat (mapcar sc (aref tfm 1)))
                        (vconcat (mapcar sc (aref tfm 2))) (vconcat (mapcar sc (aref tfm 3)))
                        (aref tfm 4)
                        (vconcat
                         (mapcar (lambda (al)
                                   (mapcar (lambda (e)
                                             (cons (car e)
                                                   (if (integerp (cdr e))
                                                       (vector (texit$ N-KERN) (funcall sc (cdr e)) 0)
                                                     (cdr e))))
                                           al))
                                 (aref tfm 5)))
                        ds
                        (let ((p (vconcat (mapcar sc (aref tfm 6)))))
                          ;; The slant is a pure number, not scaled by size.
                          (when (> (length p) 0) (aset p 0 (/ (aref (aref tfm 6) 0) 16)))
                          p)
                        ?- -1 nil nil nil)))
            (setq texit--nfonts (1+ id))
            (setq texit--fonts (texit--grow texit--fonts id))
            (aset texit--fonts id font)
            (puthash key id texit--font-ids)
            id)))))

(when (= texit--nfonts 0)
  (aset texit--fonts 0 (vector "nullfont" 0 (make-vector 256 nil) (make-vector 256 0)
                               (make-vector 256 0) (make-vector 256 0) (make-vector 256 nil)
                               (make-vector 256 nil) 0 (make-vector 7 0) -1 -1 nil nil nil))
  (setq texit--nfonts 1))

;;;; Type 1 fonts
;;
;; An outline font is a vector [NAME ENCODING CHARSTRINGS SUBRS GLYPHS PATH
;; SLANT EXTEND], where ENCODING is a vector of glyph names, CHARSTRINGS a hash
;; from name to encrypted code, and GLYPHS caches decoded outlines.

(defun texit--t1-decrypt (s start end r skip)
  "Decrypt bytes START..END of S with key R, dropping SKIP bytes."
  (let* ((n (- end start)) (out (make-string (max 0 (- n skip)) 0)) (i 0) c)
    (while (< i n)
      (setq c (aref s (+ start i)))
      (when (>= i skip) (aset out (- i skip) (logxor c (ash r -8))))
      (setq r (logand (+ (* (+ c r) 52845) 22719) 65535)
            i (1+ i)))
    out))

(defun texit--pfb-segments (s)
  "Return the (ASCII . BINARY) parts of PFB data S."
  (let ((i 0) (n (length s)) asc bin)
    (if (/= (aref s 0) 128)
        ;; PFA, or raw: find eexec.
        (let ((e (string-match "currentfile eexec[\r\n]+" s)))
          (setq e (match-end 0))
          (ignore e)
          (cons (substring s 0 e) (texit--unhex (substring s e))))
      (while (and (< i n) (= (aref s i) 128) (< (aref s (1+ i)) 3))
        (let* ((ty (aref s (1+ i)))
               (len (+ (aref s (+ i 2)) (ash (aref s (+ i 3)) 8) (ash (aref s (+ i 4)) 16)
                       (ash (aref s (+ i 5)) 24)))
               (part (substring s (+ i 6) (+ i 6 len))))
          (if (= ty 2) (setq bin (concat bin part))
            (unless bin (setq asc (concat asc part))))
          (setq i (+ i 6 len))))
      (cons asc bin))))

(defun texit--unhex (s)
  (let ((h (replace-regexp-in-string "[^0-9A-Fa-f]" "" s)))
    (apply #'unibyte-string
           (cl-loop for i from 0 below (1- (length h)) by 2
                    collect (string-to-number (substring h i (+ i 2)) 16)))))

(defvar texit--t1-cache (make-hash-table :test #'equal))

(defun texit--load-t1 (path)
  "Parse the Type 1 font file PATH."
  (or (gethash path texit--t1-cache)
      (let* ((segs (texit--pfb-segments (texit--bytes path)))
             (asc (car segs)) (enc (make-vector 256 nil))
             (priv (texit--t1-decrypt (cdr segs) 0 (length (cdr segs)) 55665 4))
             (chars (make-hash-table :test #'equal)) (subrs nil) (leniv 4) (i 0)
             (case-fold-search nil)
             (name (if (string-match "/FontName\\s-*/\\([^ \t\r\n]+\\)" asc) (match-string 1 asc) "font")))
        (while (string-match "dup\\s-+\\([0-9]+\\)\\s-*/\\([^ \t\r\n]+\\)\\s-+put" asc i)
          (aset enc (logand 255 (string-to-number (match-string 1 asc))) (match-string 2 asc))
          (setq i (match-end 0)))
        (when (string-match "/lenIV\\s-+\\([0-9]+\\)" priv)
          (setq leniv (string-to-number (match-string 1 priv))))
        (when (string-match "/Subrs\\s-+\\([0-9]+\\)" priv)
          (setq subrs (make-vector (string-to-number (match-string 1 priv)) nil)
                i (match-end 0))
          (let ((cs (or (string-match "/CharStrings" priv i) (length priv))))
            (while (and (string-match "dup\\s-+\\([0-9]+\\)\\s-+\\([0-9]+\\)\\s-+\\(?:RD\\|-|\\) " priv i)
                        (< (match-beginning 0) cs))
              (let ((k (string-to-number (match-string 1 priv)))
                    (len (string-to-number (match-string 2 priv))) (b (match-end 0)))
                (when (< k (length subrs)) (aset subrs k (substring priv b (+ b len))))
                (setq i (+ b len))
                (when (> i cs) (setq cs (or (string-match "/CharStrings" priv i) (length priv))))))))
        (when (string-match "/CharStrings" priv i)
          (setq i (match-end 0))
          (while (string-match "/\\([^ \t\r\n]+\\)\\s-+\\([0-9]+\\)\\s-+\\(?:RD\\|-|\\) " priv i)
            (let ((g (match-string 1 priv)) (len (string-to-number (match-string 2 priv)))
                  (b (match-end 0)))
              (puthash g (substring priv b (+ b len)) chars)
              (setq i (+ b len)))))
        (puthash path
                 (vector name enc chars subrs (make-hash-table :test #'equal) path leniv nil)
                 texit--t1-cache))))

(defvar texit--standard-encoding
  '((65 "A") (194 "acute") (193 "grave") (195 "circumflex") (196 "tilde") (197 "macron")
    (198 "breve") (199 "dotaccent") (200 "dieresis") (202 "ring") (203 "cedilla")
    (205 "hungarumlaut") (206 "ogonek") (207 "caron") (245 "dotlessi")))

(defun texit--std-name (c)
  (or (cadr (assq c texit--standard-encoding))
      (and (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z))) (char-to-string c))))

(defun texit--glyph-outline (t1 gname)
  "Outline of glyph GNAME in outline font T1.
A list of operations [M x y], [L x y], [C x1 y1 x2 y2 x3 y3] and [Z], in
font units (1000 per em)."
  (let ((c (gethash gname (aref t1 4) 'none)))
    (if (not (eq c 'none)) c
      (let ((code (gethash gname (aref t1 2))))
        (puthash gname (and code (texit--t1-run t1 code)) (aref t1 4))))))

(defun texit--t1-run (t1 code)
  "Interpret charstring CODE of T1 and return its outline."
  (let ((x 0) (y 0) (stack nil) (ps nil) (path nil) (open nil)
        (flex nil) (flexpts nil) (subrs (aref t1 3)) (leniv (aref t1 6)) (done nil))
    (cl-labels
        ((args () (prog1 (nreverse stack) (setq stack nil)))
         (close () (when open (push [Z] path) (setq open nil)))
         (rmove (dx dy)
           (setq x (+ x dx) y (+ y dy))
           (if flex (push (cons x y) flexpts)
             (close)
             (push (vector 'M x y) path) (setq open t)))
         (rline (dx dy) (setq x (+ x dx) y (+ y dy)) (push (vector 'L x y) path))
         (rcurve (a b c d e f)
           (let* ((x1 (+ x a)) (y1 (+ y b)) (x2 (+ x1 c)) (y2 (+ y1 d)))
             (setq x (+ x2 e) y (+ y2 f))
             (push (vector 'C x1 y1 x2 y2 x y) path)))
         (run (enc)
           (let* ((s (texit--t1-decrypt enc 0 (length enc) 4330 leniv))
                  (n (length s)) (i 0) (ret nil) b)
             (while (and (< i n) (not ret) (not done))
               (setq b (aref s i) i (1+ i))
               (cond
                ((>= b 32)
                 (push (cond ((<= b 246) (- b 139))
                             ((<= b 250) (prog1 (+ (* 256 (- b 247)) (aref s i) 108) (setq i (1+ i))))
                             ((<= b 254) (prog1 (- (* -256 (- b 251)) (aref s i) 108) (setq i (1+ i))))
                             (t (let ((v (+ (ash (aref s i) 24) (ash (aref s (+ i 1)) 16)
                                            (ash (aref s (+ i 2)) 8) (aref s (+ i 3)))))
                                  (setq i (+ i 4))
                                  (if (>= v #x80000000) (- v #x100000000) v))))
                       stack))
                (t
                 (pcase b
                   ((or 1 3) (setq stack nil))
                   (4 (rmove 0 (car (args))))
                   (5 (apply #'rline (args)))
                   (6 (rline (car (args)) 0))
                   (7 (rline 0 (car (args))))
                   (8 (apply #'rcurve (args)))
                   (9 (close) (setq stack nil))
                   (10 (let ((k (pop stack)))
                         (when (and (>= k 0) (< k (length subrs)) (aref subrs k))
                           (run (aref subrs k)))))
                   (11 (setq ret t))
                   (13 (let ((a (args))) (setq x (car a) y 0)))
                   (14 (close) (setq done t))
                   (21 (apply #'rmove (args)))
                   (22 (rmove (car (args)) 0))
                   (30 (let ((a (args))) (rcurve 0 (nth 0 a) (nth 1 a) (nth 2 a) (nth 3 a) 0)))
                   (31 (let ((a (args))) (rcurve (nth 0 a) 0 (nth 1 a) (nth 2 a) 0 (nth 3 a))))
                   (12
                    (setq b (aref s i) i (1+ i))
                    (pcase b
                      ((or 0 1 2) (setq stack nil))
                      (6 (let* ((a (args)) (asb (nth 0 a)) (adx (nth 1 a)) (ady (nth 2 a))
                                (base (progn (puthash 'parts (append (list (texit--std-name (nth 3 a)) (texit--std-name (nth 4 a))) (gethash 'parts (aref t1 4))) (aref t1 4))
                                             (texit--glyph-outline t1 (texit--std-name (nth 3 a)))))
                                (acc (texit--glyph-outline t1 (texit--std-name (nth 4 a))))
                                (sbx x))
                           (setq path (append (reverse (texit--shift-outline acc (- (+ sbx adx) asb) ady))
                                              (reverse base))
                                 open nil done t)))
                      (7 (let ((a (args))) (setq x (nth 0 a) y (nth 1 a))))
                      (12 (let* ((d (pop stack)) (m (pop stack))) (push (/ (float m) d) stack)))
                      (16 (let* ((o (pop stack)) (k (pop stack)) (a nil))
                            (dotimes (_ k) (push (pop stack) a))
                            ;; A is in the order pushed.
                            (pcase o
                              (1 (setq flex t flexpts nil))
                              (2 nil)
                              (0 (let ((p (nreverse flexpts)))
                                   (setq flex nil)
                                   (when (>= (length p) 7)
                                     (cl-destructuring-bind (p0 p1 p2 p3 p4 p5 p6 &rest rest) p (ignore p0 rest)
                                       (push (vector 'C (car p1) (cdr p1) (car p2) (cdr p2) (car p3) (cdr p3)) path)
                                       (push (vector 'C (car p4) (cdr p4) (car p5) (cdr p5) (car p6) (cdr p6)) path)))
                                   (setq ps (list (nth 1 a) (nth 2 a)))
                                   (setq ps (list (nth 2 a) (nth 1 a)))))
                              (3 (setq ps (list 3)))
                              (_ (setq ps a)))))
                      (17 (push (or (pop ps) 0) stack))
                      (33 (setq stack nil))
                      (_ (setq stack nil))))
                   (_ (setq stack nil)))))))))
      (run code)
      (close)
      (nreverse path))))

(defun texit--shift-outline (path dx dy)
  (mapcar (lambda (op)
            (let ((v (copy-sequence op)) (i 1))
              (while (< i (length v))
                (aset v i (+ (aref v i) dx)) (aset v (1+ i) (+ (aref v (1+ i)) dy))
                (setq i (+ i 2)))
              v))
          path))

;;;; From TeX fonts to outline fonts

(defun texit--map-entry (tfm)
  "Look up TFM name in pdftex.map; return (PFB ENC SLANT EXTEND) or nil."
  (let ((f (texit--find-in-trees "pdftex.map")))
    (when f
      (with-current-buffer
          (or (get-buffer " *texit-map*")
              (with-current-buffer (get-buffer-create " *texit-map*" t)
                (insert "\n") (insert-file-contents-literally f nil) (goto-char (point-min))
                (current-buffer)))
        (goto-char (point-min))
        (let ((case-fold-search nil))
          (when (re-search-forward (concat "^" (regexp-quote tfm) "[ \t].*$") nil t)
            (let ((l (match-string 0)) pfb enc slant ext)
              (when (string-match "<<?\\([^ <]+\\)\\.pf[ab]" l) (setq pfb (match-string 1 l)))
              (when (string-match "<\\[?\\([^ <]+\\.enc\\)" l) (setq enc (match-string 1 l)))
              (when (string-match "\\([-.0-9]+\\) SlantFont" l) (setq slant (string-to-number (match-string 1 l))))
              (when (string-match "\\([-.0-9]+\\) ExtendFont" l) (setq ext (string-to-number (match-string 1 l))))
              (and pfb (list pfb enc slant ext)))))))))

(defvar texit--enc-cache (make-hash-table :test #'equal))
(defun texit--read-enc (name)
  "Vector of glyph names of encoding file NAME."
  (or (gethash name texit--enc-cache)
      (let ((f (texit--find-in-trees name)) (v (make-vector 256 nil)) (i 0) (n 0))
        (when f
          (let ((s (replace-regexp-in-string "%.*$" "" (texit--bytes f))))
            (setq i (or (string-match "\\[" s) 0))
            (while (and (< n 256) (string-match "/\\([^ \t\r\n/\\[]+\\)" s i))
              (aset v n (match-string 1 s)) (setq n (1+ n) i (match-end 0)))))
        (puthash name v texit--enc-cache))))

(defun texit--font-outlines (font)
  "Return (T1 ENCODING SLANT EXTEND) for loaded FONT, or nil."
  (let ((o (aref font 13)))
    (cond
     ((eq o 'none) nil)
     (o o)
     (t
      (let* ((name (aref font 0))
             (b (expand-file-name (concat "fonts/" (pcase name ("lcircle10" "lcircle1") ("lcirclew10" "lcirclew") (_ name)) ".pfb") texit-directory))
             (r (if (file-readable-p b)
                    (let ((t1 (texit--load-t1 b))) (list t1 (aref t1 1) nil nil))
                  (let* ((e (texit--map-entry name))
                         (p (texit--font-file (or (car e) name) ".pfb")))
                    (when p
                      (let ((t1 (texit--load-t1 p)))
                        (list t1 (if (nth 1 e) (texit--read-enc (nth 1 e)) (aref t1 1))
                              (nth 2 e) (nth 3 e))))))))
        (aset font 13 (or r 'none))
        r)))))

(defun texit--char-outline (font c)
  "Outline of character C of FONT, or nil."
  (let ((o (texit--font-outlines font)))
    (when o
      (let ((g (aref (nth 1 o) c)))
        (and g (texit--glyph-outline (car o) g))))))

(provide 'texit-fonts)
;;; texit-fonts.el ends here
