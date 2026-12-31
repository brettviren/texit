;;; texit-pdf.el --- PDF output -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Writes the drawing operations of `texit-out' as a PDF file with subsets of
;; the outline fonts, links, transparency, shadings, patterns and images.
;; Also has the bits that are shared with PNG output: compression, checksums
;; and the reading of PNG files.

;;; Code:

(require 'texit-session)
(require 'texit-svg)

(defcustom texit-pdf-compress nil
  "Non-nil to compress the page contents of PDF files.
This makes the files several times smaller and takes about a second per
megabyte of contents."
  :type 'boolean :group 'texit)

;;;; Compression

(defun texit--bytes-of (n byte)
  "Unibyte string of N times BYTE."
  (let ((s (string-to-unibyte (make-string n 0)))) (if (= byte 0) s (fillarray s byte))))

(defun texit--adler32 (s)
  (let ((a 1) (b 0) (i 0) (n (length s)))
    (while (< i n)
      (let ((e (min n (+ i 3800))))
        (while (< i e) (setq a (+ a (aref s i)) b (+ b a) i (1+ i))))
      (setq a (% a 65521) b (% b 65521)))
    (+ (ash b 16) a)))

(defvar texit--crc-table
  (let ((v (make-vector 256 0)))
    (dotimes (n 256) (let ((c n)) (dotimes (_ 8) (setq c (if (= 1 (logand c 1)) (logxor #xedb88320 (ash c -1)) (ash c -1)))) (aset v n c)))
    v))

(defun texit--crc32 (s)
  (let ((c #xffffffff) (i 0) (n (length s)) (tb texit--crc-table))
    (while (< i n)
      (setq c (logxor (aref tb (logand (logxor c (aref s i)) 255)) (ash c -8)) i (1+ i)))
    (logxor c #xffffffff)))

(defun texit--be32 (n)
  (unibyte-string (logand 255 (ash n -24)) (logand 255 (ash n -16)) (logand 255 (ash n -8)) (logand 255 n)))

(defconst texit--deflate-len
  (let ((v (make-vector 259 nil)) (bases '(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258)) (extra '(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0)))
    (cl-loop for b in bases for e in extra for code from 257 do
             (cl-loop for l from b below (min 259 (+ b (ash 1 e))) do (aset v l (vector code e (- l b)))))
    v)
  "Deflate code, number of extra bits and their value by match length.")

(defconst texit--deflate-dist
  '(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537 2049 3073 4097 6145 8193 12289 16385 24577))

(defun texit--zlib (s)
  "Compress unibyte string S in zlib format, with fixed Huffman codes."
  (let* ((n (length s)) (out (make-string (+ 64 (ash (* n 9) -3) 8) 0)) (o 2) (bits 0) (nb 0) (i 0)
         (table (make-vector 32768 -1)) (rev (make-vector 512 0)) (dv (vconcat texit--deflate-dist)) (nlen texit--deflate-len))
    (setq out (string-to-unibyte out))
    (aset out 0 #x78) (aset out 1 #x01)
    (dotimes (k 512) (let ((r 0) (x k)) (dotimes (_ 9) (setq r (logior (ash r 1) (logand x 1)) x (ash x -1))) (aset rev k r)))
    (cl-macrolet ((put (v k) `(progn (setq bits (logior bits (ash ,v nb)) nb (+ nb ,k))
                                     (while (>= nb 8) (aset out o (logand bits 255)) (setq o (1+ o) bits (ash bits -8) nb (- nb 8))))))
      (cl-flet ((lit (c) (cond ((< c 144) (put (ash (aref rev (+ #x30 c)) -1) 8))
                               ((< c 256) (put (aref rev (+ #x190 (- c 144))) 9))
                               ((< c 280) (put (ash (aref rev (- c 256)) -2) 7))
                               (t (put (ash (aref rev (+ #xc0 (- c 280))) -1) 8)))))
        (put 3 3)                       ; last block, fixed codes
        (while (< i n)
          (let ((len 0) (dist 0))
            (when (< (+ i 3) n)
              (let* ((h (logand 32767 (logxor (* 2654435 (+ (aref s i) (ash (aref s (+ i 1)) 8) (ash (aref s (+ i 2)) 16))) (ash (* 40503 (aref s (+ i 1))) -3)))) (p (aref table h)))
                (aset table h i)
                (when (and (>= p 0) (< (- i p) 32768))
                  (let ((mx (min 258 (- n i))))
                    (while (and (< len mx) (= (aref s (+ p len)) (aref s (+ i len)))) (setq len (1+ len))))
                  (setq dist (- i p)))))
            (if (< len 3) (progn (lit (aref s i)) (setq i (1+ i)))
              (let ((c (aref nlen len)) (k 0))
                (lit (aref c 0)) (when (> (aref c 1) 0) (put (aref c 2) (aref c 1)))
                (setq k (if (< dist 257) 0 16))
                (while (and (< k 29) (<= (aref dv (1+ k)) dist)) (setq k (1+ k)))
                (put (ash (aref rev k) -4) 5)
                (when (> k 3) (put (- dist (aref dv k)) (1- (ash k -1)))))
              (setq i (+ i len)))))
        (lit 256)
        (when (> nb 0) (aset out o (logand bits 255)) (setq o (1+ o)))))
    (concat (substring out 0 o) (texit--be32 (texit--adler32 s)))))

(defun texit--unzlib (s)
  "Decompress zlib data S."
  (with-temp-buffer
    (set-buffer-multibyte nil) (insert s)
    (if (zlib-decompress-region (point-min) (point-max)) (buffer-string) (error "Cannot decompress"))))

;;;; PNG files

(defun texit--read-png (path)
  "Read PNG file PATH: (WIDTH HEIGHT BITS TYPE PALETTE TRNS IDAT INTERLACE)."
  (let* ((s (texit--bytes path)) (i 8) w h bits type pal trns idat inter (be (lambda (i) (+ (ash (aref s i) 24) (ash (aref s (+ i 1)) 16) (ash (aref s (+ i 2)) 8) (aref s (+ i 3))))))
    (while (< (+ i 8) (length s))
      (let ((len (funcall be i)) (ty (substring s (+ i 4) (+ i 8))) (d (+ i 8)))
        (pcase ty
          ("IHDR" (setq w (funcall be d) h (funcall be (+ d 4)) bits (aref s (+ d 8)) type (aref s (+ d 9)) inter (aref s (+ d 12))))
          ("PLTE" (setq pal (substring s d (+ d len)))) ("tRNS" (setq trns (substring s d (+ d len))))
          ("IDAT" (push (substring s d (+ d len)) idat)))
        (setq i (+ d len 4))))
    (list w h bits type pal trns (apply #'concat (nreverse idat)) inter)))

(defun texit--png-samples (png)
  "Raw samples of PNG, as from `texit--read-png', filters undone."
  (cl-destructuring-bind (w h bits type _pal _trns idat inter) png
    (unless (= inter 0) (error "Interlaced PNG"))
    (let* ((nc (pcase type (0 1) (2 3) (3 1) (4 2) (6 4))) (bpp (max 1 (/ (* nc bits) 8))) (row (/ (+ 7 (* w nc bits)) 8))
           (raw (texit--unzlib idat)) (out (make-string (* row h) 0)) (p 0))
      (setq out (string-to-unibyte out))
      (dotimes (y h)
        (let ((f (aref raw p)) (o (* y row)))
          (setq p (1+ p))
          (dotimes (x row)
            (let* ((v (aref raw p)) (a (if (>= x bpp) (aref out (- (+ o x) bpp)) 0)) (b (if (> y 0) (aref out (- (+ o x) row)) 0)))
              (setq p (1+ p))
              (aset out (+ o x)
                    (logand 255
                            (pcase f
                              (0 v) (1 (+ v a)) (2 (+ v b)) (3 (+ v (ash (+ a b) -1)))
                              (_ (let* ((c (if (and (> y 0) (>= x bpp)) (aref out (- (+ o x) row bpp)) 0)) (q (- (+ a b) c)) (pa (abs (- q a))) (pb (abs (- q b))) (pc (abs (- q c))))
                                   (+ v (cond ((and (<= pa pb) (<= pa pc)) a) ((<= pb pc) b) (t c))))))))))))
      out)))

(defun texit--raster-image (path &optional page dpi)
  "Return a PNG file with the contents of image file PATH.
Formats other than PNG need one of the usual conversion programs."
  (let ((ext (downcase (or (file-name-extension path) ""))))
    (if (equal ext "png") path
      (let* ((dpi (or dpi 200)) (out (expand-file-name (concat (secure-hash 'sha1 (format "%s %s %s %s" (expand-file-name path) page dpi (file-attribute-modification-time (file-attributes path)))) ".png")
                                                       (or texit-cache-directory temporary-file-directory)))
             (run (lambda (prog &rest args) (and (executable-find prog) (eq 0 (apply #'call-process prog nil nil nil args)) (file-exists-p out)))) (n (or page 1)))
        (make-directory (file-name-directory out) t)
        (if (or (file-exists-p out)
                (pcase ext
                  ("pdf" (or (funcall run "pdftoppm" "-png" "-singlefile" "-f" (format "%d" n) "-r" (format "%d" dpi) path (file-name-sans-extension out))
                             (funcall run "mutool" "draw" "-r" (format "%d" dpi) "-o" out path (format "%d" n))))
                  ("svg" (funcall run "rsvg-convert" "-d" (format "%d" dpi) "-p" (format "%d" dpi) "-o" out path)))
                (funcall run "convert" "-density" (format "%d" dpi) (format "%s[%d]" path (1- n)) out)
                (funcall run "magick" "-density" (format "%d" dpi) (format "%s[%d]" path (1- n)) out))
            out)))))

;;;; Fonts

(defun texit--t1-encrypt (s r)
  "Encrypt S with key R as Type 1 fonts do; four bytes are put in front."
  (let* ((n (+ 4 (length s))) (o (texit--bytes-of n 0)) (i 0))
    (while (< i n)
      (let ((c (logxor (if (< i 4) 32 (aref s (- i 4))) (ash r -8))))
        (aset o i c) (setq r (logand 65535 (+ (* (+ c r) 52845) 22719)) i (1+ i))))
    o))

(defun texit--t1-subset (path glyphs)
  "Type 1 font file PATH with only GLYPHS, as (CLEARTEXT . ENCRYPTED)."
  (let* ((segs (texit--pfb-segments (texit--bytes path))) (case-fold-search nil)
         (priv (texit--t1-decrypt (cdr segs) 0 (length (cdr segs)) 55665 4)) (cs (string-match "/CharStrings" priv)) (cs2 nil))
    ;; The word may also occur among the subroutines.
    (while (setq cs2 (string-match "/CharStrings\\s-+[0-9]+\\s-+dict" priv (if cs2 (1+ cs2) 0))) (setq cs cs2))
    (let ((i cs) (rd "RD") (nd "ND") items (want (make-hash-table :test #'equal)))
      (dolist (g glyphs) (puthash g t want))
      (while (string-match "/\\([^ \t\r\n]+\\)\\s-+\\([0-9]+\\)\\s-+\\(RD\\|-|\\) " priv i)
        (let* ((g (match-string 1 priv)) (e (+ (match-end 0) (string-to-number (match-string 2 priv)))) (b (match-beginning 0)))
          (setq rd (match-string 3 priv))
          (when (and (string-match "[^ \r\n]+" priv e) (< (match-beginning 0) (+ e 3))) (setq nd (match-string 0 priv)))
          (when (gethash g want) (push (concat (substring priv b e) " " nd "\n") items))
          (setq i e)))
      (ignore rd)
      (cons (car segs)
            (texit--t1-encrypt
             (concat (substring priv 0 cs) (format "/CharStrings %d dict dup begin\n" (length items)) (apply #'concat (nreverse items))
                     "end\nend\nreadonly put\nput\ndup/FontName get exch definefont pop\nmark currentfile closefile\n")
             55665)))))

;;;; The file

(defun texit--pdf-escape (chars)
  "PDF string of the character codes CHARS."
  (concat "(" (mapconcat (lambda (c) (cond ((memq c '(?\( ?\) ?\\)) (unibyte-string ?\\ c)) ((or (< c 32) (> c 126)) (format "\\%03o" c)) (t (unibyte-string c)))) chars "") ")"))

(defun texit--pdf-text (s)
  "PDF text string for S."
  (if (string-match-p "\\`[[:ascii:]]*\\'" s) (texit--pdf-escape (append s nil))
    (concat "<FEFF" (mapconcat (lambda (b) (format "%02X" b)) (encode-coding-string s 'utf-16be) "") ">")))

(defun texit--pn (x)
  "PDF number for X with three decimals."
  (let* ((r (round (* 1000.0 x))) (a (abs r)) (q (/ a 1000)) (f (% a 1000)))
    (concat (if (< r 0) "-" "") (number-to-string q)
            (cond ((= f 0) "") ((= 0 (% f 100)) (format ".%d" (/ f 100))) ((= 0 (% f 10)) (format ".%02d" (/ f 10))) (t (format ".%03d" f))))))
(defsubst texit--ps (sp) (texit--pn (/ sp 65536.0)))
(defun texit--pdf-rgb (c)
  (if (stringp c) (format "%s %s %s" (texit--pn (/ (string-to-number (substring c 1 3) 16) 255.0)) (texit--pn (/ (string-to-number (substring c 3 5) 16) 255.0)) (texit--pn (/ (string-to-number (substring c 5 7) 16) 255.0))) "0 0 0"))

(defun texit-pdf-write (doc file)
  "Write the `texit-doc' DOC to FILE as PDF."
  (let ((session (texit-doc-session doc)))
    (texit--with-session session
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (let ((offs (make-hash-table)) (n 2) (fonts (make-hash-table :test #'equal)) (images (make-hash-table :test #'equal)) (pats (make-hash-table :test #'equal))
              (dests (make-hash-table :test #'equal)) (links nil) (page-objs nil) (k texit--bp) (pi 0) (seen-gs (make-hash-table :test #'equal)))
          (cl-labels
              ((new () (setq n (1+ n)))
               (obj (id &rest strs) (puthash id (1- (point)) offs) (insert (format "%d 0 obj\n" id)) (dolist (s strs) (insert (if (multibyte-string-p s) (encode-coding-string s 'latin-1) s))) (insert "\nendobj\n") id)
               (stream (id dict data) (let ((z (and texit-pdf-compress (> (length data) 200) (texit--zlib data))))
                                        (obj id (format "<<%s/Length %d%s>>\nstream\n" dict (length (or z data)) (if z "/Filter/FlateDecode" "")) (or z data) "\nendstream")))
               (font (f)                ; F is a loaded font: its entry (NAME ID USED OUTLINES FONT)
                 (or (gethash (aref f 0) fonts)
                     (puthash (aref f 0) (list (format "F%d" (1+ (hash-table-count fonts))) (new) (make-bool-vector 256 nil) (texit--font-outlines f) f) fonts)))
               (image (path pg)
                 (or (gethash (cons path pg) images)
                     (puthash (cons path pg) (cons (format "I%d" (hash-table-count images)) (write-image path pg)) images)))
               (write-image (path pg)
                 (let ((ext (downcase (or (file-name-extension path) ""))))
                   (condition-case e
                       (if (member ext '("jpg" "jpeg"))
                           (let* ((s (texit--bytes path)) (i 2) w h nc)
                             (while (and (null w) (< (+ i 9) (length s)))
                               (let ((mk (aref s (1+ i))) (len (+ (ash (aref s (+ i 2)) 8) (aref s (+ i 3)))))
                                 (if (memq mk '(#xc0 #xc1 #xc2)) (setq h (+ (ash (aref s (+ i 5)) 8) (aref s (+ i 6))) w (+ (ash (aref s (+ i 7)) 8) (aref s (+ i 8))) nc (aref s (+ i 9)))
                                   (setq i (+ i 2 len)))))
                             (obj (new) (format "<</Type/XObject/Subtype/Image/Width %d/Height %d/BitsPerComponent 8/ColorSpace/%s/Filter/DCTDecode%s/Length %d>>\nstream\n" w h (pcase nc (1 "DeviceGray") (4 "DeviceCMYK") (_ "DeviceRGB")) (if (eq nc 4) "/Decode[1 0 1 0 1 0 1 0]" "") (length s)) s "\nendstream"))
                         (let* ((p (texit--read-png (or (texit--raster-image path pg 300) (error "No converter")))) (w (nth 0 p)) (h (nth 1 p)) (bits (nth 2 p)) (ty (nth 3 p))
                                (head (format "/Type/XObject/Subtype/Image/Width %d/Height %d/BitsPerComponent %d" w h bits)) (trns (nth 5 p)))
                           (if (and (memq ty '(0 2 3)) (= 0 (nth 7 p)))
                               (let ((mask (and (= ty 3) trns (= bits 8)
                                                (let* ((s (texit--png-samples p)) (o (texit--bytes-of (length s) 255))) (dotimes (i (length s)) (when (< (aref s i) (length trns)) (aset o i (aref trns (aref s i))))) (stream (new) (concat head "/ColorSpace/DeviceGray") o)))))
                                 (obj (new) (format "<<%s/ColorSpace%s%s/Filter/FlateDecode/DecodeParms<</Predictor 15/Colors %d/BitsPerComponent %d/Columns %d>>/Length %d>>\nstream\n" head
                                                    (pcase ty (0 "/DeviceGray") (2 "/DeviceRGB") (_ (format "[/Indexed/DeviceRGB %d<%s>]" (1- (/ (length (nth 4 p)) 3)) (mapconcat (lambda (b) (format "%02x" b)) (nth 4 p) ""))))
                                                    (if mask (format "/SMask %d 0 R" mask) "") (if (= ty 2) 3 1) bits w (length (nth 6 p)))
                                      (nth 6 p) "\nendstream"))
                             (let* ((s (texit--png-samples p)) (nc (if (= ty 6) 3 1)) (step (* (1+ nc) (/ bits 8))) (b (/ bits 8)) (c (texit--bytes-of (* w h nc) 0)) (a (texit--bytes-of (* w h) 0)) (i 0))
                               (dotimes (q (* w h)) (dotimes (j nc) (aset c (+ (* q nc) j) (aref s (+ i (* j b))))) (aset a q (aref s (+ i (* nc b)))) (setq i (+ i step)))
                               (let* ((head (format "/Type/XObject/Subtype/Image/Width %d/Height %d/BitsPerComponent 8" w h)) (m (stream (new) (concat head "/ColorSpace/DeviceGray") a)))
                                 (stream (new) (format "%s/ColorSpace/%s/SMask %d 0 R" head (if (= nc 3) "DeviceRGB" "DeviceGray") m) c))))))
                     (error (message "texit: image %s: %s" path (error-message-string e)) nil)))))
            (insert "%PDF-1.5\n%\342\343\317\323\n")
            (dolist (pg (texit-doc-pages doc))
              (let* ((box (nth 1 pg)) (w (aref box 1)) (h (texit--box-height box)) (hbp (/ h 65536.0 k)) (state nil) (res-fonts nil) (res nil) (out nil) (annots nil) (run nil) (run-font nil) (run-x 0) (run-y 0) (run-x0 0) (cur 0))
                (setq pi (1+ pi))
                (cl-labels
                    ((put (&rest s) (dolist (x s) (push x out)))
                     (add-res (kind name id) (let ((e (assoc kind res))) (unless e (setq e (list kind)) (push e res)) (unless (assoc name (cdr e)) (setcdr e (cons (cons name id) (cdr e))))))
                     (flush ()
                       (when run
                         (let* ((e (font run-font)) (o (nth 3 e)) (parts nil) (str nil))
                           (unless (memq e res-fonts) (push e res-fonts))
                           (dolist (r (nreverse run)) (if (consp r) (progn (when str (push (texit--pdf-escape (nreverse str)) parts) (setq str nil)) (push (texit--pn (car r)) parts)) (push r str)))
                           (when str (push (texit--pdf-escape (nreverse str)) parts))
                           (put "BT/" (car e) " " (texit--ps (aref run-font 1)) " Tf " (texit--pn (or (nth 3 o) 1)) " 0 " (texit--pn (or (nth 2 o) 0)) " -1 " (texit--ps run-x0) " " (texit--ps run-y) " Tm["
                                (mapconcat #'identity (nreverse parts) "") "]TJ ET\n"))
                         (setq run nil)))
                     (path (ops) (dolist (op ops) (if (eq (aref op 0) 'Z) (put "h ") (let ((i 1)) (while (< i (length op)) (put (texit--pn (aref op i)) " ") (setq i (1+ i)))) (put (pcase (aref op 0) ('M "m ") ('L "l ") (_ "c ")))))
                           (put "\n"))
                     (matrix (m) (put (mapconcat (lambda (i) (format "%.6g" (aref m i))) '(0 1 2 3 4 5) " ") " cm\n"))
                     (pattern (c)       ; name of the pattern resource
                       (let ((p (or (gethash (nth 1 c) pats)
                                    (puthash (nth 1 c) (let ((o (aref texit--pdf-objs (nth 1 c)))) (stream (new) (concat (nth 2 o) " ") (nth 1 o))) pats))))
                         (add-res "Pattern" (format "P%d" p) p) (add-res "ColorSpace" "PC" "[/Pattern/DeviceRGB]") (cons (format "P%d" p) (string-match-p "/PaintType\\s-*2" (nth 2 (aref texit--pdf-objs (nth 1 c)))))))
                     (set-state (gs)
                       (unless (equal gs state)
                         (flush) (put "Q q\n")
                         (dolist (c (reverse (aref gs 10)))
                           (if (nth 1 c) (let ((m (nth 1 c))) (put "") (matrix m) (path (car c)) (put (if (nth 2 c) "W* n\n" "W n\n"))
                                              (let* ((a (aref m 0)) (b (aref m 1)) (cc (aref m 2)) (d (aref m 3)) (e (aref m 4)) (f (aref m 5)) (det (- (* a d) (* b cc))))
                                                (unless (= det 0) (matrix (vector (/ d det) (/ (- b) det) (/ (- cc) det) (/ a det) (/ (- (* cc f) (* d e)) det) (/ (- (* b e) (* a f)) det))))))
                             (path (car c)) (put (if (nth 2 c) "W* n\n" "W n\n"))))
                         (when (aref gs 0) (matrix (aref gs 0)))
                         (if (consp (aref gs 1)) (let ((p (pattern (aref gs 1)))) (if (cdr p) (put "/PC cs " (texit--pdf-rgb (nth 2 (aref gs 1))) " /" (car p) " scn\n") (put "/Pattern cs /" (car p) " scn\n")))
                           (unless (equal (aref gs 1) "#000000") (put (texit--pdf-rgb (aref gs 1)) " rg\n")))
                         (unless (equal (aref gs 2) "#000000") (put (texit--pdf-rgb (aref gs 2)) " RG\n"))
                         (put (texit--pn (aref gs 3)) " w ")
                         (when (/= 0 (aref gs 4)) (put (format "%d J " (aref gs 4)))) (when (/= 0 (aref gs 5)) (put (format "%d j " (aref gs 5)))) (when (/= 10.0 (aref gs 6)) (put (texit--pn (aref gs 6)) " M "))
                         (when (aref gs 7) (put "[" (mapconcat #'texit--pn (cdr (aref gs 7)) " ") "]" (texit--pn (car (aref gs 7))) " d "))
                         (when (or (< (aref gs 8) 1) (< (aref gs 9) 1))
                           (let* ((key (cons (aref gs 8) (aref gs 9))) (id (or (gethash key seen-gs) (puthash key (obj (new) (format "<</ca %s/CA %s>>" (texit--pn (car key)) (texit--pn (cdr key)))) seen-gs))))
                             (add-res "ExtGState" (format "G%d" id) id) (put (format "/G%d gs " id))))
                         (put "\n") (setq state gs))))
                  (put "q " (texit--pn 1) " 0 0 1 0 0 cm q\n")
                  (dolist (op (texit--box-ops box))
                    (pcase (aref op 0)
                      ('char
                       (set-state (aref op 1))
                       (let* ((nd (aref op 4)) (f (aref texit--fonts (logand (ash nd -8) 4095))) (c (logand nd 255)) (x (aref op 2)) (y (aref op 3)))
                         (when (texit--font-outlines f)
                           (aset (nth 2 (font f)) c t)
                           (if (and run (eq f run-font) (= y run-y) (null (nth 2 (nth 3 (font f)))))
                               (let ((d (- x cur)))
                                 (when (> (abs d) 20)
                                   (let ((adj (/ (round (* -10000.0 (/ (float d) (aref f 1)))) 10.0))) (push (list adj) run) (setq cur (- cur (round (* adj (aref f 1) 0.001)))))))
                             (flush) (setq run-font f run-y y run-x0 x cur x))
                           (push c run) (setq run-x x cur (+ cur (or (aref (aref f 2) c) 0))))))
                      ('rule (set-state (aref op 1)) (flush) (put (texit--ps (aref op 2)) " " (texit--ps (aref op 3)) " " (texit--ps (aref op 4)) " " (texit--ps (aref op 5)) " re f\n"))
                      ('path (set-state (aref op 1)) (flush) (path (aref op 2))
                             (put (let ((f (aref op 3)) (s (aref op 4))) (cond ((and f s) (if (eq f 'evenodd) "B*" "B")) (f (if (eq f 'evenodd) "f*" "f")) (s "S") (t "n"))) "\n"))
                      ('image (set-state (aref op 1)) (flush)
                              (let ((im (and (aref op 6) (image (aref op 6) (aref op 7)))))
                                (when (cdr im) (add-res "XObject" (car im) (cdr im))
                                      (put "q " (texit--ps (aref op 4)) " 0 0 " (texit--ps (- (aref op 5))) " " (texit--ps (aref op 2)) " " (texit--ps (+ (aref op 3) (aref op 5))) " cm/" (car im) " Do Q\n"))))
                      ('shade (set-state (aref op 1)) (flush)
                              (let* ((id (new)) (stops (aref op 4)) (fns nil) (bounds nil))
                                (while (cdr stops)
                                  (let ((a (pop stops)) (b (pop stops)))
                                    (push (format "<</FunctionType 2/Domain[0 1]/C0[%s]/C1[%s]/N 1>>" (texit--pdf-rgb (cdr a)) (texit--pdf-rgb (cdr b))) fns)
                                    (when stops (push (texit--pn (car b)) bounds))))
                                (obj id (format "<</ShadingType %d/ColorSpace/DeviceRGB/Coords[%s]/Extend[%s]/Function<</FunctionType 3/Domain[0 1]/Bounds[%s]/Encode[%s]/Functions[%s]>>>>"
                                                (aref op 2) (mapconcat (lambda (v) (format "%.6g" v)) (aref op 3) " ") (if (aref op 7) "true true" "false false")
                                                (mapconcat #'identity (nreverse bounds) " ") (mapconcat (lambda (_) "0 1") fns " ") (mapconcat #'identity (reverse fns) "")))
                                (add-res "Shading" (format "S%d" id) id)
                                (put "q " (texit--pn k) " 0 0 " (texit--pn (- k)) " " (texit--pn (aref op 5)) " " (texit--pn (aref op 6)) (format " cm/S%d sh Q\n" id))))
                      ('link (let ((x (/ (aref op 2) 65536.0 k)) (y (- hbp (/ (aref op 3) 65536.0 k))) (id (new)))
                               (push id annots) (push (list id (aref op 1) x y (+ x (/ (aref op 4) 65536.0 k)) (- y (/ (aref op 5) 65536.0 k))) links)))
                      ('dest (unless (gethash (aref op 1) dests) (puthash (aref op 1) (cons pi (- hbp (/ (aref op 3) 65536.0 k))) dests)))))
                  (flush) (put "Q Q\n") (ignore run-x)
                  (let ((c (new)) (p (new)))
                    ;; All coordinates in the contents are TeX's: points, y going down.
                    (stream c "" (concat (format "%.8f 0 0 %.8f 0 %s cm\n" (/ 1.0 k) (/ -1.0 k) (texit--pn hbp)) (mapconcat #'identity (nreverse out) "")))
                    (obj p (format "<</Type/Page/Parent 2 0 R/MediaBox[0 0 %s %s]/Contents %d 0 R/Resources<</Font<<%s>>%s>>%s>>" (texit--pn (/ w 65536.0 k)) (texit--pn hbp) c
                                   (mapconcat (lambda (e) (format "/%s %d 0 R" (car e) (nth 1 e))) res-fonts "")
                                   (mapconcat (lambda (r) (format "/%s<<%s>>" (car r) (mapconcat (lambda (x) (format "/%s %s" (car x) (if (integerp (cdr x)) (format "%d 0 R" (cdr x)) (cdr x)))) (cdr r) ""))) res "")
                                   (if annots (format "/Annots[%s]" (mapconcat (lambda (a) (format "%d 0 R" a)) annots " ")) "")))
                    (push p page-objs)))))
            (setq page-objs (nreverse page-objs))
            (dolist (l links)
              (cl-destructuring-bind (id uri x0 y0 x1 y1) l
                (let ((d (gethash (texit-link-target doc uri) dests)))
                  (obj id (format "<</Type/Annot/Subtype/Link/Border[0 0 0]/Rect[%s %s %s %s]%s>>" (texit--pn x0) (texit--pn y1) (texit--pn x1) (texit--pn y0)
                                  (cond (d (format "/Dest[%d 0 R/XYZ 0 %s null]" (nth (1- (car d)) page-objs) (texit--pn (+ 12 (cdr d))))) ((string-prefix-p "#" uri) "")
                                        (t (format "/A<</S/URI/URI%s>>" (texit--pdf-escape (append (encode-coding-string uri 'utf-8) nil))))))))))
            (maphash (lambda (name e) (texit--pdf-font e name #'new #'obj #'stream)) fonts)
            (obj 2 (format "<</Type/Pages/Count %d/Kids[%s]>>" (length page-objs) (mapconcat (lambda (p) (format "%d 0 R" p)) page-objs " ")))
            (let ((outl (texit--pdf-outline doc dests page-objs #'new #'obj)))
              (obj 1 (format "<</Type/Catalog/Pages 2 0 R%s>>" (if outl (format "/Outlines %d 0 R/PageMode/UseOutlines" outl) ""))))
            (let ((info (obj (new) "<</Producer(texit)>>")) (x (1- (point))))
              (insert (format "xref\n0 %d\n0000000000 65535 f \n" (1+ n)))
              (cl-loop for i from 1 to n do (insert (if (gethash i offs) (format "%010d 00000 n \n" (gethash i offs)) "0000000000 65535 f \n")))
              (insert (format "trailer\n<</Size %d/Root 1 0 R/Info %d 0 R>>\nstartxref\n%d\n%%%%EOF\n" (1+ n) info x)))))
        (let ((coding-system-for-write 'binary)) (write-region (point-min) (point-max) file nil 'silent)))
      file)))

(defun texit--pdf-font (e name new obj stream)
  "Write the font for entry E of the TeX font NAME using NEW, OBJ and STREAM."
  (cl-destructuring-bind (_ id used o f) e
    (let* ((t1 (car o)) (enc (nth 1 o)) (codes (cl-loop for c below 256 when (and (aref used c) (aref enc c)) collect c))
           (asc (car (texit--pfb-segments (texit--bytes (aref t1 5))))) glyphs)
      (dolist (c codes) (texit--glyph-outline t1 (aref enc c)))
      (setq glyphs (cons ".notdef" (append (mapcar (lambda (c) (aref enc c)) codes) (gethash 'parts (aref t1 4)))))
      (let* ((sub (texit--t1-subset (aref t1 5) glyphs)) (ff (funcall new)) (fd (funcall new))
             (tag (let ((h (string-to-number (substring (md5 (format "%s%S" name glyphs)) 0 12) 16))) (concat (cl-loop repeat 6 collect (prog1 (+ ?A (% h 26)) (setq h (/ h 26)))))))
             (base (concat tag "+" (aref t1 0)))
             (bbox (if (string-match "/FontBBox\\s-*[{[]\\s-*\\([-0-9. ]+\\)" asc) (string-trim (match-string 1 asc)) "-200 -300 1200 1000"))
             (it (if (string-match "/ItalicAngle\\s-+\\([-0-9.]+\\)" asc) (match-string 1 asc) "0")) (size (float (aref f 1))) (a (car codes)) (z (car (last codes))))
        (funcall stream ff (format "/Length1 %d/Length2 %d/Length3 0" (length (car sub)) (length (cdr sub))) (concat (car sub) (cdr sub)))
        (funcall obj fd (format "<</Type/FontDescriptor/FontName/%s/Flags 4/FontBBox[%s]/ItalicAngle %s/Ascent 750/Descent -250/CapHeight 683/StemV 80/FontFile %d 0 R>>" base bbox it ff))
        (funcall obj id (format "<</Type/Font/Subtype/Type1/BaseFont/%s/FirstChar %d/LastChar %d/Widths[%s]/FontDescriptor %d 0 R/Encoding<</Type/Encoding/Differences[%s]>>>>" base (or a 0) (or z 0)
                                (if a (cl-loop for c from a to z concat (concat (if (aref used c) (texit--pn (/ (* 1000.0 (or (aref (aref f 2) c) 0)) size)) "0") " ")) "0") fd
                                (mapconcat (lambda (c) (format "%d/%s" c (aref enc c))) codes " ")))))))

(defun texit-link-target (doc uri)
  "The destination that the link URI in DOC leads to."
  (if (string-match "\\`#tocn:\\([^:]*\\):\\([0-9]+\\)\\'" uri)
      (let ((f (match-string 1 uri)) (n (string-to-number (match-string 2 uri))))
        (nth 4 (nth n (cl-remove-if-not (lambda (e) (equal (car e) f)) (texit-doc-toc doc)))))
    uri))

(defun texit--pdf-outline (doc dests page-objs new obj)
  "Write bookmarks for the contents of DOC; return the object number or nil."
  (let* ((levels '(("part" . 0) ("chapter" . 0) ("section" . 1) ("subsection" . 2) ("subsubsection" . 3)))
         (es (cl-loop for e in (texit-doc-toc doc) for d = (nth 4 e)
                      when (and (equal (car e) "toc") (assoc (nth 1 e) levels) d (gethash d dests))
                      collect (list (cdr (assoc (nth 1 e) levels)) (texit--plain-text (nth 2 e)) (gethash d dests) (funcall new)))))
    (when es
      (let ((root (funcall new)) (min (apply #'min (mapcar #'car es))))
        (cl-labels ((tree (lev)         ; siblings at LEV or deeper, consumed from ES
                      (let (r) (while (and es (>= (car (car es)) lev)) (let ((e (pop es))) (push (cons e (tree (1+ (car e)))) r))) (nreverse r)))
                    (emit (nodes parent)
                      (cl-loop for (n . rest) on nodes for prev = nil then cur for cur = n do
                               (let ((e (car n)) (kids (cdr n)))
                                 (funcall obj (nth 3 e) (format "<</Title%s/Parent %d 0 R%s%s%s/Dest[%d 0 R/XYZ 0 %s null]>>" (texit--pdf-text (nth 1 e)) parent
                                                                (if prev (format "/Prev %d 0 R" (nth 3 (car prev))) "") (if rest (format "/Next %d 0 R" (nth 3 (car (car rest)))) "")
                                                                (if kids (format "/First %d 0 R/Last %d 0 R/Count -%d" (nth 3 (caar kids)) (nth 3 (car (car (last kids)))) (length kids)) "")
                                                                (nth (1- (car (nth 2 e))) page-objs) (texit--pn (+ 12 (cdr (nth 2 e))))))
                                 (emit kids (nth 3 e))))))
          (let ((top (tree min)))
            (emit top root)
            (funcall obj root (format "<</Type/Outlines/First %d 0 R/Last %d 0 R/Count %d>>" (nth 3 (caar top)) (nth 3 (car (car (last top)))) (length top)))))))))

(defun texit--plain-text (toks)
  "TOKS as text without commands, except for the names of logos."
  (let ((nl (texit--cs* "numberline")) (d nil) r)
    (dolist (x toks)
      (let ((cat (and (< x (texit$ CS)) (ash x -21))))
        (cond ((= x nl) (setq d 0))
              ((eql cat 1) (when d (setq d (1+ d))))
              ((eql cat 2) (when (and d (= 0 (setq d (1- d)))) (setq d nil) (push (texit--tok 10 ?\s) r)))
              ((eql cat 3))
              (t (push x r)))))
    (let ((s (texit--toks-string (nreverse r))))
      (string-trim (replace-regexp-in-string "[ \t\n]+" " " (replace-regexp-in-string "\\\\\\([a-zA-Z@]+\\) ?\\|\\\\." (lambda (m) (or (car (member (match-string 1 m) '("TeX" "LaTeX" "TeXiT"))) "")) s t t))))))

(provide 'texit-pdf)
;;; texit-pdf.el ends here
