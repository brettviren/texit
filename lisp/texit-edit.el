;;; texit-edit.el --- Edit the typeset document -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `texit-edit-mode' shows an Org or LaTeX buffer as it is typeset, and lets
;; you type into that.  The buffer still holds the source: each typeset line
;; is an image that covers the text it was made from, and point is where it
;; always is, in the text.  The cursor and the region are drawn into the
;; images.  So every command that works on text works here as well.
;;
;; When point enters something that does not look like its source, a formula,
;; a macro call, a table or a program, the source appears in a small frame
;; below it.  Nothing in the document moves to make room for it, and what you
;; type there is typeset as you type.
;;
;; A document is a list of entries, one for each chunk of the session (see
;; texit-session.el), and an entry is a list of rows.  Only entries close to
;; what is visible have rows; the others are blank space of the right height.

;;; Code:

(require 'texit-source)
(require 'texit-preview)
(require 'texit-live)

(declare-function org-insert-item "org-list")
(declare-function org-at-item-p "org-list")
(declare-function org-list-struct "org-list")
(declare-function org-element-at-point "org-element")

(defcustom texit-edit-scale 1.0
  "Size of the text relative to that of the frame's font."
  :type 'number :group 'texit)

(defcustom texit-edit-popup 'frame
  "Where the source of what point is in appears.
`frame' is a small frame that covers what is below; `line' is in the
buffer, below the line, which is also used where there are no frames."
  :type '(choice (const frame) (const line) (const :tag "Nowhere" nil)) :group 'texit)

(defcustom texit-edit-popup-height 15
  "Most lines of source to show at once."
  :type 'integer :group 'texit)

(defcustom texit-edit-pages-delay 1.0
  "Seconds without input after which page numbers are brought up to date."
  :type 'number :group 'texit)

(defface texit-edit-cursor '((t :inherit cursor)) "Color of the cursor in typeset lines." :group 'texit)
(defface texit-edit-object '((((background dark)) :background "#2c3c50") (t :background "#e4ecf8"))
  "Background of the thing whose source is shown." :group 'texit)
(defface texit-edit-row '((t :underline nil :overline nil :strike-through nil :box nil :inverse-video nil))
  "Keeps what the source looks like from showing around the typeset lines." :group 'texit)
(defface texit-edit-popup '((((background dark)) :background "#20242c") (t :background "#fbfbf4"))
  "The source of the thing that point is in." :group 'texit)
(defface texit-edit-note '((t :inherit shadow)) "Text that stands for what is not typeset." :group 'texit)

;;;; Entries and rows

(cl-defstruct (texit-entry (:constructor texit--make-entry))
  "What a part of the buffer looks like."
  chunks                                ; list of the chunks it shows, or `preamble'
  notes                                 ; footnotes defined in it: list of (LABEL . CHUNK)
  over                                  ; overlay on all of it
  rows                                  ; vector of rows, or nil if not built
  overs                                 ; overlays of the rows
  text                                  ; what the buffer had there when the rows were built
  drop colors                           ; what the entries before it leave behind
  height)                               ; in pixels, estimated

(cl-defstruct (texit-row (:constructor texit--make-row))
  "A typeset line, or something else that is shown in one piece."
  beg                                   ; where its text begins, from the start of the entry
  head body                             ; SVG, to be put before and after the background
  width height                          ; in pixels
  chars                                 ; list of [POS X Y WIDTH SIZE LENGTH] in pixels, POS from the start of the entry
  under over)                           ; what is drawn below and above the text now

(defvar-local texit-edit--entries nil "List of the entries of the buffer.")
(defvar-local texit-edit--scale nil "Pixels for each pt.")
(defvar-local texit-edit--caret nil "(ENTRY ROW X TOP BOTTOM) of the cursor.")
(defvar-local texit-edit--painted nil "Rows with something drawn on them: list of (ENTRY . INDEX).")
(defvar-local texit-edit--object nil "(BEG END TYPE) that point is in.")
(defvar-local texit-edit--tick nil "Modification tick for which the entries are right.")
(defvar-local texit-edit--point nil "Where point was after the last command.")
(defvar-local texit-edit--goal nil "Column in pixels for moving by lines.")
(defvar-local texit-edit--blank nil "Overlay for the cursor in an empty line.")
(defvar-local texit-edit--errors nil)
(defvar texit-edit-mode)

(defsubst texit-edit--beg (e) (or (overlay-start (texit-entry-over e)) 1))
(defsubst texit-edit--end (e) (or (overlay-end (texit-entry-over e)) 1))

(defun texit-edit--px (sp) (* texit-edit--scale (/ sp 65536.0)))

(defun texit-edit--natural (nodes)
  "Height in sp of the vertical list NODES, about."
  (let ((h 0))
    (dolist (n nodes)
      (when (vectorp n)
        (pcase (aref n 0)
          ((or 0 1 2) (setq h (+ h (max 0 (aref n 2)) (max 0 (aref n 3)))))
          (10 (setq h (+ h (aref (aref n 1) 0)))) (11 (setq h (+ h (aref n 1))))
          (8 (pcase (aref n 1) ('float (setq h (+ h (texit--box-height (aref n 4)) 1600000)))
               ('columns (setq h (+ h (texit-edit--natural (aref n 3))))))))))
    h))

(defun texit-edit--items (nodes drop)
  "Cut the vertical list NODES into items (BOX SPACE STATE), and footnotes.
DROP is space to leave out at the start.  Return (ITEMS TRAILING NOTES)."
  (let ((space (- drop)) (state nil) items notes)
    (while nodes
      (let ((n (pop nodes)))
        (when (vectorp n)
          (pcase (aref n 0)
            ((or 0 1 2) (push (list n space (nreverse state)) items) (setq space 0 state nil))
            (10 (setq space (+ space (aref (aref n 1) 0)))) (11 (setq space (+ space (aref n 1))))
            (3 (push n notes))
            (8 (pcase (aref n 1)
                 ('float (push (list (aref n 4) (+ space 800000) (nreverse state)) items) (setq space 800000 state nil))
                 ('columns (setq nodes (append (aref n 3) nodes)))
                 ((or 'color 'literal 'xform 'image) (push n state))))))))
    (list (nreverse items) space (nreverse notes))))

(defun texit-edit--build (entry map session)
  "Make the rows of ENTRY from MAP and SESSION."
  (let* ((beg (texit-edit--beg entry)) (end (texit-edit--end entry)) (org (texit-map-segs map)) (drop (or (texit-entry-drop entry) 0)) (space 0) items)
    (texit--with-session session
      (dolist (c (texit-entry-chunks entry))
        (texit--chunk-settle c) (texit--chunk-refine c (texit-session-text session))
        (let ((it (texit-edit--items (texit-chunk-nodes c) (- drop space))))
          (setq drop 0 space (nth 1 it)
                items (nconc items (nth 0 it)
                             ;; Org's footnotes are shown where their text is,
                             ;; those of LaTeX below the paragraph.
                             (cl-loop for n in (nth 2 it)
                                      unless (and org (let ((p (texit-edit--first-position (vector 1 1 1 0 0 (aref n 3) 0.0 0 0 nil) map 1)))
                                                        (or (null p) (cl-some (lambda (x) (and (<= (nth 1 x) (1+ p)) (< (1+ p) (nth 2 x)))) (texit-map-notes map)))))
                                      append (nth 0 (texit-edit--items (aref n 3) -200000)))))))
      (dolist (n (texit-entry-notes entry))
        (let* ((at (- (nth 1 (assoc (car n) (texit-map-notes map))) beg)) (k (cl-position-if (lambda (it) (let ((m (texit-edit--first-position (car it) map beg))) (and m (>= m at)))) items)) (new (texit-edit--note-items (car n) (cdr n) map)))
          (setq items (if k (append (take k items) new (nthcdr k items)) (append items new)))))
      (let* ((texit--color-stack (texit-entry-colors entry)) (last -1) rows cur (width 0))
        ;; CUR is (BEG WIDTH HEIGHT OPS CHARS) of the row being made, in sp.
        (cl-flet ((finish () (when cur (push cur rows) (setq cur nil))))
          (dolist (it items)
            (let* ((b (nth 0 it)) (sp (max 0 (nth 1 it))) (rule (= (aref b 0) 2)) (h (+ sp (max 0 (aref b 2)) (max 0 (aref b 3))))
                   (w (if rule (if (= (aref b 1) (texit$ RUNNING)) 0 (aref b 1)) (+ (max 0 (aref b 4)) (aref b 1))))
                   (y0 0) (colors texit--color-stack) ops chars here (min nil))
              (cl-flet ((draw ()
                          (setq texit--color-stack colors
                                ops (texit--box-ops (vector 1 (max w 1) h 0 0 (append (nth 2 it) (list (texit--glue-node (vector sp 0 0 0 0)) b)) 0.0 0 0 nil) 0 (+ y0 h))
                                texit--color-stack texit--colors-after
                                chars nil here nil min nil)
                          (dolist (o ops)
                            (when (memq (aref o 0) '(char here))
                              (let* ((n (aref o 4)) (at (eq (aref o 0) 'here)) (s (ash n -20)) (p (and (> s 0) (if org (texit-map-to-buffer map s) (+ s (texit-map-offset map))))) (code (logand n 255)))
                                (when p
                                  (let ((r (- p beg)))
                                    (when (and (<= beg p) (< p end) (or (null min) (< r min))) (setq min r))
                                    (when at (push r here))
                                    (push (vector r (aref o 2) (aref o 3) (if at 0 (texit--char-width n)) (aref (texit--char-font n) 1)
                                                  (if at 1 (length (cdr (assq code texit--ligatures)))))
                                          chars))))))
                          ;; Text will go there, not to the number or bullet before it.
                          (when here (setq chars (cl-delete-if (lambda (c) (and (memql (aref c 0) here) (> (aref c 3) 0))) chars)))
                          (setq chars (nreverse chars) width (max width w))))
                (draw)
                (if (not (and cur (or (null min) (<= min last)))) (progn (finish) (setq cur (list (or min 0) w h ops chars)))
                  ;; It belongs to what is above.
                  (setq y0 (nth 2 cur)) (draw)
                  (setf (nth 1 cur) (max w (nth 1 cur)) (nth 2 cur) (+ y0 h) (nth 3 cur) (nconc (nth 3 cur) ops) (nth 4 cur) (nconc (nth 4 cur) chars))))
              (dolist (ch chars) (when (< (aref ch 0) (- end beg)) (setq last (max last (aref ch 0)))))))
          (when cur (setf (nth 2 cur) (max 1 (+ (nth 2 cur) (max 0 space)))))
          (finish))
        (setq rows (nreverse rows))
        (when rows (setf (nth 0 (car rows)) 0))
        (texit-edit--extend-rows rows beg)
        (setf (texit-entry-rows entry)
              (vconcat (mapcar (lambda (r) (texit-edit--finish-row r (max width (texit-p "hsize")))) rows))
              (texit-entry-text entry) (buffer-substring-no-properties beg end))
        (texit-edit--place-rows entry)))))

(defun texit-edit--extend-rows (rows beg)
  "Let ROWS begin at the beginning of a source line when that is markup.
BEG is the start of the entry."
  (let ((prev -1))
    (dolist (r rows)
      (let* ((b (nth 0 r)) (bol (save-excursion (goto-char (+ beg b)) (- (line-beginning-position) beg))))
        (when (and (> bol prev) (> b 0) (< bol b)) (setf (nth 0 r) bol)))
      (dolist (c (nth 4 r)) (setq prev (max prev (aref c 0)))))))

;; X in rows is from the left edge of the image, which is TeX's zero less this.
(defconst texit-edit--margin (* 24 65536) "Space for what sticks out of the text, in sp.")

(defun texit-edit--finish-row (r width)
  "Turn R, a list made by `texit-edit--build', into a row at least WIDTH wide."
  (cl-destructuring-bind (b w h ops chars) r
    (let* ((pad texit-edit--margin) (w (+ pad pad (max w width))) (svg (texit--svg ops w h :x0 (- pad) :unit "px" :scale texit-edit--scale :fg (texit--color-name 'default :foreground)))
           (i (if (string-search "</defs>" svg) (+ 7 (string-search "</defs>" svg)) (1+ (string-search ">" svg)))))
      (dolist (c chars) (aset c 1 (+ pad (aref c 1))) (dolist (k '(1 2 3 4)) (aset c k (texit-edit--px (aref c k)))) (when (= 0 (aref c 5)) (aset c 5 1)))
      (texit--make-row :beg b :head (substring svg 0 i) :body (substring svg i (- (length svg) 6))
                       :width (max 1 (round (texit-edit--px w))) :height (max 1 (round (texit-edit--px h))) :chars chars))))

(defun texit-edit--row-image (r)
  (list 'image :type 'svg :data (concat (texit-row-head r) (texit-row-under r) (texit-row-body r) (texit-row-over r) "</svg>")
        :scale 1 :ascent 80 :width (texit-row-width r) :height (texit-row-height r)))

(defconst texit-edit--newline (propertize "\n" 'face '(:inherit texit-edit-row :height 10) 'line-height t))

(defun texit-edit--style (over width)
  "Properties for OVER, which shows something WIDTH pixels wide."
  (overlay-put over 'line-prefix `(space :align-to (- center (,(/ width 2)))))
  (overlay-put over 'after-string texit-edit--newline)
  (overlay-put over 'texit-edit t)
  (overlay-put over 'face 'texit-edit-row)
  (overlay-put over 'priority 50))

(defun texit-edit--place-rows (e)
  "Put the rows of entry E into the buffer."
  (mapc #'delete-overlay (texit-entry-overs e)) (setf (texit-entry-overs e) nil)
  (let* ((beg (texit-edit--beg e)) (end (texit-edit--end e)) (rows (texit-entry-rows e)) (n (length rows)) (h 0) (o (texit-entry-over e)))
    (if (= n 0) (texit-edit--hide e)
      (overlay-put o 'display nil) (overlay-put o 'after-string nil) (overlay-put o 'line-prefix nil)
      (dotimes (i n)
        (let* ((r (aref rows i)) (b (min end (+ beg (texit-row-beg r)))) (f (if (< (1+ i) n) (min end (+ beg (texit-row-beg (aref rows (1+ i))))) end))
               (ov (make-overlay b (max b f))))
          (setq h (+ h (texit-row-height r)))
          (overlay-put ov 'texit-entry e) (overlay-put ov 'texit-row i)
          (if (and (derived-mode-p 'org-mode) (texit-edit--folded-p b)) (overlay-put ov 'display "")
            (texit-edit--style ov (texit-row-width r))
            (overlay-put ov 'display (texit-edit--row-image r)))
          (push ov (texit-entry-overs e))))
      (setf (texit-entry-overs e) (nreverse (texit-entry-overs e)) (texit-entry-height e) h))))

(defun texit-edit--folded-p (p)
  "Non-nil if Org has folded what is at P."
  (let ((v (get-char-property-and-overlay p 'invisible))) (and (car v) (invisible-p (car v)) (memq (car v) '(outline org-fold-outline org-fold-block org-fold-drawer)))))

(defun texit-edit--hide (e)
  "Show entry E as space, or as a note if it is something to know about."
  (mapc #'delete-overlay (texit-entry-overs e)) (setf (texit-entry-overs e) nil)
  (let ((o (texit-entry-over e)) (h (round (or (texit-entry-height e) 0))))
    (overlay-put o 'texit-entry e)
    (cond
     ((eq (texit-entry-chunks e) 'preamble)
      (texit-edit--style o (round (* 345 texit-edit--scale)))
      (overlay-put o 'display (propertize "▸ preamble" 'face 'texit-edit-note)))
     ((or (<= h 0) (and (derived-mode-p 'org-mode) (texit-edit--folded-p (overlay-start o))))
      (overlay-put o 'after-string nil) (overlay-put o 'line-prefix nil) (overlay-put o 'display ""))
     (t (texit-edit--style o (round (* 345 texit-edit--scale)))
        (overlay-put o 'display `(space :width 1 :height (,h) :ascent 80))))))

;;;;; Which part of the buffer a chunk is

(defun texit-edit--chunk-start (c map)
  "Where in the buffer the text of chunk C begins, by MAP."
  (let ((i (+ (texit-chunk-beg c))) (segs (texit-map-segs map)))
    (if (null segs) (save-excursion (goto-char (+ i (texit-map-offset map))) (skip-chars-forward " \t\n") (if (eobp) (+ i (texit-map-offset map)) (max (+ i (texit-map-offset map)) (line-beginning-position))))
      (let* ((s (texit-map--seg map i)))
        ;; The title is made of what is at the top of the buffer.
        (if (eq s (aref segs 0)) (setq i (nth 1 s) s nil))
        ;; Go on to the next block if there is nothing more in this one.
        (while (and s (or (null (nth 3 s)) (let ((v (texit-block-pos (nth 3 s))) (o (- i (nth 0 s)))) (and (> o 0) (not (cl-loop for k from o below (length v) thereis (aref v k)))))) (< (nth 1 s) (length (texit-map-text map)))) (setq i (nth 1 s) s (texit-map--seg map i)))
        (if (or (null s) (null (nth 3 s))) (if (< i (length (texit-map-text map))) (if s (nth 2 s) (point-min)) (point-max))
          (let* ((v (texit-block-pos (nth 3 s))) (o (- i (nth 0 s))))
            (if (not (cl-loop for k from 0 below (min o (length v)) thereis (aref v k))) (nth 2 s)
              ;; Inside a block: at the start of the line, if it is markup.
              (let* ((p (texit-map-near map i)) (prev (cl-loop for k from (1- (min o (length v))) downto 0 when (aref v k) return (+ (nth 2 s) (aref v k)))))
                (save-excursion (goto-char p) (skip-chars-forward " \t\n") (if (eobp) p (max (1+ (or prev 0)) (line-beginning-position))))))))))))

(defun texit-edit--first-position (box map beg)
  "Least position after BEG of the characters in BOX, relative to it."
  (let ((min nil))
    (when (<= (aref box 0) 1)
      (dolist (o (texit--box-ops box))
        (when (eq (aref o 0) 'char)
          (let* ((s (ash (aref o 4) -20)) (p (and (> s 0) (texit-map-to-buffer map s)))) (when (and p (>= p beg) (or (null min) (< p min))) (setq min p))))))
    (and min (- min beg))))

(defun texit-edit--note-uses (map chunks)
  "Alist from the labels of the footnotes of MAP to those of CHUNKS that have them."
  (let (r)
    (when (texit-map-notes map)
      (seq-do (lambda (s)
                (when (nth 3 s)
                  (dolist (n (texit-block-notes (nth 3 s)))
                    (unless (assoc (nth 2 n) r)
                      (let ((i (+ (nth 0 s) (nth 0 n)))) (push (cons (nth 2 n) (cl-find-if (lambda (c) (< i (texit-chunk-end c))) chunks)) r))))))
              (texit-map-segs map)))
    r))

(defun texit-edit--note-items (label c map)
  "Items for the footnote LABEL of an Org buffer, which is in chunk C."
  (let ((note (assoc label (texit-map-notes map))) (r nil))
    (when c
      (texit--chunk-settle c) (texit--chunk-refine c (texit-map-text map))
      (dolist (ins (nth 2 (texit-edit--items (texit-chunk-nodes c) 0)))
        (when (and (null r)
                   (cl-some (lambda (o) (and (eq (aref o 0) 'char) (let ((p (texit-map-to-buffer map (ash (aref o 4) -20)))) (and p (<= (nth 1 note) p) (< p (nth 2 note))))))
                            (texit--box-ops (vector 1 1 1 0 0 (aref ins 3) 0.0 0 0 nil))))
          (setq r (nth 0 (texit-edit--items (aref ins 3) -200000))))))
    r))

(defun texit-edit--sync (chunks map)
  "Make the entries fit CHUNKS and MAP, keeping those that are still right."
  (let* ((old (make-hash-table :test #'eq)) (entries nil) (pmin (point-min)) (uses (texit-edit--note-uses map chunks))
         (doc (and (null (texit-map-segs map)) (null (texit-map-preamble map)) (texit--preamble-end (texit-map-text map)))) parts (drop 0) (colors nil) (prev nil) (at pmin))
    (dolist (e texit-edit--entries) (let ((c (texit-entry-chunks e))) (puthash (if (consp c) (car c) c) e old)))
    ;; PARTS is a list of (BEG CHUNKS DROP COLORS).
    (when doc (push (list pmin 'preamble 0 nil) parts))
    (dolist (c chunks)
      (unless (and doc (<= (texit-chunk-end c) doc))
        (when (> (texit-chunk-drop c) 0) (setq drop (texit-edit--natural (last prev (texit-chunk-drop c)))))
        (let ((b (cond ((and doc (< (texit-chunk-beg c) doc)) (+ doc pmin)) ((null parts) pmin) (t (texit-edit--chunk-start c map)))))
          (setq b (max at (min b (point-max))) at b)
          ;; What begins at the same place is shown together.
          (if (and parts (= b (nth 0 (car parts))) (consp (nth 1 (car parts))) (or (null (texit-chunk-nodes c)) (= drop 0)))
              (setf (nth 1 (car parts)) (append (nth 1 (car parts)) (list c)))
            (push (list b (list c) drop colors) parts)))
        (setq drop 0)
        (when (texit-chunk-nodes c) (setq prev (texit-chunk-nodes c)))
        (when (cl-some (lambda (n) (and (vectorp n) (eq (aref n 0) 8) (eq (aref n 1) 'color))) (texit-chunk-nodes c))
          (setq colors (texit--colors-at-end (texit-chunk-nodes c) colors)))))
    (setq parts (nreverse parts))
    (while parts
      (let* ((p (pop parts)) (b (nth 0 p)) (f (if parts (car (car parts)) (point-max))) (c (nth 1 p)) (key (if (consp c) (car c) c)) (e (gethash key old))
             (notes (cl-loop for n in (texit-map-notes map) when (and (<= b (nth 1 n)) (< (nth 1 n) f)) collect (cons (nth 0 n) (cdr (assoc (nth 0 n) uses))))))
        (if (and e (equal (texit-entry-drop e) (nth 2 p)) (equal (texit-entry-colors e) (nth 3 p))
                 (or (eq c 'preamble) (and (= (length c) (length (texit-entry-chunks e))) (cl-every #'eq c (texit-entry-chunks e)))))
            (progn (remhash key old)
                   (unless (and (eql (texit-edit--beg e) b) (eql (texit-edit--end e) f)) (move-overlay (texit-entry-over e) b f) (setf (texit-entry-text e) nil))
                   (unless (and (= (length notes) (length (texit-entry-notes e))) (cl-every (lambda (x y) (and (equal (car x) (car y)) (eq (cdr x) (cdr y)))) notes (texit-entry-notes e)))
                     (setf (texit-entry-notes e) notes (texit-entry-text e) nil)))
          (setq e (texit--make-entry :chunks c :notes notes :over (make-overlay b f) :drop (nth 2 p) :colors (nth 3 p)
                                     :height (if (consp c) (+ (* 12 texit-edit--scale (length notes)) (texit-edit--px (max 0 (- (cl-loop for x in c sum (texit-edit--natural (texit-chunk-nodes x))) (nth 2 p))))) 0)))
          (texit-edit--hide e))
        (push e entries)))
    (maphash (lambda (_ e) (texit-edit--delete e)) old)
    (setq texit-edit--entries (nreverse entries))))

(defun texit-edit--delete (e)
  (mapc #'delete-overlay (texit-entry-overs e)) (delete-overlay (texit-entry-over e)))

(defun texit-edit--entry-at (p)
  "The entry that has position P."
  (let ((r nil))
    (dolist (o (overlays-in p (min (point-max) (1+ p))))
      (let ((e (overlay-get o 'texit-entry))) (when (and e (eq o (texit-entry-over e)) (<= (overlay-start o) p) (or (< p (overlay-end o)) (= p (point-max)))) (setq r e))))
    (or r (car (last texit-edit--entries)))))

(defun texit-edit--ensure (e)
  "Build the rows of entry E if they are missing or out of date."
  (when (and (consp (texit-entry-chunks e))
             (overlay-buffer (texit-entry-over e))
             (not (and (texit-entry-rows e)
                       (equal (texit-entry-text e) (buffer-substring-no-properties (texit-edit--beg e) (texit-edit--end e))))))
    (let ((inhibit-quit t)) (texit-edit--build e texit--map texit--session))))

;;;; Bringing it up to date

(defun texit-edit--update ()
  "Typeset what has changed and show it.  May be interrupted by input."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql tick texit-edit--tick)
      (let* ((map (texit-source-update)) (s texit--session))
        (unless (and s (equal (texit-session-file s) (texit-map-file map)) (equal (texit-session-preamble s) (texit-map-preamble map)))
          (setq s (texit-session-create (texit-map-file map) (texit-map-preamble map)) texit--session s))
        (let ((chunks (texit-session-galley s (texit-map-text map))))
          (setq texit--map map)
          (let ((inhibit-quit t)) (with-silent-modifications (texit-edit--sync chunks map)))
          (setq texit-edit--errors (cl-loop for c in chunks append (mapcar (lambda (e) (list (car e) (and (numberp (nth 1 e)) (null (nth 2 e)) (+ (texit-chunk-shift c) (nth 1 e))))) (texit-chunk-errors c)))
                texit-edit--tick tick)
          (texit-edit--pages-later))))))

(defun texit-edit--show-visible (&optional window start)
  "Build what WINDOW shows from START, and a bit around it."
  (let* ((w (or window (get-buffer-window))) (start (or start (if w (window-start w) (point)))) (h (if w (* 1.5 (window-body-height w t)) 900)) (es texit-edit--entries) before)
    (while (and es (cdr es) (<= (texit-edit--end (car es)) start)) (push (pop es) before))
    (let ((y 0)) (while (and es (< y h)) (texit-edit--ensure (car es)) (setq y (+ y (or (texit-entry-height (car es)) 0))) (pop es)))
    (let ((y 0)) (while (and before (< y (/ h 2))) (texit-edit--ensure (car before)) (setq y (+ y (or (texit-entry-height (car before)) 0))) (pop before)))))

(defvar texit-edit--timer nil)
(defvar texit-edit--pages-timer nil)

(defun texit-edit--later ()
  "Finish what was interrupted when there is no more input."
  (unless (timerp texit-edit--timer)
    (let ((b (current-buffer)))
      (setq texit-edit--timer
            (run-with-idle-timer 0.02 nil (lambda () (setq texit-edit--timer nil)
                                            (when (buffer-live-p b)
                                              (let ((w (get-buffer-window b)))
                                                (when w (with-selected-window w (when texit-edit-mode (texit-edit--refresh))))))))))))

(defun texit-edit--pages-later ()
  (unless (timerp texit-edit--pages-timer)
    (let ((b (current-buffer)))
      (setq texit-edit--pages-timer
            (run-with-idle-timer texit-edit-pages-delay nil
                                 (lambda () (setq texit-edit--pages-timer nil)
                                   (when (buffer-live-p b) (with-current-buffer b (when texit-edit-mode (texit-edit--do-pages))))))))))

(defun texit-edit--do-pages ()
  "Find the page numbers and show what depends on them."
  (if (not (eql texit-edit--tick (buffer-chars-modified-tick))) (texit-edit--later)
    (when (while-no-input
            (texit-preview--safely
             (let ((doc (texit-session-update texit--session (texit-map-text texit--map))))
               (setq texit--doc doc texit--doc-tick texit-edit--tick)
               (let ((inhibit-quit t)) (with-silent-modifications (texit-edit--sync (texit-doc-chunks doc) texit--map)))
               (texit-edit--show-visible) (texit-edit--paint)))
            nil)
      (texit-edit--pages-later))))

(defun texit-edit--refresh ()
  "Bring the whole display up to date, unless input arrives."
  (if (while-no-input
        (texit-preview--safely (texit-edit--update) (with-silent-modifications (texit-edit--show-visible) (texit-edit--ensure (texit-edit--entry-at (point))) (texit-edit--paint)))
        nil)
      (texit-edit--later)
    (texit-edit--popup)))

;;;; From positions to places

(defun texit-edit--row-of (e p)
  "Index of the row of entry E that shows position P, or nil."
  (let* ((rows (texit-entry-rows e)) (rel (- p (texit-edit--beg e))) (n (length rows)) (r nil))
    (dotimes (i n) (when (<= (texit-row-beg (aref rows i)) rel) (setq r i)))
    r))

(defun texit-edit--place (p)
  "Where position P is shown: (ENTRY INDEX X BASELINE SIZE CHAR), or nil."
  (let ((e (texit-edit--entry-at p)))
    (when e
      (texit-edit--ensure e)
      ;; In front of anything else, or where nothing is: the end of what is before.
      (let ((es (memq e texit-edit--entries)))
        (when (and (= 0 (length (texit-entry-rows e))) es)
          (let ((b nil)) (cl-loop for x in texit-edit--entries until (eq x e) when (consp (texit-entry-chunks x)) do (texit-edit--ensure x) (when (> (length (texit-entry-rows x)) 0) (setq b x)))
               (when b (setq e b)))))
      (let* ((i (texit-edit--row-of e p)) (r (and i (aref (texit-entry-rows e) i))) (rel (- p (texit-edit--beg e))) best first)
        (when r
          (dolist (c (texit-row-chars r))
            (unless first (setq first c))
            (when (and (<= (aref c 0) rel) (or (null best) (> (aref c 0) (aref best 0)))) (setq best c)))
          (cond
           (best (let* ((d (- rel (aref best 0))) (n (aref best 5)) (x (+ (aref best 1) (* (aref best 3) (min 1.0 (/ (float d) n))))))
                   ;; Blanks at the end of a line do not show.
                   (when (> d n)
                     (let ((k (- d n)) (s (+ (texit-edit--beg e) (aref best 0) n)))
                       (when (and (<= p (point-max)) (string-match-p "\\`[ \t]+\\'" (buffer-substring-no-properties s p))) (setq x (+ x (* 0.3 (min k 40) (aref best 4)))))))
                   (list e i x (aref best 2) (aref best 4) best)))
           (first (list e i (aref first 1) (aref first 2) (aref first 4) first))
           (t (list e i 0 (texit-row-height r) (min (* 10 texit-edit--scale) (texit-row-height r)) nil))))))))

(defun texit-edit--place-in (pl p ob)
  "PL, the place of P, or the start of object OB if PL is still before that."
  (or (and pl ob (> p (nth 0 ob))
           (let* ((e (nth 0 pl)) (b (texit-edit--beg e)) (c (nth 5 pl)) (from (- p b)) (to (- (nth 1 ob) b)))
             (when (or (null c) (< (aref c 0) (- (nth 0 ob) b)) (>= (aref c 0) to))
               (let (best at)
                 (dotimes (i (length (texit-entry-rows e)))
                   (dolist (x (texit-row-chars (aref (texit-entry-rows e) i)))
                     (when (and (<= from (aref x 0)) (< (aref x 0) to) (or (null best) (< (aref x 0) (aref best 0)))) (setq best x at i))))
                 (and best (list e at (aref best 1) (aref best 2) (aref best 4) best))))))
      pl))

(defun texit-edit--visible-p (p)
  "Non-nil if the character at P can be seen."
  (let* ((e (texit-edit--entry-at p)) (rel (and e (- p (texit-edit--beg e)))))
    (when e (texit-edit--ensure e)
          (seq-some (lambda (r) (cl-some (lambda (c) (and (<= (aref c 0) rel) (< rel (+ (aref c 0) (aref c 5))))) (texit-row-chars r))) (texit-entry-rows e)))))

(defun texit-edit--hit (e i x y)
  "Position of what is at X, Y of row I of entry E."
  (let* ((r (aref (texit-entry-rows e) i)) (bd nil) (best nil))
    (dolist (c (texit-row-chars r))
      (let* ((cy (aref c 2)) (s (aref c 4)) (dy (cond ((< y (- cy (* 0.8 s))) (- cy (* 0.8 s) y)) ((> y (+ cy (* 0.25 s))) (- y cy (* 0.25 s))) (t 0)))
             (dx (cond ((< x (aref c 1)) (- (aref c 1) x)) ((> x (+ (aref c 1) (aref c 3))) (- x (aref c 1) (aref c 3))) (t 0))) (d (+ (* 6 dy) dx)))
        (when (or (null bd) (< d bd)) (setq bd d best c))))
    (+ (texit-edit--beg e)
       (if (null best) (texit-row-beg r)
         (+ (aref best 0) (max 0 (min (aref best 5) (round (/ (* (aref best 5) (- x (aref best 1))) (max 0.1 (aref best 3)))))))))))

;;;; What point is in

(defconst texit-edit--flowing
  '("document" "itemize" "enumerate" "description" "quote" "quotation" "center" "flushleft" "flushright" "abstract" "verse" "multicols" "theorem" "lemma" "proof" "definition" "corollary" "remark" "proposition" "example" "sloppypar" "titlepage" "appendix")
  "Environments whose text is edited in place.")
(defconst texit-edit--plain-commands
  '("part" "chapter" "section" "subsection" "subsubsection" "paragraph" "subparagraph" "title" "author" "date" "item" "par" "noindent" "centering" "maketitle" "tableofcontents" "newpage" "clearpage" "bibliography" "appendix" "begin" "end" "small" "large" "Large" "normalsize" "medskip" "bigskip" "smallskip" "hfill" "vfill")
  "Commands that are markup for the text after them.")

(defun texit-edit--object-at (p)
  "The thing that P is in and that is not just text: (BEG END TYPE), or nil."
  (let ((e (texit-edit--entry-at p)))
    (cond
     ((null e) nil)
     ((eq (texit-entry-chunks e) 'preamble) (list (texit-edit--beg e) (texit-edit--end e) 'preamble))
     (t (or (if (texit-map-segs texit--map) (texit-edit--org-object p) (texit-edit--tex-object p (texit-edit--beg e)))
            (texit-edit--hidden-lines p))))))

(defun texit-edit--org-object (p)
  (let* ((v (texit-map-segs texit--map)) (s nil) (best nil))
    (seq-do (lambda (x) (when (and (nth 3 x) (<= (nth 2 x) p) (< p (+ (nth 2 x) (length (texit-block-pos (nth 3 x))) 100000))) (setq s x))) v)
    (when s
      (let ((o (- p (nth 2 s))))
        (dolist (x (texit-block-objs (nth 3 s)))
          (when (and (<= (nth 0 x) o) (< o (nth 1 x)) (not (memq (nth 2 x) '(special-block)))
                     (or (null best) (< (nth 0 x) (nth 0 best)) (> (nth 1 x) (nth 1 best))))
            (setq best x)))
        (when best
          (let ((b (+ (nth 2 s) (nth 0 best))) (f (min (point-max) (+ (nth 2 s) (nth 1 best)))))
            (while (and (> f b) (eq (char-before f) ?\n)) (setq f (1- f)))
            (and (< b f) (<= p f) (list b f (nth 2 best)))))))))

(defun texit-edit--skip-args (p)
  "Position after the arguments that begin at P."
  (save-excursion
    (goto-char p)
    (let ((go t))
      (while go
        (cond ((eq (char-after) ?*) (forward-char))
              ((eq (char-after) ?\[) (let ((q (save-excursion (and (re-search-forward "\\]" (min (point-max) (+ (point) 2000)) t) (point))))) (if q (goto-char q) (setq go nil))))
              ((eq (char-after) ?{) (let ((d 0) (lim (min (point-max) (+ (point) 20000))) (q nil))
                                      (save-excursion
                                        (while (and (not q) (re-search-forward "\\\\.\\|[{}]" lim t))
                                          (pcase (char-before) (?{ (unless (eq (char-before (1- (point))) ?\\) (setq d (1+ d))))
                                            (?} (unless (eq (char-before (1- (point))) ?\\) (setq d (1- d)) (when (= d 0) (setq q (point))))))))
                                      (if q (goto-char q) (setq go nil))))
              (t (setq go nil))))
      (point))))

(defun texit-edit--tex-object (p beg)
  "Like `texit-edit--object-at' for P in a LaTeX buffer, searching from BEG."
  (save-excursion
    (goto-char beg)
    (let ((r nil) (case-fold-search nil))
      (while (and (not r) (<= (point) p) (re-search-forward "\\\\begin *{\\([^}]*\\)}\\|\\\\end *{[^}]*}\\|\\\\\\([a-zA-Z@]+\\)\\|\\\\[[(]\\|\\\\.\\|\\$\\$?\\|%" nil t))
        (let* ((b (match-beginning 0)) (m (match-string-no-properties 0)) (env (match-string-no-properties 1)) (cmd (match-string-no-properties 2)) (e (point)) (type 'markup))
          (cond
           ((> b p) (goto-char (point-max)))
           (t
            (cond
             ((equal m "%") (setq e (line-end-position) type 'comment))
             ((member m '("$" "$$" "\\(" "\\["))
              (setq type 'math e (if (re-search-forward (pcase m ("$" "\\(?:[^\\$]\\|\\`\\)\\(\\$\\)") ("$$" "\\$\\$") ("\\(" "\\\\)") (_ "\\\\\\]")) nil t) (point) e)))
             ((and env (not (member (string-remove-suffix "*" env) texit-edit--flowing)))
              (let ((d 1) (re (format "\\\\\\(begin\\|end\\) *{%s}" (regexp-quote env))))
                (while (and (> d 0) (re-search-forward re nil t)) (setq d (if (equal (match-string 1) "begin") (1+ d) (1- d))))
                (setq e (if (= d 0) (point) e) type 'environment)))
             (env (setq e (texit-edit--skip-args e)))
             ((and cmd (member cmd texit-edit--plain-commands)) (setq e (if (eq (char-after e) ?\[) (texit-edit--skip-args e) e) type nil))
             (cmd (setq e (texit-edit--skip-args e) type 'macro)))
            (when (and type (< p e)) (setq r (list b e type)))
            (goto-char (max e (1+ b)))))))
      r)))

(defun texit-edit--line-hidden-p (p)
  "Non-nil if the line at P has text of which nothing can be seen."
  (save-excursion
    (goto-char p)
    (let ((b (line-beginning-position)) (e (line-end-position)))
      (and (not (string-blank-p (buffer-substring-no-properties b e)))
           (not (cl-loop for q from b below e thereis (texit-edit--visible-p q)))))))

(defun texit-edit--hidden-lines (p)
  "The lines around P that cannot be seen, as an object."
  (when (and (< p (point-max)) (or (not (texit-edit--visible-p p)) nil) (texit-edit--line-hidden-p p))
    (save-excursion
      (goto-char p) (forward-line 0)
      (let ((b (point)) e (n 0))
        (while (and (not (bobp)) (< n 30) (save-excursion (forward-line -1) (texit-edit--line-hidden-p (point)))) (forward-line -1) (setq b (point) n (1+ n)))
        (goto-char p) (setq n 0)
        (while (and (setq e (line-end-position)) (< n 30) (= 0 (forward-line 1)) (not (eobp)) (texit-edit--line-hidden-p (point))) (setq n (1+ n)))
        (list b e 'hidden)))))

(defun texit-edit--stop-p (p)
  "Non-nil if the cursor can be at P."
  (or (= p (point-min)) (= p (point-max)) (texit-edit--visible-p p) (texit-edit--visible-p (1- p)) (and (texit-edit--object-at p) t)))

(defun texit-edit--snap (forward)
  "Move point to where the cursor can be, FORWARD or else back."
  (let ((n 0) (p (point)))
    (while (and (< n 5000) (not (texit-edit--stop-p p))) (setq p (+ p (if forward 1 -1)) n (1+ n)))
    (goto-char p)))

;;;; Painting the cursor and the region

(defun texit-edit--rects (r from to face)
  "SVG for the background FACE of what is between FROM and TO in row R."
  (let ((cl (texit--color-name face :background)) runs)
    ;; One rectangle for each line, from the first to the last character.
    (dolist (c (texit-row-chars r))
      (when (and (< (aref c 0) to) (< from (+ (aref c 0) (aref c 5))))
        (let ((h (cl-find-if (lambda (u) (< (abs (- (nth 0 u) (aref c 2))) (* 0.6 (aref c 4)))) runs)) (a (aref c 1)) (b (+ (aref c 1) (aref c 3))))
          (if h (setf (nth 1 h) (min a (nth 1 h)) (nth 2 h) (max b (nth 2 h)) (nth 3 h) (max (nth 3 h) (aref c 4)))
            (push (list (aref c 2) a b (aref c 4)) runs)))))
    (mapconcat (lambda (u) (texit-edit--rect (nth 1 u) (- (nth 0 u) (* 0.85 (nth 3 u))) (- (nth 2 u) (nth 1 u)) (* 1.15 (nth 3 u)) cl)) runs "")))

(defun texit-edit--rect (x y w h color)
  "SVG for a rectangle in pixels."
  (let ((k (/ 100.0 texit-edit--scale))) (format "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\" fill=\"%s\"/>" (- (* k x) (/ texit-edit--margin 655.36)) (* k y) (* k (max w 0.5)) (* k h) color)))

(defun texit-edit--paint ()
  "Draw the cursor, the region and the thing that point is in."
  (let* ((inhibit-quit t) (p (point)) (ob (texit-edit--object-at p)) (pl (texit-edit--place-in (texit-edit--place p) p ob)) (new nil) (reg (and (region-active-p) (cons (region-beginning) (region-end)))) (blank (texit-edit--blank-line-p p)))
    (setq texit-edit--object ob
          texit-edit--caret (and pl (list (nth 0 pl) (nth 1 pl) (nth 2 pl) (- (nth 3 pl) (* 0.75 (nth 4 pl))) (+ (nth 3 pl) (* 0.22 (nth 4 pl))))))
    (cl-flet ((want (e i under over)
                (let ((x (assoc (cons e i) new (lambda (a b) (and (eq (car a) (car b)) (eq (cdr a) (cdr b)))))))
                  (if x (setcdr x (list (concat (nth 0 (cdr x)) under) (concat (nth 1 (cdr x)) over))) (push (cons (cons e i) (list under over)) new)))))
      (dolist (z (list (and ob (list (nth 0 ob) (nth 1 ob) 'texit-edit-object)) (and reg (list (car reg) (cdr reg) 'region))))
        (when z
          (dolist (o (overlays-in (nth 0 z) (max (1+ (nth 0 z)) (nth 1 z))))
            (let ((i (overlay-get o 'texit-row)) (e (overlay-get o 'texit-entry)))
              (when i (let ((u (texit-edit--rects (aref (texit-entry-rows e) i) (- (nth 0 z) (texit-edit--beg e)) (- (nth 1 z) (texit-edit--beg e)) (nth 2 z)))) (want e i u "")))))))
      (when (and pl (not blank))
        (cl-destructuring-bind (e i x top bot) texit-edit--caret
          (want e i "" (texit-edit--rect (max 0 (- x 0.5)) (max 0 top) 2 (- bot (max 0 top)) (texit--color-name 'texit-edit-cursor :background))))))
    (with-silent-modifications
      ;; Clean what is no longer wanted, then draw.
      (dolist (x texit-edit--painted)
        (unless (cl-find-if (lambda (n) (and (eq (car (car n)) (car x)) (eq (cdr (car n)) (cdr x)))) new) (texit-edit--draw (car x) (cdr x) "" "")))
      (dolist (n new) (texit-edit--draw (car (car n)) (cdr (car n)) (nth 1 n) (nth 2 n)))
      (setq texit-edit--painted (mapcar #'car new))
      (texit-edit--draw-blank (and blank pl) pl))))

(defun texit-edit--draw (e i under over)
  "Show row I of entry E with UNDER and OVER drawn on it."
  (let ((r (and (< i (length (texit-entry-rows e))) (aref (texit-entry-rows e) i))) (o (nth i (texit-entry-overs e))))
    (when (and r (not (and (equal under (or (texit-row-under r) "")) (equal over (or (texit-row-over r) "")))))
      (setf (texit-row-under r) under (texit-row-over r) over)
      (when (and o (overlay-buffer o) (consp (overlay-get o 'display))) (overlay-put o 'display (texit-edit--row-image r))))))

(defun texit-edit--blank-line-p (p)
  "Non-nil if P is where a new paragraph would begin."
  (save-excursion (goto-char p) (and (bolp) (or (eolp) (looking-at-p "[ \t]*$")) (not (texit-edit--visible-p (max (point-min) (1- p)))))))

(defun texit-edit--draw-blank (on pl)
  "Show an empty line with the cursor after the row in PL if ON."
  (when (overlayp texit-edit--blank)
    ;; The string of the overlay before goes back to what it was.
    (when (overlay-buffer texit-edit--blank) (when (overlay-get texit-edit--blank 'after-string) (overlay-put texit-edit--blank 'after-string texit-edit--newline)))
    (setq texit-edit--blank nil))
  (when on
    (let* ((o (nth (nth 1 pl) (texit-entry-overs (nth 0 pl)))) (h (* 12 texit-edit--scale)) (w (texit-row-width (aref (texit-entry-rows (nth 0 pl)) (nth 1 pl)))) (k (/ 100.0 texit-edit--scale))
           (svg (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%dpx\" height=\"%dpx\" viewBox=\"-2400 0 %.1f %.1f\">%s</svg>" w (round h) (* k w) (* k h)
                        (texit-edit--rect (texit-edit--px texit-edit--margin) (* 0.1 h) 2 (* 0.8 h) (texit--color-name 'texit-edit-cursor :background)))))
      (when (and o (overlay-get o 'after-string))
        (overlay-put o 'after-string (concat texit-edit--newline (propertize "x" 'display (list 'image :type 'svg :data svg :scale 1 :ascent 80 :width w :height (round h)) 'line-prefix (overlay-get o 'line-prefix)) texit-edit--newline))
        (setq texit-edit--blank o)))))

;;;; The source of what point is in

(defvar texit-edit--frame nil "Frame that shows source.")
(defvar-local texit-edit--source nil "Indirect buffer for the frame.")
(defvar-local texit-edit--line-popup nil "Overlay that shows source in the buffer itself.")

(defun texit-edit--popup ()
  "Show the source of what point is in, or hide it."
  (let ((ob (and texit-edit-popup (get-buffer-window) texit-edit--object)))
    (when (overlayp texit-edit--line-popup) (delete-overlay texit-edit--line-popup) (setq texit-edit--line-popup nil))
    (cond ((null ob) (texit-edit--popup-hide))
          ((and (eq texit-edit-popup 'frame) (display-graphic-p)) (texit-edit--popup-frame (nth 0 ob) (nth 1 ob)))
          (t (texit-edit--popup-line (nth 0 ob) (nth 1 ob))))))

(defun texit-edit--popup-hide () (when (and (frame-live-p texit-edit--frame) (frame-visible-p texit-edit--frame)) (make-frame-invisible texit-edit--frame)))

(defun texit-edit--source-string (beg end)
  "The source from BEG to END with the cursor."
  (font-lock-ensure beg end)
  (let* ((s (buffer-substring beg end)) (i (- (point) beg)))
    (remove-text-properties 0 (length s) '(invisible nil display nil line-prefix nil wrap-prefix nil composition nil) s)
    (setq s (concat s " "))
    (when (<= 0 i (1- (length s)))
      (if (eq (aref s i) ?\n) (setq s (concat (substring s 0 i) (propertize " " 'face 'cursor) (substring s i))) (put-text-property i (1+ i) 'face 'cursor s)))
    (add-face-text-property 0 (length s) 'texit-edit-popup t s)
    s))

(defun texit-edit--popup-line (beg end)
  "Show the source from BEG to END in the buffer."
  (let* ((c texit-edit--caret) (o (and c (car (last (texit-entry-overs (car c)))))))
    (when (and o (overlay-buffer o))
      (setq texit-edit--line-popup (make-overlay (overlay-end o) (overlay-end o)))
      (overlay-put texit-edit--line-popup 'before-string (concat (texit-edit--source-string beg end) "\n")))))

(defun texit-edit--popup-frame (beg end)
  "Show the source from BEG to END in a frame of its own."
  (let ((parent (selected-frame)) (base (current-buffer)) (p (point)) (win (selected-window)))
    ;; Not the empty lines after it, unless the cursor is there.
    (setq end (max p (save-excursion (goto-char end) (skip-chars-backward " \t\n" beg) (point))))
    (unless (buffer-live-p texit-edit--source)
      (setq texit-edit--source (make-indirect-buffer base (generate-new-buffer-name (format " *source of %s*" (buffer-name))) nil))
      (with-current-buffer texit-edit--source
        (setq-local buffer-invisibility-spec nil mode-line-format nil header-line-format nil cursor-in-non-selected-windows 'box cursor-type 'box truncate-lines nil show-trailing-whitespace nil
                    left-fringe-width 0 right-fringe-width 0 left-margin-width 1 right-margin-width 1 tab-line-format nil line-spacing nil)
        (face-remap-add-relative 'default 'texit-edit-popup)))
    (font-lock-ensure beg end)
    (unless (and (frame-live-p texit-edit--frame) (eq (frame-parent texit-edit--frame) parent))
      (when (frame-live-p texit-edit--frame) (delete-frame texit-edit--frame))
      (setq texit-edit--frame
            (let ((after-make-frame-functions nil))
              (make-frame `((parent-frame . ,parent) (minibuffer . ,(minibuffer-window parent)) (visibility . nil) (undecorated . t) (no-accept-focus . t) (no-focus-on-map . t) (no-other-frame . t) (unsplittable . t) (skip-taskbar . t)
                            (min-width . 1) (min-height . 1) (width . 20) (height . 1) (internal-border-width . 0) (child-frame-border-width . 1) (vertical-scroll-bars . nil) (horizontal-scroll-bars . nil) (menu-bar-lines . 0) (tool-bar-lines . 0) (tab-bar-lines . 0) (left-fringe . 0) (right-fringe . 0) (desktop-dont-save . t))))))
    ;; Without a window manager the frame gets the focus from the mouse.
    (redirect-frame-focus texit-edit--frame parent)
    (let* ((f texit-edit--frame) (w (frame-root-window f)) (cw (frame-char-width f)) (ch (frame-char-height f)) (frame-resize-pixelwise t) size)
      (set-face-background 'child-frame-border (texit--color-name 'shadow :foreground) f)
      (with-current-buffer texit-edit--source (widen) (narrow-to-region beg end))
      (unless (eq (window-buffer w) texit-edit--source) (set-window-dedicated-p w nil) (set-window-buffer w texit-edit--source))
      (let ((tx (window-text-pixel-size w beg end (- (frame-pixel-width parent) (* 4 cw)) (* ch texit-edit-popup-height))))
        ;; Room for the cursor at the end, and for the margins.
        (setq size (cons (+ (car tx) (* 3 cw)) (max ch (cdr tx)))))
      (unless (and (= (car size) (frame-text-width f)) (= (cdr size) (frame-text-height f))) (set-frame-size f (car size) (cdr size) t))
      (set-window-point w p)
      (let ((xy (texit-edit--popup-position win beg end size))) (when xy (modify-frame-parameters f `((left . ,(car xy)) (top . ,(cdr xy))))))
      (unless (frame-visible-p f) (make-frame-visible f))
      ;; Selecting the window, even for a moment, would undo the redirection.
      (unless (pos-visible-in-window-p p w)
        (set-window-start w (with-current-buffer texit-edit--source (save-excursion (goto-char p) (forward-line (- (/ texit-edit-popup-height 2))) (point))))))))

(defun texit-edit-switch-frame (event)
  "Handle EVENT, a switch of frames, unless it is to the one with the source."
  (interactive "e")
  (unless (eq (cadr event) texit-edit--frame) (handle-switch-frame event)))

(defun texit-edit--row-extent (e i beg end)
  "Where the characters from BEG to END are in row I of entry E.
The value is (LEFT TOP BOTTOM), or nil if there are none."
  (let ((rb (texit-edit--beg e)) left top bottom)
    (dolist (ch (texit-row-chars (aref (texit-entry-rows e) i)))
      (when (<= beg (+ rb (aref ch 0)) (1- end))
        (setq left (min (or left 1.0e6) (aref ch 1))
              top (min (or top 1.0e6) (- (aref ch 2) (* 0.8 (aref ch 4))))
              bottom (max (or bottom -1.0e6) (+ (aref ch 2) (* 0.3 (aref ch 4)))))))
    (and left (list left top bottom))))

(defun texit-edit--row-top (win e i)
  "Where row I of entry E begins in WIN, in pixels, or nil if it is not visible."
  (let* ((ov (nth i (texit-entry-overs e)))
         ;; At its start is the end of the line before.
         (v (and ov (overlay-buffer ov) (pos-visible-in-window-p (min (point-max) (1+ (overlay-start ov))) win t))))
    (and v (- (nth 1 v) (or (nth 2 v) 0)))))

(defun texit-edit--popup-position (win beg end size)
  "Where the source goes in the frame of WIN: (LEFT . TOP).
It is what is from BEG to END; SIZE is that of its frame."
  (let* ((c texit-edit--caret) (e (nth 0 c)))
    (when e
      (redisplay)
      (let* ((i (nth 1 c)) (n (length (texit-entry-rows e))) (first i) (last i) (y0 (texit-edit--row-top win e i)))
        (when y0
          ;; All the lines that it is in stay visible.
          (while (and (< (1+ last) n) (texit-edit--row-extent e (1+ last) beg end)) (setq last (1+ last)))
          (while (and (> first 0) (texit-edit--row-extent e (1- first) beg end)) (setq first (1- first)))
          (let* ((edges (window-inside-pixel-edges win)) (r (aref (texit-entry-rows e) i)) (ph (frame-pixel-height (window-frame win))) (fh (+ 2 (cdr size)))
                 (caret (list (nth 2 c) (- (nth 3 c) (* 0.1 (nth 4 c))) (nth 4 c)))
                 (at (lambda (i k) (let ((top (texit-edit--row-top win e i)) (x (or (texit-edit--row-extent e i beg end) caret))) (and top (+ (nth 1 edges) top (round (nth k x)))))))
                 (left (min (nth 2 c) (or (car (texit-edit--row-extent e i beg end)) (nth 2 c))))
                 (x0 (+ (nth 0 edges) (max 0 (/ (- (window-body-width win t) (texit-row-width r)) 2))))
                 (below (funcall at last 2)) (above (funcall at first 1))
                 (y (cond ((and below (<= (+ below 4 fh) ph)) (+ below 4))
                          ((and above (>= (- above fh 4) 0)) (- above fh 4))
                          (t (max 0 (- ph fh))))))
            (cons (max 0 (min (+ x0 (round left)) (- (frame-pixel-width (window-frame win)) (car size) 2))) y)))))))

;;;; Commands

(defun texit-edit--multiline-object-p () (and texit-edit--object (save-excursion (goto-char (nth 0 texit-edit--object)) (< (line-end-position) (nth 1 texit-edit--object)))))

(defun texit-edit--move-line (dir)
  "Move point to the typeset line below (DIR 1) or above (-1)."
  (let* ((c (or texit-edit--caret (progn (texit-edit--paint) texit-edit--caret))) (ob texit-edit--object) (from (point))
         ;; The cursor in an empty line is below the row that it is noted for.
         (blank (texit-edit--blank-line-p from)))
    (unless (and (memq last-command '(texit-edit-next-line texit-edit-previous-line)) texit-edit--goal) (setq texit-edit--goal (if blank (texit-edit--px texit-edit--margin) (nth 2 c))))
    (cond
     ;; Inside the source of something: by its lines.
     ((and (texit-edit--multiline-object-p) (texit-edit--source-line dir ob)))
     ((null c) (let ((line-move-visual nil)) (forward-line dir)))
     (t
      (let* ((e (nth 0 c)) (i (nth 1 c)) (y (if (and blank (< dir 0)) 1.0e6 (/ (+ (nth 3 c) (* 3 (nth 4 c))) 4))) (found nil) (rest (if (> dir 0) (cdr (memq e texit-edit--entries)) (cdr (memq e (reverse texit-edit--entries))))))
        (while (and e (not found))
          (setq found (texit-edit--line-in (aref (texit-entry-rows e) i) y dir))
          (if found (let ((p (texit-edit--hit e i texit-edit--goal found)))
                      ;; Never the other way, as to a note that belongs above.
                      (if (or (and ob (<= (nth 0 ob) p) (< p (nth 1 ob))) (if (> dir 0) (<= p from) (>= p from))) (setq y found found nil) (goto-char p)))
            (setq i (+ i dir) y (if (> dir 0) -1.0e6 1.0e6))
            (when (or (< i 0) (>= i (length (texit-entry-rows e))))
              (setq e nil)
              (while (and rest (not e))
                (let ((x (pop rest))) (texit-edit--ensure x) (when (> (length (texit-entry-rows x)) 0) (setq e x i (if (> dir 0) 0 (1- (length (texit-entry-rows x)))))))))))
        (when (= (point) from)
          (if (> dir 0) (goto-char (point-max)) (goto-char (point-min)))))))))

(defun texit-edit--line-in (r y dir)
  "Baseline in row R of the line next to Y in direction DIR, or nil."
  (let ((b nil) (s 0))
    (dolist (c (texit-row-chars r))
      (let ((cy (aref c 2)) (m (* 0.6 (aref c 4))))
        (when (if (> dir 0) (and (> cy (+ y m)) (or (null b) (< cy b))) (and (< cy (- y m)) (or (null b) (> cy b)))) (setq b cy s (aref c 4)))))
    ;; A superscript is not a line of its own: take what is largest nearby.
    (when b
      (let ((best b) (sz s))
        (dolist (c (texit-row-chars r)) (let ((cy (aref c 2))) (when (and (> (aref c 4) sz) (< (abs (- cy b)) (* 0.7 (aref c 4))) (if (> dir 0) (> cy y) (< cy y))) (setq best cy sz (aref c 4)))))
        best))))

(defun texit-edit--source-line (dir ob)
  "Move by a line of source in direction DIR inside OB; nil if that leaves it."
  (let* ((col (current-column)) (p (save-excursion (when (= 0 (forward-line dir)) (unless (and (> dir 0) (eobp) (not (bolp))) (move-to-column col) (point))))))
    (cond ((and p (<= (nth 0 ob) p) (<= p (nth 1 ob)) (/= p (point))) (goto-char (min p (nth 1 ob))) t)
          (t nil))))

(defun texit-edit-next-line (&optional n)
  "Move N typeset lines down."
  (interactive "^p")
  (dotimes (_ (abs (or n 1))) (texit-edit--move-line (if (< (or n 1) 0) -1 1)) (when (> (abs (or n 1)) 1) (texit-edit--paint)))
  (setq this-command 'texit-edit-next-line))
(defun texit-edit-previous-line (&optional n) "Move N typeset lines up." (interactive "^p") (texit-edit-next-line (- (or n 1))))

(defun texit-edit--line-edge (right)
  "Position of the left or RIGHT end of the typeset line that point is in."
  (let ((c texit-edit--caret))
    (cond ((texit-edit--multiline-object-p) (if right (line-end-position) (line-beginning-position)))
          ((or (null c) (texit-edit--blank-line-p (point))) (if right (line-end-position) (line-beginning-position)))
          (t (let ((y (/ (+ (nth 3 c) (* 3 (nth 4 c))) 4))) (texit-edit--hit (nth 0 c) (nth 1 c) (if right 1.0e5 -1.0e5) y))))))
(defun texit-edit-beginning-of-line () "Move to the beginning of the typeset line." (interactive "^") (goto-char (texit-edit--line-edge nil)))
(defun texit-edit-end-of-line () "Move to the end of the typeset line." (interactive "^") (goto-char (texit-edit--line-edge t)))
(defun texit-edit-kill-line ()
  "Kill to the end of the typeset line, or what separates it from the next."
  (interactive)
  (let ((e (texit-edit--line-edge t))) (kill-region (point) (if (> e (point)) e (min (point-max) (1+ (point)))))))

(defun texit-edit-newline ()
  "Begin a new line, or a new item in a list.
As always in Org and LaTeX, a new paragraph takes an empty line."
  (interactive "*")
  (cond ((or texit-edit--object (save-excursion (goto-char (line-beginning-position)) (looking-at-p "[ \t]*$"))) (newline))
        ((and (derived-mode-p 'org-mode) (org-at-item-p)) (org-insert-item))
        ((and (not (derived-mode-p 'org-mode)) (save-excursion (re-search-backward "\\\\\\(begin\\|end\\) *{\\(itemize\\|enumerate\\)}" nil t) (equal (match-string 1) "begin"))
              (save-excursion (re-search-backward "\\\\item\\|\\\\begin" nil t)))
         (insert "\n\\item "))
        (t (newline))))

(defun texit-edit--event-position (event)
  "Buffer position of what EVENT, a mouse event position, is on."
  (let* ((w (posn-window event)) (p (posn-point event)))
    (when (and (windowp w) (numberp p))
      (with-current-buffer (window-buffer w)
        (let* ((o (cl-find-if (lambda (o) (overlay-get o 'texit-row)) (overlays-in p (1+ p)))))
          (if (not o) p
            (let* ((e (overlay-get o 'texit-entry)) (i (overlay-get o 'texit-row)) (xy (posn-object-x-y event)) (image (posn-image event))
                   (x (if image (car xy) (- (car (posn-x-y event)) (/ (- (window-body-width w t) (texit-row-width (aref (texit-entry-rows e) i))) 2)))) (y (if image (cdr xy) (/ (texit-row-height (aref (texit-entry-rows e) i)) 2))))
              (texit-edit--hit e i x y))))))))

(defun texit-edit-mouse (event)
  "Move point to where EVENT is; dragging selects."
  (interactive "e")
  (let* ((s (event-start event)) (p (texit-edit--event-position s)))
    (select-window (posn-window s))
    (when p
      (deactivate-mark) (goto-char p) (texit-edit--snap t) (texit-edit--paint) (texit-edit--popup-hide)
      (let ((from (point)) ev)
        (track-mouse
          (while (progn (setq ev (read-event)) (or (mouse-movement-p ev) (memq (car-safe ev) '(switch-frame select-window))))
            (when (mouse-movement-p ev)
              (let ((q (texit-edit--event-position (event-start ev))))
                (when (and q (/= q (point)))
                  (unless mark-active (push-mark from t t))
                  (goto-char q) (texit-edit--paint) (redisplay))))))
        (if (not (eq (event-basic-type ev) 'mouse-1)) (push ev unread-command-events)
          ;; Where the button was released, if the way there was not reported.
          (let ((q (and (memq 'drag (event-modifiers ev)) (texit-edit--event-position (event-end ev)))))
            (when (and q (/= q (point)))
              (unless mark-active (push-mark from t t))
              (goto-char q))))
        (when (and (eventp ev) (memq 'double (event-modifiers ev))) (when-let* ((b (bounds-of-thing-at-point 'word))) (push-mark (car b) t t) (goto-char (cdr b))))))))

(defvar-keymap texit-edit-mode-map
  :doc "Keys while editing the typeset document."
  "<switch-frame>" #'texit-edit-switch-frame
  "<remap> <next-line>" #'texit-edit-next-line
  "<remap> <previous-line>" #'texit-edit-previous-line
  "<remap> <move-beginning-of-line>" #'texit-edit-beginning-of-line
  "<remap> <org-beginning-of-line>" #'texit-edit-beginning-of-line
  "<remap> <move-end-of-line>" #'texit-edit-end-of-line
  "<remap> <org-end-of-line>" #'texit-edit-end-of-line
  "<remap> <kill-line>" #'texit-edit-kill-line
  "<remap> <org-kill-line>" #'texit-edit-kill-line
  "<remap> <newline>" #'texit-edit-newline
  "<remap> <org-return>" #'texit-edit-newline
  "<remap> <TeX-newline>" #'texit-edit-newline
  "S-<return>" #'newline
  "<down-mouse-1>" #'texit-edit-mouse "<mouse-1>" #'ignore "<drag-mouse-1>" #'ignore
  "<double-mouse-1>" #'ignore "<double-down-mouse-1>" #'texit-edit-mouse)

(defun texit-edit--post-command ()
  "Follow the command that was just done."
  (when texit-edit-mode
    (texit-preview--safely
     (let ((changed (not (eql texit-edit--tick (buffer-chars-modified-tick)))) (moved (not (eql (point) texit-edit--point))))
       (unless (memq this-command '(texit-edit-next-line texit-edit-previous-line)) (setq texit-edit--goal nil))
       (cond
        (changed (texit-edit--refresh))
        (t (when (and moved texit-edit--point (texit-edit--entry-at (point))) (texit-edit--snap (>= (point) texit-edit--point)))
           (when (or moved mark-active texit-edit--painted) (with-silent-modifications (texit-edit--ensure (texit-edit--entry-at (point)))) (texit-edit--paint) (texit-edit--popup))))
       (setq texit-edit--point (point))))))

(defun texit-edit--scrolled (w start)
  "Build what window W shows from START."
  (with-current-buffer (window-buffer w)
    (when texit-edit-mode
      (texit-preview--safely (when (eql texit-edit--tick (buffer-chars-modified-tick)) (with-silent-modifications (save-excursion (texit-edit--show-visible w start))))))))

(defun texit-edit--refold (&rest _)
  "Show or hide what Org has unfolded or folded."
  (when texit-edit-mode
    (with-silent-modifications
      (dolist (e texit-edit--entries) (if (> (length (texit-entry-rows e)) 0) (texit-edit--place-rows e) (texit-edit--hide e))))
    (setq texit-edit--painted nil) (texit-edit--paint)))

(defvar-local texit-edit--saved nil "Local variables to restore.")

;;;###autoload
(define-minor-mode texit-edit-mode
  "Edit the current Org or LaTeX buffer as it is typeset.
What you type goes into the text at once and is shown typeset.  In a
formula, a macro or anything else that is not plain text the source is
shown in a small frame while point is in it.
\\{texit-edit-mode-map}"
  :lighter (:eval (texit-edit--lighter)) :group 'texit
  (if texit-edit-mode
      (progn
        (texit--collect-rarely)
        (when (bound-and-true-p texit-preview-mode) (texit-preview-mode -1))
        (setq texit-edit--saved (mapcar (lambda (v) (cons v (and (local-variable-p v) (list (symbol-value v))))) '(cursor-type global-disable-point-adjustment line-spacing truncate-lines redisplay-highlight-region-function redisplay-unhighlight-region-function)))
        (setq-local cursor-type nil global-disable-point-adjustment t line-spacing nil truncate-lines t
                    ;; The region is drawn into the lines.
                    redisplay-highlight-region-function #'ignore redisplay-unhighlight-region-function #'ignore
                    texit-edit--scale (* texit-edit-scale (texit-pixels-per-point)))
        (setq texit-edit--entries nil texit-edit--tick nil texit-edit--painted nil texit-edit--caret nil texit-edit--point nil texit-edit--object nil texit-edit--blank nil)
        (add-hook 'post-command-hook #'texit-edit--post-command 90 t)
        (add-hook 'window-scroll-functions #'texit-edit--scrolled nil t)
        (add-hook 'kill-buffer-hook #'texit-edit--popup-hide nil t)
        (add-hook 'window-selection-change-functions #'texit-edit--selected nil t)
        (add-hook 'org-cycle-hook #'texit-edit--refold nil t)
        (texit-edit--update)
        ;; The contents and references need page numbers from the start.
        (texit-session-update texit--session (texit-map-text texit--map)) (setq texit-edit--tick nil) (texit-edit--update)
        (with-silent-modifications (texit-edit--show-visible))
        (unless (texit-edit--stop-p (point)) (texit-edit--snap t))
        (texit-edit--paint) (setq texit-edit--point (point)))
    (remove-hook 'post-command-hook #'texit-edit--post-command t)
    (remove-hook 'window-scroll-functions #'texit-edit--scrolled t)
    (remove-hook 'kill-buffer-hook #'texit-edit--popup-hide t)
    (remove-hook 'window-selection-change-functions #'texit-edit--selected t)
    (remove-hook 'org-cycle-hook #'texit-edit--refold t)
    (texit-edit--popup-hide)
    (when (overlayp texit-edit--line-popup) (delete-overlay texit-edit--line-popup))
    (when (buffer-live-p texit-edit--source) (kill-buffer texit-edit--source))
    (mapc #'texit-edit--delete texit-edit--entries)
    (setq texit-edit--entries nil texit-edit--caret nil texit-edit--source nil)
    (dolist (v texit-edit--saved) (if (cdr v) (set (car v) (cadr v)) (kill-local-variable (car v))))))

(defun texit-edit--selected (w)
  (unless (eq w (selected-window)) (texit-edit--popup-hide)))

(defun texit-edit--lighter ()
  (if texit-edit--errors (concat " Typeset" (propertize (format "[%d]" (length texit-edit--errors)) 'face 'error)) " Typeset"))

(provide 'texit-edit)
;;; texit-edit.el ends here
