;;; texit-source.el --- From buffers to LaTeX, keeping positions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The live views need, for a buffer, its LaTeX and a way to tell which
;; character of the buffer each character of the LaTeX comes from.
;;
;; A LaTeX buffer is its own source.  An Org buffer is cut into blocks at
;; blank lines and headings; each is translated by Org's own LaTeX exporter
;; and kept, so that after an edit only the block that changed is translated
;; again.  Positions survive the exporter as text properties on words.
;;
;; `texit-source-update' returns a `texit-map' for the current buffer.

;;; Code:

(require 'texit)

(cl-defstruct texit-map
  "LaTeX TEXT made from a buffer; positions in it count from 0."
  text
  segs                                  ; vector of (BEG END ORIGIN BLOCK), or nil if TEXT is the buffer
  offset                                ; position in the buffer of TEXT's start, if there are no SEGS
  preamble                              ; preamble to use if TEXT has none
  file
  notes)                                ; list of (LABEL BEG END): footnotes defined elsewhere in the buffer

(cl-defstruct texit-block
  "Translation of part of an Org buffer."
  latex                                 ; string without properties
  pos                                   ; vector: offset in the block of each character of LATEX, or nil
  objs                                  ; list of (BEG END TYPE), offsets in the block
  notes                                 ; list of (BEG END LABEL): parts of LATEX that come from a footnote
  deps)                                 ; list of (NAME . LABEL) that links resolved to

(defun texit-map--seg (map i)
  "Segment of MAP that has character I of its text."
  (let* ((v (texit-map-segs map)) (a 0) (b (1- (length v))) r)
    (while (and (not r) (<= a b))
      (let* ((m (/ (+ a b) 2)) (s (aref v m)))
        (cond ((< i (nth 0 s)) (setq b (1- m))) ((>= i (nth 1 s)) (setq a (1+ m))) (t (setq r s)))))
    r))

(defun texit-map-to-buffer (map i)
  "Buffer position that character I of MAP's text comes from, or nil."
  (if (null (texit-map-segs map)) (+ i (texit-map-offset map))
    (let* ((s (texit-map--seg map i)) (o (and s (- i (nth 0 s)))) (b (and s (nth 3 s))))
      (when b
        (let ((p (and (< o (length (texit-block-pos b))) (aref (texit-block-pos b) o))) (n (cl-find-if (lambda (n) (and (<= (nth 0 n) o) (< o (nth 1 n)))) (texit-block-notes b))))
          (and p (if n (let ((base (cdr (assoc (nth 2 n) (nth 4 s))))) (and base (+ base p))) (+ (nth 2 s) p))))))))

(defun texit-map-near (map i)
  "Buffer position that belongs to character I of MAP's text or one close to it."
  (or (texit-map-to-buffer map i)
      (let* ((s (and (texit-map-segs map) (texit-map--seg map i))) (b (and s (nth 3 s))))
        (when b
          (let* ((v (texit-block-pos b)) (o (- i (nth 0 s))) (n (length v)) (p nil) (k o))
            (while (and (null p) (< k n)) (setq p (aref v k) k (1+ k)))
            (setq k (min o n))
            (while (and (null p) (> k 0)) (setq k (1- k) p (aref v k)))
            (+ (nth 2 s) (or p 0)))))))

(defun texit-map-from-buffer (map pos)
  "Index in MAP's text of what comes from buffer position POS, or nil.
This is the first character from there or from as little as possible after it."
  (if (null (texit-map-segs map)) (let ((i (- pos (texit-map-offset map)))) (and (<= 0 i (length (texit-map-text map))) i))
    (let ((best nil) (bd 1.0e9) (v (texit-map-segs map)) (a 0) (b nil))
      ;; Blocks are in the order of the buffer.
      (setq b (1- (length v)))
      (while (< a b)
        (let ((m (/ (+ a b 1) 2))) (if (<= (nth 2 (aref v m)) pos) (setq a m) (setq b (1- m)))))
      (dolist (k (list a (1+ a)))
        (when (and (< k (length v)) (nth 3 (aref v k)))
          (let* ((s (aref v k)) (bl (nth 3 s)) (pv (texit-block-pos bl)) (n (length pv)) (rel (- pos (nth 2 s))) (i 0))
            (while (< i n)
              (let ((p (aref pv i)))
                (when (and p (or (null (texit-block-notes bl)) (not (cl-some (lambda (x) (and (<= (nth 0 x) i) (< i (nth 1 x)))) (texit-block-notes bl)))))
                  (let ((d (- p rel))) (when (and (>= d 0) (< d bd)) (setq bd d best (+ i (nth 0 s)))))))
              (setq i (1+ i))))))
      ;; Footnotes are somewhere else in the buffer than what refers to them.
      (seq-do (lambda (s)
                (when (nth 3 s)
                  (dolist (nt (texit-block-notes (nth 3 s)))
                    (let ((base (cdr (assoc (nth 2 nt) (nth 4 s)))) (pv (texit-block-pos (nth 3 s))))
                      (when (and base (>= pos base))
                        (cl-loop for i from (nth 0 nt) below (nth 1 nt)
                                 do (let ((p (aref pv i))) (when p (let ((d (- (+ base p) pos))) (when (and (>= d 0) (< d bd)) (setq bd d best (+ i (nth 0 s)))))))))))))
              v)
      best)))

;;;; Memory

;; Every key typed in a typeset buffer makes a few megabytes of garbage.  With
;; Emacs's usual limit half of the time would go into collecting it.

(defcustom texit-gc-cons-threshold (* 128 1024 1024)
  "Value for `gc-cons-threshold' while a buffer is shown typeset, or nil.
Garbage is then collected mostly when Emacs is idle.  The value that you
have is put back when the last such buffer is gone; it is never lowered."
  :type '(choice (const :tag "Leave it alone" nil) integer) :group 'texit)

(defvar texit--gc-timer nil)
(defvar texit--gc-saved nil "What `gc-cons-threshold' was.")
(defvar texit--gc-last 0 "Number of bytes ever used, when garbage was last collected.")
(defvar texit-live-mode nil)
(defvar texit-edit-mode nil)

(defun texit--bytes-used ()
  "About how many bytes were used so far, including those that are free again."
  (let ((c (memory-use-counts))) (+ (* 16 (nth 0 c)) (* 8 (nth 2 c)) (nth 4 c))))

(defun texit--collect-rarely ()
  "Collect garbage when idle as long as there are buffers shown typeset."
  (when (and texit-gc-cons-threshold (not texit--gc-timer) (< gc-cons-threshold texit-gc-cons-threshold))
    (setq texit--gc-saved gc-cons-threshold gc-cons-threshold texit-gc-cons-threshold
          texit--gc-last (texit--bytes-used)
          texit--gc-timer (run-with-idle-timer 2 t #'texit--collect-now))))

(defun texit--collect-now ()
  (when (> (- (texit--bytes-used) texit--gc-last) (/ gc-cons-threshold 8))
    (garbage-collect) (setq texit--gc-last (texit--bytes-used)))
  (unless (cl-some (lambda (b) (or (buffer-local-value 'texit-live-mode b) (buffer-local-value 'texit-edit-mode b))) (buffer-list))
    (cancel-timer texit--gc-timer)
    (when (eql gc-cons-threshold texit-gc-cons-threshold) (setq gc-cons-threshold texit--gc-saved))
    (setq texit--gc-timer nil)))

;;;; Aligning

(defun texit-source--align (out src pos base)
  "Fill nil entries of the vector POS for OUT by finding its words in SRC.
SRC starts at BASE.  Words are looked for in order."
  (let ((i 0) (n (length out)) (cur 0) (next -1) (bound (length src)))
    (while (< i n)
      ;; Nothing can be from after the next thing whose place is known.
      (when (< next i)
        (setq next i)
        (while (and (< next n) (or (null (aref pos next)) (< (- (aref pos next) base) cur))) (setq next (1+ next)))
        (setq bound (if (< next n) (- (aref pos next) base) (length src))))
      (if (aref pos i) (let ((p (- (aref pos i) base))) (when (and (>= p cur) (< p (length src))) (setq cur (1+ p))) (setq i (1+ i)))
        (let ((c (aref out i)))
          (cond
           ((memq c '(?\s ?\n ?\t)) (setq i (1+ i)))
           ;; Org writes $x$ as \(x\): what comes first is what it is from.
           ((let* ((d (and (eq c ?\\) (< (1+ i) n) (null (aref pos (1+ i))) (memq (aref out (1+ i)) '(?\( ?\))) (substring out i (+ i 2))))
                   (at (and d (<= cur (length src)) (string-match (concat "\\$\\|" (regexp-quote d)) src cur))) (len (and at (- (match-end 0) at))))
              (when (and at (<= (+ at len) bound) (< (- at cur) 40))
                (aset pos i (+ base at)) (aset pos (1+ i) (+ base at (1- len)))
                (setq cur (+ at len) i (+ i 2)))))
           (t
            (let* ((e (if (string-match "[[:alnum:]]+" out i) (if (= (match-beginning 0) i) (match-end 0) (1+ i)) (1+ i)))
                   (e (let ((k i)) (while (and (< k e) (null (aref pos k))) (setq k (1+ k))) (max k (1+ i))))
                   (w (substring out i e)) (f (string-search w src (min cur (length src)))))
              (if (and f (<= (+ f (length w)) bound) (< (- f cur) (if (> (length w) 2) 300 40))
                       ;; A word is not found inside another.
                       (or (< (length w) 2) (not (and (> i 0) (eq (aref out (1- i)) ?\\)))))
                  (progn (dotimes (k (- e i)) (aset pos (+ i k) (+ base f k))) (setq cur (+ f (- e i))))
                nil)
              (setq i e)))))))
    pos))

(defun texit-source--fill (out src pos base)
  "Give blanks in OUT the position after what precedes them, if SRC has one.\nPOS and BASE are as for `texit-source--align'."
  (let ((n (length out)) (i 1))
    (while (< i n)
      (when (and (null (aref pos i)) (aref pos (1- i)) (memq (aref out i) '(?\s ?\n)))
        (let ((p (1+ (- (aref pos (1- i)) base))))
          (when (and (< -1 p (length src)) (memq (aref src p) '(?\s ?\n ?\t))) (aset pos i (+ base p)))))
      (setq i (1+ i)))
    pos))

;;;; LaTeX buffers

(declare-function texit-master-file "texit-preview")
(declare-function texit-buffer-preamble "texit-preview")
(declare-function texit-org-source-update "texit-org-source")

(defun texit-source-update ()
  "Return the `texit-map' of the current buffer."
  (save-restriction
    (widen)
    (if (derived-mode-p 'org-mode) (progn (require 'texit-org-source) (texit-org-source-update))
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (make-texit-map :text text :offset (point-min) :file (or (buffer-file-name) (expand-file-name "untitled.tex"))
                        :preamble (unless (texit--text-preamble text) (texit-buffer-preamble)))))))

(provide 'texit-source)
;;; texit-source.el ends here
