;;; texit-align.el --- Alignments (\halign) -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; \halign.  The state of the innermost alignment is the vector `texit--align':
;;   0 columns: vector of [U V TABSKIP]   1 index where the preamble repeats
;;   2 first tabskip   3 spec (TARGET . SPREAD)   4 current column
;;   5 omit-p   6 kind of cell end: tab, cr, span   7 first column of a span
;;   8 display-p   9 enclosing alignment
;; Cells are unset nodes [N-UNSET w h d list span column].

;;; Code:

(defvar texit--row-tag nil "Box to set flush right in the row being made, or (left . BOX).")
(defvar texit--row-bg nil "Color literal for the background of the next row.")
(defvar texit--cell-bg nil "Color literal for the background of the current cell.")
(defvar texit--align-pairs nil "Glue to put after the last column of the next alignment, or nil.")

(require 'texit-math)

(defvar texit--align nil)

(defun texit--prim-named-p (m name)
  (and (integerp m) (= (ash m -26) 2) (equal name (aref texit--prim-names (texit--val m)))))

(texit-defp "halign" (tok)
  (cond
   ((and (= texit--mode (texit$ HMODE)) (not texit--inner))
    (texit--unread tok) (texit--unread (texit--cs* "par")))
   (t
    (let* ((disp (and (= texit--mode (texit$ MMODE)) (not texit--inner)))
           (pd (if disp (aref (car texit--nest) 3) texit--prev-depth))
           (spec (texit--scan-spec)))
      (texit--begin-group 'align nil)
      (texit--push-nest (texit$ VMODE) t)
      (setq texit--prev-depth pd)
      (let* ((g0 (texit-p "tabskip")) (loop nil) (cols nil) (n 0) (done nil))
        (while (not done)
          (let (u v tk)
            ;; u part
            (while (progn
                     (setq tk (texit--preamble-token))
                     (cond ((< tk 0) (setq done t) nil)
                           ((and (< tk (texit$ CS)) (= (ash tk -21) 6)) nil)
                           ((and (< tk (texit$ CS)) (= (ash tk -21) 4) (null u) (null loop))
                            (setq loop n) t)
                           ((or (and (< tk (texit$ CS)) (= (ash tk -21) 4))
                                (texit--cr-p tk))
                            (texit--error "Missing # inserted in alignment preamble")
                            (texit--unread tk) nil)
                           (t (unless (and (null u) (= tk (texit--tok 10 32))) (push tk u)) t))))
            ;; v part
            (while (progn
                     (setq tk (texit--preamble-token))
                     (cond ((< tk 0) (setq done t) nil)
                           ((and (< tk (texit$ CS)) (= (ash tk -21) 4)) nil)
                           ((texit--cr-p tk) (setq done t) nil)
                           (t (push tk v) t))))
            (push (vector (nreverse u) (nreverse v) (texit-p "tabskip")) cols)
            (setq n (1+ n))))
        (setq texit--align (vector (vconcat (nreverse cols)) loop g0 spec 0 nil nil 0 disp texit--align texit--align-pairs)
              texit--align-pairs nil)
        ;; An inner group confines \tabskip changes to the preamble? TeX does not.
        (let ((e (texit-p "everycr"))) (when e (setq texit--toks (append e texit--toks))))
        (texit--align-peek))))))

(defun texit--cr-p (tk)
  (let ((m (texit--meaning tk))) (or (texit--prim-named-p m "cr") (texit--prim-named-p m "crcr"))))

(defun texit--preamble-token ()
  "Next preamble token, performing \\tabskip assignments and \\span."
  (let (tk again)
    (while (progn
             (setq again nil tk (texit--next-plain))
             (let ((m (if (< tk 0) nil (texit--meaning tk))))
               (cond
                ((eq m (+ (texit$ K-GLUE) (texit--par "tabskip")))
                 (texit--scan-optional-equals)
                 (texit--set (texit--par "tabskip") (texit--scan-glue))
                 (setq again t))
                ((texit--prim-named-p m "span")
                 (let* ((x (texit--next)) (mx (texit--meaning x)))
                   (if (texit--expandable-p mx) (texit--expand x mx) (texit--unread x)))
                 (setq again t))))
             again))
    tk))

(defun texit--align-peek ()
  "Look for \\noalign, the end of the alignment, or a new row."
  (let ((tok (texit--next-nonspace)) (m texit--m))
    (cond
     ((< tok 0) (texit--fin-align))
     ((texit--prim-named-p m "noalign")
      (texit--need-lbrace)
      (texit--begin-group 'noalign
                          (lambda ()
                            (texit--end-graf)
                            (texit--end-group)
                            (texit--align-peek)))
      (texit--normal-paragraph))
     ((and (< m (texit$ CS)) (= (ash m -21) 2)) (texit--fin-align))
     ((texit--prim-named-p m "crcr") (texit--align-peek))
     (t
      ;; Begin a row.
      (texit--push-nest (texit$ HMODE) t)
      (texit--tail-append (texit--glue-node (aref texit--align 2)))
      (aset texit--align 4 0)
      (texit--init-col tok m t)))))

(defun texit--init-col (tok m new)
  "Begin the current column with TOK of meaning M; NEW unless in a span."
  (let ((al texit--align))
    (when new
      (aset al 7 (aref al 4))
      (texit--push-nest (texit$ HMODE) t)
      (texit--begin-group 'cell))
    (if (texit--prim-named-p m "omit") (aset al 5 t)
      (aset al 5 nil)
      (texit--unread-x tok)
      (setq texit--toks (append (aref (aref (aref al 0) (aref al 4)) 0) texit--toks)))))

(defun texit--end-cell (kind)
  "Finish the current cell; KIND is tab, cr or span."
  (let ((al texit--align))
    (cond
     ((null al) (texit--error "Misplaced alignment tab character &"))
     (t
      (aset al 6 kind)
      (setq texit--toks
            (append (and (not (aref al 5)) (aref (aref (aref al 0) (aref al 4)) 1))
                    (cons (texit--cs* "texit@endv") texit--toks)))))))

(defun texit--align-tab (_tok) (texit--end-cell 'tab))
(texit-defp "cr" (_) (if (texit--in-cell-p) (texit--end-cell 'cr) (texit--error "Misplaced \\cr")))
(texit-defp "crcr" (_) (if (texit--in-cell-p) (texit--end-cell 'cr) (texit--error "Misplaced \\cr")))
(texit-defp "span" (_) (if texit--align (texit--end-cell 'span) (texit--error "Misplaced \\span")))
(texit-defp "omit" (_) (texit--error "Misplaced \\omit"))
(texit-defp "noalign" (_)
  (texit--error "Misplaced \\noalign") (texit--scan-text))

(defun texit--in-cell-p ()
  "Non-nil if an alignment is active and we are inside one of its cells."
  (and texit--align
       (or (eq texit--group-type 'cell)
           (cl-loop for e in texit--save-stack
                    when (and (vectorp e) (eq (aref e 0) 'cell)) return t
                    when (and (vectorp e) (eq (aref e 0) 'align)) return nil))))

(texit-defp "texit@endv" (_)
  (let ((al texit--align) (guard 0))
    ;; Close whatever was left open in the cell.
    (while (and (not (eq texit--group-type 'cell)) (< guard 100) (> texit--cur-level 0))
      (setq guard (1+ guard))
      (texit--error "Missing } inserted in alignment cell")
      (cond ((eq texit--group-type 'mshift)
             (dolist (n (texit--mlist-to-hlist (texit--fin-mlist) 2 nil)) (texit--tail-append n))
             (texit--end-group))
            ((memq texit--group-type '(math mleft)) (texit--fin-mlist) (texit--end-group))
            (texit--group-closer (funcall texit--group-closer))
            (t (texit--end-group))))
    (if (null al) (texit--error "Misplaced end of alignment cell")
      (let* ((kind (aref al 6)) (cols (aref al 0)) (c (aref al 4)) (start (aref al 7)))
        ;; Extend a periodic preamble as needed.
        (when (and (not (eq kind 'cr)) (>= (1+ c) (length cols)))
          (if (aref al 1)
              (let ((k (aref al 1)))
                (aset al 0 (vconcat cols (cl-subseq cols k)))
                (setq cols (aref al 0)))
            (texit--error "Extra alignment tab has been changed to \\cr")
            (setq kind 'cr)))
        (cond
         ((eq kind 'span)
          (aset al 4 (1+ c))
          (let ((tok (texit--next-nonspace))) (texit--init-col tok texit--m nil)))
         (t
          (texit--end-group)
          (let* ((l (texit--pop-nest)) (b (texit--hpack l)))
            (texit--tail-append (vector (texit$ N-UNSET) (aref b 1) (aref b 2) (aref b 3)
                                        l (1+ (- c start)) start texit--cell-bg))
            (setq texit--cell-bg nil)
            (texit--tail-append (texit--glue-node (aref (aref cols c) 2))))
          (if (eq kind 'cr) (texit--fin-row)
            (aset al 4 (1+ c))
            (let ((tok (texit--next-nonspace))) (texit--init-col tok texit--m t)))))))))

(defun texit--fin-row ()
  (let* ((l (texit--pop-nest)) (h 0) (d 0) (mig nil))
    (when texit--has-migrating
      (setq l (mapcar (lambda (n)
                        (if (and (vectorp n) (= (aref n 0) 13))
                            (let ((s (texit--split-migrating (aref n 4))))
                              (setq mig (append mig (cdr s)))
                              (texit--with n 4 (car s)))
                          n))
                      l)))
    (dolist (n l) (when (= (aref n 0) 13) (setq h (max h (aref n 2)) d (max d (aref n 3)))))
    (let ((row (vector (texit$ N-HLIST) 0 h d 0 l texit--row-tag texit--row-bg 0 'unset-row)))
      (setq texit--row-tag nil texit--row-bg nil)
      (texit--append-to-vlist row))
    (dolist (m mig) (texit--tail-append m))
    (let ((e (texit-p "everycr"))) (when e (setq texit--toks (append e texit--toks))))
    (texit--align-peek)))

;; \texit@alignpairs GLUE: use GLUE after the last column of the next \halign,
;; whichever column of its periodic preamble that is.
(texit-defp "texit@alignpairs" (_) (setq texit--align-pairs (texit--scan-glue)))
(texit-defp "texit@rowtag" (_)
  ;; \texit@rowtag{l or r}<box>
  (let ((left (equal "l" (texit--plain-string (texit--read-arg)))))
    (texit--scan-box (lambda (b) (setq texit--row-tag (if left (cons 'left b) b))))))

(defun texit--background (color w h d)
  "Nodes that paint a rectangle of W, H and D with COLOR and take no space."
  (list (texit--whatsit 'color 'push color 0) (vector (texit$ N-RULE) w h d)
        (texit--whatsit 'color 'pop nil 0) (texit--kern-node (- w))))

(defun texit--place-row-tag (tag items width h d box)
  "Add TAG to a row of ITEMS; return (ITEMS HEIGHT DEPTH)."
  (if (or (null tag) (floatp tag)) (list items h d)
    (let* ((left (consp tag)) (b (if left (cdr tag) tag)) (w (aref b 1)) (x 0) (right 0) (x0 nil) (shift 0))
      (dolist (n items)
        (cond ((integerp n)) ((= (aref n 0) 10) (setq x (+ x (texit--glue-size box (aref n 1)))))
              (t (let ((c (aref n 1)) (l (aref n 5)))
                   (when (and l (cl-some (lambda (k) (or (integerp k) (memq (aref k 0) '(0 1 2 16)))) l))
                     (let* ((nat (texit--list-width l)) (lead (and (vectorp (car l)) (= (aref (car l) 0) 10))))
                       (unless x0 (setq x0 (if lead (- (+ x c) nat) x)))
                       (setq right (max right (if lead (+ x c) (+ x (min c nat)))))))
                   (setq x (+ x c))))))
      ;; Too wide for the tag: it goes on a line of its own.
      (when (if left (< (or x0 width) w) (> right (- width w)))
        (setq shift (+ d (aref b 2) 131072) d (+ shift (aref b 3))))
      (list (append items (if left (list (texit--kern-node (- x)) (texit--with b 4 shift) (texit--kern-node (- width w)))
                            (list (texit--kern-node (- width x w)) (texit--with b 4 shift))))
            (max h (aref b 2)) (max d (aref b 3))))))

(defun texit--fin-align ()
  "Compute column widths and set all rows."
  (let* ((al texit--align) (cols (aref al 0)) (nc (length cols))
         (w (make-vector nc nil)) (spans (make-vector nc nil)) (disp (aref al 8))
         (rows (prog1 texit--list (setq texit--list nil))) (pd texit--prev-depth) l)
    (setq texit--align (aref al 9))
    (texit--pop-nest)
    ;; Collect natural widths.
    (dolist (r rows)
      (when (and (vectorp r) (= (aref r 0) 0) (eq (aref r 9) 'unset-row))
        (dolist (n (aref r 5))
          (when (= (aref n 0) 13)
            (let ((c (aref n 6)) (s (aref n 5)))
              (if (= s 1) (aset w c (max (or (aref w c) (- (texit$ MAXDIMEN))) (aref n 1)))
                (let ((e (assq s (aref spans c))))
                  (if e (setcdr e (max (cdr e) (aref n 1)))
                    (push (cons s (aref n 1)) (aref spans c))))))))))
    (let ((tabs (make-vector nc nil)) (last (1- nc)))
      (when (aref al 10)
        (while (and (> last 0) (null (aref w last)) (cl-loop for c from 0 to last never (assq (1+ (- last c)) (aref spans c))))
          (setq last (1- last))))
      (dotimes (c nc)
        (aset tabs c (aref (aref cols c) 2))
        (if (and (null (aref w c)) (null (aref spans c)))
            (progn (aset w c 0) (aset tabs c texit--zero-glue))
          (unless (aref w c)
            ;; Only spanned entries begin here.
            (aset w c 0) (aset tabs c texit--zero-glue)))
                (when (and (aref al 10) (= c last)) (aset tabs c (aref al 10)))
        (dolist (e (aref spans c))
          (let ((rest (- (cdr e) (aref w c) (aref (aref tabs c) 0))) (s (1- (car e))))
            (when (< (1+ c) nc)
              (if (= s 1)
                  (aset w (1+ c) (max (or (aref w (1+ c)) (- (texit$ MAXDIMEN))) rest))
                (let ((x (assq s (aref spans (1+ c)))))
                  (if x (setcdr x (max (cdr x) rest)) (push (cons s rest) (aref spans (1+ c))))))))))
      ;; Set the preamble to the desired size.
      (let* ((pre (list (texit--glue-node (aref al 2)))) box)
        (dotimes (c nc)
          (push (vector (texit$ N-HLIST) (aref w c) 0 0 0 nil 0.0 0 0 nil) pre)
          (push (texit--glue-node (aref tabs c)) pre))
        (setq box (texit--hpack (nreverse pre) (car (aref al 3)) (cdr (aref al 3))))
        (let ((width (aref box 1)) (shift (if disp (texit-p "displayindent") 0)))
          (setq l
                (mapcar
                 (lambda (r)
                   (cond
                    ((and (vectorp r) (= (aref r 0) 0) (eq (aref r 9) 'unset-row))
                     (let ((items nil) (h (aref r 2)) (d (aref r 3)))
                       (dolist (n (aref r 5))
                         (if (/= (aref n 0) 13)
                             (push n items)
                           (let* ((c (aref n 6)) (s (aref n 5)) (cw (aref w c)) b)
                             (dotimes (k (1- s))
                               (setq cw (+ cw (texit--glue-size box (aref tabs (+ c k))) (aref w (+ c k 1)))))
                             (setq b (texit--hpack (aref n 4) cw))
                             (when (aref n 7)
                               (aset b 5 (append (texit--background (aref n 7) cw h d) (aref b 5))))
                             (aset b 2 h) (aset b 3 d) (aset b 9 'cell)
                             (push b items))))
                       (setq items (nreverse items))
                       ;; Unused columns had their tabskip zeroed, so replace the tab glue.
                       (let ((cells (cl-remove-if-not (lambda (n) (= (aref n 0) 13)) (aref r 5)))
                             (res nil) (its items))
                         (push (pop its) res)
                         (while its
                           (let ((b (pop its)) (u (pop cells)))
                             (push b res)
                             (when its
                               (pop its)
                               (push (texit--glue-node (aref tabs (+ (aref u 6) (aref u 5) -1))) res))))
                         (setq items (nreverse res)))
                       (when (aref r 7) (setq items (append (texit--background (aref r 7) width h d) items)))
                       (setq r (texit--place-row-tag (aref r 6) items width h d box))
                       (vector (texit$ N-HLIST) width (nth 1 r) (nth 2 r) shift (nth 0 r) (aref box 6) (aref box 7) (aref box 8) 'row)))
                    ((and (vectorp r) (= (aref r 0) 2) (= (aref r 1) (texit$ RUNNING)))
                     (if (= shift 0) (texit--with r 1 width)
                       (let ((b (texit--hpack (list (texit--with r 1 width))))) (aset b 4 shift) b)))
                    (t r)))
                 rows)))))
    ;; L is in reverse order, like `texit--list'.
    (if (not disp)
        (progn (texit--end-group)
               (setq texit--list (append l texit--list))
               (when (= texit--mode (texit$ VMODE)) (setq texit--prev-depth pd)))
      ;; A displayed alignment takes the place of the formula.
      (texit--end-group)
      (let ((tok (texit--next-nonspace)))
        (while (and (>= texit--m (texit$ CS)) (memq (ash texit--m -26) '(5 6 7 8 9)))
          (texit--execute tok texit--m)
          (setq tok (texit--next-nonspace)))
        (if (and (< texit--m (texit$ CS)) (>= tok 0) (= 3 (ash texit--m -21)))
            (let ((t2 (texit--get-x)))
              (unless (and (< texit--m (texit$ CS)) (>= t2 0) (= 3 (ash texit--m -21)))
                (texit--unread-x t2)))
          (texit--error "Missing $$ inserted") (texit--unread-x tok)))
      (let ((pre (texit-p "predisplaypenalty")) (post (texit-p "postdisplaypenalty"))
            (as (texit-p "abovedisplayskip")) (bs (texit-p "belowdisplayskip")))
        (texit--pop-nest)
        (texit--end-group)
        (texit--tail-append (texit--penalty-node pre))
        (texit--tail-append (texit--glue-node as))
        (setq texit--list (append l texit--list))
        (texit--tail-append (texit--penalty-node post))
        (texit--tail-append (texit--glue-node bs))
        (setq texit--prev-depth pd)
        (texit--resume-after-display)))))

(provide 'texit-align)
;;; texit-align.el ends here
