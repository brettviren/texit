;;; texit-live.el --- The typeset document next to its source -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `texit-live-mode' in an Org or LaTeX buffer shows its pages in another
;; window and keeps them up to date while you type.  The pages follow point,
;; and a click on them moves point to what was clicked.

;;; Code:

(require 'texit-source)
(require 'texit-preview)

(declare-function org-fold-show-context "org-fold")

(defcustom texit-live-delay 0.02
  "Seconds without input after which the pages are brought up to date."
  :type 'number :group 'texit)

(defcustom texit-live-follow t
  "Whether the pages scroll to where point is in the source."
  :type 'boolean :group 'texit)

(defcustom texit-live-colors 'paper
  "Colors of the pages: `paper' for black on white, `theme' for those of Emacs."
  :type '(choice (const paper) (const theme)) :group 'texit)


;;;; Typesetting a buffer

(defvar-local texit--session nil "Session for the current buffer.")
(defvar-local texit--map nil "The `texit-map' that `texit--doc' was made from.")
(defvar-local texit--doc nil "The current buffer as typeset last.")
(defvar-local texit--doc-tick nil "Buffer modification tick at which `texit--doc' was made.")

(defun texit-buffer-doc (&optional passes)
  "Typeset the current buffer, or what has changed in it; return the `texit-doc'.
This may be interrupted by a quit or `throw' and continues from there when
called again.  PASSES is as for `texit-session-update'."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (and texit--doc (eql tick texit--doc-tick))
      (let* ((map (texit-source-update)) (s texit--session))
        (unless (and s (equal (texit-session-file s) (texit-map-file map)) (equal (texit-session-preamble s) (texit-map-preamble map)))
          (setq s (texit-session-create (texit-map-file map) (texit-map-preamble map)) texit--session s))
        (let ((doc (texit-session-update s (texit-map-text map) :passes (or passes 3))))
          (setq texit--map map texit--doc doc texit--doc-tick tick))))
    texit--doc))

(defun texit-doc-page-ops (doc n)
  "Drawing operations of page N of DOC."
  (let ((b (nth 1 (nth n (texit-doc-pages doc))))) (and b (texit--with-session (texit-doc-session doc) (texit--box-ops b)))))

(defun texit--first-source (box)
  "Source position of the first character with one in BOX."
  (let ((l (aref box 5)) r)
    (while (and l (null r))
      (let ((n (pop l)))
        (cond ((integerp n) (when (> (ash n -20) 0) (setq r (ash n -20))))
              ((<= (aref n 0) 1) (setq r (texit--first-source n))))))
    r))

(defun texit--page-body (page)
  "The box with the text of PAGE."
  (let* ((b (nth 1 page)) (boxes (cl-remove-if-not (lambda (n) (and (vectorp n) (<= (aref n 0) 1))) (aref b 5))))
    (car (sort (copy-sequence boxes) (lambda (a b) (> (texit--box-height a) (texit--box-height b)))))))

(defun texit-doc-page-of (doc i)
  "Number of the page of DOC where character I of the LaTeX text is, from 0."
  (let* ((chunks (texit-doc-chunks doc)) (c (or (cl-find-if (lambda (c) (< i (texit-chunk-end c))) chunks) (car (last chunks))))
         (h (texit--doc-owners doc)) (n 0) (r nil) (first nil))
    ;; Of the pages that show something of the chunk, the last one that
    ;; begins before I.
    (dolist (p (texit-doc-pages doc))
      (let* ((bd (texit--page-body p)) (has nil))
        (cl-labels ((walk (l depth)
                      (while (and l (not has))
                        (let ((m (pop l)))
                          (when (vectorp m)
                            (let ((o (gethash m h)))
                              (cond ((eq o c) (setq has t)) (o nil) ((and (<= (aref m 0) 1) (< depth 5)) (walk (aref m 5) (1+ depth))))))))))
          (when bd (walk (list bd) 0)))
        (when has
          (texit--chunk-settle c)
          (unless first (setq first n))
          (let ((f (texit--first-source bd))) (when (or (null r) (not f) (<= f i)) (setq r n)))))
      (setq n (1+ n)))
    (or r first
        ;; Nothing to see of it: where the one before it is.
        (let ((q (texit-chunk-beg c))) (and (> q 0) (not (eq c (car chunks))) (texit-doc-page-of doc (1- q)))))))

(defun texit-doc-locate (doc i)
  "Where character I of the LaTeX text appears in DOC: (PAGE X Y), or nil.
PAGE counts from 0; X and Y are in sp from the top left corner of the page."
  (let ((k (texit-doc-page-of doc i)) (best nil))
    (when k
      (texit-doc-settle doc k)
      (dolist (o (texit-doc-page-ops doc k))
        (when (eq (aref o 0) 'char)
          (let* ((s (ash (aref o 4) -20)) (d (if (<= s i) (- i s) (* 4 (- s i)))))
            (when (and (> s 0) (or (null best) (< d (car best)))) (setq best (list d k (aref o 2) (aref o 3)))))))
      (cdr best))))

(defun texit-doc-source-at (doc n x y)
  "Position in the LaTeX text of what is nearest to X, Y (sp) on page N of DOC."
  (let ((bd nil) (r nil))
    (texit-doc-settle doc n)
    (dolist (o (texit-doc-page-ops doc n))
      (when (and (eq (aref o 0) 'char) (> (ash (aref o 4) -20) 0))
        (let* ((dy (let ((b (aref o 3))) (cond ((< y (- b 450000)) (- b 450000 y)) ((> y (+ b 150000)) (- y b 150000)) (t 0)))) (dx (- x (aref o 2))) (d (+ (* 5 (abs dy)) (if (>= dx 0) dx (- 650000 dx)))))
          (when (or (null bd) (< d bd)) (setq bd d r (ash (aref o 4) -20))))))
    r))

;;;; The pages

(defvar-local texit-view--source nil "Buffer with the source of the pages in this buffer.")
(defvar-local texit-view--doc nil)
(defvar-local texit-view--gen 0)
(defvar-local texit-view--pages nil "Vector of [GENERATION KEY IMAGE], one for each page.")
(defvar-local texit-view--zoom 'width "`width' to fit the window, or pixels for each pt.")
(defvar-local texit-view--layout nil "(SCALE WIDTH-PX HEIGHT-PX STRIPS COUNT LEFT) that the buffer was laid out for.")
(defvar-local texit-view--marker nil)

(defvar-keymap texit-view-mode-map
  :doc "Keys in the buffer with the pages."
  :parent special-mode-map
  "+" #'texit-view-enlarge "=" #'texit-view-enlarge "-" #'texit-view-shrink "0" #'texit-view-fit-width
  "n" #'texit-view-next-page "p" #'texit-view-previous-page "c" #'texit-view-toggle-colors
  "RET" #'texit-view-goto-source "<mouse-1>" #'texit-view-click "<down-mouse-1>" #'ignore "e" #'texit-list-errors
  "x" #'texit-view-export)

(define-derived-mode texit-view-mode special-mode "TeXit pages"
  "Major mode for the pages of a typeset document."
  (setq-local cursor-type nil truncate-lines t line-spacing 0 buffer-undo-list t
              mode-line-process '(:eval (texit-view--status)) show-trailing-whitespace nil)
  (when (fboundp 'pixel-scroll-precision-mode) (setq-local make-cursor-line-fully-visible nil))
  (add-hook 'window-scroll-functions #'texit-view--scrolled nil t)
  (add-hook 'window-size-change-functions #'texit-view--resized nil t))

(defun texit-view--status ()
  (let ((e (and texit-view--doc (texit-preview--doc-errors texit-view--doc))))
    (concat (format " %d/%d" (1+ (or (get-text-property (window-start) 'texit-page) 0)) (length texit-view--pages))
            (if e (propertize (format " %d error%s" (length e) (if (cdr e) "s" "")) 'face 'error) ""))))

(defun texit-preview--doc-errors (doc)
  "Errors in DOC that are worth a message."
  (cl-remove-if (lambda (e) (string-prefix-p "Reference" (car e))) (texit-doc-errors doc)))

(defun texit-view--scale (window doc)
  "Pixels for each pt in WINDOW, for DOC."
  (if (numberp texit-view--zoom) texit-view--zoom
    (max 0.3 (/ (float (- (if window (window-body-width window t) 700) (* 2 (frame-char-width)))) (/ (texit-doc-width doc) 65536.0)))))

(defun texit-view--set (doc &optional window)
  "Show DOC in the current buffer, laid out for WINDOW."
  (let* ((window (or window (get-buffer-window nil t))) (k (texit-view--scale window doc)) (w (round (* k (/ (texit-doc-width doc) 65536.0)))) (h (round (* k (/ (texit-doc-height doc) 65536.0))))
         (n (length (texit-doc-pages doc))) (strip (max 8 (frame-char-height))) (ns (max 1 (/ (+ h strip -1) strip)))
         (left (if window (max 0 (/ (- (window-body-width window t) w) 2)) 0)) (lay (list k w h strip ns left)) (inhibit-read-only t))
    (setq texit-view--doc doc texit-view--gen (1+ texit-view--gen))
    (unless (and (equal lay texit-view--layout) (= n (length texit-view--pages)))
      (let* ((same (equal lay texit-view--layout)) (old (length texit-view--pages)) (v (make-vector n nil)) (starts (mapcar (lambda (w) (cons w (window-start w))) (get-buffer-window-list nil nil t))))
        (dotimes (i n) (aset v i (if (and same (< i old)) (aref texit-view--pages i) (vector 0 nil nil))))
        (setq texit-view--pages v texit-view--layout lay)
        (save-excursion
          (if same (goto-char (or (and (< n old) (text-property-any (point-min) (point-max) 'texit-page n)) (point-max))) (goto-char (point-min)))
          (delete-region (point) (point-max))
          (cl-loop for i from (if same (min old n) 0) below n do (texit-view--insert-page i)))
        (dolist (s starts) (when (window-live-p (car s)) (set-window-start (car s) (min (cdr s) (point-max)) t)))))
    (texit-view--render)))

(defun texit-view--insert-page (i)
  "Insert the lines for page I, empty as yet."
  (cl-destructuring-bind (_ w h strip ns left) texit-view--layout
    (dotimes (s ns)
      (let ((b (point)))
        (insert (propertize " " 'display `(space :width (,left))) (propertize "x" 'display `(space :width (,w) :height (,(min strip (- h (* s strip)))) :ascent 80) 'texit-image t) "\n")
        (put-text-property b (point) 'texit-page i) (put-text-property b (point) 'texit-strip s)))
    (let ((b (point))) (insert (propertize "\n" 'face '(:height 0.5))) (put-text-property b (point) 'texit-page i) (put-text-property b (point) 'texit-strip ns))))

(defun texit-view--colors ()
  (if (eq texit-live-colors 'theme) (cons (texit--color-name 'default :foreground) (texit--color-name 'default :background)) '("#000000" . "#ffffff")))

(defun texit-view--draw-page (i)
  "Make the image of page I current."
  (let ((p (aref texit-view--pages i)))
    (unless (eql (aref p 0) texit-view--gen)
      (cl-destructuring-bind (k w h strip ns _) texit-view--layout
        (let* ((cl (texit-view--colors)) (svg (texit-page-svg texit-view--doc i :unit "px" :scale k :fg (car cl) :bg (cdr cl))) (key (list svg k)))
          (unless (equal key (aref p 1))
            (let* ((img (list 'image :type 'svg :data svg :scale 1 :ascent 80 :width w :height h)) (inhibit-read-only t) (pos (text-property-any (point-min) (point-max) 'texit-page i)))
              (when (and (aref p 2) (display-graphic-p)) (image-flush (aref p 2) t))
              (aset p 1 key) (aset p 2 img)
              (when pos
                (with-silent-modifications
                  (save-excursion
                    (goto-char pos)
                    (dotimes (s ns)
                      (let ((y (* s strip))) (put-text-property (1+ (point)) (+ 2 (point)) 'display (list (list 'slice 0 y w (min strip (- h y))) img)))
                      (forward-line)))))))
          (aset p 0 texit-view--gen))))))

(defun texit-view--render ()
  "Draw the pages that are visible."
  (when texit-view--doc
    (let ((n (length texit-view--pages)))
      (dolist (w (get-buffer-window-list nil nil t))
        (let* ((a (or (get-text-property (min (window-start w) (max (point-min) (1- (point-max)))) 'texit-page) 0))
               (rows (cl-loop for (_ _ _ strip _ _) in (list texit-view--layout) return (/ (window-body-height w t) (max 1 strip)))) (b (min (1- n) (+ a 1 (/ rows (max 1 (nth 4 texit-view--layout)))))))
          (cl-loop for i from a to b do (texit-view--draw-page i)))))))

(defvar texit-view--timer nil)
(defun texit-view--later ()
  "Draw what has become visible when Emacs is idle."
  (unless (timerp texit-view--timer)
    (setq texit-view--timer
          (run-with-idle-timer 0.01 nil
                               (lambda ()
                                 (setq texit-view--timer nil)
                                 (dolist (w (window-list-1 nil 'no-minibuffer 'visible))
                                   (with-current-buffer (window-buffer w) (when (derived-mode-p 'texit-view-mode) (texit-view--render)))))))))
(defun texit-view--scrolled (&rest _) (texit-view--later))
(defun texit-view--resized (w)
  (when (window-live-p w)
    (with-current-buffer (window-buffer w)
      (when (and texit-view--doc (eq texit-view--zoom 'width) (/= (texit-view--scale w texit-view--doc) (or (car texit-view--layout) 0))) (texit-view--relayout w)))))

(defun texit-view--relayout (&optional w)
  (let* ((w (or w (get-buffer-window))) (at (and w (get-text-property (window-start w) 'texit-page))) (frac (and w texit-view--layout (/ (float (or (get-text-property (window-start w) 'texit-strip) 0)) (nth 4 texit-view--layout)))))
    (when texit-view--doc
      (texit-view--set texit-view--doc w)
      (when at (texit-view--scroll-to at (* frac (texit-doc-height texit-view--doc)) w 0)))))

(defun texit-view--position (page y)
  "Buffer position of the line that shows height Y (sp) of PAGE."
  (cl-destructuring-bind (k _ _ strip ns _) texit-view--layout
    (let ((p (text-property-any (point-min) (point-max) 'texit-page page)))
      (when p (save-excursion (goto-char p) (forward-line (min (1- ns) (max 0 (floor (/ (* k (/ y 65536.0)) strip))))) (point))))))

(defun texit-view--scroll-to (page y window &optional margin)
  "Scroll WINDOW so that height Y of PAGE is visible, MARGIN lines from the top."
  (let ((p (texit-view--position page y)))
    (when p
      (let ((lines (/ (window-body-height window t) (max 1 (nth 3 texit-view--layout)))))
        (if margin (set-window-start window p t)
          (let* ((ln (line-number-at-pos p)) (top (line-number-at-pos (window-start window))))
            (unless (<= (+ top 2) ln (+ top (max 3 (- lines 4))))
              (save-excursion (goto-char p) (forward-line (- (/ lines 3))) (set-window-start window (point) t)))))
        (set-window-point window p)))
    p))

(defun texit-view--mark (page y)
  "Point out height Y of PAGE in the fringe."
  (let ((p (texit-view--position page y)))
    (when p
      (unless texit-view--marker (setq texit-view--marker (make-overlay p p)))
      (move-overlay texit-view--marker p p)
      (overlay-put texit-view--marker 'before-string (propertize "x" 'display '(left-fringe right-triangle success))))))

;;;;; Commands

(defun texit-view-enlarge () "Show the pages larger." (interactive) (setq texit-view--zoom (* 1.1 (car texit-view--layout))) (texit-view--relayout))
(defun texit-view-shrink () "Show the pages smaller." (interactive) (setq texit-view--zoom (/ (car texit-view--layout) 1.1)) (texit-view--relayout))
(defun texit-view-fit-width () "Make the pages as wide as the window." (interactive) (setq texit-view--zoom 'width) (texit-view--relayout))
(defun texit-view-toggle-colors ()
  "Switch between black on white and the colors of the theme."
  (interactive)
  (setq texit-live-colors (if (eq texit-live-colors 'theme) 'paper 'theme) texit-view--gen (1+ texit-view--gen)) (texit-view--render))
(defun texit-view-next-page (&optional n)
  "Go N pages forward."
  (interactive "p")
  (let* ((i (max 0 (min (1- (length texit-view--pages)) (+ (or n 1) (or (get-text-property (window-start) 'texit-page) 0))))))
    (texit-view--scroll-to i 0 (selected-window) 0)))
(defun texit-view-previous-page (&optional n) "Go N pages back." (interactive "p") (texit-view-next-page (- (or n 1))))

(defun texit-view-goto-source (&optional pos x y)
  "Go to the source of what is at POS (default point).
X and Y are pixels from the top left corner of the page that POS is on, by
default those of the line at POS."
  (interactive)
  (let* ((pos (or pos (point))) (page (get-text-property pos 'texit-page)) (strip (or (get-text-property pos 'texit-strip) 0)) (k (car texit-view--layout))
         (i (and page (texit-doc-source-at texit-view--doc page (round (* 65536 (/ (or x (/ (nth 1 texit-view--layout) 3)) k))) (round (* 65536 (/ (or y (+ (* strip (nth 3 texit-view--layout)) 5)) k)))))))
    (when (and i (buffer-live-p texit-view--source))
      (let ((p (with-current-buffer texit-view--source (texit-map-near texit--map i))))
        (when p
          (select-window (or (get-buffer-window texit-view--source) (display-buffer texit-view--source '(display-buffer-use-some-window (inhibit-same-window . t)))))
          (when (or (< p (point-min)) (> p (point-max))) (widen))
          (goto-char p)
          (when (and (derived-mode-p 'org-mode) (invisible-p p)) (org-fold-show-context))
          (when (fboundp 'pulse-momentary-highlight-one-line) (pulse-momentary-highlight-one-line p)))))))

(defun texit-view-click (event)
  "Go to the source of what EVENT clicked on, or follow a link."
  (interactive "e")
  (let* ((s (event-start event)) (w (posn-window s)))
    (when (windowp w)
      (with-current-buffer (window-buffer w)
        ;; Lines are slices of the image of a page, but Emacs counts from the
        ;; corner of the whole image.
        (let* ((pos (posn-point s)) (xy (posn-object-x-y s)) (img (posn-image s)))
          (when (numberp pos) (select-window w) (texit-view-goto-source pos (and img (car xy)) (and img (cdr xy)))))))))

(defun texit-view-export (format)
  "Write the pages to a file of FORMAT."
  (interactive (list (intern (completing-read "Format: " '("pdf" "svg" "png") nil t nil nil "pdf"))))
  (let ((out (concat (file-name-sans-extension (texit-session-file (texit-doc-session texit-view--doc))) "." (symbol-name format))))
    (message "Wrote %s" (string-join (texit-write texit-view--doc format out) ", "))))

(defun texit-list-errors ()
  "List the errors of the document, with links to where they are."
  (interactive)
  (let* ((src (or texit-view--source (current-buffer))) (doc (buffer-local-value 'texit--doc src)) (map (buffer-local-value 'texit--map src)))
    (with-current-buffer (get-buffer-create "*texit errors*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (e (texit-doc-errors doc))
          (let ((p (and (null (nth 2 e)) (numberp (nth 1 e)) (texit-map-near map (nth 1 e)))))
            (insert-text-button (format "%s: %s" (if p (with-current-buffer src (line-number-at-pos p t)) (or (nth 2 e) "?")) (car e))
                                'action (lambda (_) (when p (pop-to-buffer src) (goto-char p))))
            (insert "\n")))
        (when (bobp) (insert "No errors.\n"))
        (goto-char (point-min)) (special-mode))
      (display-buffer (current-buffer)))))

;;;; The source side

(defvar-local texit-live--view nil "Buffer with the pages of the current buffer.")
(defvar-local texit-live--point nil)
(defvar texit-live--timer nil)
(defvar texit-live-mode)

(defun texit-live--schedule (&rest _)
  (unless (timerp texit-live--timer)
    (setq texit-live--timer (run-with-idle-timer texit-live-delay nil #'texit-live--update))))

(defun texit-live--update ()
  "Bring the pages of all buffers in `texit-live-mode' up to date.
Stop when input arrives and go on after it."
  (setq texit-live--timer nil)
  (let ((r (while-no-input
             (dolist (b (buffer-list))
               (when (and (buffer-local-value 'texit-live-mode b) (get-buffer-window b 'visible))
                 (with-current-buffer b (texit-preview--safely (texit-live-refresh)))))
             nil)))
    (when r (texit-live--schedule))))

(defun texit-live-refresh ()
  "Typeset the current buffer and show the result."
  (interactive)
  (let ((new (not (and texit--doc (eql texit--doc-tick (buffer-chars-modified-tick))))) (doc (texit-buffer-doc)) (view texit-live--view) (pt (point)))
    (when (buffer-live-p view)
      (when (or new (not (eq doc (buffer-local-value 'texit-view--doc view)))) (with-current-buffer view (texit-view--set doc)))
      (when (and texit-live-follow (or new (not (eql pt texit-live--point))))
        (setq texit-live--point pt)
        (texit-live--follow doc view)))))

(defun texit-live--follow (doc view)
  "Show in VIEW the part of DOC that point is at."
  (let* ((i (texit-map-from-buffer texit--map (point))) (l (and i (texit-doc-locate doc i))))
    (when l
      (with-current-buffer view
        (texit-view--mark (nth 0 l) (nth 2 l))
        (dolist (w (get-buffer-window-list view nil t)) (unless (eq w (selected-window)) (texit-view--scroll-to (nth 0 l) (nth 2 l) w)))
        (texit-view--render)))))

(defun texit-live--make-view ()
  "Create and show the buffer for the pages of the current buffer."
  (let ((src (current-buffer)) (view (get-buffer-create (format "*pages: %s*" (buffer-name)))))
    (with-current-buffer view (texit-view-mode) (setq texit-view--source src texit-view--layout nil texit-view--pages nil texit-view--doc nil) (let ((inhibit-read-only t)) (erase-buffer)))
    (setq texit-live--view view)
    (display-buffer view '((display-buffer-reuse-window display-buffer-in-direction) (direction . right) (window-width . 0.5)))
    view))

;;;###autoload
(define-minor-mode texit-live-mode
  "Show the current Org or LaTeX buffer typeset in another window.
The pages change as you type.  They follow point if `texit-live-follow' is
non-nil; clicking on them moves point to the source."
  :lighter " Live" :group 'texit
  (if texit-live-mode
      (progn
        (texit--collect-rarely)
        (texit-live--make-view)
        (add-hook 'after-change-functions #'texit-live--schedule nil t)
        (add-hook 'post-command-hook #'texit-live--moved nil t)
        (add-hook 'kill-buffer-hook #'texit-live--kill-view nil t)
        (texit-live--schedule))
    (remove-hook 'after-change-functions #'texit-live--schedule t)
    (remove-hook 'post-command-hook #'texit-live--moved t)
    (remove-hook 'kill-buffer-hook #'texit-live--kill-view t)
    (texit-live--kill-view)))

(defun texit-live--moved () (when (and texit-live-follow (not (eql (point) texit-live--point))) (texit-live--schedule)))
(defun texit-live--kill-view ()
  (when (buffer-live-p texit-live--view)
    (let ((w (get-buffer-window texit-live--view t))) (when (and w (window-parent w)) (ignore-errors (delete-window w))))
    (kill-buffer texit-live--view))
  (setq texit-live--view nil))

(provide 'texit-live)
;;; texit-live.el ends here
