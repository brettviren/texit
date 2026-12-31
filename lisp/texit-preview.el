;;; texit-preview.el --- Show LaTeX fragments as typeset -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `texit-preview-mode' shows the formulas, tables, program text, quotes, and
;; other LaTeX such as TikZ pictures, of an Org or LaTeX buffer as they look
;; when typeset.  With point on one its source appears, with the result next to it that follows what you
;; type; it is replaced again when point leaves.
;;
;; Only what is visible in a window is typeset, so that the size of the
;; document does not matter.

;;; Code:

(require 'texit)
(require 'color)

(declare-function org-element-context "org-element")
(declare-function org-element-at-point "org-element")
(declare-function org-element-type "org-element-ast")
(declare-function org-element-property "org-element-ast")
(declare-function org-remove-indentation "org-macs")
(declare-function texit-org-preamble "texit-org")
(declare-function texit-org-block-preamble "texit-org-source")
(declare-function texit-org-block-latex "texit-org-source")
(defvar TeX-master)

(defgroup texit nil "Typesetting LaTeX in Emacs." :group 'tex :group 'org)

(defcustom texit-preview-environments
  '("tikzpicture" "tikzcd" "picture" "tabular" "tabular*" "tabularx" "forest" "circuitikz"
    "table" "table*" "longtable" "quote" "quotation" "verse" "note" "notes" "verbatim" "verbatim*" "Verbatim" "lstlisting" "minted")
  "Environments of LaTeX buffers to show typeset, besides those for math."
  :type '(repeat string))

(defcustom texit-preview-org-elements
  '(table src-block example-block quote-block verse-block special-block)
  "Elements of Org buffers to show typeset, besides LaTeX.
A special block is one like #+begin_note.  If LaTeX has no environment of
that name, it is shown as a quote that begins with the name."
  :type '(set (const table) (const src-block) (const example-block) (const fixed-width)
              (const quote-block) (const verse-block) (const center-block) (const special-block)))

(defcustom texit-preview-while-editing t
  "Whether the result is shown next to a fragment that is being edited."
  :type 'boolean)

(defcustom texit-preview-center t
  "Whether displayed formulas, pictures and tables are centered in the window."
  :type 'boolean)

(defcustom texit-preview-delay 0.05
  "Seconds without input after which previews are brought up to date."
  :type 'number)

(defface texit-preview-source '((((background dark)) :background "#2c2c3c" :extend nil) (t :background "#f0f0f8" :extend nil))
  "Face for the source of the fragment at point.")
(defface texit-preview-error '((t :inherit error :underline t))
  "Face for fragments with errors.")

(defvar texit-preview-mode)

(defmacro texit-preview--safely (&rest body)
  "Do BODY, turning errors into messages."
  `(condition-case err (progn ,@body) (error (message "texit-preview: %s" (error-message-string err)))))

;;;; Finding fragments

(defconst texit-preview--math-environments
  '("equation" "align" "gather" "multline" "flalign" "alignat" "eqnarray" "displaymath" "math"))
(defconst texit-preview--verbatim-environments '("verbatim" "Verbatim" "lstlisting" "minted" "comment" "alltt" "filecontents"))

(defun texit-preview--tex-scan ()
  "All fragments of the current LaTeX buffer as a list of (BEG END TYPE).
TYPE is the name of the environment, or nil."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (let ((case-fold-search nil) r (re "\\\\\\\\\\|\\\\[$%]\\|%\\|\\$\\$?\\|\\\\\\([[(]\\)\\|\\\\begin *{\\([^}\n]+\\)}\\|\\\\verb\\*?\\([^a-zA-Z* ]\\)\\|\\\\end{document}")
            (envs (append (cl-loop for e in texit-preview--math-environments collect e collect (concat e "*")) texit-preview-environments)))
        (when (re-search-forward "^[^%\n]*\\\\begin{document}" nil t) nil)
        (while (re-search-forward re nil t)
          (let ((b (match-beginning 0)) (c (match-string 0)))
            (cond
             ((equal c "%") (forward-line 1))
             ((match-beginning 1)
              (when (search-forward (if (equal (match-string 1) "[") "\\]" "\\)") (texit-preview--limit) t) (push (list b (point)) r)))
             ((match-beginning 2)
              (let ((e (match-string-no-properties 2)))
                (cond ((member (string-remove-suffix "*" e) texit-preview--verbatim-environments)
                       (when (and (search-forward (format "\\end{%s}" e) nil t) (member e envs)) (push (list b (point) e) r)))
                      ((member e envs)
                       (let ((end (texit-preview--end-of-env e))) (when end (goto-char end) (push (if (member (string-remove-suffix "*" e) texit-preview--math-environments) (list b end) (list b end e)) r)))))))
             ((match-beginning 3) (skip-chars-forward (concat "^\n" (regexp-quote (match-string 3)))) (unless (eolp) (forward-char)))
             ((member c '("$" "$$"))
              (let ((lim (texit-preview--limit)) (ok nil))
                (while (and (not ok) (re-search-forward (if (equal c "$") "\\\\.\\|\\$" "\\\\.\\|\\$\\$") lim t))
                  (unless (eq (char-after (match-beginning 0)) ?\\) (setq ok t)))
                (if ok (push (list b (point)) r) (goto-char (+ b (length c))))))
             ((equal c "\\end{document}") (goto-char (point-max))))))
        (nreverse r)))))

(defun texit-preview--limit () (save-excursion (if (re-search-forward "\n[ \t]*\n" nil t) (match-beginning 0) (point-max))))

(defun texit-preview--end-of-env (e)
  "Position after the \\end that belongs to environment E begun before point."
  (let ((d 1) (re (format "\\\\\\(begin\\|end\\) *{%s}" (regexp-quote e))))
    (save-excursion
      (while (and (> d 0) (re-search-forward re nil t)) (setq d (if (equal (match-string 1) "begin") (1+ d) (1- d))))
      (and (= d 0) (point)))))

(defun texit-preview--org-element (d)
  "Outermost element at D, or around it, that is shown as a whole, or nil."
  (let (r)
    (while d
      (when (and (memq (org-element-type d) texit-preview-org-elements)
                 (not (eq (org-element-property :type d) 'table.el))
                 ;; Org would write "nil" for a block with nothing in it.
                 (or (memq (org-element-type d) '(src-block example-block fixed-width)) (org-element-property :contents-begin d)))
        (setq r d))
      (setq d (org-element-property :parent d)))
    r))

(defun texit-preview--org-fragment (d)
  "The fragment (BEG END TYPE) that is the element or object D of Org."
  (let* ((type (org-element-type d)) (latex (memq type '(latex-fragment latex-environment)))
         (e (save-excursion (goto-char (org-element-property :end d)) (skip-chars-backward " \r\t\n") (point)))
         (b (save-excursion
              (goto-char (or (and latex (org-element-property :post-affiliated d)) (org-element-property :begin d)))
              ;; A caption is part of what is shown; this is not.
              (let ((case-fold-search t)) (while (and (not latex) (looking-at "[ \t]*#\\+results\\(?:\\[.*\\]\\)?:")) (forward-line)))
              (skip-chars-forward " \t") (point))))
    (when (> e b) (if latex (list b e) (list b e type)))))

(defun texit-preview--org-scan (beg end)
  "Fragments of the current Org buffer that begin between BEG and END.
One that begins before BEG and ends after it is among them."
  (save-excursion
    (goto-char beg)
    (let (r)
      (cl-flet ((add (d) (let ((f (texit-preview--org-fragment d)))
                           (when f (unless (equal (car f) (caar r)) (push f r)) (goto-char (max (point) (cadr f)))))))
        (let ((d (and texit-preview-org-elements (texit-preview--org-element (org-element-at-point))))) (when d (add d)))
        (while (and (< (point) end) (re-search-forward "\\$\\|\\\\[[(]\\|^[ \t]*\\(?:\\\\begin{[A-Za-z0-9*]+}\\||\\|: \\|#\\+[a-z]+[_a-z]*\\)" end t))
          (let* ((d (save-excursion (goto-char (match-beginning 0)) (skip-chars-forward " \t") (org-element-context))) (o (texit-preview--org-element d)))
            (cond (o (add o))
                  ((memq (org-element-type d) '(latex-fragment latex-environment)) (add d))))))
      (nreverse r))))

(defvar-local texit-preview--scan-cache nil)
(defun texit-preview-fragments (beg end)
  "List of (BEG END TYPE) of the fragments between BEG and END.
TYPE is the type of an Org element or the name of an environment of LaTeX, or
nil for math."
  (if (derived-mode-p 'org-mode) (texit-preview--org-scan (save-excursion (goto-char beg) (backward-paragraph 1) (point)) end)
    (let ((k (list (buffer-chars-modified-tick) texit-preview-environments)))
      (unless (equal k (car texit-preview--scan-cache)) (setq texit-preview--scan-cache (cons k (texit-preview--tex-scan))))
      (cl-remove-if-not (lambda (f) (and (< (car f) end) (> (cadr f) beg))) (cdr texit-preview--scan-cache)))))

(defvar-local texit-preview--number-cache nil)
(defun texit-preview--number (pos)
  "Number of the equation at POS, or nil if LaTeX does not number it."
  (let ((k (buffer-chars-modified-tick)))
    (unless (eql k (car texit-preview--number-cache))
      (let ((n 1) (case-fold-search nil) r)
        (save-excursion
          (save-restriction
            (widen) (goto-char (point-min))
            (while (re-search-forward "^[^%\n]*\\\\begin{\\(equation\\|align\\|gather\\|multline\\|flalign\\|alignat\\|eqnarray\\)}" nil t)
              (let ((b (- (match-beginning 1) 7)) (e (match-string-no-properties 1)))
                (push (cons b n) r)
                (let ((end (or (texit-preview--end-of-env e) (point))) (m 1))
                  (unless (member e '("equation" "multline"))
                    (while (re-search-forward "\\\\\\\\\\|\\\\nonumber\\|\\\\notag" end t)
                      (cond ((not (equal (match-string 0) "\\\\")) (setq m (1- m)))
                            ((not (looking-at "\\(?:\\[[^]]*\\]\\)?[ \t\n]*\\\\end{")) (setq m (1+ m))))))
                  (goto-char (max (point) end))
                  (setq n (+ n (max m 0))))))))
        (setq texit-preview--number-cache (cons k r))))
    (cdr (assq pos (cdr texit-preview--number-cache)))))

(defvar-local texit-preview--caption-cache nil)
(defun texit-preview--captions ()
  "List of (POSITION . COUNTER) of what has a caption in the current buffer."
  (let ((k (buffer-chars-modified-tick)))
    (unless (eql k (car texit-preview--caption-cache))
      (let ((case-fold-search nil) r)
        (save-excursion
          (save-restriction
            (widen) (goto-char (point-min))
            (if (derived-mode-p 'org-mode)
                (let ((case-fold-search t) (code (pcase (bound-and-true-p org-latex-src-block-backend) ('listings "lstlisting") ((or 'engraved 'minted) "listing") (_ "figure"))))
                  (while (re-search-forward "^[ \t]*#\\+caption\\(?:\\[.*\\]\\)?:" nil t)
                    (let ((b (save-excursion (goto-char (match-beginning 0)) (skip-chars-forward " \t") (point))))
                      (forward-line)
                      (while (and (not (eobp)) (looking-at "[ \t]*#\\+\\(?:caption\\|name\\|header\\|plot\\|results\\|attr_[a-z]+\\)\\(?:\\[.*\\]\\)?:")) (forward-line))
                      (push (cons b (cond ((looking-at "[ \t]*|") "table") ((looking-at "[ \t]*#\\+begin_src") code) (t "figure"))) r))))
              (while (re-search-forward "^[^%\n]*?\\\\begin{\\(?:\\(table\\*?\\)}\\|lstlisting}\\[[^]]*caption *=\\)" nil t)
                (let* ((e (match-string-no-properties 1)) (b (save-excursion (goto-char (match-beginning 0)) (search-forward "\\begin{") (match-beginning 0))) (end (and e (texit-preview--end-of-env e))))
                  (cond ((null e) (push (cons b "lstlisting") r))
                        ((and end (search-forward "\\caption" end t)) (push (cons b "table") r) (goto-char end))))))))
        (setq texit-preview--caption-cache (cons k (nreverse r)))))
    (cdr texit-preview--caption-cache)))

(defun texit-preview--numbers (beg end type)
  "What numbers the fragment of TYPE from BEG to END begins with.
This is the number of an equation, or nil, and for one that has a TYPE an
alist from counters to numbers."
  (if (null type) (texit-preview--number beg)
    (let ((caps (texit-preview--captions)) r)
      (dolist (c '("table" "listing" "lstlisting" "figure"))
        (when (cl-some (lambda (x) (and (equal (cdr x) c) (<= beg (car x)) (< (car x) end))) caps)
          (push (cons c (1+ (cl-count-if (lambda (x) (and (equal (cdr x) c) (< (car x) beg))) caps))) r)))
      (texit-preview--number beg)
      (let ((n (cl-loop for x in (cdr texit-preview--number-cache) when (and (<= beg (car x)) (< (car x) end)) minimize (cdr x))))
        (when n (push (cons "equation" n) r)))
      r)))

;;;; Preambles

(defun texit-master-file ()
  "File that the current LaTeX buffer is part of, or nil."
  (let ((m (cond ((and (boundp 'TeX-master) (stringp TeX-master)) TeX-master)
                 ((save-excursion (save-restriction (widen) (goto-char (point-max))
                                                    (and (re-search-backward "^%+ *TeX-master: *\"\\(.*\\)\"" (max (point-min) (- (point-max) 3000)) t) (match-string-no-properties 1)))))
                 ((save-excursion (save-restriction (widen) (goto-char (point-min))
                                                    (and (re-search-forward "^% *!TEX root *= *\\(.*?\\) *$" 1000 t) (match-string-no-properties 1))))))))
    (when m (let ((f (expand-file-name m))) (cl-find-if #'file-readable-p (list (concat f ".tex") f))))))

(defvar-local texit-preview--preamble-cache nil)
(defun texit-buffer-preamble ()
  "LaTeX preamble that fragments of the current buffer need."
  (if (derived-mode-p 'org-mode) (progn (require 'texit-org) (texit-org-preamble))
    (let ((k (buffer-chars-modified-tick)))
      (unless (eql k (car texit-preview--preamble-cache))
        (setq texit-preview--preamble-cache
              (cons k (save-restriction
                        (widen)
                        (let ((end (save-excursion (goto-char (point-min)) (and (re-search-forward "^[^%\n]*\\\\begin *{document}" nil t) (point)))) f)
                          (or (and end (texit--text-preamble (buffer-substring-no-properties (point-min) end)))
                              (and (setq f (texit-master-file))
                                   (texit--text-preamble (let ((b (get-file-buffer f))) (if b (with-current-buffer b (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))) (texit--file-text f)))))
                              texit-default-preamble))))))
      (cdr texit-preview--preamble-cache))))

;;;; Images

(defvar texit-preview--images (make-hash-table :test #'equal) "Images made before.")

(defun texit--text-scale ()
  "How much larger than usual the text of the current buffer is."
  (expt (if (boundp 'text-scale-mode-step) text-scale-mode-step 1.2) (if (bound-and-true-p text-scale-mode) (or (bound-and-true-p text-scale-mode-amount) 0) 0)))

(defun texit-preview--left-p (type)
  "Non-nil if a fragment of TYPE begins at the left margin."
  (if (stringp type) (member (string-remove-suffix "*" type) '("quote" "quotation" "verse" "note" "notes" "verbatim" "Verbatim" "lstlisting" "minted"))
    (not (memq type '(nil table)))))

(defun texit-preview--org-typeset (text number pre)
  "Typeset the Org element TEXT with preamble PRE; NUMBER is an alist."
  (let ((case-fold-search t) (i 0) envs)
    (while (string-match "^[ \t]*#\\+begin_\\([a-z]+\\)" text i)
      (setq i (match-end 0))
      (let ((e (match-string 1 text)))
        (unless (member (downcase e) '("src" "example" "quote" "verse" "center" "export" "comment")) (cl-pushnew e envs :test #'equal))))
    (texit-typeset-fragment (string-trim-right (texit-org-block-latex (concat (org-remove-indentation text) "\n"))) :preamble pre :dir default-directory :display t :counters number :environments envs)))

(defun texit-preview-image (text &optional number type)
  "Return (IMAGE FRAGMENT) for the LaTeX TEXT in the current buffer.
NUMBER and TYPE are what `texit-preview--numbers' and
`texit-preview-fragments' give for it.  In Org buffers, TEXT is that of an Org
element if there is a TYPE."
  (let* ((org (and type (symbolp type)))
         (pre (if org (progn (require 'texit-org-source) (texit-org-block-preamble)) (texit-buffer-preamble))) (fg (texit--color-name 'default :foreground)) (scale (texit--text-scale))
         (key (list text number type default-directory (sxhash-equal pre) fg scale (texit-pixels-per-point))))
    (or (gethash key texit-preview--images)
        (let ((f (cond (org (texit-preview--org-typeset text number pre))
                       (type (texit-typeset-fragment text :preamble pre :dir default-directory :counters number))
                       (t (texit-typeset-fragment text :preamble pre :dir default-directory :equation number)))))
          ;; Show the indentation too.
          (when (and (texit-preview--left-p type) (> (texit-fragment-x f) 0))
            (cl-incf (texit-fragment-width f) (texit-fragment-x f)) (setf (texit-fragment-x f) 0))
          (when (> (hash-table-count texit-preview--images) 3000) (clrhash texit-preview--images))
          (puthash key (list (texit-fragment-image f :fg fg :scale scale) f) texit-preview--images)))))

;;;; Overlays

(defvar-local texit-preview--open nil "Overlay whose source is shown, or nil.")
(defvar-local texit-preview--hidden nil "List of overlays for fragments that the user wants as source.")

(defun texit-preview--errors (frag)
  "Errors of FRAG that are not just unknown references."
  (cl-remove-if (lambda (e) (string-prefix-p "Reference" (car e))) (texit-fragment-errors frag)))

(defun texit-preview--string (img frag type)
  "IMG of FRAG, which has TYPE, as a string, centered if it is displayed."
  (let ((s (propertize "x" 'display img)))
    (if (or (texit-fragment-depth frag) (not texit-preview-center) (texit-preview--left-p type)) s
      (concat (propertize " " 'display `(space :align-to (- center (0.5 . ,img)))) s))))

(defun texit-preview--show (ov)
  "Make overlay OV look as it should, depending on where point is."
  (let* ((text (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))) (type (overlay-get ov 'texit-type)) (num (texit-preview--numbers (overlay-start ov) (overlay-end ov) type))
         (r (texit-preview-image text num type)) (img (car r)) (frag (cadr r)) (err (texit-preview--errors frag))
         (msg (and err (concat "texit: " (caar err)))) (disp (null (texit-fragment-depth frag))))
    (overlay-put ov 'texit-text text) (overlay-put ov 'texit-number num)
    (overlay-put ov 'help-echo msg)
    (cond
     ((eq ov texit-preview--open)
      (overlay-put ov 'display nil) (overlay-put ov 'before-string nil)
      (overlay-put ov 'face (if err '(texit-preview-error texit-preview-source) 'texit-preview-source))
      (overlay-put ov 'after-string
                   (when texit-preview-while-editing
                     (concat (if disp "\n" " ") (texit-preview--string img frag type) (if err (propertize (concat " " msg) 'face 'error) "")))))
     ;; An empty block would leave nothing to see.
     ((or err (memq ov texit-preview--hidden) (and type (<= (texit-fragment-width frag) 65536) (<= (texit-fragment-height frag) 65536)))
      (overlay-put ov 'display nil) (overlay-put ov 'before-string nil) (overlay-put ov 'after-string nil)
      (overlay-put ov 'face (and err 'texit-preview-error)))
     (t (overlay-put ov 'face nil) (overlay-put ov 'after-string nil)
        (overlay-put ov 'before-string (and disp texit-preview-center (not (texit-preview--left-p type)) (propertize " " 'display `(space :align-to (- center (0.5 . ,img))))))
        (overlay-put ov 'display img)))))

(defun texit-preview--current-p (ov)
  (and (overlay-buffer ov) (equal (overlay-get ov 'texit-text) (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))
       (equal (overlay-get ov 'texit-number) (texit-preview--numbers (overlay-start ov) (overlay-end ov) (overlay-get ov 'texit-type)))))

(defun texit-preview--at (pos)
  "Preview overlay with its source at POS."
  (cl-find-if (lambda (o) (and (overlay-get o 'texit-preview) (or (< pos (overlay-end o)) (eq o texit-preview--open))))
              (overlays-in (max (point-min) (1- pos)) (min (point-max) (1+ pos)))
              :from-end nil))

(defun texit-preview-region (beg end)
  "Bring the previews between BEG and END up to date."
  (interactive "r")
  (let ((old (cl-remove-if-not (lambda (o) (overlay-get o 'texit-preview)) (overlays-in beg end))) (pt (point)))
    (dolist (f (texit-preview-fragments beg end))
      (let* ((b (car f)) (e (cadr f)) (ov (cl-find-if (lambda (o) (and (= (overlay-start o) b) (= (overlay-end o) e))) old)) (new (null ov)))
        (if ov (setq old (delq ov old))
          (setq ov (make-overlay b e nil t nil))
          (overlay-put ov 'texit-preview t) (overlay-put ov 'evaporate t) (overlay-put ov 'priority 10)
          ;; The one that point is in keeps its state when it grows.
          (when (and texit-preview--open (or (null (overlay-buffer texit-preview--open)) (and (<= b (overlay-end texit-preview--open)) (>= e (overlay-start texit-preview--open)))) (<= b pt e)) (setq texit-preview--open ov))
          (when (and (null texit-preview--open) (<= b pt) (< pt e) (eq (current-buffer) (window-buffer))) (setq texit-preview--open ov)))
        (unless (equal (overlay-get ov 'texit-type) (nth 2 f)) (overlay-put ov 'texit-type (nth 2 f)) (setq new t))
        (when (or new (not (texit-preview--current-p ov))) (texit-preview--show ov))))
    (dolist (o old) (when (and (overlay-buffer o) (<= beg (overlay-start o))) (when (eq o texit-preview--open) (setq texit-preview--open nil)) (setq texit-preview--hidden (delq o texit-preview--hidden)) (delete-overlay o)))))

(defun texit-preview--post-command ()
  "Open the fragment that point enters and close the one that it leaves."
  (let ((ov (texit-preview--at (point))) (was texit-preview--open))
    (unless (eq ov was)
      (setq texit-preview--open ov)
      (when (and was (overlay-buffer was)) (texit-preview--safely (texit-preview--show was)))
      (when ov (texit-preview--safely (texit-preview--show ov)))))
  (texit-preview--schedule))

(defvar texit-preview--timer nil)
(defun texit-preview--schedule (&rest _)
  (unless (timerp texit-preview--timer)
    (setq texit-preview--timer (run-with-idle-timer texit-preview-delay nil #'texit-preview--update-windows))))

(defun texit-preview--update-windows ()
  "Bring the previews in all windows up to date, unless input arrives."
  (setq texit-preview--timer nil)
  (let ((r (while-no-input
             (dolist (w (window-list-1 nil 'no-minibuffer 'visible))
               (with-current-buffer (window-buffer w)
                 (when (bound-and-true-p texit-preview-mode)
                   (texit-preview--safely
                    (texit-preview-region (window-start w) (min (point-max) (+ (or (window-end w) (point-max)) 200)))))))
             nil)))
    (when r (texit-preview--schedule))))

(defun texit-preview--scrolled (&rest _) (texit-preview--schedule))

(defun texit-preview-refresh (&rest _)
  "Typeset all previews again, as after a change of colors."
  (interactive)
  (dolist (b (buffer-list))
    (with-current-buffer b
      (when (bound-and-true-p texit-preview-mode)
        (dolist (o (overlays-in (point-min) (point-max))) (when (overlay-get o 'texit-preview) (overlay-put o 'texit-text nil)))
        (texit-preview--schedule)))))

(defun texit-preview-clear ()
  "Remove the previews of the current buffer."
  (interactive)
  (save-restriction (widen) (dolist (o (overlays-in (point-min) (point-max))) (when (overlay-get o 'texit-preview) (delete-overlay o))))
  (setq texit-preview--open nil texit-preview--hidden nil))

(defun texit-preview-buffer ()
  "Show all fragments of the buffer typeset, also outside windows."
  (interactive)
  (texit-preview-region (point-min) (point-max)))

(defun texit-preview-toggle (&optional arg)
  "Switch the fragment at point, or in the region, between source and image.
Without a fragment at point show those of the buffer that are hidden.
With prefix ARG turn previews off altogether."
  (interactive "P")
  (cond (arg (texit-preview-mode -1))
        ((not texit-preview-mode) (texit-preview-mode 1))
        ((use-region-p) (setq texit-preview--hidden nil) (texit-preview-region (region-beginning) (region-end)))
        (t (let ((ov (texit-preview--at (point))))
             (cond ((null ov) (dolist (o (prog1 texit-preview--hidden (setq texit-preview--hidden nil))) (when (overlay-buffer o) (texit-preview--show o))))
                   ((memq ov texit-preview--hidden) (setq texit-preview--hidden (delq ov texit-preview--hidden) texit-preview--open nil) (texit-preview--show ov))
                   (t (push ov texit-preview--hidden)))))))

(defvar-keymap texit-preview-mode-map
  :doc "Keys of `texit-preview-mode'."
  "<remap> <org-latex-preview>" #'texit-preview-toggle
  "<remap> <preview-at-point>" #'texit-preview-toggle)

;;;###autoload
(define-minor-mode texit-preview-mode
  "Show the LaTeX fragments of the buffer as they look when typeset.
In Org buffers these are the LaTeX fragments and environments and the elements
in `texit-preview-org-elements', in LaTeX buffers math and the environments in
`texit-preview-environments'."
  :lighter " TeXit" :group 'texit
  (if texit-preview-mode
      (progn
        (add-hook 'post-command-hook #'texit-preview--post-command nil t)
        (add-hook 'after-change-functions #'texit-preview--schedule nil t)
        (add-hook 'window-scroll-functions #'texit-preview--scrolled nil t)
        (add-hook 'window-configuration-change-hook #'texit-preview--schedule nil t)
        (add-hook 'text-scale-mode-hook #'texit-preview-refresh nil t)
        (add-hook 'enable-theme-functions #'texit-preview-refresh)
        (add-hook 'change-major-mode-hook #'texit-preview-clear nil t)
        (texit-preview--schedule))
    (remove-hook 'post-command-hook #'texit-preview--post-command t)
    (remove-hook 'after-change-functions #'texit-preview--schedule t)
    (remove-hook 'window-scroll-functions #'texit-preview--scrolled t)
    (remove-hook 'window-configuration-change-hook #'texit-preview--schedule t)
    (remove-hook 'text-scale-mode-hook #'texit-preview-refresh t)
    (texit-preview-clear)))

(provide 'texit-preview)
;;; texit-preview.el ends here
