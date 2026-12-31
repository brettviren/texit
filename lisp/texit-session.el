;;; texit-session.el --- Incremental typesetting -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A session typesets one document again and again as its text changes.
;;
;; The document is cut into chunks at the places where TeX is between
;; paragraphs at the outer level.  Each chunk remembers its nodes and what it
;; changed in the TeX state: a journal of old values to go back, and an effect
;; of new values to go forward.  After an edit the state goes back to the last
;; chunk before the edit and typesetting resumes there.  As soon as a chunk
;; ends where an old one ended and in the same state, the old chunks that
;; follow are used as they are.  Pages are then built anew, which is cheap.
;;
;; Chunks also record which labels they looked up.  A chunk whose references
;; have changed is typeset again by the same means, so there are no separate
;; passes over the document.
;;
;; The state after a preamble is kept, in memory and for slow ones on disk, so
;; that packages like TikZ need to be read only once.

;;; Code:

(require 'texit-packages)

(cl-defstruct (texit-state (:constructor texit--make-state))
  "A saved TeX state: what a format file or typeset preamble leaves behind."
  eqtb objs (nobjs 0) vfiles hyph files
  nodes)                                ; page commands given in the preamble

(cl-defstruct (texit-chunk (:constructor texit--make-chunk))
  "A piece of a document that was typeset by itself."
  beg end rstate nodes journal effect labels toc cites uses errors track depth
  (drop 0)                              ; nodes it removed from the end of the one before
  (shift 0)                             ; to be added to the positions within
  refined                               ; whether `texit--chunk-refine' was done
  tail                                  ; what can be seen of its end
  valid final)

(cl-defstruct (texit-session (:constructor texit--make-session))
  "A document being typeset repeatedly."
  file dir jobname
  preamble                              ; string if TEXT is a body only
  text src
  base base-pos                         ; state and position to start from
  eqtb level stamp objs nobjs vfiles hyph
  done                                  ; chunks typeset, most recent first
  rest                                  ; old chunks that follow, in order
  (synced t) old new                    ; tables: how the state differs from then
  labels toc cites
  doc)

(cl-defstruct texit-doc
  "A typeset document."
  pages          ; list of (page BOX NUMBER X Y)
  nodes          ; the main vertical list
  errors         ; list of (MESSAGE POSITION FILE FILE-POSITION)
  width height   ; paper size in sp
  session labels toc
  chunks owners) ; to find the chunk that something on a page comes from

(defvar texit-debug nil "Non-nil to signal internal errors instead of reporting them.")

(defvar texit--kernel nil "State with the LaTeX kernel loaded.")

(defcustom texit-cache-directory
  (expand-file-name "texit" (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Directory for saved preamble states, or nil to save none."
  :type '(choice directory (const nil)) :group 'texit)

(defcustom texit-default-preamble
  "\\documentclass{article}\n\\usepackage{amsmath,amssymb,graphicx,xcolor,hyperref}\n"
  "Preamble for LaTeX fragments that come without one."
  :type 'string :group 'texit)

;;;; States

(defmacro texit--with-session (s &rest body)
  "Run BODY with the TeX state of session S current."
  (declare (indent 1) (debug t))
  (let ((v (make-symbol "s")))
    `(let* ((,v ,s)
            (texit--eqtb (texit-session-eqtb ,v)) (texit--level (texit-session-level ,v))
            (texit--stamp (texit-session-stamp ,v)) (texit--journal nil) (texit--epoch texit--epoch)
            (texit--pdf-objs (texit-session-objs ,v)) (texit--pdf-nobjs (texit-session-nobjs ,v))
            (texit--vfiles (texit-session-vfiles ,v)) (texit--hyph-exceptions (texit-session-hyph ,v))
            (texit--input-dir (texit-session-dir ,v)) (default-directory texit--input-dir)
            (texit--jobname (texit-session-jobname ,v))
            (texit--labels (or (texit-session-labels ,v) (make-hash-table :test #'equal)))
            (texit--toc (texit-session-toc ,v)) (texit--citations (texit-session-cites ,v))
            (gc-cons-threshold (max gc-cons-threshold (* 256 1024 1024))))
       (texit--ensure-eqtb)
       (unwind-protect (progn ,@body)
         (setf (texit-session-eqtb ,v) texit--eqtb (texit-session-level ,v) texit--level
               (texit-session-stamp ,v) texit--stamp (texit-session-objs ,v) texit--pdf-objs
               (texit-session-nobjs ,v) texit--pdf-nobjs)))))

(defun texit--save-state ()
  "Copy of the current state."
  (texit--make-state :eqtb (copy-sequence texit--eqtb) :objs (copy-sequence texit--pdf-objs)
                     :nobjs texit--pdf-nobjs :vfiles (copy-hash-table texit--vfiles)
                     :hyph (copy-hash-table texit--hyph-exceptions)))

(defun texit--session-reset (s state)
  "Give session S a copy of STATE."
  (let ((n (length (texit-state-eqtb state))))
    (setf (texit-session-eqtb s) (copy-sequence (texit-state-eqtb state))
          (texit-session-level s) (make-vector n 0)
          (texit-session-stamp s) (make-vector n -1)
          (texit-session-objs s) (copy-sequence (texit-state-objs state))
          (texit-session-nobjs s) (texit-state-nobjs state)
          (texit-session-vfiles s) (copy-hash-table (texit-state-vfiles state))
          (texit-session-hyph s) (copy-hash-table (texit-state-hyph state))
          (texit-session-base s) state)))

(defun texit--reset-lists ()
  (setq texit--nest nil texit--stop nil texit--prev-depth texit--ignore-depth texit--has-migrating nil
        texit--prev-graf 0 texit--space-factor 1000 texit--incompleat nil texit--align nil
        texit--row-tag nil texit--row-bg nil texit--cell-bg nil texit--align-pairs nil texit--eqno nil
        texit--kern-next nil texit--checkpoint-function nil
        texit--pages nil texit--page-count 0 texit--marks nil texit--messages nil))

(defun texit--load-kernel ()
  "Create `texit--kernel' unless it exists."
  (unless texit--kernel
    (dolist (d '("tex" "fonts"))
      (unless (file-directory-p (expand-file-name d texit-directory))
        (user-error "texit was installed without its \"%s\" directory; its recipe needs :files (:defaults \"tex\" \"fonts\")" d)))
    (texit--init-state)
    (unless texit--patterns (texit--load-patterns))
    (texit--reset-lists)
    (let ((gc-cons-threshold (max gc-cons-threshold (* 128 1024 1024))))
      (dolist (f '("texit-kernel" "texit-classes" "texit-packages"))
        (let* ((file (expand-file-name (concat "tex/" f ".tex") texit-directory)))
          (texit--reset-run)
          (setq texit--start-time (float-time) texit--stop nil texit--src (texit--file-source file) texit--len (length texit--src)
                texit--pos 0 texit--rstate 0 texit--src-name f texit--src-main nil)
          (texit--main-loop)
          (dolist (e (reverse texit--errors))
            (display-warning 'texit (format "%s:%s: %s" f (nth 3 e) (car e)))))))
    (setq texit--kernel (texit--save-state))))

(defun texit--finish-run ()
  "Close everything that the source left open."
  (setq texit--stop nil texit--checkpoint-function nil)
  (texit--close-groups 0)
  (let ((guard 0))
    (while (and texit--nest (< (cl-incf guard) 1000))
      (if (and (= texit--mode (texit$ HMODE)) (not texit--inner)) (texit--end-graf)
        (let ((l (texit--pop-nest)))
          ;; Rows and cells of an unfinished alignment cannot be shown.
          (setq l (cl-remove-if (lambda (n) (and (vectorp n) (or (eq (aref n 0) 13) (and (<= (aref n 0) 1) (not (numberp (aref n 6))))))) l))
          (setq texit--list (append (reverse l) texit--list))))))
  (when (= texit--mode (texit$ HMODE)) (texit--end-graf)))

;;;; Running a chunk

(defun texit--at-checkpoint () (setq texit--stop 'checkpoint))

(defun texit--list-tail (list)
  "What later material can see of LIST, which is in reverse."
  (mapcar (lambda (n) (and (vectorp n) (if (memq (aref n 0) '(10 11 12)) n (aref n 0)))) (take 3 list)))

(defun texit--guarded (fn)
  "Call FN; turn a Lisp error into an abort."
  (condition-case e (funcall fn)
    (error (when texit-debug (signal (car e) (cdr e)))
           (throw 'texit-abort (error-message-string e)))))

(defun texit--next-paragraph (src pos limit)
  "Position in SRC after the first empty line at or after POS."
  (while (and (< pos limit) (not (and (eq (aref src pos) ?\n) (< (1+ pos) limit) (eq (aref src (1+ pos)) ?\n)))) (setq pos (1+ pos)))
  (min limit (+ pos 2)))

(defun texit--run-chunk (s limit)
  "Typeset the next chunk of session S, reading no further than LIMIT.
Return the chunk.  Leave the state as it was if there is a non-local exit."
  (let* ((prev (car (texit-session-done s))) (beg (if prev (texit-chunk-end prev) (texit-session-base-pos s)))
         (texit--labels-new (make-hash-table :test #'equal)) (ok nil) base final)
    (texit--reset-run)
    (texit--reset-lists)
    (texit--new-epoch)
    (setq texit--start-time (float-time) texit--src (texit-session-src s) texit--len limit texit--pos beg texit--src-beg beg texit--src-main t
          texit--rstate (if prev (texit-chunk-rstate prev) 0)
          texit--prev-depth (if prev (texit-chunk-depth prev) texit--ignore-depth)
          texit--list (let ((l (texit-session-done s))) ; so that \lastskip works
                        (while (and l (null (texit-chunk-nodes (car l)))) (setq l (cdr l)))
                        (and l (reverse (last (texit-chunk-nodes (car l)) 3))))
          base texit--list
          texit--track (make-hash-table) texit--refs-used nil texit--toc-new nil texit--undefined-refs nil
          texit--at-boundary nil texit--checkpoint-function #'texit--at-checkpoint)
    (let ((cites texit--citations))
      (unwind-protect
          (let ((ab (catch 'texit-abort (texit--guarded #'texit--main-loop) nil)))
            (when ab
              (push (list (pcase ab ('too-long "This does not seem to end; gave up") ('errors "Too many errors; gave up on this part") (_ (format "Gave up: %s" ab))) texit--src-beg nil texit--pos) texit--errors))
            (unless (and (eq texit--stop 'checkpoint) (not ab))
              (setq final (not (and ab (< texit--pos limit))))
              (when (or ab (not (eq texit--stop 'eof)) (> texit--cur-level 0) texit--nest (/= texit--mode (texit$ VMODE)) (= limit (length texit--src)))
                (setq texit--start-time (float-time) texit--steps 0)
                (catch 'texit-abort (texit--guarded #'texit--finish-run))
                (unless (listp texit--list) (setq texit--list nil)))
              ;; After something hopeless go on with the next paragraph.
              (unless final
                (texit--clear-levels)
                (setq texit--pos (max (1+ beg) (texit--next-paragraph texit--src texit--pos limit)) texit--rstate 0)))
            (setq ok t))
        (unless ok (texit--undo-journal texit--journal) (texit--new-epoch)))
      (let ((nodes nil) (l texit--list) (drop 0) (tail (texit--list-tail texit--list)))
        ;; Usually the old list is the tail of the new one, but \unskip and
        ;; the like may have taken something off it.
        (while (not (or (memq l (list base (cdr base) (cddr base))) (null l))) (push (car l) nodes) (setq l (cdr l)))
        (while (and base (not (eq l base))) (setq drop (1+ drop) base (cdr base)))
        (setq texit--checkpoint-function nil)
        (prog1 (texit--make-chunk
                :beg beg :end (if (and final (= limit (length texit--src))) limit texit--pos) :rstate texit--rstate
                :nodes nodes :drop drop :tail tail
                :journal texit--journal :effect (texit--journal-effect texit--journal)
                :labels (let (r) (maphash (lambda (k v) (push (cons k v) r)) texit--labels-new) (nreverse r))
                :toc (nreverse texit--toc-new) :cites (cl-ldiff texit--citations cites)
                :uses texit--refs-used :errors (reverse texit--errors) :track texit--track :depth texit--prev-depth
                :final (and final (= limit (length texit--src))))
          (when final (texit--clear-levels))
          (texit--new-epoch))))))

(defun texit--clear-levels ()
  (dolist (e texit--journal) (aset texit--level (car e) 0))
  (setq texit--save-stack nil texit--cur-level 0))

;;;; Going back and forth

(defun texit--session-undo (s)
  "Undo the last chunk of S and return it."
  (let ((c (pop (texit-session-done s))))
    (texit--undo-journal (texit-chunk-journal c))
    c))

(defun texit--session-skip (s)
  "Use the next old chunk of S as it is."
  (let ((c (pop (texit-session-rest s))))
    (dolist (e (texit-chunk-effect c)) (aset texit--eqtb (car e) (cdr e)))
    (push c (texit-session-done s))))

(defun texit--session-compare (s old-chunk new-chunk)
  "Non-nil if the state after NEW-CHUNK is what it was after OLD-CHUNK."
  (and (eql (texit-chunk-end old-chunk) (texit-chunk-end new-chunk))
       (eql (texit-chunk-rstate old-chunk) (texit-chunk-rstate new-chunk))
       (eql (texit-chunk-depth old-chunk) (texit-chunk-depth new-chunk))
       (equal (texit-chunk-tail old-chunk) (texit-chunk-tail new-chunk))
       (let ((old (texit-session-old s)) (new (texit-session-new s)))
         (catch 'differ
           (maphash (lambda (i v) (unless (equal v (aref texit--eqtb i)) (throw 'differ nil))) old)
           (maphash (lambda (i v) (unless (or (equal v (aref texit--eqtb i)) (not (eq (gethash i old 'none) 'none))) (throw 'differ nil))) new)
           t))))

(defun texit--session-reusable (s)
  "Non-nil if the next old chunk of S is still right and what comes next.
It is not next if something was inserted just before it."
  (let ((r (car (texit-session-rest s))) (c (car (texit-session-done s))))
    (and r (texit-chunk-valid r) (eql (texit-chunk-beg r) (if c (texit-chunk-end c) (texit-session-base-pos s))))))

(defun texit--session-step (s limit)
  "Typeset one chunk of S, or skip over old chunks that are still right."
  (when (texit-session-synced s)
    (while (texit--session-reusable s)
      (texit--session-skip s)))
  (unless (let ((c (car (texit-session-done s)))) (and c (texit-chunk-final c)))
    (when (texit-session-synced s)
      (setf (texit-session-synced s) nil (texit-session-old s) (make-hash-table) (texit-session-new s) (make-hash-table)))
    (let ((c (texit--run-chunk s limit)) (new (texit-session-new s)) (old (texit-session-old s)) last)
      (setf (texit-chunk-valid c) t)
      (dolist (e (reverse (texit-chunk-journal c)))
        (when (eq (gethash (car e) new 'none) 'none) (puthash (car e) (cdr e) new)))
      (push c (texit-session-done s))
      (while (and (texit-session-rest s) (<= (texit-chunk-end (car (texit-session-rest s))) (texit-chunk-end c)))
        (setq last (pop (texit-session-rest s)))
        (dolist (e (texit-chunk-effect last)) (puthash (car e) (cdr e) old)))
      (when (and last (eq (texit-chunk-final last) (texit-chunk-final c)) (texit--session-compare s last c))
        (setf (texit-session-synced s) t (texit-session-old s) nil (texit-session-new s) nil)))
    t))

(defun texit--shift-tree (nodes d)
  "Add D to the source positions of the characters in the list NODES."
  (let ((l nodes) (dd (* d 1048576)) n)
    (while l
      (setq n (car l))
      (cond ((integerp n) (when (> n 1048575) (setcar l (+ n dd)))) ; some have no source
            ((vectorp n)
             (pcase (aref n 0)
               ((or 0 1 13) (texit--shift-tree (aref n 5) d))
               (7 (dolist (i '(1 2 3)) (let ((x (and (< i (length n)) (aref n i)))) (when (consp x) (texit--shift-tree x d)))))
               (3 (texit--shift-tree (aref n 3) d))
               (5 (when (consp (aref n 1)) (texit--shift-tree (aref n 1) d)))
               (8 (when (and (eq (aref n 1) 'here) (> (aref n 2) 1048575)) (aset n 2 (+ (aref n 2) dd)))
                  (let ((b (pcase (aref n 1) ('float (aref n 4)) ('mpar (aref n 2))))) (when (vectorp b) (texit--shift-tree (aref b 5) d)))))))
      (setq l (cdr l)))))

(defun texit--chunk-settle (c)
  "Bring the positions inside chunk C up to date."
  (let ((d (texit-chunk-shift c)) (inhibit-quit t)) ; half of it would be wrong
    (unless (= d 0)
      (texit--shift-tree (texit-chunk-nodes c) d)
      (let ((h (make-hash-table)))
        (maphash (lambda (k v) (puthash (+ k d) (+ v d) h)) (texit-chunk-track c))
        (setf (texit-chunk-track c) h))
      (setf (texit-chunk-errors c)
            (mapcar (lambda (e) (if (numberp (nth 1 e)) (cons (car e) (cons (+ d (nth 1 e)) (cddr e))) e)) (texit-chunk-errors c))
            (texit-chunk-uses c) (mapcar (lambda (u) (append (take 3 u) (list (+ d (nth 3 u))))) (texit-chunk-uses c))
            (texit-chunk-shift c) 0))))

(defconst texit--ligatures '((11 . "ff") (12 . "fi") (13 . "fl") (14 . "ffi") (15 . "ffl") (34 . "''") (92 . "``") (123 . "--") (124 . "---") (16 . "i") (17 . "j"))
  "What the characters of TeX's text fonts that are not themselves stand for.")

(defconst texit--no-symbol '("frac" "dfrac" "tfrac" "left" "right" "big" "Big" "bigl" "bigr" "Bigl" "Bigr" "text" "mathrm" "mathbf" "mathit" "mathcal" "mathbb" "operatorname" "label" "displaystyle" "quad" "qquad" "limits" "nonumber" "notag")
  "Commands that do not by themselves show a symbol.")

(defun texit--skip-commands (text cur f)
  "Non-nil if there is nothing but markup in TEXT between CUR and F."
  (let ((case-fold-search nil) (ok t))
    (while (and ok (< cur f))
      (let ((m (string-match "[[:alnum:]\\]" text cur)))
        (cond ((or (null m) (>= m f)) (setq cur f))
              ((eq m (string-match "\\\\\\(?:[a-zA-Z@]+\\|.\\)" text m)) (setq cur (match-end 0)))
              (t (setq ok nil)))))
    (and ok (<= cur f))))

(defconst texit--verbatim-regexp "\\\\begin{\\(?:[vV]erbatim\\*?\\|lstlisting\\|minted\\)}\\(?:\\[[^]]*]\\)?" "Start of text that is typeset as it is.")

(defun texit--verbatim-start (text s)
  "If verbatim text begins at S in TEXT, return (START . COMMANDS).
COMMANDS is non-nil if \\, { and } are what they are elsewhere."
  (let ((case-fold-search nil) (fancy nil) (head (substring text s (min (length text) (+ s 20)))) opt b)
    (cond ((string-match "\\`\\\\\\(?:begin{B?Verbatim}\\|Verb\\(?:[^a-zA-Z@]\\|\\'\\)\\)" head)
           (setq fancy t b (+ s (if (eq (aref head 1) ?V) 5 (match-end 0)))))
          ((and (string-prefix-p "\\begin{" head) (eq s (string-match texit--verbatim-regexp text s))) (setq b (match-end 0))))
    (when (and fancy (< b (length text)) (eq (aref text b) ?\[) (string-match "\\[\\(\\(?:{[^{}]*}\\|\\\\.\\|[^]]\\)*\\)\\]" text b))
      (setq opt (match-string 1 text) b (match-end 0)))
    (when b
      (cons b (and fancy
                   (if (and opt (string-search "commandchars" opt)) (not (string-match-p "commandchars *= *none" opt))
                     (let ((i (string-search "commandchars" text))) (and i (< i s) (< i (or (string-search "\\begin{document}" text) 0))))))))))

(defun texit--command-char (text p e)
  "The next character shown by the program text with commands in TEXT.
Look from P to E.  Return (CHARACTER POSITION NEXT), or nil at the end."
  (let ((case-fold-search nil) r)
    (while (and (not r) (< p e))
      (let ((c (aref text p)))
        (cond ((memq c '(?{ ?} ?\s ?\n ?\t)) (setq p (1+ p)))
              ((or (/= c ?\\) (>= (1+ p) e)) (setq r (list c p (1+ p))))
              ((/= (1+ p) (or (string-match "[a-zA-Z@]+" text (1+ p)) -1)) (setq r (list (aref text (1+ p)) (1+ p) (+ p 2))))
              (t (let ((name (match-string 0 text)) (q (match-end 0)))
                   (cond ((and (equal name "char") (string-match "\\([0-9]+\\)\\(?:{}\\)?" text q)) (setq r (list (string-to-number (match-string 1 text)) p (match-end 0))))
                         ;; The name of a color is not shown.
                         ((member name '("color" "textcolor")) (setq p (or (and (string-match "}" text q) (match-end 0)) e)))
                         (t (setq p q))))))))
    r))

(defun texit--chunk-refine (c text)
  "Find out where in TEXT the characters in chunk C come from exactly.
While typesetting, what is in the arguments of a macro gets the position of
the macro.  Chunk C must be settled."
  (unless (texit-chunk-refined c)
    (setf (texit-chunk-refined c) t)
    (let ((inhibit-quit t) (cells nil) (brk t) (starts nil))
      ;; Collect the characters: (CELL . BREAK-BEFORE), last first.
      (cl-labels ((walk (l)
                    (while l
                      (let ((n (car l)))
                        (cond ((integerp n) (when (> (ash n -20) 0) (push (cons l brk) cells) (setq brk nil)))
                              ((vectorp n)
                               (pcase (aref n 0)
                                 ((or 0 1 13) (setq brk t) (when (listp (aref n 5)) (walk (aref n 5))) (setq brk t))
                                 (10 (setq brk t))
                                 (7 (let ((x (aref n 1))) (when (consp x) (walk x))) (let ((x (and (> (length n) 3) (aref n 3)))) (when (consp x) (walk x))))
                                 (3 (setq brk t) (walk (aref n 3)))
                                 (5 (when (consp (aref n 1)) (walk (aref n 1))))
                                 (8 (let ((b (pcase (aref n 1) ('float (aref n 4)) ('mpar (aref n 2))))) (when (vectorp b) (setq brk t) (walk (aref b 5)) (setq brk t))))))))
                      (setq l (cdr l)))))
        (walk (texit-chunk-nodes c)))
      (setq cells (vconcat (nreverse cells)))
      (let ((h (make-hash-table)))
        (seq-do (lambda (e) (puthash (ash (car (car e)) -20) t h)) cells)
        (maphash (lambda (k _) (push k starts)) h) (setq starts (vconcat (sort starts #'<))))
      (let ((i 0) (n (length cells)) (len (length text)) (case-fold-search nil))
        (while (< i n)
          (let* ((s (ash (car (car (aref cells i))) -20)) (j (1+ i)))
            (while (and (< j n) (= s (ash (car (car (aref cells j))) -20))) (setq j (1+ j)))
            ;; Characters from the text itself are where they say.
            (when (and (< s len) (or (> (- j i) 1) (memq (aref text s) '(?\\ ?} ?*))))
              (funcall (if (texit--verbatim-start text s) #'texit--refine-verbatim #'texit--refine-run) cells i j text s
                                 (let ((a 0) (b (length starts))) ; the next start after S
                                   (while (< a b) (let ((m (/ (+ a b) 2))) (if (<= (aref starts m) s) (setq a (1+ m)) (setq b m))))
                                   (min len (if (< a (length starts)) (aref starts a) (max (texit-chunk-end c) (1+ s)))))))
            (setq i j)))))))

(defun texit--refine-verbatim (cells i j text s e)
  "Find CELLS I to J, all from the verbatim text at S, in TEXT up to E.
Every character is there in the same order with only blanks between."
  (let* ((start (texit--verbatim-start text s)) (cur (car start)) next)
    (while (and (cdr start) (< i j))
      (let* ((cell (car (aref cells i))) (code (logand (car cell) 255)) (n (texit--command-char text cur e)))
        (setq code (pcase code (18 ?`) (13 ?\') (_ code)) next (and n (eq (car n) code)))
        (when next (setq cur (nth 2 n)))
        (setcar cell (+ (logand (car cell) 1048575) (ash (if next (nth 1 n) 0) 20)))
        (setq i (1+ i))))
    (while (< i j)
      (let* ((cell (car (aref cells i))) (code (logand (car cell) 255)) (p cur)
             (code (pcase code (18 ?`) (13 ?\') (_ code))))
        (while (and (< p e) (memq (aref text p) '(?\s ?\n ?\t))) (setq p (1+ p)))
        (if (and (< p e) (or (eq (aref text p) code) (and (eq code 32) (setq p cur) (< p e))))
            (setq cur (1+ p))
          (setq p 0))                   ; the number of a line, for example
        (setcar cell (+ (logand (car cell) 1048575) (ash p 20)))
        (setq i (1+ i))))))

(defun texit--refine-run (cells i j text s e)
  "Find CELLS I to J, all from the macro at S, in TEXT between S and E."
  (let* ((cur s) (case-fold-search nil)
         (added (or (string-match-p "[[:alnum:]{[(]" (substring text s (1+ s)))
                    (eq s (string-match "\\\\\\(?:\\(?:sub\\)*section\\|chapter\\|part\\|\\(?:sub\\)?paragraph\\|caption\\|item\\|footnote\\|begin\\|maketitle\\)\\>" text s)))))
    (when (eq (aref text s) ?\\)
      (string-match "\\\\\\(?:[a-zA-Z@]+\\|.\\|\n\\)" text s) (setq cur (match-end 0))
      (cond ((equal (match-string 0 text) "\\maketitle")
             (let ((p (string-search "\\title" text))) (if (and p (< p s)) (setq e s cur (+ p 6)) (setq cur e))))
            ((equal (match-string 0 text) "\\tableofcontents") (setq cur e))))
    ;; Some commands leave us at the end of their argument.
    (when (eq (aref text s) ?})
      (let ((d 1) (p s))
        (while (and (> p 0) (> d 0)) (setq p (1- p)) (pcase (aref text p) (?} (setq d (1+ d))) (?{ (setq d (1- d)))))
        (setq cur p e s)))
    (while (and (< i j) (< cur e))
      (let* ((k i) (w "") (lens nil) (done nil))
        ;; The word that starts here, with the length after each character.
        (while (and (< k j) (or (= k i) (not (cdr (aref cells k)))))
          (let* ((code (logand (car (car (aref cells k))) 255)))
            (setq w (concat w (or (cdr (assq code texit--ligatures)) (string code))) k (1+ k)) (push (length w) lens)))
        (while (and lens (not done))
          (let* ((ln (car lens)) (part (substring w 0 ln)) (f (string-search part text cur)) (n 0))
            ;; A short one may first be found in the name of a command.
            (while (and f (<= ln 3) (< n 8) (<= (+ f ln) e) (not (texit--skip-commands text cur f)))
              (setq n (1+ n) f (and (< n 8) (string-search part text (1+ f)))))
            (if (and f (<= (+ f ln) e))
                (let ((q (length (cdr lens))) (at (cons 0 (reverse lens))))
                  (dotimes (m (1+ q))
                    (let ((cell (car (aref cells (+ i m))))) (setcar cell (+ (logand (car cell) 1048575) (ash (+ f (nth m at)) 20)))))
                  (setq cur (+ f ln) i (+ i q 1) done t))
              (setq lens (cdr lens)))))
        (unless done
          (let* ((cell (car (aref cells i))) (code (logand (car cell) 255)) (p cur) found)
            (if (not (or (< code 32) (string-match-p "\\`\\(?:cm\\(?:sy\\|ex\\|mi\\)\\|ms[ab]m\\|eu\\)" (or (aref (aref texit--fonts (logand (ash (car cell) -8) 4095)) 0) ""))))
                ;; Something that TeX added, like the number of a section, is
                ;; from nowhere, but a logo is from its command.
                (while (< i k)
                  (when added (let ((c (car (aref cells i)))) (setcar c (logand (car c) 1048575))))
                  (setq i (1+ i)))
              ;; Perhaps a symbol.
              (while (and (not found) (setq p (string-match "\\\\\\([a-zA-Z]+\\|.\\)" text p)) (< p e))
                (if (member (match-string 1 text) texit--no-symbol) (setq p (match-end 0)) (setq found p)))
              (cond ((and found (texit--skip-commands text cur found))
                     (setcar cell (+ (logand (car cell) 1048575) (ash found 20))) (setq cur (match-end 0)))
                    ;; The bullet of an item is not its first character.
                    ((and (< (1+ i) j) (string-match-p "[[:alnum:]]" (substring text s (1+ s)))) (setcar cell (logand (car cell) 1048575))))
              (setq i (1+ i)))))))))

(defun texit--common-suffix (a b min)
  "Length of the common suffix of strings A and B, leaving MIN characters of each."
  (let* ((la (length a)) (lb (length b)) (n (- (min la lb) min)) (i 0))
    (while (and (< i n) (eq (aref a (- la i 1)) (aref b (- lb i 1)))) (setq i (1+ i)))
    i))

(defun texit--session-edit (s text)
  "Note that the text of S is now TEXT; go back to before the change."
  (let* ((old (texit-session-text s)) (cmp (if old (compare-strings old nil nil text nil nil) 1)))
    (unless (eq cmp t)
      (let* ((a (1- (abs cmp))) (suf (if old (texit--common-suffix old text a) 0))
             (eend (- (length (or old "")) suf)) (d (- (length text) (length (or old ""))))
             (pre (cond ((> (texit-session-base-pos s) 0) (texit-session-base-pos s)) ((texit-session-preamble s) nil) (old (texit--preamble-end old)))))
        (setf (texit-session-text s) text (texit-session-src s) (vconcat text))
        (if (or (null old) (and pre (or (<= a pre) (not (eql pre (texit--preamble-end text)))))) (texit--session-start s)
          (while (let ((c (car (texit-session-done s)))) (and c (or (> (texit-chunk-end c) a) (texit-chunk-final c)
                                                                             ;; It may have stopped only because there was no more.
                                                                             (= (texit-chunk-end c) (length old))
                                                                             ;; The name of a command may go on after its end.
                                                                             (and (= (texit-chunk-end c) a) (> a 0) (not (eq (aref text (1- a)) ?\n))))))
            (let ((c (texit--session-undo s)))
              (if (texit-session-synced s) (push c (texit-session-rest s))
                ;; An interrupted update: the older history is of no use.
                (setf (texit-session-rest s) nil))))
          (dolist (c (texit-session-rest s))
            (when (< (texit-chunk-beg c) eend)
              (setf (texit-chunk-valid c) nil))
            (if (< (texit-chunk-end c) eend) (setf (texit-chunk-end c) -1)
              (cl-incf (texit-chunk-end c) d))
            (cl-incf (texit-chunk-beg c) d)
            (cl-incf (texit-chunk-shift c) d)))))))

;;;; Preambles

(defvar texit--preambles nil "Alist from (PREAMBLE . DIRECTORY) to state, most recent first.")

(defun texit--preamble-end (text)
  "Position in TEXT of \\begin{document}, or nil."
  (and (string-match "^\\(?:[^%\n]\\|\\\\%\\)*?\\(\\\\begin[ \t]*{document}\\)" text)
       (match-beginning 1)))

(defun texit--session-start (s)
  "Set session S to the start of its text, or after the preamble if that is known."
  (texit--load-kernel)
  (let* ((text (texit-session-text s)) (pre (texit-session-preamble s)) (end (if pre nil (texit--preamble-end text)))
         (key (and end (> end 0) (cons (substring text 0 end) (texit-session-dir s))))
         (state (and key (texit--find-preamble key))))
    (setf (texit-session-done s) nil (texit-session-rest s) nil (texit-session-synced s) t)
    (texit--session-reset s (or state (and pre (texit--body-state pre (texit-session-dir s))) texit--kernel))
    (setf (texit-session-base-pos s) (if state end 0))
    (setq texit--eqtb (texit-session-eqtb s) texit--level (texit-session-level s) texit--stamp (texit-session-stamp s)
          texit--pdf-objs (texit-session-objs s) texit--pdf-nobjs (texit-session-nobjs s)
          texit--vfiles (texit-session-vfiles s) texit--hyph-exceptions (texit-session-hyph s))
    (texit--ensure-eqtb)))

(defun texit--body-state (preamble dir)
  "The state inside a document with PREAMBLE, for a file in DIR."
  (let* ((key (cons (concat preamble "\0body") dir)))
    (or (texit--find-preamble key)
        (let ((s (texit--make-session :dir dir :jobname "texit" :text "" :base-pos 0)))
          (setf (texit-session-text s) (concat preamble "\n\\begin{document}")
                (texit-session-src s) (vconcat (texit-session-text s)))
          (let ((t0 (float-time)) state)
            (texit--load-kernel)
            (texit--session-reset s texit--kernel)
            (texit--with-session s
              (let (c)
                (while (not (texit-chunk-final (setq c (texit--run-chunk s (length (texit-session-src s))))))
                  (push c (texit-session-done s)))
                (setf (texit-session-doc s) (append (texit-chunk-errors c) (cl-mapcan (lambda (c) (copy-sequence (texit-chunk-errors c))) (texit-session-done s)))))
              (setq state (texit--save-state))
              (setf (texit-state-nodes state) (cl-remove-if-not (lambda (n) (and (vectorp n) (eq (aref n 0) 8) (eq (aref n 1) 'page))) (texit--chunks-nodes (reverse (texit-session-done s))))))
            (texit--keep-preamble key state (- (float-time) t0) (texit-session-doc s))
            state)))))

(defvar texit--preamble-errors (make-hash-table :test #'equal) "Errors found in preambles, by key.")

(defun texit--keep-preamble (key state time errors)
  "Remember STATE for KEY; it took TIME seconds to make and had ERRORS."
  (setq texit--preambles (take 24 (cons (cons key state) (cl-remove key texit--preambles :key #'car :test #'equal))))
  (puthash key errors texit--preamble-errors)
  (when (and texit-cache-directory (> time 0.25) (null errors))
    (condition-case e (texit--write-preamble key state)
      (error (message "texit: could not save a preamble: %s" (error-message-string e))))))

(defun texit--find-preamble (key)
  (let ((e (assoc key texit--preambles)))
    (if e (progn (setq texit--preambles (cons e (delq e texit--preambles))) (cdr e))
      (let ((st (and texit-cache-directory (condition-case nil (texit--read-preamble key) (error nil)))))
        (when st (push (cons key st) texit--preambles))
        st))))

(defun texit--library-stamp ()
  "A string that changes when texit itself does."
  (format "%s %s" emacs-version
          ;; Package managers may install links: the time of the file counts.
          (mapcar (lambda (f) (time-convert (file-attribute-modification-time (file-attributes (file-truename f))) 'integer))
                  (append (mapcar (lambda (f) (expand-file-name f texit-directory))
                                  '("tex/texit-kernel.tex" "tex/texit-classes.tex" "tex/texit-packages.tex"))
                          (directory-files texit-lisp-directory t "\\`texit.*\\.el\\'")))))

(defun texit--preamble-file (key)
  (expand-file-name (concat (secure-hash 'sha1 (format "%s\0%s\0%s" (car key) (cdr key) (texit--library-stamp))) ".state") texit-cache-directory))

(defun texit--write-preamble (key state)
  "Save STATE for KEY on disk, as differences to the kernel."
  (let* ((eq (texit-state-eqtb state)) (k (texit-state-eqtb texit--kernel)) (nk (length k)) idx vals
         (print-circle nil) (print-length nil) (print-level nil) (print-escape-newlines t)
         (coding-system-for-write 'utf-8-emacs-unix))
    (dotimes (i (min (length eq) texit--cs-next))
      (let ((v (aref eq i))) (unless (equal v (and (< i nk) (aref k i))) (push i idx) (push v vals))))
    (make-directory texit-cache-directory t)
    (with-temp-file (texit--preamble-file key)
      (prin1 (list 'texit-state 2
                   (cl-loop for i from (texit$ CSBASE) below texit--cs-next collect (aref texit--cs-names i))
                   (cl-loop for i below texit--nfonts collect (let ((f (aref texit--fonts i))) (and f (cons (aref f 0) (aref f 1)))))
                   idx (vconcat vals) (take (1+ (texit-state-nobjs state)) (append (texit-state-objs state) nil)) (texit-state-nobjs state)
                   (texit-state-vfiles state) (texit-state-hyph state) (texit-state-nodes state)
                   (mapcar (lambda (f) (cons f (file-attribute-modification-time (file-attributes f))))
                           (cl-remove-if-not #'file-exists-p (texit-state-files state))))
             (current-buffer)))
    ;; Do not let the directory grow without bound.
    (let ((fs (sort (directory-files-and-attributes texit-cache-directory t "\\.state\\'")
                    (lambda (a b) (time-less-p (file-attribute-modification-time (cdr b)) (file-attribute-modification-time (cdr a)))))))
      (dolist (f (nthcdr 40 fs)) (delete-file (car f))))))

(defun texit--read-preamble (key)
  "Read back what `texit--write-preamble' saved for KEY."
  (let ((file (texit--preamble-file key)))
    (when (file-readable-p file)
      (let* ((gc-cons-threshold (* 512 1024 1024))
             (d (with-temp-buffer
                  (let ((coding-system-for-read 'utf-8-emacs-unix)) (insert-file-contents file))
                  (goto-char (point-min)) (read (current-buffer)))))
        (cl-destructuring-bind (_ version names fonts idx vals objs nobjs vfiles hyph nodes files) d
          (when (and (eq version 2) (cl-every (lambda (f) (equal (cdr f) (file-attribute-modification-time (file-attributes (car f))))) files))
            (let* ((n (length names)) (map (make-vector n 0)) (same t) (i 0)
                   (fmap (vconcat (mapcar (lambda (f) (if f (texit--load-font (car f) (cdr f)) 0)) fonts)))
                   (fsame (cl-loop for x across fmap for j from 0 always (eq x j)))
                   eqtb)
              (dolist (nm names)
                (let ((j (if nm (texit--cs-index nm) (+ i (texit$ CSBASE)))))
                  (aset map i j) (unless (= j (+ i (texit$ CSBASE))) (setq same nil)) (setq i (1+ i))))
              (setq eqtb (make-vector (max (length (texit-state-eqtb texit--kernel)) (+ 4096 texit--cs-next)) nil))
              (let ((k (texit-state-eqtb texit--kernel))) (dotimes (j (length k)) (aset eqtb j (aref k j))))
              (setq i (length vals))
              (dolist (ix idx)
                (setq i (1- i))
                (let ((v (aref vals (- (length vals) i 1))))
                  (unless same (setq v (texit--map-value ix v map)))
                  (unless fsame (setq v (texit--map-fonts ix v fmap)))
                  (aset eqtb (if (< ix (texit$ CSBASE)) ix (aref map (- ix (texit$ CSBASE)))) v)))
              (texit--make-state :eqtb eqtb :objs (vconcat objs (make-vector 64 nil)) :nobjs nobjs :vfiles vfiles :hyph hyph
                                 :nodes (if same nodes (mapcar (lambda (n) (vector 8 'page (texit--map-value (texit$ TOKSPAR) (aref n 2) map))) nodes))
                                 :files (mapcar #'car files)))))))))

(defun texit--map-value (ix v map)
  "Renumber the control sequences in value V of slot IX by MAP."
  (let ((base (texit$ CSBASE)) (cs (texit$ CS)) (nox (texit$ NOX)))
    (cl-labels ((tok (x) (cond ((not (integerp x)) (tree x))
                               ((>= x nox) (+ nox (tok (- x nox))))
                               ((>= x (+ cs base)) (+ cs (aref map (- x cs base)))) (t x)))
                (tree (x) (cond ((consp x) (cons (tok (car x)) (tok (cdr x)))) ((integerp x) (tok x)) ((stringp x) x) ((vectorp x) x) (t x)))
                (lst (l) (if (cl-some (lambda (x) (and (integerp x) (>= x (+ cs base)))) l) (mapcar #'tok l) l)))
      (cond ((or (>= ix base) (and (>= ix (texit$ ACTIVE)) (< ix base)))
             (if (vectorp v) (vector (aref v 0) (mapcar (lambda (s) (if (consp s) (lst s) s)) (aref v 1)) (aref v 2) (mapcar (lambda (s) (if (consp s) (lst s) s)) (aref v 3)))
               v))
            ((and (>= ix (texit$ TOKSPAR)) (< ix (texit$ BOX))) (lst v))
            ((and (>= ix (texit$ USERSLOT)) (< ix (texit$ ACTIVE))) (tree v))
            (t v)))))

(defun texit--map-fonts (ix v fmap)
  "Renumber the fonts in value V of slot IX by FMAP."
  (cl-labels ((nodes (l) (mapcar (lambda (n) (cond ((integerp n) (let ((f (logand (ash n -8) 4095))) (+ n (* 256 (- (aref fmap f) f)))))
                                                   ((and (vectorp n) (memq (aref n 0) '(0 1))) (box n)) (t n))) l))
              (box (b) (let ((c (copy-sequence b))) (aset c 5 (nodes (aref c 5))) c)))
    (cond ((and (integerp v) (or (= ix (texit$ CURFONT)) (and (>= ix (texit$ FAM)) (< ix (+ 48 (texit$ FAM)))))) (aref fmap v))
          ((and (integerp v) (or (>= ix (texit$ CSBASE)) (>= ix (texit$ ACTIVE))) (= (ash v -26) 10)) (+ (ash 10 26) (aref fmap (texit--val v))))
          ((and (>= ix (texit$ BOX)) (< ix (texit$ CATCODE)) (vectorp v)) (box v))
          (t v))))

;;;; Updating

(defun texit--use-value (u)
  "Current value of what the recorded use U looked up."
  (pcase (car u)
    ('toc (texit--toc-value (nth 1 u)))
    ('cites texit--citations)
    ('float (texit--float-here (nth 1 u)))
    (n (let ((e (gethash n texit--labels))) (if e (nth (nth 1 u) e) 'undefined)))))

(defun texit--toc-value (file)
  (cl-loop for e in texit--toc when (equal (car e) file) collect (copy-sequence e)))

(defun texit--session-collect (s)
  "Gather labels, contents and citations of the chunks of S.
Return the chunks in order."
  (let ((chunks (reverse (texit-session-done s))) (labels (make-hash-table :test #'equal)) toc cites)
    (dolist (c chunks)
      (dolist (l (texit-chunk-labels c)) (puthash (car l) (cdr l) labels))
      (dolist (e (texit-chunk-toc c)) (push e toc))
      (dolist (k (reverse (texit-chunk-cites c))) (cl-pushnew k cites :test #'equal)))
    (setq texit--labels labels texit--toc (nreverse toc) texit--citations cites)
    ;; The names of the entries depend only on their order, so that a table of
    ;; contents changes only when a heading does.
    (let ((i 0)) (dolist (e texit--toc) (setf (nth 4 e) (format "#toc:%d" (setq i (1+ i))))))
    (setf (texit-session-labels s) labels (texit-session-toc s) texit--toc (texit-session-cites s) cites)
    chunks))

(defun texit--chunks-nodes (chunks)
  "The vertical list made of CHUNKS."
  (if (cl-every (lambda (c) (= 0 (texit-chunk-drop c))) chunks)
      (apply #'append (append (mapcar #'texit-chunk-nodes chunks) '(nil)))
    (let (r)
      (dolist (c chunks) (setq r (append (reverse (texit-chunk-nodes c)) (nthcdr (texit-chunk-drop c) r))))
      (nreverse r))))

(defun texit--session-stale (s)
  "Mark the chunks of S whose references have changed; return non-nil if any."
  (let (r)
    (dolist (c (texit-session-done s))
      (when (cl-some (lambda (u) (not (equal (nth 2 u) (texit--use-value u)))) (texit-chunk-uses c))
        (setf (texit-chunk-valid c) nil) (setq r c)))
    ;; Go back to before the first of them.
    (when r
      (let (c) (while (progn (setq c (texit--session-undo s)) (push c (texit-session-rest s)) (not (eq c r))))))
    r))

(defun texit-session-create (&optional file preamble)
  "Make a session for FILE.
With PREAMBLE, a string, the texts given to it are only the body of a document."
  (texit--make-session :file file :dir (if file (file-name-directory (expand-file-name file)) default-directory)
                       :jobname (if file (file-name-base file) "texit") :preamble preamble :base-pos 0))

(defun texit--doc-owners (doc)
  "Table from the nodes in the main vertical list of DOC to their chunks."
  (or (texit-doc-owners doc)
      (let ((h (make-hash-table :test #'eq)))
        (dolist (c (texit-doc-chunks doc))
          (dolist (n (texit-chunk-nodes c))
            (when (vectorp n)
              (puthash n c h)
              (pcase (aref n 0)
                (3 (dolist (m (aref n 3)) (when (vectorp m) (puthash m c h))))
                (8 (when (eq (aref n 1) 'float) (puthash (aref n 4) c h)))))))
        (setf (texit-doc-owners doc) h))))

(defun texit-doc-settle (doc n)
  "Bring the source positions on page N of DOC up to date.
Return the chunks that the page is made of."
  (let ((h (texit--doc-owners doc)) (text (texit-session-text (texit-doc-session doc))) r)
    (cl-labels ((walk (l depth)
                  (dolist (m l)
                    (when (vectorp m)
                      (let ((c (gethash m h)))
                        (cond (c (unless (memq c r) (push c r) (texit--chunk-settle c) (texit--chunk-refine c text)))
                              ((and (<= (aref m 0) 1) (< depth 7)) (walk (aref m 5) (1+ depth)))))))))
      (let ((b (nth 1 (nth n (texit-doc-pages doc))))) (when b (walk (aref b 5) 0))))
    r))

(defun texit--keep-pages (labels toc)
  "Give entries without a page number the one they had in LABELS or TOC."
  (maphash (lambda (k e) (let ((o (gethash k labels)))
                           (when o
                             (if (string-prefix-p "@float:" k) (unless (car e) (setcar e (car o)))
                               (unless (nth 1 e) (setf (nth 1 e) (nth 1 o)))))))
           texit--labels)
  (dolist (e texit--toc)
    (unless (nth 3 e)
      (let ((o (cl-find-if (lambda (o) (and (nth 3 o) (equal (take 3 o) (take 3 e)))) toc)))
        (when o (setf (nth 3 e) (nth 3 o)))))))

(defun texit--session-start-once (s text)
  "Prepare session S for TEXT if it is new."
  (unless (texit-session-eqtb s)
    (setf (texit-session-text s) text (texit-session-src s) (vconcat text))
    (let (texit--eqtb texit--level texit--stamp (texit--pdf-objs texit--pdf-objs) (texit--pdf-nobjs texit--pdf-nobjs) (texit--vfiles texit--vfiles) (texit--hyph-exceptions texit--hyph-exceptions)
                      (texit--input-dir (texit-session-dir s)))
      (texit--session-start s))))

(defun texit-session-galley (s text)
  "Typeset TEXT in session S without making pages; return its chunks in order.
Page numbers in references are those of the last `texit-session-update'."
  (texit--session-start-once s text)
  (texit--with-session s
    (texit--session-edit s text)
    (let ((pass 0) (labels (or (texit-session-labels s) (make-hash-table :test #'equal))) (toc (texit-session-toc s)) chunks)
      (while (progn (setq pass (1+ pass))
                    (texit--session-typeset s)
                    (setq chunks (texit--session-collect s))
                    (texit--keep-pages labels toc)
                    (and (< pass 3) (texit--session-stale s))))
      ;; Leave no chunks undone when out of passes.
      chunks)))

(cl-defun texit-session-update (s text &key (passes 4) positions)
  "Typeset TEXT in session S, using what is still right of the text before.
Return a `texit-doc'.  References are settled in at most PASSES rounds.
POSITIONS non-nil brings all source positions in the nodes up to date;
otherwise use `texit-doc-settle' for the pages where they matter.
It is safe to quit or throw out of this function; the next call goes on
from where it was."
  (texit--session-start-once s text)
  (texit--with-session s
    (texit--session-edit s text)
    (let ((pass 0) chunks pages nodes)
      (while (progn
               (setq pass (1+ pass))
               (texit--session-typeset s)
               (setq chunks (texit--session-collect s))
               (setq nodes (append (texit-state-nodes (texit-session-base s)) (texit--chunks-nodes chunks)))
               (when positions (mapc #'texit--chunk-settle chunks))
               (texit--reset-run) (texit--reset-lists)
               (texit--new-epoch)
               (let ((ok nil) (texit--track nil))
                 (unwind-protect
                     (let ((ab (catch 'texit-abort (texit--guarded (lambda () (texit--build-pages nodes))) nil)))
                       (setq ok t pages (reverse texit--pages))
                       (setf (texit-session-doc s)
                             (make-texit-doc :pages pages :nodes nodes :width (texit--dimcs "paperwidth") :height (texit--dimcs "paperheight")
                                             :session s :chunks chunks :labels texit--labels :toc texit--toc
                                             :errors (append (and ab (list (list (format "Page building: %s" ab) 0 nil 0))) (reverse texit--errors)))))
                   (texit--undo-journal texit--journal) (texit--new-epoch)
                   (ignore ok)))
               (and (< pass passes) (texit--session-stale s))))
      (let ((doc (texit-session-doc s)) (perr (gethash (let ((p (texit-session-preamble s)) (e (texit-session-base-pos s))) (cons (if p (concat p "\0body") (substring text 0 e)) (texit-session-dir s))) texit--preamble-errors)))
        (setf (texit-doc-errors doc)
              (append perr
                      (cl-loop for c in chunks append
                               (append (mapcar (lambda (e) (if (numberp (nth 1 e)) (cons (car e) (cons (+ (texit-chunk-shift c) (nth 1 e)) (cddr e))) e)) (texit-chunk-errors c))
                                       (cl-loop for u in (texit-chunk-uses c)
                                                when (and (stringp (car u)) (not (gethash (car u) texit--labels)))
                                                collect (list (format "Reference `%s' undefined" (string-remove-prefix "bib@" (car u))) (+ (texit-chunk-shift c) (nth 3 u)) nil 0))))
                      (texit-doc-errors doc)))
        doc))))

(defun texit--session-typeset (s)
  "Typeset what is missing of session S."
  (let* ((len (length (texit-session-src s)))
         (pre (and (not (texit-session-preamble s)) (= 0 (texit-session-base-pos s)) (texit--preamble-end (texit-session-text s))))
         (t0 (float-time)))
    ;; The preamble is run by itself so that its state can be kept.
    (when (and pre (> pre 0))
      (while (and (not (and (texit-session-synced s) (texit--session-reusable s)))
                  (< (let ((c (car (texit-session-done s)))) (if c (texit-chunk-end c) 0)) pre)
                  (texit--session-step s pre))
        (let ((c (car (texit-session-done s))))
          (when (and (>= (texit-chunk-end c) pre) (null (texit-chunk-final c)))
            (let ((st (texit--save-state)) (key (cons (substring (texit-session-text s) 0 pre) (texit-session-dir s))))
              (setf (texit-state-files st) (cl-remove-if-not (lambda (f) (string-prefix-p (texit-session-dir s) f)) texit--files-read))
              (when (and (null (cdr (texit-session-done s)))
                         (cl-every (lambda (n) (and (vectorp n) (eq (aref n 0) 8) (eq (aref n 1) 'page))) (texit-chunk-nodes c))
                         (null (texit-chunk-uses c)) (null (texit-chunk-labels c)))
                (setf (texit-state-nodes st) (texit-chunk-nodes c))
                (texit--keep-preamble key st (- (float-time) t0) (texit-chunk-errors c))))))))
    (while (texit--session-step s len))
    ;; At the end there is nothing left to differ from.
    (unless (texit-session-rest s)
      (setf (texit-session-synced s) t (texit-session-old s) nil (texit-session-new s) nil))))

(defun texit--extent (points m &optional pad)
  "Extent (LEFT TOP RIGHT BOTTOM) of POINTS, a list (X Y X Y ...), under matrix M.
PAD is half the width of the pen that is drawn along them."
  (let* ((pad (or pad 0.0)) (px pad) (py pad) l tp r b)
    (when m (setq px (* pad (sqrt (+ (expt (aref m 0) 2) (expt (aref m 2) 2)))) py (* pad (sqrt (+ (expt (aref m 1) 2) (expt (aref m 3) 2))))))
    (while points
      (let* ((x0 (pop points)) (y0 (pop points))
             (x (if m (+ (* (aref m 0) x0) (* (aref m 2) y0) (aref m 4)) x0)) (y (if m (+ (* (aref m 1) x0) (* (aref m 3) y0) (aref m 5)) y0)))
        (setq l (if l (min l x) x) r (if r (max r x) x) tp (if tp (min tp y) y) b (if b (max b y) y))))
    (and l (list (- l px) (- tp py) (+ r px) (+ b py)))))

(defun texit--path-points (path)
  "The points of PATH as a list (X Y X Y ...), control points included."
  (cl-loop for e in path nconc (cdr (append e nil))))

(defun texit--extent-within (a b)
  "What extents A and B have in common, or nil."
  (when (and a b)
    (let ((l (max (nth 0 a) (nth 0 b))) (tp (max (nth 1 a) (nth 1 b))) (r (min (nth 2 a) (nth 2 b))) (bt (min (nth 3 a) (nth 3 b))))
      (and (<= l r) (<= tp bt) (list l tp r bt)))))

(defun texit--box-ink (box)
  "Extent (LEFT TOP RIGHT BOTTOM) in sp of what is visible in BOX."
  (let ((l nil) (tp nil) (r nil) (b nil) (clips (make-hash-table :test 'eq)))
    (cl-labels
        ((add (x0 y0 x1 y1) (setq l (if l (min l x0) x0) tp (if tp (min tp y0) y0) r (if r (max r x1) x1) b (if b (max b y1) y1)))
         ;; Extent of the list C of clip paths; lists share their tails.
         (clip (c)
           (or (gethash c clips)
               (puthash c (let ((e (or (texit--extent (texit--path-points (nth 0 (car c))) (nth 1 (car c))) 'empty)))
                            (if (cdr c) (let ((o (clip (cdr c)))) (or (and (consp e) (consp o) (texit--extent-within e o)) 'empty)) e))
                        clips)))
         ;; E is in points.
         (add-pt (gs e)
           (when (aref gs 10) (let ((c (clip (aref gs 10)))) (setq e (and (consp c) (texit--extent-within e c)))))
           (when e (add (floor (* 65536 (nth 0 e))) (floor (* 65536 (nth 1 e))) (ceiling (* 65536 (nth 2 e))) (ceiling (* 65536 (nth 3 e))))))
         ;; The arguments are in sp.
         (rect (gs x0 y0 x1 y1)
           (if (not (or (aref gs 0) (aref gs 10))) (add x0 y0 x1 y1)
             (let ((x0 (/ x0 65536.0)) (y0 (/ y0 65536.0)) (x1 (/ x1 65536.0)) (y1 (/ y1 65536.0)))
               (add-pt gs (texit--extent (list x0 y0 x1 y0 x1 y1 x0 y1) (aref gs 0)))))))
      (dolist (op (texit--box-ops box))
        (let ((gs (aref op 1)))
          (pcase (aref op 0)
            ('char (let* ((n (aref op 4)) (f (aref texit--fonts (logand (ash n -8) 4095))) (c (logand n 255)) (x (aref op 2)) (y (aref op 3)))
                     (rect gs x (- y (or (aref (aref f 3) c) 0)) (+ x (or (aref (aref f 2) c) 0)) (+ y (or (aref (aref f 4) c) 0)))))
            ((or 'rule 'image) (rect gs (aref op 2) (aref op 3) (+ (aref op 2) (aref op 4)) (+ (aref op 3) (aref op 5))))
            ('path (add-pt gs (texit--extent (texit--path-points (aref op 2)) (aref gs 0) (and (aref op 4) (* 0.5 (aref gs 3))))))
            ('shade
             ;; A shading fills the clip path; without one take its own size.
             (if (aref gs 10) (let ((c (clip (aref gs 10)))) (when (consp c) (add-pt gs c)))
               (let* ((c (aref op 3)) (k texit--bp) (ox (aref op 5)) (oy (aref op 6)))
                 (add-pt gs (texit--extent
                             (if (= (aref op 2) 2) (list (+ ox (* k (nth 0 c))) (- oy (* k (nth 1 c))) (+ ox (* k (nth 2 c))) (- oy (* k (nth 3 c))))
                               (let ((x (+ ox (* k (nth 3 c)))) (y (- oy (* k (nth 4 c)))) (q (* k (nth 5 c)))) (list (- x q) (- y q) (+ x q) (- y q) (+ x q) (+ y q) (- x q) (+ y q))))
                             (aref gs 0))))))))))
    (and l (list l tp r b))))

(provide 'texit-session)
;;; texit-session.el ends here
