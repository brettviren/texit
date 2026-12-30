;;; texit-core.el --- TeX state, tokens, scanning and expansion -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The "eyes, mouth and gullet" of a TeX engine written in Emacs Lisp.
;;
;; Data representation (chosen for speed):
;;
;; - A token is a fixnum.  Character tokens are CATCODE<<21 | CHAR.  Control
;;   sequence tokens (and active characters) are 2^26 + INDEX where INDEX is a
;;   slot of the state vector `texit--eqtb'.
;; - All state that obeys TeX grouping lives in the one vector `texit--eqtb'.
;; - The meaning of a control sequence is nil (undefined), a vector (macro), or
;;   a fixnum KIND<<26 | VALUE, KIND 0 being an implicit character token.
;; - The unread expansion is the single list `texit--toks'.  Expanding a macro
;;   conses its replacement on the front; when the list is empty tokens come
;;   from the source text.
;; - Every state write is journalled relative to the last checkpoint, so state
;;   can be rolled back cheaply.  Incremental typesetting relies on this.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;;;; Compile time constants

(eval-and-compile
  (defmacro texit$ (name)
    "Expand to the integer constant NAME."
    (or (get name 'texit-const) (error "Unknown texit constant %s" name)))

  (defmacro texit-defconsts (&rest pairs)
    "Define compile-time integer constants from PAIRS of NAME VALUE."
    (let (forms)
      (while pairs
        (let ((n (pop pairs)) (v (eval (pop pairs) t)))
          (put n 'texit-const v)
          (push `(put ',n 'texit-const ,v) forms)))
      `(eval-and-compile ,@forms))))

(texit-defconsts
 ;; Token and meaning encoding.
 CS (ash 1 26) CAT (ash 1 21) CHMASK (1- (ash 1 21)) VMASK (1- (ash 1 26))
 NOX (ash 1 40)
 ;; Kinds of meanings (KIND << 26).
 K-XPRIM (ash 1 26) K-PRIM (ash 2 26) K-CHARDEF (ash 3 26)
 K-MATHCHAR (ash 4 26) K-INT (ash 5 26) K-DIM (ash 6 26) K-GLUE (ash 7 26)
 K-MU (ash 8 26) K-TOKS (ash 9 26) K-FONT (ash 10 26) K-END (ash 11 26)
 ;; Regions of eqtb.
 INTPAR 0 COUNT 128 DIMPAR 4224 DIMEN 4352 GLUEPAR 8448 SKIP 8512
 MUPAR 12608 MUSKIP 12616 TOKSPAR 16712 TOKS 16728 BOX 20824
 CATCODE 24920 LCCODE 25176 UCCODE 25432 SFCODE 25688 MATHCODE 25944
 DELCODE 26200 FAM 26456 CURFONT 26504 PARSHAPE 26505 ILPEN 26506
 CLPEN 26507 WPEN 26508 DWPEN 26509 INMATHML 26510 USERSLOT 26520
 ACTIVE 26568 CSBASE 27000
 NREG 4096
 ;; Modes.
 VMODE 1 HMODE 2 MMODE 3
 ;; Glue orders are 0..3.
 INFBAD 10000 EJECT -10000 MAXDIMEN 1073741823 RUNNING -1073741824
 ;; Node types.
 N-HLIST 0 N-VLIST 1 N-RULE 2 N-INS 3 N-MARK 4 N-ADJUST 5 N-DISC 7
 N-WHATSIT 8 N-MATH 9 N-GLUE 10 N-KERN 11 N-PENALTY 12 N-UNSET 13
 N-STYLE 14 N-CHOICE 15 N-NOAD 16 N-FRAC 17)

(defmacro texit--tok (cat ch)
  "Character token of catcode CAT and character CH."
  (if (and (integerp cat) (integerp ch))
      (+ (* cat (texit$ CAT)) ch)
    `(+ ,(if (integerp cat) (* cat (get 'CAT 'texit-const))
           `(* ,cat (texit$ CAT)))
        ,ch)))

(defmacro texit--kind (m) `(ash ,m -26))
(defmacro texit--val (m) `(logand ,m (texit$ VMASK)))

(defgroup texit nil
  "Render LaTeX without a TeX installation."
  :group 'tex)

(define-error 'texit-error "TeXit error")

;;;; State

(defvar texit--eqtb nil "The TeX state vector.")
(defvar texit--level nil "Group level at which each eqtb slot was last set.")
(defvar texit--stamp nil "Journal epoch at which each eqtb slot was last set.")
(defvar texit--epoch 0)
(defvar texit--epoch-counter 0)
(defvar texit--journal nil "List of (INDEX . OLD) since the last checkpoint.")
(defvar texit--cur-level 0)
(defvar texit--save-stack nil)

(defvar texit--cs-table (make-hash-table :test #'equal :size 8000)
  "Map from control sequence name to eqtb index, shared by all states.")
(defvar texit--cs-names (make-vector 60000 nil)
  "Names of control sequences by eqtb index.")
(defvar texit--cs-next (texit$ CSBASE))
(defvar texit--cs-single (make-vector 256 nil)
  "Tokens of single character control sequences.")

(defvar texit--toks nil "Pending tokens.")
(defvar texit--src [] "Characters of the current source.")
(defvar texit--pos 0)
(defvar texit--len 0)
(defvar texit--rstate 0 "Reader state: 0 new line, 1 mid line, 2 skip blanks.")
(defvar texit--src-main t "Non-nil when reading the main source.")
(defvar texit--src-beg 0 "Main source position of the material being typeset.")
(defvar texit--src-name nil)
(defvar texit--input-stack nil)
(defvar texit--src-on-end nil "Tokens to insert when the current source ends.")
(defvar texit--track nil "Hash table of macro call extents, or nil.")

(defvar texit--cond-stack nil "List of conditional limits: `fi', `else', `or'.")
(defvar texit--global nil "Non-nil when a \\global prefix is active.")
(defvar texit--pflags 0 "Prefix flags: 1 long, 2 outer, 4 protected.")
(defvar texit--afterassign nil)
(defvar texit--m 0 "Meaning of the token most recently returned by get-x.")
(defvar texit--errors nil)
(defvar texit--nerrors 0)
(defvar texit--steps 0)
(defcustom texit-time-limit 20
  "Seconds after which a paragraph that does not end is given up."
  :type 'number :group 'texit)
(defvar texit-max-steps 200000000
  "Macro expansions allowed in one run before giving up.")
(defvar texit--messages nil)
(defvar texit--mode (texit$ VMODE))
(defvar texit--inner nil "Non-nil in restricted horizontal, internal vertical, or inline math.")
(defvar texit--list nil "Current list of nodes, most recent first.")
(defvar texit--vfiles (make-hash-table :test #'equal) "Virtual output files.")
(defvar texit--in-csname 0)
(defvar texit--jobname "texit" "Value of \\jobname.")
(defvar texit--fonts (make-vector 256 nil) "All loaded fonts.")
(defvar texit--nfonts 0)
(defvar texit--streams-in (make-vector 32 nil))
(defvar texit--input-dir nil "Directory of the document, for \\input.")

;;;; Primitive tables

(defvar texit--xprims (make-vector 512 nil) "Expandable primitives.")
(defvar texit--xprim-cond (make-vector 512 nil)
  "Role of an expandable primitive in conditionals: if, else, or, fi.")
(defvar texit--nxprims 0)
(defvar texit--prims (make-vector 2048 nil) "Unexpandable primitives.")
(defvar texit--prim-get (make-vector 2048 nil)
  "Getters for primitives that are internal quantities.")
(defvar texit--nprims 0)
(defvar texit--xprim-names (make-vector 512 nil))
(defvar texit--prim-names (make-vector 2048 nil))
(defvar texit--initial nil "Alist of (INDEX . MEANING) that every state starts with.")
(defvar texit--prim-ids (make-hash-table :test #'equal)
  "Primitive name to meaning.")

(defun texit--grow (vec n)
  "Return VEC grown to hold at least N elements."
  (if (< n (length vec)) vec
    (vconcat vec (make-vector (- (max (* 2 (length vec)) (1+ n)) (length vec)) nil))))

(defun texit--cs-index (name)
  "Return the eqtb index for control sequence NAME, creating it if needed."
  (or (gethash name texit--cs-table)
      (let ((i texit--cs-next))
        (setq texit--cs-next (1+ i))
        (setq texit--cs-names (texit--grow texit--cs-names i))
        (aset texit--cs-names i name)
        (texit--ensure-eqtb)
        (puthash name i texit--cs-table)
        i)))

(defun texit--ensure-eqtb ()
  (when (and texit--eqtb (>= texit--cs-next (length texit--eqtb)))
    (let ((n (* 2 texit--cs-next)) (old (length texit--eqtb)))
      (setq texit--eqtb (vconcat texit--eqtb (make-vector (- n old) nil))
            texit--level (vconcat texit--level (make-vector (- n old) 0))
            texit--stamp (vconcat texit--stamp (make-vector (- n old) -1))))))

(defsubst texit--cs (name)
  "Return the token of control sequence NAME."
  (+ (texit$ CS) (texit--cs-index name)))

(eval-and-compile
  (defconst texit--reserved
    '("par" "relax" "" "endcsname" "inaccessible" "cr" "texit@endrun" "texit@endv"
      "right" "protect" "texit@undefined" "lbrace" "rbrace")
    "Control sequences whose eqtb index is fixed, in order.")
  (defmacro texit--cs* (name)
    "Token of the literal control sequence NAME; cheap for reserved names."
    (let ((p (cl-position name texit--reserved :test #'equal)))
      (if p (+ p (get 'CS 'texit-const) (get 'CSBASE 'texit-const))
        `(texit--cs ,name)))))
(dolist (n texit--reserved) (texit--cs-index n))
(cl-assert (= (texit--cs "relax") (texit--cs* "relax")))

(defun texit--initially (idx val)
  "Arrange for eqtb slot IDX to hold VAL in every new state."
  (let ((c (assq idx texit--initial)))
    (if c (setcdr c val) (push (cons idx val) texit--initial)))
  (when texit--eqtb (aset texit--eqtb idx val)))

(defun texit--add-xprim (name fn &optional role)
  (let* ((old (gethash name texit--prim-ids))
         (id (if old (texit--val old)
               (prog1 texit--nxprims (setq texit--nxprims (1+ texit--nxprims))))))
    (aset texit--xprims id fn)
    (aset texit--xprim-cond id role)
    (aset texit--xprim-names id name)
    (puthash name (+ (texit$ K-XPRIM) id) texit--prim-ids)
    (texit--initially (texit--cs-index name) (+ (texit$ K-XPRIM) id))))

(defun texit--add-prim (name fn &optional getter)
  (let* ((old (gethash name texit--prim-ids))
         (id (if old (texit--val old)
               (prog1 texit--nprims (setq texit--nprims (1+ texit--nprims))))))
    (aset texit--prims id fn)
    (aset texit--prim-get id getter)
    (aset texit--prim-names id name)
    (puthash name (+ (texit$ K-PRIM) id) texit--prim-ids)
    (texit--initially (texit--cs-index name) (+ (texit$ K-PRIM) id))))

(defmacro texit-defx (name args &rest body)
  "Define expandable primitive NAME.
ARGS is a list with one variable, bound to the token."
  (declare (indent 2))
  (let ((fn (intern (concat "texit--x/" name))))
    `(progn (defun ,fn ,args ,@body)
            (texit--add-xprim ,name #',fn))))

(defmacro texit-defif (name args &rest body)
  "Define conditional primitive NAME; BODY returns its truth value."
  (declare (indent 2))
  (let ((fn (intern (concat "texit--x/" name))))
    `(progn (defun ,fn (tok) (ignore tok)
                   (texit--do-if (lambda ,args ,@body)))
            (texit--add-xprim ,name #',fn 'if))))

(defmacro texit-defp (name args &rest body)
  "Define unexpandable primitive NAME.
ARGS is a list with one variable, bound to the token."
  (declare (indent 2))
  (let ((fn (intern (concat "texit--p/" name))))
    `(progn (defun ,fn ,args ,@body)
            (texit--add-prim ,name #',fn))))

(defmacro texit-defq (name type getter &optional setter)
  "Define internal quantity NAME of TYPE (int, dim, glue, mu, toks).
GETTER is an expression for its value.  SETTER, if any, is an expression
executed when the primitive occurs as a command."
  (declare (indent 2))
  (let ((g (intern (concat "texit--q/" name))) (s (intern (concat "texit--p/" name))))
    `(progn (defun ,g () (setq texit--vtype ',type) ,getter)
            (defun ,s (tok) (ignore tok)
                   ,(or setter `(texit--error "You can't use \\%s here" ,name)))
            (texit--add-prim ,name #',s #',g))))

;; These two must come first; their meanings are compile time constants.
(texit--add-prim "relax" #'ignore)
(texit--add-prim "endcsname" (lambda (_) (texit--error "Extra \\endcsname")))
(texit-defconsts RELAX (ash 2 26)
                 ENDCSNAME (1+ (ash 2 26)))

(defvar texit--glue-prims nil "Names of primitives whose value is glue.")
(defvar texit--id-the -1)
(defvar texit--id-unexpanded -1)
(defvar texit--id-noexpand -1)

;;;; Errors

(defun texit--where ()
  "Describe the current input position as (POSITION . NAME)."
  (cons texit--src-beg texit--src-name))

(defun texit--error (fmt &rest args)
  "Record a TeX error described by FMT and ARGS, and carry on."
  (setq texit--nerrors (1+ texit--nerrors))
  (when (> texit--nerrors 200) (throw 'texit-abort 'errors))
  (push (list (apply #'format fmt args) texit--src-beg texit--src-name texit--pos)
        texit--errors)
  nil)

;;;; eqtb access

(defmacro texit--eq (region &optional i)
  "Value of eqtb slot I of REGION."
  (if i `(aref texit--eqtb (+ (texit$ ,region) ,i))
    `(aref texit--eqtb (texit$ ,region))))

(defsubst texit--note (i)
  "Journal slot I before it is changed."
  (unless (eq (aref texit--stamp i) texit--epoch)
    (aset texit--stamp i texit--epoch)
    (push (cons i (aref texit--eqtb i)) texit--journal)))

(defun texit--lset (i v)
  "Assign V to slot I at the current group level."
  (texit--note i)
  (unless (eq (aref texit--level i) texit--cur-level)
    (push (cons i (cons (aref texit--eqtb i) (aref texit--level i)))
          texit--save-stack)
    (aset texit--level i texit--cur-level))
  (aset texit--eqtb i v))

(defun texit--gset (i v)
  "Assign V to slot I globally."
  (texit--note i)
  (aset texit--level i 0)
  (aset texit--eqtb i v))

(defun texit--rawset (i v)
  "Change slot I to V without affecting what grouping will restore."
  (texit--note i)
  (aset texit--eqtb i v))

(defsubst texit--set (i v)
  "Assign V to slot I, honouring a pending \\global."
  (if (or texit--global (/= (aref texit--eqtb 43) 0)) ; 43: \globaldefs
      (texit--gset-or-local i v)
    (texit--lset i v)))

(defun texit--gset-or-local (i v)
  (let ((g (aref texit--eqtb 43)))
    (if (or (> g 0) (and (= g 0) texit--global)) (texit--gset i v)
      (texit--lset i v))))

;; Group markers on the save stack are vectors [TYPE CLOSER POSITION].

(defvar texit--group-type 'bottom)
(defvar texit--group-closer nil)

(defun texit--begin-group (type &optional closer)
  "Open a group of TYPE.  CLOSER is called for its closing brace.
CLOSER must itself call `texit--end-group'."
  (push (vector texit--group-type texit--group-closer texit--src-beg)
        texit--save-stack)
  (setq texit--group-type type
        texit--group-closer closer
        texit--cur-level (1+ texit--cur-level)))

(defun texit--end-group ()
  "Restore the state saved since the matching `texit--begin-group'."
  (let (it after)
    (while (progn (setq it (pop texit--save-stack))
                  (consp it))
      (let ((i (car it)))
        (cond
         ((eq i 'after) (setq after (cons (cdr it) after)))
         ((eq 0 (aref texit--level i)))  ; set globally in the meantime
         (t (texit--note i)
            (aset texit--eqtb i (cadr it))
            (aset texit--level i (cddr it))))))
    (when it
      (setq texit--group-type (aref it 0)
            texit--group-closer (aref it 1)
            texit--cur-level (1- texit--cur-level)))
    (when after
      (setq texit--toks (nconc after texit--toks)))))

;;;; Checkpoints

(defun texit--new-epoch ()
  "Start a new journal epoch."
  (setq texit--epoch-counter (1+ texit--epoch-counter)
        texit--epoch texit--epoch-counter
        texit--journal nil))

(defun texit--undo-journal (journal)
  "Restore the slots recorded in JOURNAL, a list of (INDEX . OLD)."
  (dolist (e journal)
    (aset texit--eqtb (car e) (cdr e))
    (aset texit--level (car e) 0)))

(defun texit--journal-effect (journal)
  "Return the list of (INDEX . NEW) for slots of JOURNAL that differ."
  (let (r)
    (dolist (e journal)
      (let ((new (aref texit--eqtb (car e))))
        (unless (equal new (cdr e))
          (push (cons (car e) new) r))))
    r))

(defun texit--apply-effect (effect)
  "Set the slots listed in EFFECT."
  (dolist (e effect)
    (texit--note (car e))
    (aset texit--eqtb (car e) (cdr e))
    (aset texit--level (car e) 0)))

;;;; Reading tokens from the source

(defun texit--open-source (text &optional name main)
  "Make string TEXT the current source, remembering the old one."
  (push (list texit--src texit--pos texit--len texit--rstate texit--src-main
              texit--src-name texit--toks texit--src-on-end)
        texit--input-stack)
  (setq texit--src (if (vectorp text) text (vconcat text)) texit--pos 0
        texit--len (length texit--src)
        texit--rstate 0 texit--src-main main texit--src-name name
        texit--toks nil texit--src-on-end nil))

(defun texit--close-source ()
  "Return to the source that was current before this one."
  (let ((e (pop texit--input-stack)))
    (setq texit--src (pop e) texit--pos (pop e) texit--len (pop e)
          texit--rstate (pop e) texit--src-main (pop e) texit--src-name (pop e)
          texit--toks (pop e) texit--src-on-end (pop e))))

(defsubst texit--catcode (c)
  (if (< c 256) (texit--eq CATCODE c)
    (if (eq (upcase c) (downcase c)) 12 11)))

(defun texit--hexval (c)
  (cond ((null c) nil) ((and (>= c ?0) (<= c ?9)) (- c ?0))
        ((and (>= c ?a) (<= c ?f)) (- c 87))))

(defun texit--caret-notation (c)
  "Handle ^^ notation; point is after first ^ (character C).
Returns non-nil, with the source rewritten, when the notation applies."
  (let ((p texit--pos))
    (when (and (< (1+ p) texit--len) (eq (aref texit--src p) c)
               (< (aref texit--src (1+ p)) 128)
               (/= (aref texit--src (1+ p)) 10))
      (let* ((a (aref texit--src (1+ p)))
             (b (and (< (+ 2 p) texit--len) (aref texit--src (+ 2 p))))
             (ha (texit--hexval a)) (hb (texit--hexval b))
             (code (if (and ha hb) (+ (* 16 ha) hb)
                     (if (< a 64) (+ a 64) (- a 64))))
             (at (if (and ha hb) (+ p 2) (1+ p))))
        ;; The source vector may be shared with a cache; copy before changing.
        (setq texit--src (copy-sequence texit--src))
        (aset texit--src at code)
        (setq texit--pos at)
        t))))

(defun texit--read-cs ()
  "Read a control sequence; position is after the escape character."
  (if (>= texit--pos texit--len) (texit--cs* "")
    (let* ((src texit--src) (p texit--pos) (c (aref src p)) (cat (texit--catcode c)))
      (cond
       ((= c 10)
        (let ((e (aref texit--eqtb 48)))  ; \endlinechar
          (setq texit--pos (1+ p) texit--rstate 0)
          (if (and (>= e 0) (< e 256)) (texit--cs (char-to-string e))
            (texit--cs* ""))))
       ((= cat 11)
        (let ((q (1+ p)) (len texit--len) (eqtb texit--eqtb))
          (while (and (< q len)
                      (progn (setq c (aref src q))
                             (if (< c 256) (eq 11 (aref eqtb (+ (texit$ CATCODE) c)))
                               (= 11 (texit--catcode c)))))
            (setq q (1+ q)))
          (cond
           ((and (< (+ q 2) len) (eq (texit--catcode c) 7) (eq (aref src (1+ q)) c)
                 (progn (setq texit--pos (1+ q)) (texit--caret-notation c)))
            ;; Rare: ^^ inside a control word.  Start again with it replaced.
            (let ((name (concat (append (cl-subseq src p q) nil))))
              (setq src texit--src q texit--pos)
              (while (and (< q len) (= 11 (texit--catcode (aref src q))))
                (setq name (concat name (list (aref src q))) q (1+ q)))
              (setq texit--pos q texit--rstate 2)
              (texit--cs name)))
           (t
            (setq texit--pos q texit--rstate 2)
            (if (= q (1+ p))
                (setq c (aref src p)
                      c (or (and (< c 256) (aref texit--cs-single c))
                            (let ((tk (texit--cs (char-to-string c))))
                              (when (< c 256) (aset texit--cs-single c tk))
                              tk)))
              (let ((name (make-string (- q p) 0)) (i 0))
                (while (< p q)
                  (setq c (aref src p))
                  (when (and (> c 127) (not (multibyte-string-p name)))
                    (setq name (string-to-multibyte name)))
                  (aset name i c)
                  (setq p (1+ p) i (1+ i)))
                (+ (texit$ CS) (or (gethash name texit--cs-table)
                                   (texit--cs-index name)))))))))
       ((and (= cat 7) (progn (setq texit--pos (1+ p)) (texit--caret-notation c)))
        (texit--read-cs))
       (t (setq texit--pos (1+ p)
                texit--rstate (if (= cat 10) 2 1))
          (or (and (< c 256) (aref texit--cs-single c))
              (let ((tk (texit--cs (char-to-string c))))
                (when (< c 256) (aset texit--cs-single c tk))
                tk)))))))

(defun texit--read-token ()
  "Read the next token from the source.  Return -1 at the very end."
  (let (tok (c 0) (cat 0))
    (while (not tok)
      (if (>= texit--pos texit--len)
          (if (null texit--input-stack)
              (setq tok -1)
            (let ((e texit--src-on-end))
              (texit--close-source)
              (when e (setq texit--toks (append e texit--toks))))
            (when texit--toks (setq tok (pop texit--toks))))
        (setq c (aref texit--src texit--pos))
        (when texit--src-main (setq texit--src-beg texit--pos))
        (setq texit--pos (1+ texit--pos))
        (setq cat (if (< c 256) (aref texit--eqtb (+ (texit$ CATCODE) c))
                    (texit--catcode c)))
        (cond
         ((= c 10)
          (let* ((e (aref texit--eqtb 48))
                 (ec (if (and (>= e 0) (< e 256)) (texit--eq CATCODE e) 9))
                 (st texit--rstate))
            (setq texit--rstate 0)
            (cond ((= ec 5)
                   (cond ((= st 0) (setq tok (texit--cs* "par")))
                         ((= st 1) (setq tok (texit--tok 10 32)))))
                  ((= ec 13) (setq tok (+ (texit$ CS) (texit$ ACTIVE) e)))
                  ((= ec 10) (when (= st 1) (setq tok (texit--tok 10 32))))
                  ((or (= ec 9) (= ec 14)))
                  (t (setq tok (texit--tok ec e))))))
         ((or (= cat 11) (= cat 12))
          (setq texit--rstate 1 tok (texit--tok cat c)))
         ((= cat 10)
          (when (= texit--rstate 1)
            ;; Spaces at the end of a line vanish.
            (let ((p texit--pos))
              (while (and (< p texit--len) (memq (aref texit--src p) '(32 9)))
                (setq p (1+ p)))
              (setq texit--pos p)
              (unless (and (< p texit--len) (= (aref texit--src p) 10))
                (setq texit--rstate 2 tok (texit--tok 10 32))))))
         ((= cat 0) (setq tok (texit--read-cs)))
         ((= cat 14)
          (let ((p texit--pos))
            (while (and (< p texit--len) (/= (aref texit--src p) 10))
              (setq p (1+ p)))
            (setq texit--pos (1+ p) texit--rstate 0)))
         ((= cat 13)
          (setq texit--rstate 1 tok (+ (texit$ CS) (texit$ ACTIVE) c)))
         ((= cat 7)
          (unless (texit--caret-notation c)
            (setq texit--rstate 1 tok (texit--tok 7 c))))
         ((= cat 9))
         ((= cat 15) (setq texit--rstate 1))
         ((= cat 5)
          (let ((st texit--rstate) (p texit--pos))
            (while (and (< p texit--len) (/= (aref texit--src p) 10))
              (setq p (1+ p)))
            (setq texit--pos (1+ p) texit--rstate 0)
            (cond ((= st 0) (setq tok (texit--cs* "par")))
                  ((= st 1) (setq tok (texit--tok 10 32))))))
         (t (setq texit--rstate 1 tok (texit--tok cat c))))))
    tok))

(defsubst texit--next ()
  "Return the next unexpanded token."
  (if texit--toks (pop texit--toks) (texit--read-token)))

(defsubst texit--unread (tok)
  "Put TOK back."
  (push tok texit--toks))

(defsubst texit--next-plain ()
  "Next token, without any \\noexpand marking."
  (let ((tk (texit--next)))
    (if (>= tk (texit$ NOX)) (- tk (texit$ NOX)) tk)))

(defsubst texit--meaning (tok)
  "Meaning of token TOK."
  (if (>= tok (texit$ CS)) (aref texit--eqtb (- tok (texit$ CS))) tok))

;;;; Strings and tokens

(defun texit--str-toks (str &optional tail)
  "Tokens for the characters of STR (spaces catcode 10, others 12) before TAIL."
  (let ((i (length str)))
    (while (> i 0)
      (setq i (1- i))
      (let ((c (aref str i)))
        (push (if (= c 32) (texit--tok 10 32) (texit--tok 12 c)) tail)))
    tail))

(defun texit--cs-name (tok)
  "Name of control sequence token TOK, or string of an active character."
  (let ((i (- tok (texit$ CS))))
    (if (< i (texit$ CSBASE)) (char-to-string (- i (texit$ ACTIVE)))
      (aref texit--cs-names i))))

(defun texit--escape-string ()
  (let ((e (aref texit--eqtb 45))) ; \escapechar
    (if (and (>= e 0) (< e 256)) (char-to-string e) "")))

(defun texit--tok-string (tok &optional last)
  "Printed form of TOK.  LAST non-nil omits the space after control words."
  (cond
   ((< tok 0) "")
   ((>= tok (texit$ NOX)) (texit--tok-string (- tok (texit$ NOX)) last))
   ((>= tok (+ (texit$ CS) (texit$ CSBASE)))
    (let ((n (texit--cs-name tok)))
      (if (equal n "") (concat (texit--escape-string) "csname" (texit--escape-string) "endcsname")
        (concat (texit--escape-string) n
                (if (or last (and (= (length n) 1)
                                  (/= 11 (texit--catcode (aref n 0)))))
                    "" " ")))))
   ((>= tok (texit$ CS)) (texit--cs-name tok))
   ((= (ash tok -21) 6) (let ((s (char-to-string (logand tok (texit$ CHMASK)))))
                          (concat s s)))
   ((= (ash tok -21) 5) (format "#%d" (logand tok (texit$ CHMASK))))
   (t (char-to-string (logand tok (texit$ CHMASK))))))

(defun texit--toks-string (toks)
  "Printed form of the token list TOKS."
  (mapconcat #'texit--tok-string toks ""))

(defun texit--plain-string (toks)
  "Concatenate the characters of TOKS, for names of files, colours etc."
  (mapconcat (lambda (tk) (if (< tk (texit$ CS))
                              (char-to-string (logand tk (texit$ CHMASK)))
                            (texit--tok-string tk t)))
             toks ""))

(defun texit--tokenize (str)
  "Tokenize STR using the current catcodes."
  (let ((texit--src (vconcat str)) (texit--pos 0) (texit--len (length str))
        (texit--rstate 1) (texit--src-main nil) (texit--toks nil)
        (texit--input-stack nil) (texit--src-on-end nil) r tk)
    (while (>= (setq tk (texit--read-token)) 0) (push tk r))
    (nreverse r)))

;;;; Macros
;;
;; A macro is a vector [NARGS BODY FLAGS PATTERN].  BODY is a reversed list of
;; segments; a segment is a list of tokens or the number of a parameter.
;; PATTERN is nil when all parameters are undelimited, otherwise a list
;; (PREFIX DELIM1 DELIM2 ...) of token lists.

(defun texit--make-body (toks)
  "Convert TOKS, with parameter tokens of category 5, to macro body form."
  (let (segs cur)
    (dolist (tk toks)
      (if (and (< tk (texit$ CS)) (= (ash tk -21) 5))
          (progn (when cur (push (nreverse cur) segs) (setq cur nil))
                 (push (logand tk 15) segs))
        (push tk cur)))
    (when cur (push (nreverse cur) segs))
    segs))

(defun texit--body-toks (body)
  "Inverse of `texit--make-body'."
  (let (tail)
    (dolist (seg body)
      (setq tail (if (integerp seg) (cons (texit--tok 5 seg) tail)
                   (append seg tail))))
    tail))

(defun texit--make-macro (toks &optional nargs flags pattern)
  (vector (or nargs 0) (texit--make-body toks) (or flags 0) pattern))

(defsubst texit--lbrace-p (tok)
  (= (ash tok -21) 1))
(defsubst texit--rbrace-p (tok)
  (= (ash tok -21) 2))

(defun texit--scan-balanced ()
  "Read tokens up to the brace closing an already read left brace."
  (let ((depth 1) r tk (n texit--toks))
    (while (> depth 0)
      (setq tk (if texit--toks (pop texit--toks) (texit--read-token)))
      (cond ((>= tk (texit$ CS)) (push tk r))
            ((< tk 0) (setq depth 0)
             (texit--error "File ended while scanning an argument"))
            ((= (ash tk -21) 1) (setq depth (1+ depth)) (push tk r))
            ((= (ash tk -21) 2) (setq depth (1- depth))
             (when (> depth 0) (push tk r)))
            (t (push tk r))))
    (ignore n)
    (nreverse r)))

(defun texit--read-arg (&optional short)
  "Read an undelimited macro argument.
SHORT non-nil means a \\par in it is an error, which ends the argument."
  (let ((tk (texit--next)))
    (while (= tk (texit--tok 10 32)) (setq tk (texit--next)))
    (when (>= tk (texit$ NOX)) (setq tk (- tk (texit$ NOX))))
    (cond ((< tk 0) (texit--error "File ended while scanning use of a macro") nil)
          ((and (< tk (texit$ CS)) (texit--lbrace-p tk))
           (if short (texit--scan-short) (texit--scan-balanced)))
          ((and (< tk (texit$ CS)) (texit--rbrace-p tk))
           (texit--error "Argument of a macro has an extra }")
           (texit--unread tk) nil)
          ((and short (= tk (texit--cs* "par")))
           (texit--error "Paragraph ended before a macro was complete")
           (texit--unread tk) nil)
          (t (list tk)))))

(defun texit--scan-short ()
  "Like `texit--scan-balanced' but stop, with an error, at \\par."
  (let ((depth 1) r tk (par (texit--cs* "par")))
    (while (> depth 0)
      (setq tk (if texit--toks (pop texit--toks) (texit--read-token)))
      (cond ((>= tk (texit$ CS))
             (if (= tk par)
                 (progn (texit--error "Paragraph ended before a macro was complete")
                        (texit--unread tk)
                        (setq depth 0))
               (push tk r)))
            ((< tk 0) (setq depth 0)
             (texit--error "File ended while scanning an argument"))
            ((= (ash tk -21) 1) (setq depth (1+ depth)) (push tk r))
            ((= (ash tk -21) 2) (setq depth (1- depth))
             (when (> depth 0) (push tk r)))
            (t (push tk r))))
    (nreverse r)))

(defun texit--read-delimited (delim short)
  "Read an argument delimited by the token list DELIM."
  (let* ((rdelim (reverse delim)) (last (car rdelim)) (n (length delim))
         (single (= n 1)) (par (texit--cs* "par"))
         r tk (depth 0) (done nil) (groups 0) (items 0))
    ;; GROUPS counts top level brace groups and ITEMS other top level tokens,
    ;; to know whether the argument is exactly one group.
    (while (not done)
      (setq tk (if texit--toks (pop texit--toks) (texit--read-token)))
      (cond
       ((< tk 0) (setq done t)
        (texit--error "File ended while scanning use of a macro"))
       ((and (= depth 0) (= tk last)
             (or single
                 (let ((a (cdr rdelim)) (b r))
                   (while (and a b (eq (car a) (car b)))
                     (setq a (cdr a) b (cdr b)))
                   (null a))))
        (setq r (nthcdr (1- n) r)
              items (- items (1- n))
              done t))
       ((>= tk (texit$ CS))
        (if (and short (= tk par))
            (progn (setq done t)
                   (texit--error "Paragraph ended before a macro was complete")
                   (texit--unread tk))
          (when (= depth 0) (setq items (1+ items)))
          (push tk r)))
       ((= (ash tk -21) 1)
        (when (= depth 0) (setq groups (1+ groups)))
        (setq depth (1+ depth)) (push tk r))
       ((= (ash tk -21) 2)
        (if (= depth 0)
            (progn (texit--error "Argument of a macro has an extra }")
                   (setq done t) (texit--unread tk))
          (setq depth (1- depth)) (push tk r)))
       (t (when (= depth 0) (setq items (1+ items)))
          (push tk r))))
    (setq r (nreverse r))
    (if (and (= groups 1) (= items 0))
        (nbutlast (cdr r))
      r)))

(defvar texit--start-time 0 "When the current chunk was begun.")

(defun texit--check-limits ()
  "Abort if a document seems to be in a loop."
  (when (or (> texit--steps texit-max-steps)
            (> (- (float-time) texit--start-time) texit-time-limit)
            (and (= 0 (logand texit--steps 262143)) (> (length texit--toks) 8000000)))
    (throw 'texit-abort 'too-long)))

(defun texit--call-macro (tok m)
  "Expand the call of macro M by token TOK."
  (setq texit--steps (1+ texit--steps))
  (when (= 0 (logand texit--steps 16383)) (texit--check-limits))
  (let ((n (aref m 0)) (pat (aref m 3)) (body (aref m 1))
        (args nil) (ok t))
    (cond
     ((and (eq n 0) (null pat))
      (setq texit--toks
            (cond ((null body) texit--toks)
                  (t (append (car body) texit--toks)))))
     (t
      (let ((beg texit--src-beg) (short (= 0 (logand 1 (aref m 2))))
            (track (and texit--src-main (null texit--toks))))
        (if (null pat)
            (cond ((eq n 1) (setq args (list (texit--read-arg short))))
                  (t (let ((i 0))
                       (while (< i n)
                         (push (texit--read-arg short) args)
                         (setq i (1+ i)))
                       (setq args (nreverse args)))))
          ;; Match the text before the first parameter.
          (dolist (p (car pat))
            (when ok
              (let ((tk (texit--next-plain)))
                (unless (eq tk p)
                  (texit--unread tk)
                  (setq ok nil)
                  (texit--error "Use of %s doesn't match its definition"
                                (texit--tok-string tok t))))))
          (when ok
            (dolist (d (cdr pat))
              (push (if d (texit--read-delimited d short) (texit--read-arg short)) args))
            (setq args (nreverse args))))
        (when texit--src-main (setq texit--src-beg beg))
        (when (and track texit--track) (puthash beg texit--pos texit--track)))
      (when ok
        (let ((tail texit--toks))
          (dolist (seg body)
            (setq tail
                  (if (integerp seg)
                      (let ((a (if (eq seg 1) (car args) (nth (1- seg) args))))
                        (if a (append a tail) tail))
                    (append seg tail))))
          (setq texit--toks tail)))))))

(defun texit--undefined (tok)
  "Recover from undefined control sequence TOK."
  (texit--error "Undefined control sequence %s" (texit--tok-string tok t))
  (let ((h (aref texit--eqtb (texit--cs-index "texit@undefined"))))
    (when h
      (setq texit--toks
            (cons (texit--cs* "texit@undefined")
                  (cons (texit--tok 1 ?{)
                        (texit--str-toks (texit--tok-string tok t)
                                         (cons (texit--tok 2 ?}) texit--toks))))))))

(defsubst texit--expandable-p (m)
  "Non-nil if meaning M is expandable."
  (or (not (integerp m)) (= (ash m -26) 1)))

(defsubst texit--expand (tok m)
  "Expand token TOK with expandable meaning M."
  (cond ((vectorp m) (texit--call-macro tok m))
        (m (funcall (aref texit--xprims (- m (texit$ K-XPRIM))) tok))
        (t (texit--undefined tok))))

(defun texit--get-x ()
  "Return the next token after expansion and set `texit--m' to its meaning."
  (let (tok m)
    (while
        (progn
          (setq tok (if texit--toks (pop texit--toks) (texit--read-token)))
          (cond ((< tok (texit$ CS)) (setq m tok) nil)
                ((>= tok (texit$ NOX))
                 (setq tok (- tok (texit$ NOX)))
                 (setq m (texit--meaning tok))
                 (when (texit--expandable-p m)
                   (setq m (texit$ RELAX)))
                 nil)
                (t (setq m (aref texit--eqtb (- tok (texit$ CS))))
                   (cond ((not (integerp m)) t)
                         (t (= (ash m -26) 1))))))
      (cond ((vectorp m) (texit--call-macro tok m))
            (m (funcall (aref texit--xprims (- m (texit$ K-XPRIM))) tok))
            (t (texit--undefined tok))))
    (setq texit--m m)
    tok))

(defun texit--expand-list (toks)
  "Fully expand TOKS, as \\edef would, and return the result."
  (let ((saved texit--toks))
    (setq texit--toks (append toks (cons (texit--tok 2 ?}) saved)))
    (texit--scan-expanded)))

(defvar texit--keep-params nil
  "Non-nil makes `texit--scan-expanded' mark # from \\the and \\unexpanded.
Such characters are not parameters of the macro being defined.")

(defsubst texit--quote-params (toks)
  "Mark the parameter characters in TOKS if `texit--keep-params' says so."
  (if (not texit--keep-params) toks
    (mapcar (lambda (tk) (if (= (ash tk -21) 6) (+ tk (texit$ NOX)) tk)) toks)))

(defun texit--scan-expanded ()
  "Read up to an unmatched right brace, expanding, as in \\edef."
  (let ((depth 1) r tok m)
    (while (> depth 0)
      (setq tok (if texit--toks (pop texit--toks) (texit--read-token)))
      (cond
       ((>= tok (texit$ NOX)) (push (- tok (texit$ NOX)) r))
       ((>= tok (texit$ CS))
        (setq m (aref texit--eqtb (- tok (texit$ CS))))
        (cond
         ((vectorp m)
          (if (= 0 (logand 4 (aref m 2))) (texit--call-macro tok m)
            (push tok r)))
         ((null m) (texit--undefined tok))
         ((= (ash m -26) 1)
          (let ((id (- m (texit$ K-XPRIM))))
            (cond
             ((eq id texit--id-the)
              (setq r (nconc (nreverse (texit--quote-params (texit--the))) r)))
             ((eq id texit--id-unexpanded)
              (texit--need-lbrace)
              (setq r (nconc (nreverse (texit--quote-params (texit--scan-balanced))) r)))
             ((eq id texit--id-noexpand)
              (setq tok (texit--next-plain))
              (when (>= tok 0) (push tok r)))
             (t (funcall (aref texit--xprims id) tok)))))
         (t (push tok r))))
       ((< tok 0) (setq depth 0)
        (texit--error "File ended while scanning an expansion"))
       ((= (ash tok -21) 1) (setq depth (1+ depth)) (push tok r))
       ((= (ash tok -21) 2) (setq depth (1- depth))
        (when (> depth 0) (push tok r)))
       (t (push tok r))))
    (nreverse r)))

(defun texit--need-lbrace ()
  "Skip expanded spaces and \\relax up to and including a left brace."
  (let (tok (relax (texit$ RELAX)))
    (while (progn (setq tok (texit--get-x))
                  (or (and (< texit--m (texit$ CS)) (= (ash texit--m -21) 10))
                      (eq texit--m relax))))
    (unless (and (< texit--m (texit$ CS)) (= (ash texit--m -21) 1))
      (texit--error "Missing { inserted")
      (when (>= tok 0) (texit--unread tok)))))

(defun texit--scan-text (&optional expand)
  "Scan a braced general text; EXPAND non-nil expands it."
  (texit--need-lbrace)
  (if expand (texit--scan-expanded) (texit--scan-balanced)))

(defun texit--scan-string ()
  "Scan an expanded braced text as a string."
  (texit--plain-string (texit--scan-text t)))

;;;; Scanning keywords, numbers, dimensions, glue

(defun texit--space-p (m)
  (and (< m (texit$ CS)) (= (ash m -21) 10)))

(defun texit--next-nonspace ()
  "Next expanded non-space token."
  (let (tok)
    (while (progn (setq tok (texit--get-x))
                  (and (< texit--m (texit$ CS)) (= (ash texit--m -21) 10))))
    tok))

(defun texit--scan-keyword (word)
  "If the input continues with keyword WORD, skip it and return t."
  (let ((i 0) (n (length word)) seen (ok t) tok)
    (while (and ok (< i n))
      (setq tok (texit--get-x))
      (cond
       ((and (< tok (texit$ CS)) (>= tok 0)
             (let ((c (logand tok (texit$ CHMASK))))
               (or (eq c (aref word i)) (eq c (- (aref word i) 32)))))
        (push tok seen) (setq i (1+ i)))
       ((and (= i 0) (texit--space-p texit--m)) (push tok seen))
       (t (setq ok nil)
          (when (>= tok 0)
            (if (and (>= tok (texit$ CS)) (eq texit--m (texit$ RELAX)))
                (push (+ tok (if (texit--expandable-p (texit--meaning tok)) (texit$ NOX) 0)) seen)
              (push tok seen))))))
    (unless ok
      (setq texit--toks (nconc (nreverse seen) texit--toks)))
    ok))

(defun texit--scan-optional-equals ()
  (let ((tok (texit--next-nonspace)))
    (unless (eq tok (texit--tok 12 ?=))
      (when (>= tok 0) (texit--unread tok)))))

(defvar texit--vtype 'int "Type of the value returned by `texit--internal'.")

(defun texit--scan-reg ()
  "Scan a register number."
  (let ((n (texit--scan-int)))
    (if (and (>= n 0) (< n (texit$ NREG))) n
      (texit--error "Bad register code %s" n) 0)))

(defun texit--internal (m)
  "Return the internal quantity with meaning M, or nil if it is not one.
Sets `texit--vtype' to int, dim, glue, mu, font or toks."
  (let ((k (ash m -26)))
    (cond
     ((= k 5) (setq texit--vtype 'int) (aref texit--eqtb (texit--val m)))
     ((= k 6) (setq texit--vtype 'dim) (aref texit--eqtb (texit--val m)))
     ((= k 2) (let ((g (aref texit--prim-get (texit--val m))))
                (and g (funcall g))))
     ((= k 7) (setq texit--vtype 'glue) (aref texit--eqtb (texit--val m)))
     ((or (= k 3) (= k 4)) (setq texit--vtype 'int) (texit--val m))
     ((= k 8) (setq texit--vtype 'mu) (aref texit--eqtb (texit--val m)))
     ((= k 9) (setq texit--vtype 'toks) (aref texit--eqtb (texit--val m)))
     ((= k 10) (setq texit--vtype 'font) (texit--val m)))))

(defun texit--signs ()
  "Scan optional signs; return (TOKEN . NEGATIVE-P) with `texit--m' set."
  (let ((neg nil) tok)
    (while (progn (setq tok (texit--next-nonspace))
                  (cond ((eq tok (texit--tok 12 ?-)) (setq neg (not neg)) t)
                        ((eq tok (texit--tok 12 ?+)) t))))
    (cons tok neg)))

(defun texit--coerce-int (v)
  (pcase texit--vtype
    ((or 'int 'dim) v)
    ((or 'glue 'mu) (aref v 0))
    (_ (texit--error "Missing number, treated as zero") 0)))

(defun texit--scan-int ()
  "Scan an integer."
  (let ((neg nil) tok m (v 0))
    (while (progn (setq tok (texit--get-x) m texit--m)
                  (cond ((>= tok (texit$ CS)) (texit--space-p m))
                        ((= (ash tok -21) 10) t)
                        ((eq tok (texit--tok 12 ?-)) (setq neg (not neg)) t)
                        ((eq tok (texit--tok 12 ?+)) t))))
    (cond
     ((and (>= tok (texit--tok 12 ?0)) (<= tok (texit--tok 12 ?9)))
      (while (and (>= tok (texit--tok 12 ?0)) (<= tok (texit--tok 12 ?9)))
        (setq v (+ (* 10 v) (- tok (texit--tok 12 ?0)))
              tok (texit--get-x)))
      (unless (texit--space-p texit--m) (texit--unread-x tok)))
     ((>= m (texit$ CS))
      (let ((iv (texit--internal m)))
        (if iv (setq v (texit--coerce-int iv))
          (texit--error "Missing number, treated as zero")
          (texit--unread-x tok))))
     ((eq tok (texit--tok 12 ?`))
      (let ((c (texit--next-plain)))
        (setq v (cond ((< c 0) 0)
                      ((< c (texit$ CS)) (logand c (texit$ CHMASK)))
                      (t (let ((n (texit--cs-name c)))
                           (if (= (length n) 1) (aref n 0)
                             (texit--error "Improper alphabetic constant") ?0)))))
        (setq tok (texit--get-x))
        (unless (texit--space-p texit--m) (texit--unread-x tok))))
     ((or (eq tok (texit--tok 12 ?')) (eq tok (texit--tok 12 ?\")))
      (let ((base (if (eq tok (texit--tok 12 ?')) 8 16)) d)
        (while (progn
                 (setq tok (texit--get-x))
                 (setq d (let ((c (logand tok (texit$ CHMASK))) (cat (ash tok -21)))
                           (cond ((>= tok (texit$ CS)) nil)
                                 ((and (= cat 12) (>= c ?0) (< c (+ ?0 (min base 10)))) (- c ?0))
                                 ((and (= base 16) (memq cat '(11 12)) (>= c ?A) (<= c ?F)) (- c 55)))))
                 d)
          (setq v (+ (* base v) d)))
        (unless (texit--space-p texit--m) (texit--unread-x tok))))
     (t (texit--error "Missing number, treated as zero")
        (texit--unread-x tok)))
    (when (> v 2147483647)
      (texit--error "Number too big") (setq v 2147483647))
    (if neg (- v) v)))

(defun texit--unread-x (tok)
  "Put back TOK, last returned by `texit--get-x'."
  (cond ((< tok 0))
        ((and (>= tok (texit$ CS))
              (eq texit--m (texit$ RELAX))
              (not (eq (texit--meaning tok) texit--m)))
         (push (+ tok (texit$ NOX)) texit--toks))
        (t (push tok texit--toks))))

(defun texit--xn-over-d (x n d)
  "X*N/D with TeX's truncation toward zero."
  (/ (* x n) d))

(defconst texit--units
  '(("pt" 1 1) ("mm" 7227 2540) ("cm" 7227 254) ("in" 7227 100) ("bp" 7227 7200)
    ("pc" 12 1) ("dd" 1238 1157) ("cc" 14856 1157) ("nd" 685 642) ("nc" 1370 107)))

(defvar texit--fil-order 0 "Order of infinity seen by the last `texit--scan-dimen'.")

(defun texit--font-param (f n)
  "Parameter N (1-based) of font number F."
  (let* ((font (aref texit--fonts f)) (p (and font (aref font 9))))
    (if (and p (<= n (length p))) (aref p (1- n)) 0)))

(defun texit--scan-dimen (&optional mu inf)
  "Scan a dimension.  MU means math units.  INF allows fil units."
  (setq texit--fil-order 0)
  (let* ((s (texit--signs)) (tok (car s)) (neg (cdr s)) (m texit--m)
         (int 0) (frac 0) (v nil))
    ;; Obtain either a complete internal dimension V or a factor INT+FRAC/2^16.
    (cond
     ((and (>= m (texit$ CS)) (let ((iv (texit--internal m)))
                                (and iv
                                     (pcase texit--vtype
                                       ('int (setq int iv) (when (< int 0) (setq neg (not neg) int (- int))) t)
                                       ('dim (setq v iv))
                                       ((or 'glue 'mu) (setq v (aref iv 0)))
                                       (_ nil)))))
      ;; `texit--vtype' int: a factor, a unit follows.
      )
     ((or (eq tok (texit--tok 12 ?.)) (eq tok (texit--tok 12 ?,))
          (and (>= tok (texit--tok 12 ?0)) (<= tok (texit--tok 12 ?9))))
      (while (and (>= tok (texit--tok 12 ?0)) (<= tok (texit--tok 12 ?9)))
        (setq int (+ (* 10 int) (- tok (texit--tok 12 ?0)))
              tok (texit--get-x)))
      (when (or (eq tok (texit--tok 12 ?.)) (eq tok (texit--tok 12 ?,)))
        (let ((num 0) (den 1) (k 0))
          (setq tok (texit--get-x))
          (while (and (>= tok (texit--tok 12 ?0)) (<= tok (texit--tok 12 ?9)))
            (when (< k 17)
              (setq num (+ (* 10 num) (- tok (texit--tok 12 ?0))) den (* den 10) k (1+ k)))
            (setq tok (texit--get-x)))
          ;; TeX's round_decimals.
          (setq frac (/ (1+ (/ (* num 131072) den)) 2))))
      (unless (texit--space-p texit--m) (texit--unread-x tok)))
     ((or (eq tok (texit--tok 12 ?`)) (eq tok (texit--tok 12 ?')) (eq tok (texit--tok 12 ?\")))
      (texit--unread tok)
      (setq int (texit--scan-int)))
     (t (texit--error "Missing number, treated as zero")
        (texit--unread-x tok)))
    (unless v
      (setq v (texit--scan-unit int frac mu inf)))
    (when (> (abs v) (texit$ MAXDIMEN))
      (texit--error "Dimension too large") (setq v (texit$ MAXDIMEN)))
    (if neg (- v) v)))

(defun texit--scan-unit (int frac mu inf)
  "Scan a unit of measure and return INT+FRAC/65536 of it in sp."
  (if (and inf (texit--scan-keyword "fil"))
      (progn
        (setq texit--fil-order 1)
        (while (texit--scan-keyword "l")
          (when (< texit--fil-order 3) (setq texit--fil-order (1+ texit--fil-order))))
        (+ (* int 65536) frac))
    (let ((tok (texit--next-nonspace)) u v)
      (if (and (>= texit--m (texit$ CS)) (setq u (texit--internal texit--m)))
          (progn
            (setq u (pcase texit--vtype ((or 'glue 'mu) (aref u 0)) ((or 'int 'dim) u)
                      (_ (texit--error "Illegal unit of measure") 65536)))
            (+ (* int u) (/ (* u frac) 65536)))
        (texit--unread-x tok)
        (setq v
              (cond
               (mu (unless (texit--scan-keyword "mu")
                     (texit--error "Illegal unit of measure (mu inserted)"))
                   (+ (* int 65536) frac))
               ((texit--scan-keyword "em")
                (setq u (texit--font-param (texit--eq CURFONT) 6))
                (+ (* int u) (/ (* u frac) 65536)))
               ((texit--scan-keyword "ex")
                (setq u (texit--font-param (texit--eq CURFONT) 5))
                (+ (* int u) (/ (* u frac) 65536)))
               ((texit--scan-keyword "px") (+ (* int 65781) (/ (* 65781 frac) 65536)))
               (t
                (texit--scan-keyword "true")
                (if (texit--scan-keyword "sp") int
                  (let ((e texit--units))
                    (while (and e (not (texit--scan-keyword (caar e)))) (setq e (cdr e)))
                    (if (null e)
                        (progn (texit--error "Illegal unit of measure (pt inserted)")
                               (+ (* int 65536) frac))
                      (let* ((n (nth 1 (car e))) (d (nth 2 (car e)))
                             (q (/ (* int n) d)) (r (% (* int n) d))
                             (f (/ (+ (* n frac) (* 65536 r)) d)))
                        (+ (* (+ q (/ f 65536)) 65536) (% f 65536)))))))))
        ;; One optional space after the unit.
        (setq tok (texit--get-x))
        (unless (texit--space-p texit--m) (texit--unread-x tok))
        v))))

(defconst texit--zero-glue [0 0 0 0 0])

(defun texit--scan-glue (&optional mu)
  "Scan a glue specification; MU means muglue.
Return a vector [WIDTH STRETCH STRETCH-ORDER SHRINK SHRINK-ORDER]."
  (let* ((s (texit--signs)) (tok (car s)) (neg (cdr s)) w)
    (setq w (and (>= texit--m (texit$ CS))
                 (let ((id (texit--val texit--m)))
                   ;; Only glue valued quantities are taken whole.
                   (or (memq (ash texit--m -26) '(7 8))
                       (and (= (ash texit--m -26) 2)
                            (aref texit--prim-get id)
                            (member (aref texit--prim-names id)
                                  texit--glue-prims))))
                 (texit--internal texit--m)))
    (if (vectorp w)
        (if neg (vector (- (aref w 0)) (- (aref w 1)) (aref w 2) (- (aref w 3)) (aref w 4)) w)
      (if (integerp w) (setq w (if neg (- w) w))
        (texit--unread-x tok)
        (setq w (texit--scan-dimen mu))
        (when neg (setq w (- w))))
      (let ((st 0) (sto 0) (sh 0) (sho 0))
        (when (texit--scan-keyword "plus")
          (setq st (texit--scan-dimen mu t) sto texit--fil-order))
        (when (texit--scan-keyword "minus")
          (setq sh (texit--scan-dimen mu t) sho texit--fil-order))
        (if (and (eq w 0) (eq st 0) (eq sh 0)) texit--zero-glue
          (vector w st sto sh sho))))))


(defun texit--dimen-string (v &optional unit)
  "TeX's printed form of dimension V."
  (let* ((neg (< v 0)) (a (abs v)) (int (/ a 65536)) (s (% a 65536))
         (digits nil) (delta 10))
    (setq s (+ (* 10 s) 5))
    (while (progn
             (when (> delta 65536) (setq s (+ s 32768 -50000)))
             (push (+ ?0 (/ s 65536)) digits)
             (setq s (* 10 (% s 65536)) delta (* delta 10))
             (> s delta)))
    (concat (if neg "-" "") (number-to-string int) "."
            (concat (nreverse digits)) (or unit "pt"))))

(defun texit--glue-string (g &optional unit)
  (setq unit (or unit "pt"))
  (let ((u (lambda (o) (if (= o 0) unit (concat "fi" (make-string o ?l))))))
    (concat (texit--dimen-string (aref g 0) unit)
            (unless (= 0 (aref g 1))
              (concat " plus " (texit--dimen-string (aref g 1) (funcall u (aref g 2)))))
            (unless (= 0 (aref g 3))
              (concat " minus " (texit--dimen-string (aref g 3) (funcall u (aref g 4))))))))

;;;; \the and friends

(defun texit--the ()
  "Tokens for the internal quantity that follows."
  (texit--get-x)
  (let ((v (and (>= texit--m (texit$ CS)) (texit--internal texit--m))))
    (cond
     ((and (null v) (not (eq texit--vtype 'toks)))
      (texit--error "You can't use this after \\the") (texit--str-toks "0"))
     ((and (null v) (>= texit--m (texit$ CS))
           (not (or (= (ash texit--m -26) 9)
                    (and (= (ash texit--m -26) 2) (aref texit--prim-get (texit--val texit--m))))))
      (texit--error "You can't use this after \\the") (texit--str-toks "0"))
     (t (pcase texit--vtype
          ('int (texit--str-toks (number-to-string v)))
          ('dim (texit--str-toks (texit--dimen-string v)))
          ('glue (texit--str-toks (texit--glue-string v)))
          ('mu (texit--str-toks (texit--glue-string v "mu")))
          ('font (list (texit--font-token v)))
          (_ (copy-sequence v)))))))

(defun texit--font-token (f)
  "Control sequence token that selects font F."
  (let* ((name (format "texit@font%d" f)) (i (texit--cs-index name)))
    (unless (aref texit--eqtb i)
      (texit--gset i (+ (texit$ K-FONT) f)))
    (+ (texit$ CS) i)))

(texit-defx "the" (_tok)
  (setq texit--toks (nconc (texit--the) texit--toks)))
(texit-defx "noexpand" (_tok)
  (let ((tk (texit--next-plain)))
    (when (>= tk 0)
      (texit--unread (if (>= tk (texit$ CS)) (+ tk (texit$ NOX)) tk)))))
(texit-defx "unexpanded" (_tok)
  (texit--need-lbrace)
  (setq texit--toks (nconc (mapcar (lambda (tk) (if (>= tk (texit$ CS)) (+ tk (texit$ NOX)) tk))
                                   (texit--scan-balanced))
                           texit--toks)))
(setq texit--id-the (texit--val (gethash "the" texit--prim-ids))
      texit--id-noexpand (texit--val (gethash "noexpand" texit--prim-ids))
      texit--id-unexpanded (texit--val (gethash "unexpanded" texit--prim-ids)))

(texit-defx "expandafter" (_tok)
  (let* ((a (texit--next)) (b (texit--next))
         (m (cond ((< b (texit$ CS)) b) ((>= b (texit$ NOX)) 0) (t (texit--meaning b)))))
    (cond ((< b 0))
          ((and (integerp m) (/= (ash m -26) 1)) (texit--unread b))
          (t (texit--expand b m)))
    (when (>= a 0) (texit--unread a))))

(texit-defx "string" (_tok)
  (let ((tk (texit--next-plain)))
    (when (>= tk 0)
      (setq texit--toks
            (texit--str-toks (if (< tk (texit$ CS)) (char-to-string (logand tk (texit$ CHMASK)))
                               (texit--tok-string tk t))
                             texit--toks)))))

(texit-defx "number" (_tok)
  (let ((v (texit--scan-int)))
    (setq texit--toks (texit--str-toks (number-to-string v) texit--toks))))

(defun texit--roman (n)
  (let ((r "") (v '((1000 . "m") (900 . "cm") (500 . "d") (400 . "cd") (100 . "c")
                    (90 . "xc") (50 . "l") (40 . "xl") (10 . "x") (9 . "ix")
                    (5 . "v") (4 . "iv") (1 . "i"))))
    (while v
      (if (>= n (caar v)) (setq r (concat r (cdar v)) n (- n (caar v)))
        (setq v (cdr v))))
    r))

(texit-defx "romannumeral" (_tok)
  (let ((v (texit--scan-int)))
    (when (> v 0)
      (setq texit--toks (texit--str-toks (texit--roman v) texit--toks)))))

(defun texit--meaning-string (tok)
  (let ((m (texit--meaning tok)) (e (texit--escape-string)))
    (cond
     ((null m) "undefined")
     ((vectorp m)
      (let ((pat (aref m 3)) (n (aref m 0)) (fl (aref m 2)) (i 0))
        (concat (if (/= 0 (logand 4 fl)) (concat e "protected") "")
                (if (/= 0 (logand 1 fl)) (concat e "long") "")
                (if (/= 0 (logand 5 fl)) " " "")
                "macro:"
                (texit--toks-string (car pat))
                (mapconcat (lambda (k) (setq i (1+ i))
                             (concat (format "#%d" i) (texit--toks-string (nth k pat))))
                           (number-sequence 1 n) "")
                "->" (texit--toks-string (texit--body-toks (aref m 1))))))
     ((< m (texit$ CS))
      (let ((c (char-to-string (logand m (texit$ CHMASK)))))
        (concat (pcase (ash m -21)
                  (1 "begin-group character ") (2 "end-group character ")
                  (3 "math shift character ") (4 "alignment tab character ")
                  (6 "macro parameter character ") (7 "superscript character ")
                  (8 "subscript character ") (10 "blank space ")
                  (11 "the letter ") (_ "the character "))
                c)))
     (t (let ((k (ash m -26)) (v (texit--val m)))
          (pcase k
            (1 (concat e (aref texit--xprim-names v)))
            (2 (concat e (aref texit--prim-names v)))
            (3 (format "%schar\"%X" e v))
            (4 (format "%smathchar\"%X" e v))
            (10 (format "select font %s" (aref (aref texit--fonts v) 0)))
            (_ (cl-loop for (r name par) in
                        '((COUNT "count" INTPAR) (DIMEN "dimen" DIMPAR) (SKIP "skip" GLUEPAR)
                          (MUSKIP "muskip" MUPAR) (TOKS "toks" TOKSPAR))
                        for kk in '(5 6 7 8 9)
                        when (= kk k)
                        return (let ((base (get r 'texit-const)))
                                 (ignore par)
                                 (if (>= v base) (format "%s%s%d" e name (- v base))
                                   (concat e (texit--param-name v))))))))))))

(defvar texit--param-names nil "Alist of eqtb index to parameter name.")
(defun texit--param-name (i) (or (cdr (assq i texit--param-names)) "?"))

(texit-defx "meaning" (_tok)
  (let ((tk (texit--next-plain)))
    (when (>= tk 0)
      (setq texit--toks (texit--str-toks (texit--meaning-string tk) texit--toks)))))

(texit-defx "detokenize" (_tok)
  (texit--need-lbrace)
  ;; Parameter characters are doubled, as everywhere TeX shows tokens.
  (let ((s (texit--toks-string (cl-loop for tk in (texit--scan-balanced) collect tk when (= (ash tk -21) 6) collect tk))))
    (setq texit--toks (texit--str-toks s texit--toks))))

(texit-defx "expanded" (_tok)
  (texit--need-lbrace)
  (let ((r (texit--scan-expanded)))
    (setq texit--toks (nconc r texit--toks))))

(defun texit--scan-csname ()
  "Scan the body of \\csname; return the name."
  (let (cs tok (multi nil))
    (setq texit--in-csname (1+ texit--in-csname))
    (while (progn (setq tok (texit--get-x))
                  (and (>= tok 0) (< tok (texit$ CS))))
      (setq tok (logand tok (texit$ CHMASK)))
      (when (> tok 127) (setq multi t))
      (push tok cs))
    (setq texit--in-csname (1- texit--in-csname))
    (unless (eq texit--m (texit$ ENDCSNAME))
      (texit--error "Missing \\endcsname inserted")
      (texit--unread-x tok))
    (ignore multi)
    (concat (nreverse cs))))

(texit-defx "csname" (_tok)
  (let* ((i (texit--cs-index (texit--scan-csname))))
    (unless (aref texit--eqtb i)
      (texit--lset i (texit$ RELAX)))
    (texit--unread (+ (texit$ CS) i))))

(texit-defx "jobname" (_tok)
  (setq texit--toks (texit--str-toks texit--jobname texit--toks)))
(texit-defx "fontname" (_tok)
  (let* ((f (texit--scan-font)) (font (aref texit--fonts f)))
    (setq texit--toks
          (texit--str-toks (let ((ds (aref font 8)) (size (aref font 1)))
                             (if (and ds (/= ds size)) (format "%s at %s" (aref font 0) (texit--dimen-string size)) (aref font 0)))
                           texit--toks))))
(texit-defx "eTeXrevision" (_tok) (setq texit--toks (texit--str-toks ".6" texit--toks)))
(texit-defx "pdftexrevision" (_tok) (setq texit--toks (texit--str-toks "26" texit--toks)))
(texit-defx "pdftexbanner" (_tok) (setq texit--toks (texit--str-toks "texit" texit--toks)))
(texit-defx "pdfstrcmp" (_tok)
  (let* ((a (texit--toks-string (texit--scan-text t))) (b (texit--toks-string (texit--scan-text t))))
    (setq texit--toks (texit--str-toks (cond ((string= a b) "0") ((string< a b) "-1") (t "1"))
                                       texit--toks))))
(texit-defx "pdfescapestring" (_tok)
  (setq texit--toks (texit--str-toks (texit--toks-string (texit--scan-text t)) texit--toks)))
(texit-defx "pdfescapename" (_tok)
  (setq texit--toks (texit--str-toks (texit--toks-string (texit--scan-text t)) texit--toks)))
(texit-defx "pdfmdfivesum" (_tok)
  (let ((file (texit--scan-keyword "file")))
    (ignore file)
    (setq texit--toks (texit--str-toks (upcase (md5 (texit--toks-string (texit--scan-text t)) nil nil 'utf-8))
                                       texit--toks))))
(texit-defx "pdffilesize" (_tok) (texit--scan-text t)
  (setq texit--toks (texit--str-toks "1" texit--toks)))
(texit-defx "pdfcreationdate" (_tok)
  (setq texit--toks (texit--str-toks (format-time-string "D:%Y%m%d%H%M%S") texit--toks)))
(texit-defx "pdfuniformdeviate" (_tok)
  (let ((n (texit--scan-int)))
    (setq texit--toks (texit--str-toks (number-to-string (texit--random n)) texit--toks))))

(defvar texit--seed 42)
(defun texit--random (n)
  (setq texit--seed (% (+ (* texit--seed 1103515245) 12345) 2147483648))
  (if (> n 0) (% (/ texit--seed 8) n) 0))

;;;; Conditionals

(defun texit--skip-cond ()
  "Skip to the \\else, \\or or \\fi of the current conditional.
Return the role of the token found."
  (let ((depth 0) tok m role done)
    (while (not done)
      (setq tok (if texit--toks (pop texit--toks) (texit--read-token)))
      (cond
       ((and (>= tok (texit$ CS)) (< tok (texit$ NOX)))
        (setq m (aref texit--eqtb (- tok (texit$ CS))))
        (when (and (integerp m) (= (ash m -26) 1)
                   (setq role (aref texit--xprim-cond (- m (texit$ K-XPRIM)))))
          (cond ((eq role 'if) (setq depth (1+ depth)))
                ((eq role 'fi) (if (= depth 0) (setq done t) (setq depth (1- depth))))
                ((= depth 0) (setq done t)))))
       ((< tok 0) (setq done t role 'fi)
        (texit--error "Incomplete conditional; all text was ignored"))))
    role))

(defvar texit--unless nil)

(defun texit--do-if (test)
  "Evaluate conditional with TEST function."
  (let ((neg texit--unless) cell val)
    (setq texit--unless nil)
    (setq cell (list 'if))
    (push cell texit--cond-stack)
    (setq val (funcall test))
    (when neg (setq val (not val)))
    (if val (setcar cell 'else)
      ;; Skip to \else or \fi, popping finished nested conditionals.
      (let (role)
        (while (progn (setq role (texit--skip-cond))
                      (cond ((not (eq cell (car texit--cond-stack)))
                             ;; An unfinished inner conditional.
                             (when (eq role 'fi) (pop texit--cond-stack)) t)
                            ((eq role 'or) (texit--error "Extra \\or") t))))
        (if (eq role 'fi) (pop texit--cond-stack)
          (setcar cell 'fi))))))

(texit--add-xprim
 "fi" (lambda (_) (if texit--cond-stack
                      (if (eq (caar texit--cond-stack) 'if)
                          (texit--insert-relax "fi")
                        (pop texit--cond-stack))
                    (texit--error "Extra \\fi")))
 'fi)

(defun texit--insert-relax (name)
  "While a conditional is still being evaluated, delimit it by \\relax."
  (setq texit--toks (cons (+ (texit$ NOX) (texit--cs* "relax"))
                          (cons (texit--cs name) texit--toks))))

(defun texit--else-or (name)
  (cond
   ((null texit--cond-stack) (texit--error "Extra \\%s" name))
   ((eq (caar texit--cond-stack) 'if) (texit--insert-relax name))
   (t (while (not (eq (texit--skip-cond) 'fi)))
      (pop texit--cond-stack))))

(texit--add-xprim "else" (lambda (_) (texit--else-or "else")) 'else)
(texit--add-xprim "or" (lambda (_) (texit--else-or "or")) 'or)
(texit-defx "unless" (_tok)
  (let* ((tk (texit--next)) (m (texit--meaning tk)))
    (setq texit--unless t)
    (texit--expand tk m)))

(texit-defif "iftrue" () t)
(texit-defif "iffalse" () nil)

(defun texit--scan-relation ()
  (let* ((tok (texit--next-nonspace)))
    (cond ((eq tok (texit--tok 12 ?<)) ?<)
          ((eq tok (texit--tok 12 ?=)) ?=)
          ((eq tok (texit--tok 12 ?>)) ?>)
          (t (texit--error "Missing = inserted for \\ifnum")
             (texit--unread-x tok) ?=))))

(texit-defif "ifnum" ()
  (let* ((a (texit--scan-int)) (r (texit--scan-relation)) (b (texit--scan-int)))
    (cond ((eq r ?<) (< a b)) ((eq r ?=) (= a b)) (t (> a b)))))
(texit-defif "ifdim" ()
  (let* ((a (texit--scan-dimen)) (r (texit--scan-relation)) (b (texit--scan-dimen)))
    (cond ((eq r ?<) (< a b)) ((eq r ?=) (= a b)) (t (> a b)))))
(texit-defif "ifpdfabsnum" ()
  (let* ((a (abs (texit--scan-int))) (r (texit--scan-relation)) (b (abs (texit--scan-int))))
    (cond ((eq r ?<) (< a b)) ((eq r ?=) (= a b)) (t (> a b)))))
(texit-defif "ifpdfabsdim" ()
  (let* ((a (abs (texit--scan-dimen))) (r (texit--scan-relation)) (b (abs (texit--scan-dimen))))
    (cond ((eq r ?<) (< a b)) ((eq r ?=) (= a b)) (t (> a b)))))
(texit-defif "ifodd" () (/= 0 (logand 1 (texit--scan-int))))
(texit-defif "ifvmode" () (= texit--mode (texit$ VMODE)))
(texit-defif "ifhmode" () (= texit--mode (texit$ HMODE)))
(texit-defif "ifmmode" () (= texit--mode (texit$ MMODE)))
(texit-defif "ifinner" () texit--inner)

(defun texit--if-token ()
  "Expanded token for \\if and \\ifcat as (CHAR . CATCODE)."
  (let ((tok (texit--get-x)))
    (cond ((< tok 0) '(256 . 0))
          ((< texit--m (texit$ CS))
           (cons (logand texit--m (texit$ CHMASK)) (ash texit--m -21)))
          ((and (>= tok (+ (texit$ CS) (texit$ ACTIVE))) (< tok (+ (texit$ CS) (texit$ CSBASE)))
                (eq texit--m (texit$ RELAX)))
           (cons (- tok (texit$ CS) (texit$ ACTIVE)) 13))
          (t '(256 . 0)))))

(texit-defif "if" ()
  (let* ((a (texit--if-token)) (b (texit--if-token))) (= (car a) (car b))))
(texit-defif "ifcat" ()
  (let* ((a (texit--if-token)) (b (texit--if-token))) (= (cdr a) (cdr b))))
(texit-defif "ifx" ()
  (let* ((a (texit--next-plain)) (b (texit--next-plain)))
    (or (eq a b)
        (let ((ma (texit--meaning a)) (mb (texit--meaning b)))
          (or (eq ma mb) (and (vectorp ma) (vectorp mb) (equal ma mb)))))))
(texit-defif "ifdefined" ()
  (let ((a (texit--next-plain))) (and (texit--meaning a) t)))
(texit-defif "ifcsname" ()
  (let ((i (gethash (texit--scan-csname) texit--cs-table)))
    (and i (aref texit--eqtb i) t)))
(texit-defif "ifincsname" () (> texit--in-csname 0))
(texit-defif "ifvoid" () (null (texit--eq BOX (texit--scan-reg))))
(texit-defif "ifhbox" ()
  (let ((b (texit--eq BOX (texit--scan-reg)))) (and b (= (aref b 0) (texit$ N-HLIST)))))
(texit-defif "ifvbox" ()
  (let ((b (texit--eq BOX (texit--scan-reg)))) (and b (= (aref b 0) (texit$ N-VLIST)))))
(texit-defif "ifeof" ()
  (let ((n (texit--scan-int)))
    (not (and (>= n 0) (< n 32) (aref texit--streams-in n)))))
(texit-defif "iffontchar" ()
  (let* ((f (texit--scan-font)) (c (texit--scan-int)))
    (and (< c 256) (aref (aref (aref texit--fonts f) 2) c) t)))

(texit--add-xprim
 "ifcase"
 (lambda (_)
   (let ((cell (list 'if)) n role)
     (push cell texit--cond-stack)
     (setq n (texit--scan-int))
     (setq texit--unless nil)
     (if (= n 0) (setcar cell 'or)
       (let ((done nil))
         (while (not done)
           (setq role (texit--skip-cond))
           (cond ((not (eq cell (car texit--cond-stack)))
                  (when (eq role 'fi) (pop texit--cond-stack)))
                 ((eq role 'or) (setq n (1- n))
                  (when (= n 0) (setcar cell 'or) (setq done t)))
                 ((eq role 'else) (setcar cell 'fi) (setq done t))
                 (t (pop texit--cond-stack) (setq done t))))))))
 'if)

;;;; Parameters

(defmacro texit-defparams (region kind default &rest names)
  "Define parameters NAMES in eqtb REGION with meaning KIND.
Each element is NAME or (NAME VALUE); others start as DEFAULT."
  `(let ((i (texit$ ,region)))
     (dolist (n ',names)
       (let ((name (if (consp n) (car n) n)) (v (if (consp n) (cadr n) ,default)))
         (texit--initially (texit--cs-index name) (+ (texit$ ,kind) i))
         (push (cons i name) texit--param-names)
         (puthash name (+ (texit$ ,kind) i) texit--prim-ids)
         (texit--initially i v)
         (put (intern (concat "texit-par-" name)) 'texit-const i)
         (setq i (1+ i))))))

(eval-and-compile
  (defconst texit--int-params
    '(("pretolerance" 100) ("tolerance" 200) ("linepenalty" 10) ("hyphenpenalty" 50) ; 0
      ("exhyphenpenalty" 50) ("clubpenalty" 150) ("widowpenalty" 150)               ; 4
      ("displaywidowpenalty" 50) ("brokenpenalty" 100) ("binoppenalty" 700)         ; 7
      ("relpenalty" 500) ("predisplaypenalty" 10000) "postdisplaypenalty"           ; 10
      "interlinepenalty" ("doublehyphendemerits" 10000) ("finalhyphendemerits" 5000) ; 13
      ("adjdemerits" 10000) ("mag" 1000) ("delimiterfactor" 901) "looseness"        ; 16
      ("time" 720) ("day" 1) ("month" 1) ("year" 2026) ("showboxbreadth" 5)         ; 20
      ("showboxdepth" 3) ("hbadness" 1000) ("vbadness" 1000) "pausing" "tracingonline" ; 25
      "tracingmacros" "tracingstats" "tracingparagraphs" "tracingpages"             ; 30
      "tracingoutput" ("tracinglostchars" 1) "tracingcommands" "tracingrestores"    ; 34
      ("uchyph" 1) "outputpenalty" "maxdeadcycles" ("hangafter" 1) "floatingpenalty" ; 38
      "globaldefs"                                                                  ; 43
      ("fam" -1) ("escapechar" 92) ("defaulthyphenchar" 45) ("defaultskewchar" -1)  ; 44
      ("endlinechar" 13) ("newlinechar" 10) ("language" 0) ("lefthyphenmin" 2)      ; 48
      ("righthyphenmin" 3) "holdinginserts" "errorcontextlines" "tracingassigns"    ; 52
      "tracinggroups" "tracingifs" "tracingscantokens" "tracingnesting" ; 56
      "predisplaydirection" "lastlinefit" "savingvdiscards" "savinghyphcodes" ; 60
      ("pdfoutput" 1) ("pdfcompresslevel" 9) ("pdfdecimaldigits" 3) ("pdfobjcompresslevel" 0) ; 64
      ("pdfminorversion" 5) ("pdfmajorversion" 1) "pdfadjustspacing" "pdfprotrudechars" ; 68
      ("synctex" 0) "deadcycles" "insertpenalties" "badness" "spacefactorsave" ; 72
      "TeXXeTstate" "suppressfontnotfounderror" "pdfpkresolution" "pdfuniqueresname"
      "pdfgentounicode" "pdfinclusioncopyfonts" "pdfinclusionerrorlevel" "pdfgamma"
      "pdfimagegamma" "pdfimagehicolor" "pdfimageapplygamma" "pdfdraftmode"
      "pdfinfoomitdate" "pdfsuppressptexinfo" "tracinghyphens" "tracingcharsubdef"
      "partokencontext" "showtokens@int" "interactionmode"))
  (defconst texit--dim-params
    '("parindent" "mathsurround" ("lineskiplimit" 0) "hsize" "vsize" ("maxdepth" 262144) ; 0
      "splitmaxdepth" ("boxmaxdepth" 1073741823) ("hfuzz" 6554) ("vfuzz" 6554)      ; 6
      ("delimitershortfall" 327680) ("nulldelimiterspace" 78643) ("scriptspace" 32768) ; 10
      "predisplaysize" "displaywidth" "displayindent" "overfullrule" "hangindent"   ; 13
      "hoffset" "voffset" "emergencystretch" ("pdfpagewidth" 40258437) ("pdfpageheight" 52029158) ; 18
      ("pdfhorigin" 4736286) ("pdfvorigin" 4736286) "pdflinkmargin" ; 23
      "pdfthreadmargin" "pdfdestmargin" "pdfpxdimen" "pdfignoreddimen" "pagegoal@d"
      "pdffirstlineheight" "pdflastlinedepth" "pdfeachlineheight" "pdfeachlinedepth"))
  (defconst texit--glue-params
    '("lineskip" "baselineskip" "parskip" "abovedisplayskip" "belowdisplayskip" ; 0
      "abovedisplayshortskip" "belowdisplayshortskip" "leftskip" "rightskip"    ; 5
      "topskip" "splittopskip" "tabskip" "spaceskip" "xspaceskip"               ; 9
      ("parfillskip" [0 65536 1 0 0])))                                         ; 14
  (defconst texit--mu-params
    '(("thinmuskip" [196608 0 0 0 0]) ("medmuskip" [262144 131072 0 262144 0])
      ("thickmuskip" [327680 327680 0 0 0])))
  (defconst texit--toks-params
    '("output" "everypar" "everymath" "everydisplay" "everyhbox" "everyvbox"
      "everyjob" "everycr" "errhelp" "everyeof" "pdfpageresources" "pdfpageattr" "pdfpagesattr"
      "pdfpkmode"))
  (defmacro texit--par (name)
    "Eqtb index of the TeX parameter called NAME, a compile time constant."
    (cl-loop for (list base) in `((,texit--int-params ,(get 'INTPAR 'texit-const))
                                  (,texit--dim-params ,(get 'DIMPAR 'texit-const))
                                  (,texit--glue-params ,(get 'GLUEPAR 'texit-const))
                                  (,texit--mu-params ,(get 'MUPAR 'texit-const))
                                  (,texit--toks-params ,(get 'TOKSPAR 'texit-const)))
             for p = (cl-position name list
                                  :test (lambda (n e) (equal n (if (consp e) (car e) e))))
             when p return (+ base p)
             finally (error "No TeX parameter %s" name)))
  (defmacro texit-p (name)
    "Value of the TeX parameter called NAME."
    `(aref texit--eqtb (texit--par ,name))))

(defun texit--def-params (list base kind default)
  (dolist (n list)
    (let ((name (if (consp n) (car n) n)) (v (if (consp n) (cadr n) default)))
      (texit--initially (texit--cs-index name) (+ kind base))
      (push (cons base name) texit--param-names)
      (puthash name (+ kind base) texit--prim-ids)
      (texit--initially base v)
      (setq base (1+ base)))))
(texit--def-params texit--int-params (texit$ INTPAR) (texit$ K-INT) 0)
(texit--def-params texit--dim-params (texit$ DIMPAR) (texit$ K-DIM) 0)
(texit--def-params texit--glue-params (texit$ GLUEPAR) (texit$ K-GLUE) [0 0 0 0 0])
(texit--def-params texit--mu-params (texit$ MUPAR) (texit$ K-MU) [0 0 0 0 0])
(texit--def-params texit--toks-params (texit$ TOKSPAR) (texit$ K-TOKS) nil)

;; The literal indices used in early functions above must agree.
(cl-assert (= 43 (texit--par "globaldefs")))
(cl-assert (= 45 (texit--par "escapechar")))
(cl-assert (= 48 (texit--par "endlinechar")))

;;;; Fresh state

(defun texit--init-state ()
  "Create a fresh INITEX-like state."
  (let ((n (max 65536 (* 2 texit--cs-next))))
    (setq texit--eqtb (make-vector n nil)
          texit--level (make-vector n 0)
          texit--stamp (make-vector n -1)))
  (fillarray texit--level 0)
  (cl-loop for i from (texit$ COUNT) below (texit$ GLUEPAR) do (aset texit--eqtb i 0))
  (cl-loop for i from (texit$ GLUEPAR) below (texit$ TOKSPAR)
           do (aset texit--eqtb i texit--zero-glue))
  (dotimes (c 256)
    (let ((letter (or (and (>= c ?a) (<= c ?z)) (and (>= c ?A) (<= c ?Z)))))
      (aset texit--eqtb (+ (texit$ CATCODE) c) (if (or letter (and (> c 191) (/= c 215) (/= c 247))) 11 12))
      (aset texit--eqtb (+ (texit$ LCCODE) c) (if letter (downcase c) 0))
      (aset texit--eqtb (+ (texit$ UCCODE) c) (if letter (upcase c) 0))
      (aset texit--eqtb (+ (texit$ SFCODE) c) (if (and (>= c ?A) (<= c ?Z)) 999 1000))
      (aset texit--eqtb (+ (texit$ MATHCODE) c)
            (cond (letter (+ #x7100 c)) ((and (>= c ?0) (<= c ?9)) (+ #x7000 c)) (t c)))
      (aset texit--eqtb (+ (texit$ DELCODE) c) -1)))
  (pcase-dolist (`(,c . ,k) '((?\\ . 0) (32 . 10) (13 . 5) (0 . 9) (127 . 15) (?% . 14) (9 . 10)))
    (aset texit--eqtb (+ (texit$ CATCODE) c) k))
  (aset texit--eqtb (+ (texit$ DELCODE) ?.) 0)
  (aset texit--eqtb (texit$ CURFONT) 0)
  (dotimes (i 48) (aset texit--eqtb (+ (texit$ FAM) i) 0))
  (dolist (e texit--initial) (aset texit--eqtb (car e) (cdr e)))
  (texit--reset-run)
  (texit--new-epoch))

(defun texit--reset-run ()
  "Reset everything but the eqtb."
  (setq texit--cur-level 0 texit--save-stack nil texit--group-type 'bottom
        texit--group-closer nil texit--toks nil texit--src [] texit--pos 0
        texit--len 0 texit--rstate 0 texit--input-stack nil texit--src-on-end nil
        texit--src-main t texit--src-name nil texit--src-beg 0
        texit--cond-stack nil texit--global nil texit--pflags 0 texit--afterassign nil
        texit--mode (texit$ VMODE) texit--inner nil texit--list nil
        texit--errors nil texit--nerrors 0 texit--steps 0 texit--unless nil
        texit--in-csname 0))

;;;; Definitions and assignments (executed by the stomach)

(defun texit--scan-definable ()
  "Return the eqtb index of the control sequence that follows."
  (let ((tk (texit--next-plain)))
    (while (= tk (texit--tok 10 32)) (setq tk (texit--next-plain)))
    (cond ((>= tk (texit$ CS)) (- tk (texit$ CS)))
          (t (texit--error "Missing control sequence inserted")
             (when (>= tk 0) (texit--unread tk))
             (texit--cs-index "inaccessible")))))

(defun texit--scan-params ()
  "Scan a macro parameter text and its opening brace.
Return (NARGS PATTERN . EXTRA) where EXTRA is a brace to append to the body."
  (let ((n 0) cur lists tk extra done)
    (while (not done)
      (setq tk (texit--next))
      (cond
       ((< tk 0) (setq done t) (texit--error "File ended while scanning definition"))
       ((>= tk (texit$ CS)) (push tk cur))
       ((= (ash tk -21) 1) (setq done t))
       ((= (ash tk -21) 2) (setq done t) (texit--error "Missing { inserted")
        (texit--unread (texit--tok 2 ?})))
       ((= (ash tk -21) 6)
        (setq tk (texit--next))
        (cond
         ((and (< tk (texit$ CS)) (>= tk 0) (= (ash tk -21) 1))
          (push tk cur) (setq extra tk done t))
         (t
          (setq n (1+ n))
          (unless (eq tk (texit--tok 12 (+ ?0 n)))
            (texit--error "Parameters must be numbered consecutively")
            (when (>= tk 0) (texit--unread tk)))
          (push (nreverse cur) lists) (setq cur nil))))
       (t (push tk cur))))
    (push (nreverse cur) lists)
    (setq lists (nreverse lists))
    (cons n (cons (and (cl-some #'identity lists) lists) extra))))

(defun texit--scan-body (nargs &optional expand)
  "Scan a macro body after its left brace."
  (if (not expand)
      (let ((depth 1) r tk)
        (while (> depth 0)
          (setq tk (if texit--toks (pop texit--toks) (texit--read-token)))
          (cond ((>= tk (texit$ CS)) (push (if (>= tk (texit$ NOX)) (- tk (texit$ NOX)) tk) r))
                ((< tk 0) (setq depth 0) (texit--error "File ended while scanning definition"))
                ((= (ash tk -21) 1) (setq depth (1+ depth)) (push tk r))
                ((= (ash tk -21) 2) (setq depth (1- depth)) (when (> depth 0) (push tk r)))
                ((= (ash tk -21) 6)
                 (let ((d (texit--next)))
                   (cond ((and (< d (texit$ CS)) (= (ash d -21) 6)) (push d r))
                         ((and (> d (texit--tok 12 ?0)) (<= d (texit--tok 12 (+ ?0 nargs))))
                          (push (texit--tok 5 (- d (texit--tok 12 ?0))) r))
                         (t (texit--error "Illegal parameter number in definition")
                            (when (>= d 0) (texit--unread d))))))
                (t (push tk r))))
        (nreverse r))
    ;; \edef: expand, then interpret parameter characters.
    (let ((in (let ((texit--keep-params t)) (texit--scan-expanded))) r tk)
      (while in
        (setq tk (pop in))
        (if (>= tk (texit$ NOX)) (push (- tk (texit$ NOX)) r)
        (if (and (< tk (texit$ CS)) (= (ash tk -21) 6) (> nargs 0))
            (let ((d (pop in)))
              (cond ((null d) (push tk r))
                    ((and (> d (texit--tok 12 ?0)) (<= d (texit--tok 12 (+ ?0 nargs))))
                     (push (texit--tok 5 (- d (texit--tok 12 ?0))) r))
                    (t (push d r))))
          (if (and (< tk (texit$ CS)) (= (ash tk -21) 6)
                   in (< (car in) (texit$ CS)) (= (ash (car in) -21) 6))
              (progn (pop in) (push tk r))
            (push tk r)))))
      (nreverse r))))

(defun texit--after-assignment ()
  (setq texit--global nil texit--pflags 0)
  (when texit--afterassign
    (texit--unread texit--afterassign)
    (setq texit--afterassign nil)))

(defun texit--do-def (global expand)
  (let* ((i (texit--scan-definable)) (g (or global texit--global))
         (flags (logand texit--pflags 5))
         (ps (texit--scan-params)) (n (car ps)) (pat (cadr ps)) (extra (cddr ps))
         (body (texit--scan-body n expand)))
    (when extra (setq body (nconc body (list extra))))
    (setq texit--global g)
    (texit--set i (vector n (texit--make-body body) flags pat))
    (texit--after-assignment)))

(texit-defp "def" (_) (texit--do-def nil nil))
(texit-defp "gdef" (_) (texit--do-def t nil))
(texit-defp "edef" (_) (texit--do-def nil t))
(texit-defp "xdef" (_) (texit--do-def t t))
(texit-defp "global" (_) (setq texit--global t) (texit--prefixed))
(texit-defp "long" (_) (setq texit--pflags (logior 1 texit--pflags)) (texit--prefixed))
(texit-defp "outer" (_) (texit--prefixed))
(texit-defp "protected" (_) (setq texit--pflags (logior 4 texit--pflags)) (texit--prefixed))

(defun texit--prefixed ()
  "Execute the command that a prefix applies to, then clear the prefix."
  (let (tok (relax (texit$ RELAX)))
    (while (progn (setq tok (texit--get-x))
                  (or (texit--space-p texit--m) (eq texit--m relax))))
    (let* ((m texit--m) (k (ash m -26)))
      (cond ((< tok 0))
            ((= k 0) (texit--error "You can't use a prefix with this")
             (setq texit--global nil texit--pflags 0)
             (texit--unread tok))
            (t (texit--execute tok m)
               (setq texit--global nil texit--pflags 0))))))

(defun texit--execute (tok m)
  "Execute the unexpandable command token TOK with meaning M (not a character)."
  (let ((k (ash m -26)) (v (texit--val m)))
    (cond
     ((= k 2) (funcall (aref texit--prims v) tok))
     ((= k 3) (texit--do-char v))
     ((= k 5) (texit--scan-optional-equals)
      (let ((x (texit--scan-int))) (texit--set v x) (texit--after-assignment)))
     ((= k 6) (texit--scan-optional-equals)
      (let ((x (texit--scan-dimen))) (texit--set v x) (texit--after-assignment)))
     ((= k 7) (texit--scan-optional-equals)
      (let ((x (texit--scan-glue))) (texit--set v x) (texit--after-assignment)))
     ((= k 8) (texit--scan-optional-equals)
      (let ((x (texit--scan-glue t))) (texit--set v x) (texit--after-assignment)))
     ((= k 9) (texit--assign-toks v))
     ((= k 10) (texit--set (texit$ CURFONT) v) (texit--after-assignment))
     ((= k 4) (texit--do-mathchar v)))))

(declare-function texit--do-char "texit-build")
(declare-function texit--do-mathchar "texit-math")
(declare-function texit--scan-font "texit-build")

(defun texit--assign-toks (i)
  "Assign the token list that follows to slot I."
  (let ((g texit--global) tok v (relax (texit$ RELAX)))
    (setq tok (texit--next-nonspace))
    (when (eq tok (texit--tok 12 ?=)) (setq tok (texit--next-nonspace)))
    (while (or (eq texit--m relax) (texit--space-p texit--m))
      (setq tok (texit--get-x)))
    (cond ((and (< texit--m (texit$ CS)) (= (ash texit--m -21) 1))
           (setq v (texit--scan-balanced)))
          ((and (>= texit--m (texit$ CS))
                (progn (setq v (texit--internal texit--m)) (eq texit--vtype 'toks))))
          (t (setq v nil) (texit--error "Missing { inserted") (texit--unread-x tok)))
    (setq texit--global g)
    (texit--set i v)
    (texit--after-assignment)))

(defun texit--let (i m)
  (texit--set i m)
  (texit--after-assignment))

(texit-defp "let" (_)
  (let ((i (texit--scan-definable)) (tk (texit--next-plain)))
    (while (= tk (texit--tok 10 32)) (setq tk (texit--next-plain)))
    (when (= tk (texit--tok 12 ?=))
      (setq tk (texit--next-plain))
      (when (= tk (texit--tok 10 32)) (setq tk (texit--next-plain))))
    (texit--let i (if (< tk 0) nil (texit--meaning tk)))))
(texit-defp "futurelet" (_)
  (let* ((i (texit--scan-definable)) (a (texit--next)) (b (texit--next)))
    (when (>= b 0) (texit--unread b))
    (when (>= a 0) (texit--unread a))
    (when (>= b (texit$ NOX)) (setq b (- b (texit$ NOX))))
    (texit--set i (if (< b 0) (texit$ RELAX) (texit--meaning b)))
    (texit--after-assignment)))

(defmacro texit--defshorthand (name kind region)
  `(texit-defp ,name (_)
     (let ((i (texit--scan-definable)) (g texit--global))
       (texit--set i (texit$ RELAX)) ; so that the number may end in the new name
       (texit--scan-optional-equals)
       (let ((n ,(if region '(texit--scan-reg) '(texit--scan-int))))
         (setq texit--global g)
         (texit--let i (+ (texit$ ,kind) n ,(if region `(texit$ ,region) 0)))))))
(texit--defshorthand "chardef" K-CHARDEF nil)
(texit--defshorthand "mathchardef" K-MATHCHAR nil)
(texit--defshorthand "countdef" K-INT COUNT)
(texit--defshorthand "dimendef" K-DIM DIMEN)
(texit--defshorthand "skipdef" K-GLUE SKIP)
(texit--defshorthand "muskipdef" K-MU MUSKIP)
(texit--defshorthand "toksdef" K-TOKS TOKS)

(defmacro texit--defreg (name type region scan)
  `(texit-defq ,name ,type (prog1 (texit--eq ,region (texit--scan-reg)) (setq texit--vtype ',type))
     (let ((g texit--global) (i (+ (texit$ ,region) (texit--scan-reg))))
       (texit--scan-optional-equals)
       (let ((v ,scan))
         (setq texit--global g)
         (texit--set i v)
         (texit--after-assignment)))))
(texit--defreg "count" int COUNT (texit--scan-int))
(texit--defreg "dimen" dim DIMEN (texit--scan-dimen))
(texit--defreg "skip" glue SKIP (texit--scan-glue))
(texit--defreg "muskip" mu MUSKIP (texit--scan-glue t))
(texit-defq "toks" toks (prog1 (texit--eq TOKS (texit--scan-reg)) (setq texit--vtype 'toks))
  (let ((g texit--global) (i (+ (texit$ TOKS) (texit--scan-reg))))
    (setq texit--global g)
    (texit--assign-toks i)))

(defun texit--scan-char-code ()
  (let ((c (texit--scan-int)))
    (if (and (>= c 0) (< c 256)) c -1)))
(defmacro texit--defcode (name region default)
  `(texit-defq ,name int
     (let ((c (texit--scan-char-code)))
       (setq texit--vtype 'int)
       (if (< c 0) ,default (texit--eq ,region c)))
     (let ((g texit--global) (c (texit--scan-char-code)))
       (texit--scan-optional-equals)
       (let ((v (texit--scan-int)))
         (setq texit--global g)
         (when (>= c 0) (texit--set (+ (texit$ ,region) c) v))
         (texit--after-assignment)))))
(texit--defcode "catcode" CATCODE 12)
(texit--defcode "lccode" LCCODE 0)
(texit--defcode "uccode" UCCODE 0)
(texit--defcode "sfcode" SFCODE 1000)
(texit--defcode "mathcode" MATHCODE 0)
(texit--defcode "delcode" DELCODE -1)

(defun texit--scan-var ()
  "Scan a variable for \\advance etc; return (INDEX . KIND) or nil."
  (let ((tok (texit--next-nonspace)) (m texit--m))
    (let ((k (if (>= tok 0) (ash m -26) 0)))
      (cond
       ((and (>= k 5) (<= k 8)) (cons (texit--val m) k))
       ((= k 2)
        (pcase (aref texit--prim-names (texit--val m))
          ("count" (cons (+ (texit$ COUNT) (texit--scan-reg)) 5))
          ("dimen" (cons (+ (texit$ DIMEN) (texit--scan-reg)) 6))
          ("skip" (cons (+ (texit$ SKIP) (texit--scan-reg)) 7))
          ("muskip" (cons (+ (texit$ MUSKIP) (texit--scan-reg)) 8))
          (_ (texit--error "You can't use this after \\advance") nil)))
       (t (texit--error "You can't use this after \\advance")
          (texit--unread-x tok) nil)))))

(defun texit--glue-add (a b)
  "Sum of glue specs A and B."
  (let ((st (aref a 1)) (sto (aref a 2)) (sh (aref a 3)) (sho (aref a 4)))
    (cond ((= sto (aref b 2)) (setq st (+ st (aref b 1))))
          ((and (< sto (aref b 2)) (/= 0 (aref b 1))) (setq st (aref b 1) sto (aref b 2))))
    (cond ((= sho (aref b 4)) (setq sh (+ sh (aref b 3))))
          ((and (< sho (aref b 4)) (/= 0 (aref b 3))) (setq sh (aref b 3) sho (aref b 4))))
    (vector (+ (aref a 0) (aref b 0)) st (if (= st 0) 0 sto) sh (if (= sh 0) 0 sho))))

(defun texit--arith (op)
  (let* ((g texit--global) (var (texit--scan-var)) (i (car var)) (k (cdr var)))
    (texit--scan-keyword "by")
    (when var
      (let ((old (aref texit--eqtb i)) new)
        (if (eq op 'advance)
            (setq new (pcase k
                        (5 (+ old (texit--scan-int)))
                        (6 (+ old (texit--scan-dimen)))
                        (_ (texit--glue-add (texit--scan-glue (= k 8)) old))))
          (let* ((n (texit--scan-int))
                 (f (if (eq op 'multiply) (lambda (x) (* x n))
                      (if (= n 0) (progn (texit--error "Arithmetic overflow") #'identity)
                        (lambda (x) (/ x n))))))
            (setq old (aref texit--eqtb i))
            (setq new (if (<= k 6) (funcall f old)
                        (vector (funcall f (aref old 0)) (funcall f (aref old 1)) (aref old 2)
                                (funcall f (aref old 3)) (aref old 4))))))
        (when (and (<= k 6) (> (abs new) (if (= k 5) 2147483647 (texit$ MAXDIMEN))))
          (texit--error "Arithmetic overflow") (setq new old))
        (setq texit--global g)
        (texit--set i new)))
    (texit--after-assignment)))
(texit-defp "advance" (_) (texit--arith 'advance))
(texit-defp "multiply" (_) (texit--arith 'multiply))
(texit-defp "divide" (_) (texit--arith 'divide))

;;;; e-TeX expressions

(defun texit--round-div (n d)
  "N/D rounded to nearest, halves away from zero."
  (if (= d 0) (progn (texit--error "Arithmetic overflow") 0)
    (let* ((neg (not (eq (< n 0) (< d 0)))) (n (abs n)) (d (abs d))
           (q (/ (+ (* 2 n) d) (* 2 d))))
      (if neg (- q) q))))

(defun texit--scan-expr (type)
  "Scan an expression of TYPE int, dim, glue or mu."
  (let ((v (texit--scan-expr-1 type)) (tok (texit--next-nonspace)))
    (unless (eq texit--m (texit$ RELAX))
      (texit--unread-x tok))
    (setq texit--vtype type)
    v))

(defun texit--expr-map (f v)
  (if (integerp v) (funcall f v)
    (vector (funcall f (aref v 0)) (funcall f (aref v 1)) (aref v 2)
            (funcall f (aref v 3)) (aref v 4))))

(defun texit--scan-factor (type)
  (let ((tok (texit--next-nonspace)))
    (if (eq tok (texit--tok 12 ?\())
        (let ((v (texit--scan-expr-1 type)))
          (setq tok (texit--next-nonspace))
          (unless (eq tok (texit--tok 12 ?\)))
            (texit--error "Missing ) inserted for expression") (texit--unread-x tok))
          v)
      (texit--unread-x tok)
      (pcase type
        ('int (texit--scan-int)) ('dim (texit--scan-dimen))
        ('glue (texit--scan-glue)) (_ (texit--scan-glue t))))))

(defun texit--scan-expr-1 (type)
  (let ((sum nil) (sign 1) term tok done)
    (while (not done)
      ;; A term.
      (setq term (texit--scan-factor type))
      (let (more)
        (setq more t)
        (while more
          (setq tok (texit--next-nonspace))
          (cond
           ((eq tok (texit--tok 12 ?*))
            (let ((n (texit--scan-factor 'int)))
              ;; Scaling: n*f/d keeps full precision.
              (setq tok (texit--next-nonspace))
              (if (eq tok (texit--tok 12 ?/))
                  (let ((d (texit--scan-factor 'int)))
                    (setq term (texit--expr-map (lambda (x) (texit--round-div (* x n) d)) term)))
                (texit--unread-x tok)
                (setq term (texit--expr-map (lambda (x) (* x n)) term)))))
           ((eq tok (texit--tok 12 ?/))
            (let ((d (texit--scan-factor 'int)))
              (setq term (texit--expr-map (lambda (x) (texit--round-div x d)) term))))
           (t (setq more nil)))))
      (when (= sign -1) (setq term (texit--expr-map #'- term)))
      (setq sum (cond ((null sum) term) ((integerp sum) (+ sum term))
                      (t (texit--glue-add term sum))))
      (cond ((eq tok (texit--tok 12 ?+)) (setq sign 1))
            ((eq tok (texit--tok 12 ?-)) (setq sign -1))
            (t (texit--unread-x tok) (setq done t))))
    sum))

(texit-defq "numexpr" int (texit--scan-expr 'int))
(texit-defq "dimexpr" dim (texit--scan-expr 'dim))
(texit-defq "glueexpr" glue (texit--scan-expr 'glue))
(texit-defq "muexpr" mu (texit--scan-expr 'mu))
(texit-defq "gluestretch" dim (prog1 (aref (texit--scan-glue) 1) (setq texit--vtype 'dim)))
(texit-defq "glueshrink" dim (prog1 (aref (texit--scan-glue) 3) (setq texit--vtype 'dim)))
(texit-defq "gluestretchorder" int (prog1 (aref (texit--scan-glue) 2) (setq texit--vtype 'int)))
(texit-defq "glueshrinkorder" int (prog1 (aref (texit--scan-glue) 4) (setq texit--vtype 'int)))
(setq texit--glue-prims '("skip" "muskip" "glueexpr" "muexpr" "lastskip"))

(texit-defq "inputlineno" int
  (let ((n 1) (i 0) (e (min texit--pos texit--len)))
    (while (< i e) (when (eq 10 (aref texit--src i)) (setq n (1+ n))) (setq i (1+ i)))
    n))
(texit-defq "currentgrouplevel" int texit--cur-level)
(texit-defq "currentgrouptype" int
  (pcase texit--group-type ('bottom 0) ('simple 1) ('hbox 2) ('vbox 4) ('align 6)
         ('math 9) ('semi 14) ('mshift 15) (_ 1)))
(texit-defq "currentiflevel" int (length texit--cond-stack))
(texit-defq "currentiftype" int 0)
(texit-defq "eTeXversion" int 2)
(texit-defq "pdftexversion" int 140)
(texit-defq "pdfelapsedtime" int 0)
(texit-defq "pdfrandomseed" int texit--seed)
(texit-defq "pdfshellescape" int 0)

;;;; Other mode independent primitives

(texit-defp "begingroup" (_) (texit--begin-group 'semi))
(texit-defp "endgroup" (_)
  (if (eq texit--group-type 'semi) (texit--end-group)
    (texit--error "Extra \\endgroup")))
(texit-defp "aftergroup" (_)
  (let ((tk (texit--next-plain)))
    (if (= texit--cur-level 0) (when (>= tk 0) (texit--unread tk))
      (push (cons 'after tk) texit--save-stack))))
(texit-defp "afterassignment" (_) (setq texit--afterassign (texit--next-plain)))
(texit-defp "ignorespaces" (_)
  (let (tok) (while (progn (setq tok (texit--get-x)) (texit--space-p texit--m)))
       (texit--unread-x tok)))
(texit-defp "uppercase" (_) (texit--shift-case (texit$ UCCODE) #'upcase))
(texit-defp "lowercase" (_) (texit--shift-case (texit$ LCCODE) #'downcase))

(defun texit--shift-case (region uni)
  (let ((toks (texit--scan-text)))
    (setq texit--toks
          (nconc
           (mapcar (lambda (tk)
                     (cond
                      ((< tk (texit$ CS))
                       (let* ((c (logand tk (texit$ CHMASK)))
                              (n (if (< c 128) (aref texit--eqtb (+ region c))
                                   (funcall uni c))))
                         (if (and n (/= n 0)) (+ (- tk c) n) tk)))
                      ((and (>= tk (+ (texit$ CS) (texit$ ACTIVE)))
                            (< tk (+ (texit$ CS) (texit$ CSBASE))))
                       (let ((n (aref texit--eqtb (+ region (- tk (texit$ CS) (texit$ ACTIVE))))))
                         (if (= n 0) tk (+ (texit$ CS) (texit$ ACTIVE) n))))
                      (t tk)))
                   toks)
           texit--toks))))

(texit-defp "message" (_) (push (texit--toks-string (texit--scan-text t)) texit--messages))
(texit-defp "errmessage" (_) (texit--error "%s" (texit--toks-string (texit--scan-text t))))
(dolist (n '("nonstopmode" "scrollmode" "batchmode" "errorstopmode"))
  (texit--add-prim n #'ignore))
(dolist (n '("show" "showbox" "showthe" "showlists"))
  (texit--add-prim n (lambda (_) (texit--next))))
(texit--add-prim "showtokens" (lambda (_) (texit--scan-text)))

(texit-defp "endinput@now" (_) nil)
(texit-defx "endinput" (_tok)
  ;; The rest of the current line is still read.
  (let ((p texit--pos))
    (while (and (< p texit--len) (/= 10 (aref texit--src p))) (setq p (1+ p)))
    (setq texit--len (min texit--len (1+ p)))))

(texit-defx "scantokens" (_tok)
  (texit--need-lbrace)
  ;; Parameter characters are doubled, as everywhere TeX shows tokens.
  (let ((s (texit--toks-string (cl-loop for tk in (texit--scan-balanced) collect tk when (= (ash tk -21) 6) collect tk))))
    (texit--open-source (concat s "\n"))
    (setq texit--src-on-end (copy-sequence (texit-p "everyeof")))))

(defun texit--scan-file-name ()
  "Scan a file name, plain or braced."
  (let ((tok (texit--next-nonspace)) cs)
    (if (and (< texit--m (texit$ CS)) (>= tok 0) (= (ash texit--m -21) 1))
        (setq cs (texit--plain-string (texit--scan-expanded)))
      (let ((q nil))
        (while (and (>= tok 0) (< tok (texit$ CS))
                    (or q (/= (ash tok -21) 10)))
          (let ((c (logand tok (texit$ CHMASK))))
            (if (= c ?\") (setq q (not q)) (push c cs)))
          (setq tok (texit--get-x)))
        (unless (texit--space-p texit--m) (texit--unread-x tok))
        (setq cs (concat (nreverse cs)))))
    (string-trim (replace-regexp-in-string "\"" "" cs))))

(declare-function texit--find-file "texit-build")
(declare-function texit--file-source "texit-build")

(texit-defx "input" (_tok)
  (let* ((name (texit--scan-file-name)) (v (gethash name texit--vfiles))
         (f (and (not v) (texit--find-file name '("" ".tex")))))
    (cond (v (texit--open-source v name))
          (f (texit--open-source (texit--file-source f) name))
          (t (texit--error "File `%s' not found" name)))))

(texit-defp "openin" (_)
  (let ((n (texit--scan-int)))
    (texit--scan-optional-equals)
    (let* ((name (texit--scan-file-name)) (v (gethash name texit--vfiles))
           (f (and (not v) (texit--find-file name '("" ".tex")))))
      (when (and (>= n 0) (< n 32))
        (aset texit--streams-in n
              (cond (v (cons v 0)) (f (cons (texit--file-source f) 0))))))))
(texit-defp "closein" (_)
  (let ((n (texit--scan-int)))
    (when (and (>= n 0) (< n 32)) (aset texit--streams-in n nil))))

(defun texit--read-line-toks (n verb)
  "Read one line (or balanced lines) from input stream N."
  (let ((st (and (>= n 0) (< n 32) (aref texit--streams-in n))) r)
    (if (null st) (list (texit--cs* "par"))
      (let* ((v (car st)) (p (cdr st)) (len (length v)) (depth 0) (first t))
        (while (and (or first (> depth 0)) (<= p len))
          (setq first nil)
          (let ((q p))
            (while (and (< q len) (/= 10 (aref v q))) (setq q (1+ q)))
            (let ((line (concat (append (cl-subseq v p q) nil))))
              (setq p (1+ q))
              (if verb
                  (setq r (nconc r (texit--str-toks line) (list (texit--tok 12 13))))
                (let ((ts (texit--tokenize (concat line "\n"))))
                  (dolist (tk ts)
                    (when (< tk (texit$ CS))
                      (pcase (ash tk -21) (1 (cl-incf depth)) (2 (cl-decf depth)))))
                  (setq r (nconc r ts)))))))
        (aset texit--streams-in n (and (< p len) (cons v p)))
        r))))

(defun texit--do-read (verb)
  (let ((g texit--global) (n (texit--scan-int)) i)
    (unless (texit--scan-keyword "to") (texit--error "Missing `to' inserted"))
    (setq i (texit--scan-definable))
    (setq texit--global g)
    (texit--set i (texit--make-macro (texit--read-line-toks n verb)))
    (texit--after-assignment)))
(texit-defp "read" (_) (texit--do-read nil))
(texit-defp "readline" (_) (texit--do-read t))

(provide 'texit-core)
;;; texit-core.el ends here
