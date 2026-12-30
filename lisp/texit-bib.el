;;; texit-bib.el --- Bibliographies from .bib files -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Does the work of BibTeX for the standard styles: plain, unsrt, abbrv and
;; alpha, and natbib's plainnat, unsrtnat and abbrvnat.  Other styles are
;; treated as the nearest of these.  `texit--make-bbl' returns the text of a
;; thebibliography environment for the works cited so far.

;;; Code:

(require 'texit-latex)
(declare-function ucs-normalize-NFD-string "ucs-normalize")

(defvar texit--citations)

(defconst texit--bib-months
  '(("jan" . "January") ("feb" . "February") ("mar" . "March") ("apr" . "April") ("may" . "May") ("jun" . "June")
    ("jul" . "July") ("aug" . "August") ("sep" . "September") ("oct" . "October") ("nov" . "November") ("dec" . "December")))
(defconst texit--bib-short-months
  '(("jan" . "Jan.") ("feb" . "Feb.") ("mar" . "Mar.") ("apr" . "Apr.") ("may" . "May") ("jun" . "June")
    ("jul" . "July") ("aug" . "Aug.") ("sep" . "Sept.") ("oct" . "Oct.") ("nov" . "Nov.") ("dec" . "Dec.")))

;;;; Reading

(defvar texit--bib-cache nil "Alist from file name to (TIME ENTRIES STRINGS).")

(defun texit--bib-value (strings)
  "Read a field value at point: pieces joined by #."
  (let ((r "") (more t))
    (while more
      (skip-chars-forward " \t\n\r")
      (setq r (concat r
                      (cond
                       ((memq (char-after) '(?{ ?\"))
                        (let* ((q (char-after)) (d 0) (beg (1+ (point))) (go t))
                          (forward-char)
                          (while (and go (not (eobp)))
                            (pcase (char-after)
                              (?\\ (forward-char))
                              (?{ (setq d (1+ d)))
                              (?} (if (and (= d 0) (eq q ?{)) (setq go nil) (setq d (1- d))))
                              (?\" (when (and (= d 0) (eq q ?\")) (setq go nil))))
                            (when (and go (not (eobp))) (forward-char)))
                          (prog1 (buffer-substring-no-properties beg (point)) (unless (eobp) (forward-char)))))
                       (t (let ((b (point))) (skip-chars-forward "^ \t\n\r,#})")
                               (let ((w (buffer-substring-no-properties b (point))))
                                 (if (string-match-p "\\`[0-9]+\\'" w) w (or (gethash (downcase w) strings) ""))))))))
      (skip-chars-forward " \t\n\r")
      (if (eq (char-after) ?#) (forward-char) (setq more nil)))
    (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " r))))

(defun texit--bib-read (file months)
  "Entries of the .bib FILE as a list of (KEY TYPE (FIELD . VALUE)...).
MONTHS defines the names of months."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((strings (make-hash-table :test #'equal)) (preamble "") entries)
      (dolist (m months) (puthash (car m) (cdr m) strings))
      (goto-char (point-min))
      (while (re-search-forward "@[ \t\n]*\\([a-zA-Z]+\\)[ \t\n]*[{(]" nil t)
        (let ((type (downcase (match-string 1))))
          (pcase type
            ("comment")
            ("preamble" (setq preamble (concat preamble (texit--bib-value strings))))
            ("string" (when (looking-at "[ \t\n]*\\([^ \t\n={}]+\\)[ \t\n]*=")
                        (goto-char (match-end 0))
                        (let ((k (downcase (match-string 1)))) (puthash k (texit--bib-value strings) strings))))
            (_ (when (looking-at "[ \t\n]*\\([^ \t\n,{}]+\\)[ \t\n]*,?")
                 (goto-char (match-end 0))
                 (let ((key (match-string 1)) fields)
                   (while (looking-at "[ \t\n\r,]*\\([^] \t\n\r={},()]+\\)[ \t\n\r]*=")
                     (goto-char (match-end 0))
                     (let ((f (downcase (match-string 1)))) (push (cons f (texit--bib-value strings)) fields)))
                   (push (cons key (cons type (nreverse fields))) entries)))))))
      (cons preamble (nreverse entries)))))

(defun texit--bib-entries (file months)
  (let* ((time (file-attribute-modification-time (file-attributes file))) (key (cons file (length (cdr (car months))))) (c (assoc key texit--bib-cache)))
    (unless (and c (equal (nth 1 c) time))
      (setq c (list key time (texit--bib-read file months)))
      (setf (alist-get key texit--bib-cache nil nil #'equal) (cdr c)))
    (nth 2 c)))

;;;; Names

(defun texit--bib-split (s sep)
  "Split S at the regexp SEP outside braces."
  (let ((i 0) (b 0) (d 0) r)
    (while (< i (length s))
      (pcase (aref s i)
        (?{ (setq d (1+ d) i (1+ i))) (?} (setq d (1- d) i (1+ i)))
        (_ (if (and (= d 0) (eq i (string-match sep s i))) (progn (push (substring s b i) r) (setq i (match-end 0) b i)) (setq i (1+ i))))))
    (nreverse (cons (substring s b) r))))

(defun texit--bib-lower-p (w)
  "Non-nil if the word W counts as a `von' part."
  (let ((case-fold-search nil) (i 0) (d 0) (r 'none))
    (while (and (eq r 'none) (< i (length w)))
      (let ((c (aref w i)))
        (cond ((and (= c ?{) (= d 0) (< (1+ i) (length w)) (= (aref w (1+ i)) ?\\))
               (setq r (and (string-match "\\\\\\(?:[a-zA-Z]+[ {]*\\|[^a-zA-Z][ {]*\\)\\([a-zA-Z]\\)" w i) (let ((ch (aref (match-string 1 w) 0))) (= ch (downcase ch))))))
              ((= c ?{) (setq d (1+ d))) ((= c ?}) (setq d (1- d)))
              ((and (= d 0) (/= (upcase c) (downcase c))) (setq r (= c (downcase c)))))
        (setq i (1+ i))))
    (eq r t)))

(defun texit--bib-name (s)
  "Split the name S into (FIRST VON LAST JR), each a list of words."
  (let* ((parts (mapcar #'string-trim (texit--bib-split s ","))) (words (lambda (x) (delete "" (texit--bib-split x "[ ~]+")))) (w (funcall words (car parts))))
    (if (cdr parts)
        (let (von) (while (and (cdr w) (texit--bib-lower-p (car w))) (push (pop w) von))
             (list (funcall words (or (if (nth 2 parts) (nth 2 parts) (nth 1 parts)) "")) (nreverse von) w (and (nth 2 parts) (funcall words (nth 1 parts)))))
      (let (first von)
        (while (and (cdr w) (not (texit--bib-lower-p (car w)))) (push (pop w) first))
        (if (null (cdr w)) (list (nreverse first) nil w nil)
          (let ((n (cl-position-if #'texit--bib-lower-p (butlast w) :from-end t)))
            (setq von (take (1+ (or n -1)) w) w (nthcdr (1+ (or n -1)) w))
            (list (nreverse first) von w nil)))))))

(defun texit--bib-names (s) (mapcar #'texit--bib-name (mapcar #'string-trim (texit--bib-split s "[ \t\n]+and[ \t\n]+"))))

(defun texit--bib-initial (w)
  "Initial of the word W, keeping hyphens."
  (mapconcat (lambda (p) (cond ((string-prefix-p "{\\" p) (concat (if (string-match "\\`{[^}]*}\\|\\`{\\\\[^}]*}+" p) (match-string 0 p) p) "."))
                               ((string-match "[[:alpha:]]" p) (concat (match-string 0 p) ".")) (t p)))
             (texit--bib-split w "-") "-"))

(defun texit--bib-join (words)
  "Join WORDS with ties as BibTeX does."
  (let ((n (length words)))
    (cond ((< n 2) (or (car words) ""))
          (t (let ((s (car words)))
               (cl-loop for w in (cdr words) for i from 1
                        do (setq s (concat s (if (or (= i (1- n)) (and (= i 1) (< (length (car words)) 3))) "~" " ") w)))
               s)))))

(defun texit--bib-before-name (s)
  "S with a tie after it if it is short, else a space."
  (concat s (if (< (length (replace-regexp-in-string "{\\\\[^}]*}" "x" s)) 3) "~" " ")))

(defun texit--bib-format-name (n abbrev)
  (let ((f (if abbrev (mapcar #'texit--bib-initial (nth 0 n)) (nth 0 n))) (von (nth 1 n)) (last (nth 2 n)) (jr (nth 3 n)))
    (concat (if f (texit--bib-before-name (texit--bib-join f)) "") (if von (texit--bib-before-name (texit--bib-join von)) "") (texit--bib-join last) (if jr (concat ", " (texit--bib-join jr)) ""))))

(defun texit--bib-format-names (s abbrev)
  (let* ((l (texit--bib-names s)) (n (length l)))
    (cl-loop for x in l for i from 1 for t1 = (texit--bib-format-name x abbrev)
             concat (cond ((= i 1) t1) ((and (= i n) (equal (nth 2 x) '("others"))) " et~al.") ((< i n) (concat ", " t1)) ((= n 2) (concat " and " t1)) (t (concat ", and " t1))))))

;;;; Text

(defun texit--bib-lowercase (s)
  "Lower-case the title S except its first letter and what is in braces."
  (let ((i 0) (d 0) (start t) (o (copy-sequence s)))
    (while (< i (length s))
      (let ((c (aref s i)))
        (cond ((= c ?{) (setq d (1+ d) start nil)) ((= c ?}) (setq d (1- d)))
              ((and (= c ?\\) (string-match "\\\\[a-zA-Z]+" s i) (= (match-beginning 0) i)) (setq i (1- (match-end 0))))
              ((> d 0))
              ((= c ?:) (setq start 'colon))
              ((memq c '(?\s ?~)))
              (t (unless start (aset o i (downcase c))) (setq start nil)))
        (setq i (1+ i))))
    o))

(defun texit--bib-sortable (s)
  (let ((s (replace-regexp-in-string "\\\\[a-zA-Z]+ *\\|\\\\." "" (or s ""))))
    (downcase (string-trim (replace-regexp-in-string " +" " " (replace-regexp-in-string "[-~]" " " (replace-regexp-in-string "[^-~ [:alnum:]]" "" (texit--bib-ascii s))))))))

(defun texit--bib-ascii (s)
  "S without accents."
  (require 'ucs-normalize)
  (if (string-match-p "[[:nonascii:]]" s) (replace-regexp-in-string "[\u0300-\u036f]" "" (ucs-normalize-NFD-string s)) s))

(defun texit--bib-end (s)
  "S with a period at its end if it needs one."
  (if (or (string-empty-p s) (string-match-p "[.?!][}'\"]*\\'" s)) s (concat s ".")))

(defun texit--bib-pages (p)
  (if (string-match-p "[-,+]" p) (cons "pages" (replace-regexp-in-string "\\([^-]\\)-\\([^-]\\)" "\\1--\\2" p)) (cons "page" p)))

(defun texit--bib-tie (word s) (concat word (if (< (length s) 3) "~" " ") s))

;;;; Entries

(defvar texit--bib-suffixes nil "Alist from key to the letter that tells it from others.")

(defun texit--bib-blocks (e abbrev nat)
  "The blocks of entry E, each a list of sentences.
ABBREV asks for initials, NAT for the additions of natbib's styles."
  (cl-labels
      ((g (f) (let ((v (cdr (assoc f (cddr e))))) (and v (not (string-empty-p v)) v)))
       (names (f) (and (g f) (texit--bib-format-names (g f) abbrev)))
       (eds () (and (g "editor") (concat (names "editor") (if (cdr (texit--bib-names (g "editor"))) (if abbrev ", editors" ", editors") (if abbrev ", editor" ", editor")))))
       (com (&rest l) (let ((l (delq nil l))) (and l (string-join l ", "))))
       (em (s) (and s (format (if nat "\\emph{%s}" "{\\em %s}") s)))
       (title () (and (g "title") (texit--bib-lowercase (g "title"))))
       (year () (and (not (string-empty-p (texit--bib-year e)))
                     (concat (texit--bib-year e) (let ((x (and nat (cdr (assoc (car e) texit--bib-suffixes))))) (if (member x '(nil "")) "" (format "{\\natexlab{%s}}" x))))))
       (date () (if (year) (if (g "month") (concat (g "month") " " (year)) (year)) (g "month")))
       (vol (&optional mid) (cond ((g "volume") (concat (texit--bib-tie (if mid "volume" "Volume") (g "volume")) (if (g "series") (concat " of " (em (g "series"))) "")))))
       (numser (&optional mid) (cond ((g "volume") nil)
                                     ((g "number") (concat (texit--bib-tie (if mid "number" "Number") (g "number")) (if (g "series") (concat " in " (g "series")) "")))
                                     (t (g "series"))))
       (edition (&optional mid) (and (g "edition") (concat (if mid (downcase (g "edition")) (capitalize (g "edition"))) " edition")))
       (chap-pages () (if (g "chapter") (com (texit--bib-tie (if (g "type") (downcase (g "type")) "chapter") (g "chapter")) (pages)) (pages)))
       (pages () (and (g "pages") (let ((p (texit--bib-pages (g "pages")))) (texit--bib-tie (car p) (cdr p)))))
       (in-ed-book () (and (g "booktitle") (if (g "editor") (concat "In " (eds) ", " (em (g "booktitle"))) (concat "In " (em (g "booktitle"))))))
       (proc-end () (if (g "address") (list (com (g "address") (date)) (com (g "organization") (g "publisher"))) (list (com (g "organization") (g "publisher") (date)))))
       (tail () (delq nil (append (when nat (list (and (g "isbn") (list (concat "ISBN " (g "isbn")))) (and (g "issn") (list (concat "ISSN " (g "issn"))))
                                                  (and (g "doi") (list (format "\\doi{%s}" (g "doi")))) (and (g "url") (list (format "URL \\url{%s}" (g "url"))))))
                                  (list (and (g "note") (list (g "note"))))))))
    (append
     (pcase (nth 1 e)
       ("article" (list (list (names "author")) (list (title))
                        (list (let* ((vnp (concat (or (g "volume") "") (if (g "number") (format (if nat "\\penalty0 (%s)" "(%s)") (g "number")) "")
                                                  (if (g "pages") (if (or (g "volume") (g "number")) (concat (if nat ":\\penalty0 " ":") (cdr (texit--bib-pages (g "pages")))) (pages)) ""))))
                                (com (em (g "journal")) (and (not (string-empty-p vnp)) vnp) (date))))))
       ((or "book" "inbook")
        (let ((in (equal (nth 1 e) "inbook")))
          (list (list (or (names "author") (eds))) (list (com (em (g "title")) (vol t) (and in (chap-pages))))
                (list (numser) (com (g "publisher") (g "address") (edition t) (date))))))
       ("booklet" (list (list (names "author")) (list (title)) (list (com (g "howpublished") (g "address") (date)))))
       ("incollection" (list (list (names "author")) (list (title))
                             (list (com (in-ed-book) (vol t) (numser t) (chap-pages)) (com (g "publisher") (g "address") (edition t) (date)))))
       ((or "inproceedings" "conference") (list (list (names "author")) (list (title))
                                                (let ((p (proc-end)))
                                                  (if (g "address") (cons (com (in-ed-book) (vol t) (numser t) (pages) (car p)) (cdr p))
                                                    (cons (com (in-ed-book) (vol t) (numser t) (pages)) p)))))
       ("manual"
        (if nat (list (list (names "author")) (list (em (g "title"))) (list (com (g "organization") (g "address") (edition t) (date))))
          (let* ((a (g "author")) (o (and a (com (g "organization") (g "address")))) (o (or o (and (not a) (not (g "organization")) (g "address")))) (ti (em (g "title"))))
            (cons (list (or (names "author") (com (g "organization") (g "address"))))
                  (if o (list (list ti) (list (com o (edition t) (date)))) (list (list (com ti (edition t) (date)))))))))
       ((or "mastersthesis" "thesis") (list (list (names "author")) (list (title)) (list (com (or (g "type") "Master's thesis") (or (g "school") (g "institution")) (g "address") (date)))))
       ("phdthesis" (list (list (names "author")) (list (em (g "title"))) (list (com (or (g "type") "PhD thesis") (g "school") (g "address") (date)))))
       ("proceedings" (list (list (or (eds) (g "organization"))) (list (com (em (g "title")) (vol t) (numser t) (and (g "address") (com (g "address") (date))))
                                                                       (if (g "address") (com (and (g "editor") (g "organization")) (g "publisher")) (com (and (g "editor") (g "organization")) (g "publisher") (date))))))
       ("techreport" (list (list (names "author")) (list (title)) (list (com (if (g "number") (texit--bib-tie (or (g "type") "Technical Report") (g "number")) (or (g "type") "Technical report")) (g "institution") (g "address") (date)))))
       ("unpublished" (list (list (names "author")) (list (title)) (list (com (g "note") (date)))))
       (_ (list (list (names "author")) (list (title)) (list (com (g "howpublished") (and (g "eprint") (format "%s:%s" (or (g "archiveprefix") "arXiv") (g "eprint"))) (date))))))
     (if (equal (nth 1 e) "unpublished") nil (tail)))))

(defun texit--bib-year (e) (or (cdr (assoc "year" (cddr e))) (let ((d (cdr (assoc "date" (cddr e))))) (and d (string-match "[0-9]\\{4\\}" d) (match-string 0 d))) ""))
(defun texit--bib-people (e) (let ((f (cddr e))) (or (cdr (assoc "author" f)) (cdr (assoc "editor" f)))))
(defun texit--bib-organization (e)
  "Name of the organization that E is listed under if it has no people."
  (let ((o (cdr (assoc "organization" (cddr e))))) (and o (not (texit--bib-people e)) (replace-regexp-in-string "\\`The +" "" o))))
(defun texit--bib-prefix (s n)
  "The first N letters of S, where {\\\\...} is one letter."
  (let ((i 0) (r ""))
    (while (and (> n 0) (< i (length s)))
      (cond ((eq i (string-match "{\\\\\\(?:[^{}]\\|{[^{}]*}\\)*}" s i)) (setq r (concat r (match-string 0 s)) i (match-end 0) n (1- n)))
            ((memq (aref s i) '(?{ ?})) (setq i (1+ i)))
            (t (setq r (concat r (substring s i (1+ i))) i (1+ i) n (1- n)))))
    r))

(defun texit--bib-alpha-label (e)
  (let* ((p (texit--bib-people e)) (ns (and p (texit--bib-names p))) (y (texit--bib-year e))
         (ini (lambda (n) (mapconcat (lambda (w) (texit--bib-prefix w 1)) (append (nth 1 n) (nth 2 n)) ""))))
    (concat (cond ((null ns) (texit--bib-prefix (or (texit--bib-organization e) (car e)) 3))
                  ((null (cdr ns)) (if (cdr (append (nth 1 (car ns)) (nth 2 (car ns)))) (funcall ini (car ns)) (texit--bib-prefix (car (nth 2 (car ns))) 3)))
                  (t (concat (cl-loop for n in (take (if (> (length ns) 4) 3 4) ns) concat (if (equal (nth 2 n) '("others")) "{\\etalchar{+}}" (funcall ini n))) (if (> (length ns) 4) "{\\etalchar{+}}" ""))))
            (if (>= (length y) 2) (substring y -2) y))))

(defun texit--bib-short-names (e)
  "Names of E for an author-year citation."
  (let* ((p (texit--bib-people e)) (ns (and p (texit--bib-names p))) (f (lambda (n) (concat (if (nth 1 n) (texit--bib-before-name (texit--bib-join (nth 1 n))) "") (texit--bib-join (nth 2 n))))))
    (cond ((null ns) (or (texit--bib-organization e) (car e))) ((null (cdr ns)) (funcall f (car ns)))
          ((and (null (cddr ns)) (not (equal (nth 2 (cadr ns)) '("others")))) (concat (funcall f (car ns)) " and " (funcall f (cadr ns))))
          (t (concat (funcall f (car ns)) " et~al.")))))

(defun texit--bib-all-names (e)
  "All names of E if its short form for citations leaves some out."
  (let ((ns (let ((p (texit--bib-people e))) (and p (texit--bib-names p)))))
    (if (or (null (cddr ns)) (equal (nth 2 (car (last ns))) '("others"))) ""
      (cl-loop for (n . more) on ns for i from 0
               concat (concat (cond ((= i 0) "") (more ", ") (t ", and ")) (if (nth 1 n) (texit--bib-before-name (texit--bib-join (nth 1 n))) "") (texit--bib-join (nth 2 n)))))))

(defun texit--make-bbl (files)
  "Text of the bibliography made from the .bib FILES for what is cited."
  (let* ((style (or (texit--u U-BIBSTYLE) "plain")) (style (if (stringp style) style "plain"))
         (nat (string-match-p "nat\\|apa\\|agsm\\|chicago\\|authoryear" style)) (abbrev (string-match-p "abbrv\\|ieee\\|aps\\|acm\\|siam\\|phys\\|JHEP\\|elsarticle" style))
         (alpha (string-match-p "alpha" style)) (unsorted (string-match-p "unsrt\\|ieee\\|aps\\|phys\\|JHEP" style))
         (table (make-hash-table :test #'equal)) (order nil) (pre "") entries)
    (dolist (f files)
      (let ((r (texit--bib-entries f (if abbrev texit--bib-short-months texit--bib-months))))
        (setq pre (concat pre (car r)))
        (dolist (e (cdr r)) (unless (gethash (downcase (car e)) table) (puthash (downcase (car e)) e table) (push e order)))))
    (dolist (k (reverse texit--citations))
      (if (equal k "*") (dolist (e (reverse order)) (cl-pushnew e entries :test #'eq))
        (let ((e (gethash (downcase k) table)))
          (when e
            ;; The key is spelled as in the citation.
            (cl-pushnew (cons k (cdr e)) entries :test (lambda (a b) (equal (car a) (car b))))
            (let ((x (cdr (assoc "crossref" (cddr e)))))
              (when (and x (gethash (downcase x) table))
                (let ((p (gethash (downcase x) table)))
                  (setcar entries (append (car entries) (delq nil (mapcar (lambda (f) (cond ((equal (car f) "title") (and (not (assoc "booktitle" (cddr e))) (cons "booktitle" (cdr f)))) ((assoc (car f) (cddr e)) nil) (t f))) (cddr p))))))))))))
    (setq entries (nreverse entries))
    (let ((labels (and alpha (mapcar (lambda (e) (cons (car e) (texit--bib-alpha-label e))) entries))))
      (unless unsorted
        (setq entries (sort entries (lambda (a b) (string< (texit--bib-key a labels abbrev nat) (texit--bib-key b labels abbrev nat))))))
      ;; Tell equal labels apart with letters.
      (when (or alpha nat)
        (let ((lab (lambda (e) (if alpha (cdr (assoc (car e) labels)) (concat (texit--bib-short-names e) (texit--bib-year e))))) (count (make-hash-table :test #'equal)) (seen (make-hash-table :test #'equal)) r)
          (dolist (e entries) (cl-incf (gethash (funcall lab e) count 0)))
          (dolist (e entries)
            (let ((l (funcall lab e))) (push (cons (car e) (if (> (gethash l count) 1) (char-to-string (+ ?a (1- (cl-incf (gethash l seen 0))))) "")) r)))
          (setq texit--bib-suffixes r))))
    (let* ((alphas (and alpha (mapcar (lambda (e) (concat (texit--bib-alpha-label e) (cdr (assoc (car e) texit--bib-suffixes)))) entries)))
           (widest (if alpha (or (car (sort (copy-sequence alphas) (lambda (a b) (> (length a) (length b))))) "") (make-string (length (number-to-string (max 1 (length entries)))) ?9))))
      (concat pre "\\providecommand{\\etalchar}[1]{$^{#1}$}\\providecommand{\\natexlab}[1]{#1}\\providecommand{\\doi}[1]{doi: #1}\\providecommand{\\url}[1]{\\texttt{#1}}\n"
              "\\begin{thebibliography}{" (if (string-match-p "\\`9+\\'" widest) (number-to-string (max 1 (length entries))) widest) "}\n"
              (cl-loop for e in entries for i from 0
                       concat (concat "\n\\bibitem" (cond (alpha (format "[%s]" (nth i alphas)))
                                                          (nat (format "[%s(%s%s)%s]" (texit--bib-short-names e) (texit--bib-year e)
                                                                       (let ((x (cdr (assoc (car e) texit--bib-suffixes)))) (if (member x '(nil "")) "" (format "{\\natexlab{%s}}" x))) (texit--bib-all-names e))) (t ""))
                                      "{" (car e) "}\n"
                                      (mapconcat (lambda (b) (mapconcat #'texit--bib-end (delq nil b) " "))
                                                 (cl-remove-if (lambda (b) (null (delq nil (copy-sequence b)))) (texit--bib-blocks e abbrev nat)) "\n\\newblock ")
                                      "\n"))
              "\n\\end{thebibliography}\n"))))

(defun texit--bib-key (e labels abbrev nat)
  "String that entry E is sorted by."
  (concat (if labels (texit--bib-sortable (cdr (assoc (car e) labels))) "") "    "
          (let ((p (texit--bib-people e)))
            (if p (mapconcat (lambda (n) (concat (texit--bib-sortable (string-join (append (nth 1 n) (nth 2 n)) " "))
                                                 (if (nth 0 n) (concat "  " (texit--bib-sortable (string-join (if abbrev (mapcar #'texit--bib-initial (nth 0 n)) (nth 0 n)) " "))) "")
                                                 (if (nth 3 n) (concat "  " (texit--bib-sortable (string-join (nth 3 n) " "))) "")))
                             (texit--bib-names p) "   ")
              (texit--bib-sortable (or (texit--bib-organization e) (car e)))))
          "    " (texit--bib-year e) "    "
          (if nat (downcase (car e)) (texit--bib-sortable (replace-regexp-in-string "\\`\\(?:A\\|An\\|The\\) " "" (or (cdr (assoc "title" (cddr e))) ""))))))

(provide 'texit-bib)
;;; texit-bib.el ends here
