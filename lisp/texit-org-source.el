;;; texit-org-source.el --- Org buffers for the live views -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Brett Viren
;; Author: Brett Viren
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Translates an Org buffer to LaTeX block by block, see texit-source.el.
;; The transcoders are those of Org's LaTeX back-end, with the user's
;; settings.  What needs a look at the whole document is done here: links
;; within it, footnotes and which subtrees to leave out.  Nothing is
;; evaluated; results of Babel blocks appear as they are in the buffer.

;;; Code:

(require 'texit-source)
(require 'texit-preview)
(require 'texit-org)
(require 'org-macro)
(require 'oc)

;;;; Back-end

(defvar texit-org--links nil "While translating: hash from names in the buffer to labels.")
(defvar texit-org--footnotes nil "While translating: alist from footnote label to its text.")
(defvar texit-org--deps nil)
(defvar texit-org--exports nil)
(defvar texit-org--all-code nil "Non-nil to translate source blocks also if they are not exported.")
(defvar texit-org--cites nil "Non-nil if citations are left to natbib.")

(defun texit-org--normalize (s) (downcase (string-trim (replace-regexp-in-string "[ \t\n]+" " " (replace-regexp-in-string "\\[[0-9%/]*\\]" "" s)))))
(defun texit-org--heading-label (title) (concat "org:" (replace-regexp-in-string "[^a-z0-9]+" "-" (texit-org--normalize title))))

(defun texit-org--call (type obj contents info)
  "What Org's LaTeX back-end makes of OBJ, which has TYPE."
  (funcall (cdr (assq type (plist-get info :texit-transcoders))) obj contents info))

(defun texit-org--headline (h contents info)
  "Transcode headline H with a label by which links find it."
  (let ((s (texit-org--call 'headline h contents info)) (at (org-element-property :texit-at h)))
    (when (and at (string-match "\\`\\\\[a-z]+\\*?{\\(\\)}" s))
      (setq s (replace-match "\\texithere{}" t t s 1))
      (put-text-property 0 (string-search "\n" s) 'texit-at at s))
    (replace-regexp-in-string "\n+\\'" (lambda (m) (concat (format "\n\\label{%s}" (texit-org--heading-label (org-element-property :raw-value h))) m)) s t t)))

(defun texit-org--item (item contents info)
  "Transcode ITEM; one without text gets a place for the cursor."
  (let ((at (org-element-property :texit-at item)))
    (texit-org--call 'item item (if (and at (string-blank-p (or contents ""))) (propertize "\\texithere{}" 'texit-at at) contents) info)))

(defun texit-org--resolve (name)
  (let ((l (or (gethash (texit-org--normalize (string-remove-prefix "*" name)) texit-org--links) (gethash name texit-org--links)))) (push (cons name l) texit-org--deps) l))

(defun texit-org--link (link desc info)
  "Transcode LINK, resolving those within the document."
  (let ((type (org-element-property :type link)) (path (org-element-property :path link)))
    (if (not (member type '("fuzzy" "custom-id" "id" "radio" "coderef"))) (texit-org--call 'link link desc info)
      (let ((label (cond ((equal type "coderef") nil) (t (texit-org--resolve (if (equal type "custom-id") (concat "#" path) path))))))
        (cond ((null label) (or desc (format "\\textit{%s}" (org-latex-plain-text path info))))
              (desc (format "\\hyperref[%s]{%s}" label desc))
              (t (format "\\ref{%s}" label)))))))

(defun texit-org--footnote (ref _contents info)
  "Transcode the footnote reference REF."
  (let* ((label (org-element-property :label ref)) (inline (eq (org-element-property :type ref) 'inline))
         (text (and label (cdr (assoc label texit-org--footnotes)))))
    (cond
     (inline (format "\\footnote{%s}" (string-trim (org-export-data (org-element-contents ref) info))))
     (text
      (let* ((tree (texit-org--parse text)) (s (progn (texit-org--annotate tree) (string-trim (let ((info (texit-org--prepare tree info))) (org-export-data (plist-get info :parse-tree) info))))))
        ;; Positions are relative to the definition.
        (concat "\\footnote{" (propertize s 'texit-note label) "}")))
     (t (format "\\footnote{%s}" (org-latex-plain-text (concat "Undefined footnote " (or label "")) info))))))

(defun texit-org--exports-of (params)
  "The :exports setting in the header arguments PARAMS of a block."
  (if (and params (string-match ":exports +\\([a-z]+\\)" params)) (match-string 1 params) (or (cdr (assq :exports org-babel-default-header-args)) "code")))

(defun texit-org--src (block contents info)
  "Transcode source BLOCK if it is to be exported."
  (if (and (not texit-org--all-code) (member (texit-org--exports-of (org-element-property :parameters block)) '("none" "results"))) ""
    (texit-org--engraved (texit-org--call 'src-block block contents info) info
                         (lambda () (goto-char (org-element-property :post-affiliated block)) (forward-line) (point)) (org-element-property :end block))))

(defun texit-org--engraved (s info start end)
  "Mark where the characters of coloured program text S come from.
S is what the `engraved' back-end made.  The text itself is in the current
buffer after the position that START returns, and before END."
  (if (not (and end (eq (plist-get info :latex-src-block-backend) 'engraved)
                (string-match "\\\\begin{Verbatim}.*\n\\|\\\\Verb\\(?:\\[.*?\\]\\)?{" s)))
      s
    (let* ((p (match-end 0)) (e (or (string-search "\n\\end{Verbatim}" s p) (length s))) c)
      (setq s (copy-sequence s))
      (save-excursion
        (goto-char (funcall start))
        (let (from to at)
          (cl-flet ((mark () (when from (put-text-property from to 'texit-pos (1- at) s))))
            (while (setq c (texit--command-char s p e))
              (skip-chars-forward " \t\n")
              ;; Org takes out the comma that protects a line.
              (when (and (eq (char-after) ?,) (/= (car c) ?,)) (forward-char))
              (when (and (< (point) end) (eq (char-after) (car c)))
                (if (/= (aref s (nth 1 c)) (car c)) ; \char and its number
                    (put-text-property (nth 1 c) (1+ (nth 1 c)) 'texit-at (1- (point)) s)
                  (if (and from (= (nth 1 c) to) (= (- (point) at) (- to from))) (setq to (1+ to))
                    (mark) (setq from (nth 1 c) to (1+ from) at (point))))
                (forward-char))
              (setq p (nth 2 c)))
            (mark))))
      s)))

(defun texit-org--inline-src (obj contents info)
  (let ((end (org-element-property :end obj)))
    (if (and end (save-excursion (goto-char end) (looking-at "{{{results("))) ""
      (texit-org--engraved (texit-org--call 'inline-src-block obj contents info) info
                           (lambda () (goto-char (org-element-property :begin obj)) (when (looking-at "src_[^][ \t\n{}]+\\(?:\\[[^]]*\\]\\)?{") (goto-char (match-end 0))) (point)) end))))

(defun texit-org--citation (c contents info)
  "Transcode citation C for natbib."
  (ignore contents info)
  (format "%s{%s}" (pcase (car-safe (org-cite-citation-style c info)) ("text" "\\citet") ("author" "\\citeauthor") ("year" "\\citeyear") (_ "\\citep"))
          (mapconcat (lambda (r) (org-element-property :key r)) (org-cite-get-references c) ",")))

(defun texit-org--keyword (k contents info)
  (if (and texit-org--cites (equal (org-element-property :key k) "PRINT_BIBLIOGRAPHY"))
      (format "\\bibliographystyle{plainnat}\\bibliography{%s}" (mapconcat (lambda (f) (string-remove-suffix ".bib" f)) (plist-get info :bibliography) ","))
    (texit-org--call 'keyword k contents info)))

(org-export-define-derived-backend 'texit-live 'latex
  :filters-alist '((:filter-plain-text . texit-org--logo))
  :translate-alist '((headline . texit-org--headline) (item . texit-org--item) (link . texit-org--link) (footnote-reference . texit-org--footnote) (src-block . texit-org--src)
                     (inline-src-block . texit-org--inline-src) (keyword . texit-org--keyword) (footnote-definition . ignore)))

;;;; Positions

(defun texit-org--annotate (tree)
  "Mark the words of the text in TREE with their position (from 0)."
  (cl-labels ((walk (node)
                (let ((p (or (org-element-property :contents-begin node) (org-element-property :begin node) 1)))
                  (dolist (c (org-element-contents node))
                    (if (stringp c)
                        (progn (texit-org--mark c (1- p)) (setq p (+ p (length c))))
                      (walk c)
                      (when (org-element-type-p c 'item) (let ((tag (org-element-property :tag c))) (when tag (secondary tag c ":: "))))
                      (setq p (or (org-element-property :end c) p))))))
              (secondary (l parent _s)
                (let ((p (save-excursion (goto-char (org-element-property :begin parent)) (skip-chars-forward " \t") (skip-chars-forward "^ \t\n") (skip-chars-forward " \t") (point))))
                  (dolist (c l) (if (stringp c) (progn (texit-org--mark c (1- p)) (setq p (+ p (length c)))) (walk c) (setq p (or (org-element-property :end c) p))))))
              (titles (node)
                (org-element-map node 'headline
                  (lambda (h) (let ((p (save-excursion (goto-char (org-element-property :begin h)) (let ((r (org-element-property :raw-value h))) (if (search-forward r (line-end-position) t) (- (point) (length r)) nil)))))
                                (when p (dolist (c (org-element-property :title h)) (if (stringp c) (progn (texit-org--mark c (1- p)) (setq p (+ p (length c)))) (walk c) (setq p (or (org-element-property :end c) p))))))))))
    (walk tree) (titles tree)
    ;; Where the text of headlines and items begins: the last character before it.
    (org-element-map tree '(headline item)
      (lambda (o)
        (save-excursion
          (goto-char (org-element-property :begin o))
          (when (looking-at (if (org-element-type-p o 'headline) "\\*+[ \t]+"
                              "[ \t]*\\(?:[-+*]\\|[0-9A-Za-z]+[.)]\\)\\(?:[ \t]+\\[@[0-9A-Za-z]+\\]\\)?\\(?:[ \t]+\\[[ X-]\\]\\)?[ \t]*"))
            (org-element-put-property o :texit-at (- (match-end 0) 2))))))
    (org-element-map tree '(table paragraph src-block example-block latex-environment special-block fixed-width)
      (lambda (o)
        (let ((caps (org-element-property :caption o)) (case-fold-search t))
          (when caps
            (save-excursion
              (goto-char (org-element-property :begin o))
              (dolist (cap caps)
                (when (re-search-forward "^[ \t]*#\\+caption\\(?:\\[.*\\]\\)?:[ \t]*" (org-element-property :post-affiliated o) t)
                  (let ((p (point)))
                    ;; What is not a string knows where it is within the caption only.
                    (dolist (c (if (consp (car cap)) (car cap) cap))
                      (cond ((stringp c)
                             (let ((f (save-excursion (goto-char p) (and (search-forward (string-trim c) (line-end-position) t) (- (match-beginning 0) (- (length c) (length (string-trim-left c))))))))
                               (when f (texit-org--mark c (1- f)) (setq p (+ f (length c)))))))))))))))))) 

(defun texit-org--mark (s p)
  "Mark the words of string S, which is at offset P."
  (let ((i 0))
    (while (string-match "[^] \t\n\\\\{}$%&#_^~<>|\"'`.[-]+" s i)
      (setq i (match-end 0))
      (put-text-property (match-beginning 0) i 'texit-pos (+ p (match-beginning 0)) s))))

(defun texit-org--positions (out src)
  "Vector of the offsets in SRC that the characters of OUT come from."
  (let* ((n (length out)) (v (make-vector n nil)) (i 0) (ns (length src)))
    (while (< i n)
      (let ((e (next-single-property-change i 'texit-pos out n)) (p (get-text-property i 'texit-pos out)) (note (get-text-property i 'texit-note out)))
        (when p
          (if (or note (and (<= (+ p (- e i)) ns) (eq t (compare-strings out i e src p (+ p (- e i))))))
              (while (< i e) (aset v i p) (setq i (1+ i) p (1+ p)))
            ;; Shortened: find what is left.
            (let ((f (string-search (substring-no-properties out i e) src (min p ns)))) (when f (while (< i e) (aset v i f) (setq i (1+ i) f (1+ f)))))))
        (setq i e)))
    (setq i 0)
    (while (< i n)
      (let ((e (next-single-property-change i 'texit-at out n)) (p (get-text-property i 'texit-at out)))
        (if (and p (< p ns)) (while (< i e) (aset v i p) (setq i (1+ i))) (setq i e))))
    v))

;;;; Translating blocks

(defvar texit-org--work nil "Buffer in which blocks are parsed.")

(defun texit-org--work-buffer (keywords)
  "Buffer to parse blocks of a document with KEYWORDS in."
  (unless (buffer-live-p texit-org--work)
    (setq texit-org--work (generate-new-buffer " *texit-org*"))
    (with-current-buffer texit-org--work
      (let ((org-inhibit-startup t) (org-mode-hook nil) (text-mode-hook nil) (outline-mode-hook nil)) (delay-mode-hooks (org-mode)))
      (setq-local org-element-use-cache nil) (buffer-disable-undo)))
  (with-current-buffer texit-org--work
    (unless (equal keywords (bound-and-true-p texit-org--work-keywords))
      (erase-buffer) (insert (string-join keywords "\n") "\n")
      (let ((org-inhibit-startup t)) (org-set-regexps-and-options))
      (setq-local texit-org--work-keywords keywords)))
  texit-org--work)

(defun texit-org--parse (text)
  "Parse tree of the Org TEXT, in the work buffer."
  (erase-buffer) (insert text)
  (org-element-parse-buffer))

(defun texit-org--prepare (tree info)
  "Do to TREE what Org does before it transcodes one; return INFO for it."
  (let ((info (org-combine-plists info (list :exported-data (make-hash-table :test #'eq :size 401) :parse-tree tree))))
    ;; Footnotes are looked up in the buffer, not in this block.
    (cl-letf (((symbol-function 'org-export--missing-definitions) #'ignore)) (org-export--prune-tree tree info))
    (org-export--remove-uninterpreted-data tree info)
    (org-export--expand-links tree info)
    (plist-put info :parse-tree (org-export-filter-apply-functions (plist-get info :filter-parse-tree) tree info))))

(defun texit-org--translate (text info dir)
  "Translate the block TEXT to a `texit-block'.
INFO has the export options, DIR is the directory of the document."
  (with-current-buffer texit-org--work
    (setq default-directory dir)
    (let* ((texit-org--deps nil) (src text) (case-fold-search t))
      (erase-buffer) (insert text)
      (when (string-match-p "^[ \t]*#\\+include:" text) (ignore-errors (org-export-expand-include-keyword nil dir)))
      (when (string-search "{{{" text)
        ;; One that is not defined, perhaps because it is being typed, stays.
        (ignore-errors (org-macro-replace-all (plist-get info :texit-macros) '("TITLE" "AUTHOR" "DATE"))))
      (let* ((tree (org-element-parse-buffer)) (same (equal (buffer-substring-no-properties (point-min) (point-max)) text)) objs out)
        (when same
          (org-element-map tree '(latex-fragment latex-environment link entity code verbatim bold italic underline strike-through subscript superscript footnote-reference timestamp inline-src-block
                                                 src-block example-block fixed-width table export-block export-snippet macro target radio-target citation statistics-cookie line-break special-block keyword)
            (lambda (o) (push (list (1- (org-element-property :begin o)) (- (org-element-property :end o) 1 (or (org-element-property :post-blank o) 0)) (org-element-type o)) objs))))
        (when same (texit-org--annotate tree))
        (let ((info (texit-org--prepare tree info)))
          (setq tree (plist-get info :parse-tree))
          (setq info (plist-put info :headline-numbering (org-export--collect-headline-numbering tree info)))
          (setq out (condition-case err (org-export-data tree info)
                      (error (concat "\\texttt{" (org-latex-plain-text (error-message-string err) info) "}\n\n")))))
        (let* ((pos (texit-org--positions out src)) (notes nil) (i 0) (n (length out)) (plain (substring-no-properties out)))
          (while (< i n)
            (let ((e (next-single-property-change i 'texit-note out n)) (l (get-text-property i 'texit-note out)))
              (when l (push (list i e l) notes)
                    (let ((ft (cdr (assoc l texit-org--footnotes))) (sub (substring plain i e)) (v (make-vector (- e i) nil)))
                      (dotimes (k (- e i)) (aset v k (aref pos (+ i k))))
                      (texit-source--fill sub ft (texit-source--align sub ft v 0) 0)
                      (dotimes (k (- e i)) (aset pos (+ i k) (or (aref v k) -1)))))
              (setq i e)))
          (texit-source--align plain src pos 0) (texit-source--fill plain src pos 0)
          (dotimes (k n) (when (eql (aref pos k) -1) (aset pos k nil)))
          (make-texit-block :latex plain :pos pos :objs (nreverse objs) :notes notes :deps texit-org--deps))))))

;;;; Cutting the buffer into blocks

(defvar texit-org--note-tmp nil)
(defconst texit-org--item "[ \t]*\\(?:[-+]\\|[0-9]+[.)]\\|[A-Za-z][.)]\\)\\(?:[ \t]\\|$\\)\\|[ \t]+\\*[ \t]")

(defun texit-org--cut (info)
  "Cut the current buffer into blocks.
Return (BLOCKS NAMES NOTES MINLEVEL): BLOCKS is a list of (BEG END TEXT),
NAMES a hash from names to labels, NOTES a list of (LABEL BEG TEXT)."
  (let ((names (make-hash-table :test #'equal)) (case-fold-search t) (exclude (plist-get info :exclude-tags)) (exports "code") blocks notes (minlevel 100))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*#\\+name:[ \t]*\\(.*?\\)[ \t]*$\\|<<\\([^<>\n]+\\)>>" nil t)
        (let ((n (or (match-string-no-properties 1) (match-string-no-properties 2)))) (puthash (texit-org--normalize n) n names)))
      (goto-char (point-min))
      ;; Settings at the top show up in the title.
      (while (not (eobp))
        (let ((beg (point)))
          (cond
           ((looking-at "\\(\\*+\\)[ \t]+\\(.*\\)$")
            (let* ((level (- (match-end 1) (match-beginning 1))) (title (match-string-no-properties 2)) (tags nil))
              (when (string-match "[ \t]+:\\([[:alnum:]_@#%:]+\\):[ \t]*\\'" title) (setq tags (split-string (match-string 1 title) ":" t) title (substring title 0 (match-beginning 0))))
              (if (or (string-match-p "\\`COMMENT\\>" title) (cl-intersection tags exclude :test #'equal) (and (null (plist-get info :with-archived-trees)) (member "ARCHIVE" tags))
                      (and org-footnote-section (equal title org-footnote-section)))
                  (let ((sub (progn (forward-line) (point))))
                    (if (re-search-forward (format "^\\*\\{1,%d\\} " level) nil t) (beginning-of-line) (goto-char (point-max)))
                    (save-excursion (let ((e (point))) (goto-char sub) (while (re-search-forward "^\\[fn:\\([-_[:word:]]+\\)\\]" e t) (texit-org--note)  (push (pop texit-org--note-tmp) notes)))))
                (setq minlevel (min minlevel level))
                (forward-line)
                (while (looking-at "[ \t]*\\(?:CLOSED\\|DEADLINE\\|SCHEDULED\\):") (forward-line))
                (when (looking-at "[ \t]*:PROPERTIES:[ \t]*$")
                  (let ((s (point)))
                    (if (re-search-forward "^[ \t]*:END:[ \t]*$" nil t) (forward-line) (forward-line))
                    (save-excursion (let ((e (point)))
                                      (goto-char s) (when (re-search-forward "^[ \t]*:CUSTOM_ID:[ \t]*\\(\\S-+\\)" e t) (puthash (concat "#" (match-string-no-properties 1)) (match-string-no-properties 1) names))
                                      (goto-char s) (when (re-search-forward "^[ \t]*:ID:[ \t]*\\(\\S-+\\)" e t) (puthash (texit-org--normalize (match-string-no-properties 1)) (texit-org--heading-label title) names))))))
                ;; Not back to the heading if that is the last line and has no newline.
                (let ((p (point))) (skip-chars-forward " \t\n") (beginning-of-line) (when (< (point) p) (goto-char p)))
                (let ((ti (if (and org-todo-regexp (string-match (concat "\\`\\(?:" org-todo-regexp "\\)[ \t]+") title)) (substring title (match-end 0)) title)))
                  (setq ti (replace-regexp-in-string "\\`\\[#.\\][ \t]*" "" ti))
                  (puthash (texit-org--normalize ti) (texit-org--heading-label ti) names))
                (push (list beg (point) (buffer-substring-no-properties beg (point)) level) blocks))))
           ((looking-at "\\[fn:\\([-_[:word:]]+\\)\\]") (texit-org--note) (push (pop texit-org--note-tmp) notes))
           (t
            (let ((list (looking-at texit-org--item)) (go t) (keep t))
              (when (looking-at "[ \t]*#\\+results\\(?:\\[.*?\\]\\)?:") (setq keep (member exports '("results" "both"))))
              (while (and go (not (eobp)))
                (cond
                 ((and (> (point) beg) (looking-at "\\*+[ \t]")) (setq go nil))
                 ((looking-at "[ \t]*#\\+begin_\\(\\S-+\\)\\(.*\\)$")
                  (let ((k (regexp-quote (match-string 1))) (args (match-string-no-properties 2)))
                    (when (equal k "src") (setq exports (texit-org--exports-of args)))
                    (forward-line) (texit-org--skip-to (format "^[ \t]*#\\+end_%s" k))))
                 ((looking-at "[ \t]*\\\\begin{\\([^}]+\\)}") (let ((k (regexp-quote (match-string 1)))) (texit-org--skip-to (format "\\\\end{%s}" k)) ))
                 ((looking-at "[ \t]*:[-_[:word:]]+:[ \t]*$") (forward-line) (texit-org--skip-to "^[ \t]*:end:[ \t]*$"))
                 ((looking-at "[ \t]*$")
                  (let ((nl 0)) (while (and (not (eobp)) (looking-at "[ \t]*$")) (forward-line) (setq nl (1+ nl)))
                       (when (or (not list) (> nl 1) (not (or (looking-at "[ \t]") (looking-at texit-org--item))) (looking-at "\\*+[ \t]")) (setq go nil))
                       (when (and (not go) (not (eobp)) (string-blank-p (buffer-substring beg (point)))) (setq beg beg))))
                 (t (unless list (when (looking-at texit-org--item) (setq list t))) (forward-line))))
              (when keep (push (list beg (point) (buffer-substring-no-properties beg (point))) blocks))))))))
    (let ((minlevel (if (= minlevel 100) 1 minlevel)) (h (plist-get info :headline-levels)))
      (list (texit-org--join-low (nreverse blocks) (+ minlevel -1 (if (integerp h) h 3))) names (nreverse notes) minlevel))))

(defun texit-org--join-low (blocks deepest)
  "Join headings below level DEEPEST in BLOCKS with what follows them.
Org makes lists of these, so they cannot be translated one by one."
  (let (r)
    (while blocks
      (let* ((b (pop blocks)))
        (when (and (nth 3 b) (> (nth 3 b) deepest))
          (while (and blocks (not (and (nth 3 (car blocks)) (<= (nth 3 (car blocks)) deepest))))
            (let ((c (pop blocks)))
              ;; What was left out in between becomes blank, to keep the positions.
              (setq b (list (nth 0 b) (nth 1 c)
                            (concat (nth 2 b) (replace-regexp-in-string "[^\n]" " " (buffer-substring-no-properties (nth 1 b) (nth 0 c))) (nth 2 c)) (nth 3 b))))))
        (push b r)))
    (nreverse r)))

(defun texit-org--skip-to (re)
  "Go to the line after the next that matches RE, unless a heading comes first."
  (let ((p (point)))
    (if (and (re-search-forward (concat "\\(" re "\\)\\|^\\*+[ \t]") nil t) (match-beginning 1)) (forward-line) (goto-char p) (forward-line))))

(defun texit-org--note ()
  "Read the footnote definition at the beginning of this line."
  (beginning-of-line)
  (when (looking-at "\\[fn:\\([-_[:word:]]+\\)\\][ \t]*")
    (let ((l (match-string-no-properties 1)) (b (match-end 0)))
      (goto-char b)
      (if (re-search-forward "^\\(?:\\[fn:[-_[:word:]]+\\]\\|\\*+[ \t]\\)\\|^[ \t]*\n[ \t]*\n" nil t) (goto-char (match-beginning 0)) (goto-char (point-max)))
      (when (looking-at "[ \t]*\n[ \t]*\n") (skip-chars-forward " \t\n") (beginning-of-line))
      (push (list l b (buffer-substring-no-properties b (point))) texit-org--note-tmp))))

;;;; The whole document

(defvar-local texit-org--state nil "(KEY INFO HEAD TAIL HEAD-POS CACHE) of the last translation.")

(defun texit-org--info (keywords)
  "Export options for the current buffer, which has KEYWORDS."
  (let* ((backend (org-export-get-backend 'texit-live)) (org-latex-prefer-user-labels t)
         (info (org-combine-plists (org-export--get-export-attributes backend) (org-export-get-environment backend)))
         (all (org-export-get-all-transcoders 'latex)))
    (ignore keywords)
    (setq info (org-export-install-filters info))
    (org-cite-store-bibliography info)
    (org-cite-store-export-processor info)
    (setq info (plist-put info :texit-transcoders all))
    (setq info (plist-put info :latex-prefer-user-labels t))
    (setq info (plist-put info :texit-macros (progn (org-macro-initialize-templates org-export-global-macros) org-macro-templates)))
    (when (memq (car-safe (plist-get info :cite-export)) '(nil basic))
      (setq info (plist-put info :translate-alist (append '((citation . texit-org--citation)) (plist-get info :translate-alist)))
            info (plist-put info :texit-natbib t)))
    info))

(defun texit-org--title-last (s)
  "Move the title and author in document S out of the preamble.
So a change to them leaves the preamble as it was."
  (let ((case-fold-search nil) (all nil))
    (setq s (replace-regexp-in-string "^ *pdf\\(?:author\\|title\\)={.*},?\n" "" s))
    (dolist (k '("title" "author" "date"))
      (when (string-match (format "^\\\\%s{.*}\n" k) s) (push (match-string 0 s) all) (setq s (replace-match "" t t s))))
    (if (string-match "\\\\begin{document}\n" s) (replace-match (concat (match-string 0 s) (string-join (nreverse all))) t t s) s)))

(defun texit-org--code-sample ()
  "Org text with a source block for each theme of those in the current buffer.
Org looks for them to decide what the preamble has to define when the
back-end for source blocks is `engraved'."
  (let ((case-fold-search t) themes)
    (save-excursion (save-restriction (widen)
      (goto-char (point-min))
      (if (not (re-search-forward "^[ \t]*#\\+begin_src\\|\\_<src_[^][ \t\n{}]" nil t)) ""
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*#\\+attr_latex:.*:engraved-theme[ \t]+\\([^ \t\n]+\\)" nil t) (cl-pushnew (match-string-no-properties 1) themes :test #'equal))
        (concat (mapconcat (lambda (th) (format "#+attr_latex: :engraved-theme %s\n#+begin_src text\n#+end_src\n\n" th)) (sort themes #'string<) "")
                "#+begin_src text\n#+end_src\n"))))))

(defun texit-org--template (info keywords code)
  "Text around the body of the document: (HEAD . TAIL).
CODE is that of `texit-org--code-sample', or nil."
  (with-current-buffer (texit-org--work-buffer keywords)
    (let* ((tree (texit-org--parse (or code ""))) (info (org-combine-plists info (list :parse-tree tree :headline-offset 0 :headline-numbering nil :exported-data (make-hash-table :test #'eq))))
           (s (let ((org-export-time-stamp-file nil)) (org-latex-template "\0" (plist-put info :time-stamp-file nil))))
           (s (if (plist-get info :texit-natbib) (replace-regexp-in-string "\\\\begin{document}" "\\\\usepackage[round]{natbib}\n\\\\begin{document}" s t)
                (or (ignore-errors (org-cite-finalize-export s info)) s)))
           (s (texit-org--title-last s))
           (i (string-search "\0" s)))
      (cons (substring-no-properties s 0 i) (substring-no-properties s (1+ i))))))

(defun texit-org--ready ()
  "Bring `texit-org--state' up to date with the export options; return it."
  (let* ((keywords (texit-org--keywords)) (st texit-org--state) (code (and (eq org-latex-src-block-backend 'engraved) (texit-org--code-sample))) (key (list keywords org-latex-src-block-backend code)))
    (unless (and st (equal key (nth 0 st)))
      (let* ((info (texit-org--info keywords)) (tm (texit-org--template info keywords code)) (hp (make-vector (length (car tm)) nil))
             (end (save-excursion (goto-char (point-min)) (let ((e (point-min))) (while (and (not (eobp)) (looking-at "[ \t]*\\(?:#.*\\)?$")) (when (looking-at "[ \t]*#") (setq e (line-end-position))) (forward-line)) e)))
             (src (buffer-substring-no-properties (point-min) end)))
        ;; Only the title, author and date can be found in the buffer.
        (dolist (k '("title" "author" "date"))
          (when (and (string-match (format "^\\\\%s{\\(.+\\)}$" k) (car tm)))
            (let* ((b (match-beginning 1)) (e (match-end 1)) (case-fold-search t) (sb (and (string-match (format "^#\\+%s:[ \t]*\\(.*\\)$" k) src) (match-beginning 1))) (v (make-vector (- e b) nil)))
              (when sb (texit-source--align (substring (car tm) b e) (substring src sb) v sb) (texit-source--fill (substring (car tm) b e) (substring src sb) v sb)
                    (dotimes (i (- e b)) (aset hp (+ b i) (aref v i)))))))
        (setq st (list key info (car tm) (cdr tm) (make-texit-block :latex (car tm) :pos hp) (make-hash-table :test #'equal)) texit-org--state st)))
    st))

(defun texit-org-block-preamble ()
  "LaTeX preamble that the blocks of the current Org buffer need."
  (let ((head (nth 2 (texit-org--ready)))) (substring head 0 (string-search "\\begin{document}" head))))

(defun texit-org-block-latex (text)
  "LaTeX for TEXT, one element of the current Org buffer."
  (let* ((keywords (texit-org--keywords)) (st (texit-org--ready)) (info (nth 1 st)) (dir default-directory))
    (texit-org--work-buffer keywords)
    (cl-destructuring-bind (_ names notes _) (texit-org--cut info)
      (let ((texit-org--links names) (texit-org--cites (plist-get info :texit-natbib)) (texit-org--footnotes (mapcar (lambda (n) (cons (nth 0 n) (nth 2 n))) notes))
            (org-latex-prefer-user-labels t) (org-export-use-babel nil) (texit-org--all-code t))
        (texit-block-latex (texit-org--translate text (copy-sequence info) dir))))))

(defun texit-org-source-update ()
  "Return the `texit-map' of the current Org buffer."
  (let ((st (texit-org--ready)) (keywords (texit-org--keywords)) (dir default-directory))
    (cl-destructuring-bind (_ info head tail hb cache) st
      (texit-org--work-buffer keywords)
      (cl-destructuring-bind (blocks names notes minlevel) (texit-org--cut info)
        (let* ((texit-org--links names) (texit-org--cites (plist-get info :texit-natbib)) (texit-org--footnotes (mapcar (lambda (n) (cons (nth 0 n) (nth 2 n))) notes))
               (note-base (mapcar (lambda (n) (cons (nth 0 n) (nth 1 n))) notes)) (org-latex-prefer-user-labels t) (org-export-use-babel nil)
               (info (plist-put (copy-sequence info) :headline-offset (- 1 minlevel))) (fresh (make-hash-table :test #'equal))
               (i (length head)) (texts (list head)) (segs (list (list 0 (length head) (point-min) hb nil))))
          (while blocks
            (let* ((b (pop blocks)) (text (nth 2 b)) (fn (and (string-search "[fn:" text) (let ((p 0) r) (while (string-match "\\[fn:\\([-_[:word:]]+\\)\\]" text p) (setq p (match-end 0)) (push (assoc (match-string 1 text) texit-org--footnotes) r)) r)))
                   (k (list text fn minlevel)) (bl (or (gethash k fresh) (gethash k cache))))
              (when (or (null bl) (cl-some (lambda (d) (not (equal (cdr d) (let ((texit-org--deps nil)) (texit-org--resolve (car d)))))) (texit-block-deps bl)))
                (setq bl (texit-org--translate text info dir)))
              (puthash k bl fresh)
              (let ((n (length (texit-block-latex bl))))
                (when (> n 0) (push (texit-block-latex bl) texts) (push (list i (+ i n) (nth 0 b) bl note-base) segs) (setq i (+ i n))
                  ;; Org drops blank lines at the end of what it translates.
                  (let ((nl (and blocks (null (nth 3 (car blocks))) (null (nth 3 b)) (string-match "\n\\(\\(?:[ \t]*\n\\)+\\)\\'" text) (cl-count ?\n text :start (match-beginning 1)))))
                    (when nl (push (make-string nl ?\n) texts) (push (list i (+ i nl) (nth 1 b) nil nil) segs) (setq i (+ i nl))))))))
          (setf (nth 5 texit-org--state) fresh)
          (push tail texts) (push (list i (+ i (length tail)) (point-max) nil nil) segs)
          (make-texit-map :text (apply #'concat (nreverse texts)) :segs (vconcat (nreverse segs))
                          :notes (mapcar (lambda (n) (list (nth 0 n) (save-excursion (goto-char (nth 1 n)) (line-beginning-position)) (+ (nth 1 n) (length (nth 2 n))))) notes) :file (concat (file-name-sans-extension (or (buffer-file-name) (expand-file-name "untitled"))) ".tex")))))))

(provide 'texit-org-source)
;;; texit-org-source.el ends here
