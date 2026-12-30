;;; texit-fuzz.el --- Check that incremental typesetting equals typesetting afresh -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'texit)

(defun texit-fuzz-signature (doc)
  "Something that is the same for two documents that look the same."
  (texit--with-session (texit-doc-session doc)
    (mapcar (lambda (p)
              (mapcar (lambda (op) (pcase (aref op 0)
                                     ('char (list (logand (aref op 4) 1048575) (aref op 2) (aref op 3)))
                                     ('rule (list 'r (aref op 2) (aref op 3) (aref op 4) (aref op 5)))
                                     (k k)))
                      (texit--box-ops (nth 1 p))))
            (texit-doc-pages doc))))

(defvar texit-fuzz-bits
  '("x" " word" "\n\n" "\\section{New}\n" "$a_1$" "\\begin{equation}y\\end{equation}" "\\label{new}" "{" "}" "\\" "$" "%"
    "\\ref{new}" "\\footnote{Note.}" "\\begin{itemize}\\item z\\end{itemize}" "\\def\\zz{q}" "\\zz " "\\stepcounter{equation}" "\\bfseries " "\n"))

(defun texit-fuzz (file count seed)
  "Make COUNT random edits to the text of FILE; return the number of differences."
  (setq texit-debug t)
  (random (format "%s" seed))
  (let* ((text (with-temp-buffer (insert-file-contents file) (buffer-string)))
         (s (texit-session-create file)) (texit-cache-directory nil) (texit-max-steps 100000) (texit-time-limit 100) (bad 0) (start (or (texit--preamble-end text) 0)) hist)
    (texit-session-update s text)
    (dotimes (i count)
      (let* ((chunks (texit-doc-chunks (texit-session-doc s)))
             ;; Often just where two pieces meet.
             (p (if (and chunks (= 0 (random 3))) (min (length text) (max start (texit-chunk-beg (nth (random (length chunks)) chunks)))) (+ start (random (- (length text) start))))) (bit (nth (random (length texit-fuzz-bits)) texit-fuzz-bits)) (old text))
        (setq text (pcase (random 4)
                     (0 (concat (substring text 0 p) (substring text (min (length text) (+ p (random 12))))))
                     (1 (if hist (pop hist) text))
                     (_ (concat (substring text 0 p) bit (substring text p)))))
        (push old hist)
        (when (= 0 (random 5)) ; an interrupted update
          (let ((n (random 6)) (f (symbol-function 'texit--run-chunk)))
            (cl-letf (((symbol-function 'texit--run-chunk) (lambda (&rest a) (if (< (cl-decf n) 0) (throw 'stop nil) (apply f a)))))
              (catch 'stop (texit-session-update s text)))))
        (let ((a (texit-session-update s text :positions (= 0 (random 3)))) (b (texit-session-update (texit-session-create file) text)))
          (unless (and (equal (texit-fuzz-signature a) (texit-fuzz-signature b))
                       (equal (sort (mapcar #'car (texit-doc-errors a)) #'string<) (sort (mapcar #'car (texit-doc-errors b)) #'string<)))
            (setq bad (1+ bad))
            (when (getenv "TEXIT_FUZZ_DUMP")
              (with-temp-file (concat (getenv "TEXIT_FUZZ_DUMP") "-old.tex") (insert old))
              (with-temp-file (concat (getenv "TEXIT_FUZZ_DUMP") "-new.tex") (insert text)))
            (when (<= bad 3)
              (when (equal (texit-fuzz-signature (texit-session-update s text)) (texit-fuzz-signature b)) (message "settles later"))
              (message "edit %d of seed %s at %d differs: pages %d/%d errors %S / %S same look %s" i seed p (length (texit-doc-pages a)) (length (texit-doc-pages b))
                       (take 3 (mapcar #'car (texit-doc-errors a))) (take 3 (mapcar #'car (texit-doc-errors b))) (equal (texit-fuzz-signature a) (texit-fuzz-signature b))))
            (setq s (texit-session-create file)) (texit-session-update s text)))))
    bad))

(provide 'texit-fuzz)
;;; texit-fuzz.el ends here
