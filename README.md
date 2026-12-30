# texit

LaTeX, typeset by Emacs. texit is a TeX engine and a LaTeX kernel written in
Emacs Lisp. It renders documents and fragments to SVG, PNG, PDF and Emacs
buffers without running `latex`, `dvipng` or any other program.

* Line breaks, page breaks, math and spacing are TeX's: most test documents
  come out glyph for glyph where `pdflatex` puts them.
* Computer Modern and the AMS fonts are included. Other packages, such as TikZ
  and pgfplots, are read from a TeX distribution if there is one.
* After an edit only what changed is typeset again, about 20 ms in a 60-page
  document.

Needs Emacs 29.1 or later, with SVG for display. Native compilation matters a
great deal for speed.

## Setup

```elisp
(add-to-list 'load-path "/path/to/texit/lisp")
(require 'texit)
```

Run `make` first to byte-compile.

To look around without touching your configuration, use `bin/texit-demo`, or
`bin/texit-demo FILE` with an Org or LaTeX file of your own.

## From Lisp and the command line

* `M-x texit-export-file` writes the PDF, SVG or PNG of a LaTeX file.
* `bin/texit-demo --export paper.tex` does so from a shell.
* `(texit-typeset TEXT)` returns a document with pages, and
  `(texit-typeset-fragment "$x^2$")` a formula with its baseline.

## Tests and speed

* `test/run-tests [PATTERN]` runs the unit tests and compares what texit
  typesets with `pdflatex`. Cases that are known to differ are listed as such.
* `test/run-bench` compares the speed. With nothing cached a 60-page document
  takes texit longer than one run of pdflatex, and less than the three runs
  that its references need. TikZ is several times slower than in pdflatex the
  first time.

Both run Emacs with `-Q`.

## Licence

GPL-3.0-or-later. The fonts have their own terms, see `fonts/README`.
