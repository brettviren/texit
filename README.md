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

Needs Emacs 29.1 or later, with SVG for display. It was developed with 31.1.

## Screenshots

Popup editing window of math in WYSIWYG mode:

![WYSIWYG editing of math mode](docs/texit-screenshot-math.png)

Popup editing window of TikZ in WYSIWYG mode:

![WYSIWYG editing of TikZ mode](docs/texit-screenshot-tikz.png)

Side-by-side mode with org source and inline latex preview fragments:

![Side-by-side mode](docs/texit-screenshot-sbys.png)

## Try it

    make
    bin/texit-demo            # a tour, in an Emacs without your configuration
    bin/texit-demo FILE       # with an Org or LaTeX file of your own

## Setup

```elisp
(add-to-list 'load-path "/path/to/texit/lisp")
(load "texit-autoloads")
```

Run `make` first; it also writes the autoloads.

Package managers that build from a recipe have to be told to install the `tex`
and `fonts` directories along with the Lisp files. With straight:

```elisp
(use-package texit
  :straight (:host github :repo "brettviren/texit"
             :files (:defaults "tex" "fonts")))
```

`:files` is the same in a recipe for MELPA, Quelpa or Elpaca.

All the modes work in Org and in
LaTeX buffers, with or without AUCTeX.

| Command | What it does |
|---|---|
| `M-x texit-preview-mode` | Shows formulas, tables, source blocks, quotes and notes typeset in the text. The source appears when point enters one. |
| `M-x texit-live-mode` | Shows the pages in another window. They change as you type and follow point; a click leads to the source. |
| `M-x texit-edit-mode` | Turns the buffer itself into the typeset document. |

To have formulas typeset everywhere:

```elisp
(add-hook 'org-mode-hook #'texit-preview-mode)
(add-hook 'latex-mode-hook #'texit-preview-mode)   ; LaTeX-mode-hook for AUCTeX
```

### Typing into the typeset document

In `texit-edit-mode` you type into lines as TeX breaks them. The file stays the
Org or LaTeX file it is. When point enters something that is not plain text,
such as a formula, a macro, a table or a source block, a small frame shows its
source. Typing goes there while the document around it follows. Set
`texit-edit-popup` to `line` to have the source below the paragraph instead.

Emacs collects garbage less often while `texit-live-mode` or `texit-edit-mode`
is on; see `texit-gc-cons-threshold`.

### Org export

`(require 'texit-org)` adds texit to the export menu (`C-c C-e`): PDF, SVG, PNG,
and HTML with MathML. `texit-org-pdf-mode` makes Org's own LaTeX export use texit
for the PDF.

Org writes the words TeX and LaTeX as their logos. texit has one of its own,
`\TeXiT`, and does the same to the word TeXiT, both in its exports and in the
typeset views. LaTeX does not know `\TeXiT`, so Org's own LaTeX export leaves the
word alone, also with `texit-org-pdf-mode`.

## From Lisp and the command line

* `M-x texit-export-file` writes the PDF, SVG or PNG of a LaTeX file.
* `bin/texit-demo --export [--format=pdf|svg|png|html] FILES` does so from a
  shell, for LaTeX and Org files; `html` is for Org.
* `(texit-typeset TEXT)` returns a document with pages, and
  `(texit-typeset-fragment "$x^2$")` a formula with its baseline.

## Tests and speed

* `test/run-tests [PATTERN]` runs the unit tests and compares what texit
  typesets with `latex`. Cases that are known to differ are listed as such.
* `test/run-bench` compares the speed.

Both run Emacs with `-Q`. Seconds on one 12-core machine, byte code:

| | texit, nothing cached | after an edit | pdflatex, one run |
|---|---|---|---|
| 60 pages of text and math | 0.43 | 0.024 | 0.46 |
| 2-page article | 0.03 | 0.003 | 0.22 |
| a TikZ picture | 1.6 | 0.24 | 0.34 |
| a pgfplots chart | 3.7 | 0.98 | 0.51 |
| 100 formulas | 0.02 | | 0.36 with dvipng |

texit's times include settling references, for which pdflatex needs two or three
runs. Native compilation makes texit about 1.4 times faster. TikZ and pgfplots
are large TeX programs, and running them is slower here than in pdflatex.

## What differs from LaTeX

Of 90 test cases, 16 are known to differ, and `test/run-tests` lists them. Ten use
packages of which texit has its own version or fonts: cleveref, enumitem,
listings, algorithm, natbib, siunitx, subcaption, soul and csquotes, T1 fonts and
Latin Modern. The others are a few symbols and one page break. Usually spacing is
off by a point or so; listings and cleveref differ more. Org source blocks are not run while a buffer
is shown typeset; their last results are shown.

## Inspiration 

This work was inspired by [texfont](https://theblazehen.github.io/texfont/) and of course all the org and latex related support that Emacs has provided since time immemorial. 

## Licence

texit is free software under the GNU General Public License, version 3 or any
later version. The fonts and the hyphenation patterns are by others and have
their own terms. `REUSE.toml` lists the licence of every file, and `reuse lint`
checks it.
