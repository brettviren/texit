A new font will render LaTeX typed into a web-based text entry so that it looks like a LaTeX compiler rendered it.  It works well but has with some limitations.  The demo page is https://theblazehen.github.io/texfont/ .

Apply this idea in the context of Emacs Elisp to make `texit` family of functions to allow Emacs to interpret LaTeX and render it into an Emacs buffer or to PDF or PNG or SVG files without relying on external TeX compilers.  The implementation must provide comprehensive support of basic LaTeX and allow external packages such as TikZ to be used.  A core set of Elisp files should provide the basic interpretation and rendering.  It should be comprehensive in what it supports and it should be fast.  It must handle full LaTeX files as well as fragments such as those embedded in org mode buffers.

On top of the core `texit`, provide support for org-mode.  Provide a LaTeX/PDF and LaTeX/HTML export.  For HTML, MathML can be used.  Provide a version of org latex preview that uses `texit`.  Provide a new mode that lets the user edit org content in one Emacs buffer while displaying the rendered document in another such that the render refreshes as the user types.  Provide a new kind of WYSIWYG mode where the user can type directly into the rendered buffer and when the cursor enters a word formed by a LaTeX macro, including inlined math or an org babel source block or other block that is not simply text, the mode will show an overlay that contains the underlying source text so that the user may edit that text while not disrupting the render (eg, as org-fragtog causes).  While editing in the overlay, the underlying render will still refresh.

Also, on top of `texit` provide for LaTeX buffers this same set of features and modes: preview, side-by-side and WYSIWYG modes. 

Strive for this latex support to "just work" with minimal user configuration needed beyond loading an Emacs mode.

Produce a test suite that checks for quality of render against standard compilers such as `pdflatex` and `dvipng`.  Also include tests with large and complex org and latex files to check that `texit` rendering is reasonably quick.  Aim for as fast or faster than the standard external compilers.  Tests should run Emacs independently from the user's Emacs configuration.  Provide a script for the user to run this isolated Emacs so the test fodder can also serve as a user demo.

Build this in phases: 1. core, 2. org-mode latex preview, 3. org side-by-side mode, 4. org WYSIWYG mode, 5. latex mode preview, 6. latex mode side-by-side, 7. latex mode WYSIWYG.  When one phase is done, continue to the next.  Make git commits as you go.

