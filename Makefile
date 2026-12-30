EMACS ?= emacs
EL := $(filter-out lisp/texit-autoloads.el,$(wildcard lisp/*.el))
ELC := $(EL:.el=.elc)

.PHONY: all compile test clean demo bench
all: compile

compile: $(ELC) lisp/texit-autoloads.el

lisp/texit-autoloads.el: $(EL)
	$(EMACS) -Q --batch --eval '(loaddefs-generate "lisp" "$(abspath $@)")'
	touch $@

# A file is compiled again when one that it requires is: macros and the layout
# of structures are compiled into what uses them.
L := lisp/texit
$(L)-fonts.elc: $(L)-core.elc
$(L)-build.elc: $(L)-fonts.elc
$(L)-math.elc: $(L)-build.elc
$(L)-align.elc: $(L)-math.elc
$(L)-out.elc: $(L)-align.elc
$(L)-svg.elc: $(L)-out.elc
$(L)-latex.elc: $(L)-svg.elc $(L)-symbols.elc
$(L)-page.elc $(L)-bib.elc: $(L)-latex.elc
$(L)-packages.elc: $(L)-page.elc
$(L)-session.elc: $(L)-packages.elc
$(L)-pdf.elc $(L)-mathml.elc: $(L)-session.elc
$(L)-png.elc: $(L)-pdf.elc
$(L).elc: $(L)-png.elc $(L)-mathml.elc $(L)-bib.elc
$(L)-org.elc $(L)-preview.elc $(L)-source.elc: $(L).elc
$(L)-live.elc: $(L)-source.elc $(L)-preview.elc
$(L)-org-source.elc: $(L)-source.elc $(L)-preview.elc $(L)-org.elc
$(L)-edit.elc: $(L)-live.elc

lisp/%.elc: lisp/%.el
	$(EMACS) -Q --batch -L lisp --eval "(setq load-prefer-newer t)" -f batch-byte-compile $<

test: compile
	test/run-tests

bench: compile
	test/run-bench

demo: compile
	bin/texit-demo

clean:
	rm -f lisp/*.elc lisp/texit-autoloads.el
