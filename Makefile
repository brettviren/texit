EMACS ?= emacs
EL := $(filter-out lisp/texit-autoloads.el,$(wildcard lisp/*.el))
ELC := $(EL:.el=.elc)

.PHONY: all compile test clean demo bench
all: compile

compile: $(ELC)

lisp/%.elc: lisp/%.el lisp/texit-core.el
	$(EMACS) -Q --batch -L lisp --eval "(setq load-prefer-newer t)" -f batch-byte-compile $<

test: compile
	test/run-tests

bench: compile
	test/run-bench

demo: compile
	bin/texit-demo

clean:
	rm -f lisp/*.elc
