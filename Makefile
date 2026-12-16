# Run the test suite:   make test
# Byte-compile:         make compile
#
# The R tests need ESS.  By default it is looked up in a Doom/straight
# build directory; point ESS_DIR elsewhere if needed:
#   make test ESS_DIR=/path/to/ess/lisp

EMACS   ?= emacs
ESS_DIR ?= $(firstword $(wildcard $(HOME)/.emacs.d/.local/straight/build-*/ess) \
                       $(wildcard $(HOME)/.emacs.d/elpa/ess-*))

LOAD = -L . $(if $(ESS_DIR),-L $(ESS_DIR))

.PHONY: test compile bench clean

test:
	$(EMACS) -Q --batch $(LOAD) -l test/electric-spacing-test.el \
	  -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch $(LOAD) \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile *.el

bench:
	$(EMACS) -Q --batch $(LOAD) -l test/electric-spacing-bench.el

clean:
	rm -f *.elc test/*.elc
