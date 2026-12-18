# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS   ?= emacs
# Sinopia (avit-io/sinopia): a clone beside this one, or SINOPIA=… its root. Its lisp/ is the
# library, and its tools/good-parts.el is the check of the subset this is written in.
SINOPIA ?= ../sinopia

.PHONY: test compile

# The laws, as tests of ERT. The ones of the effect give the frame of the batch a size.
test:
	$(EMACS) --batch -Q -L lisp -L $(SINOPIA)/lisp -l $(SINOPIA)/tools/good-parts.el \
	  -l test/ponteggio-test.el -f ert-run-tests-batch-and-exit

# No warning is let through.
compile:
	$(EMACS) --batch -Q -L lisp -L $(SINOPIA)/lisp --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el
	rm -f lisp/*.elc
