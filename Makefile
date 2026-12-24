# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS   ?= emacs
# Sinopia (avit-io/sinopia): a clone beside this one, or SINOPIA=… its root. Its lisp/ is the
# library, and its tools/good-parts.el is the check of the subset this is written in.
SINOPIA ?= ../sinopia
# Mestiere (avit-io/mestiere), which stands between an agent and this: a clone beside this one, or
# MESTIERE=… its root.
MESTIERE ?= ../mestiere
# Spolvero (avit-io/spolvero), which the pages are written on: a clone beside this one, or
# SPOLVERO=… its root.
SPOLVERO ?= ../spolvero
# Ocra (avit-io/ocra): a clone beside this one, or OCRA=… its lisp/. Only for the site.
OCRA    ?= ../ocra/lisp
# acp (xenodium/acp.el), which a session speaks to its agent in: a clone beside this one, or
# ACP=… its root.  In the shell of Nix it is already there.
ACP     ?= ../acp.el
# mcp-server-lib (laurynas-biveinis/mcp-server-lib.el), which serves a session its tools: a clone
# beside this one, or MCP=… its root.  In the shell of Nix it is already there.
MCP     ?= ../mcp-server-lib.el

# Capitolato (avit-io/capitolato), which writes test/ponteggio-laws.el from the claims of the design:
# a clone beside this one, or CAPITOLATO=… its root, with Bottega beside it, or BOTTEGA=… its root.
CAPITOLATO ?= ../capitolato

.PHONY: test compile laws site

# The laws, as tests of ERT. The ones of the effect give the frame of the batch a size.
test:
	$(EMACS) --batch -Q -L lisp -L $(ACP) -L $(MCP) -L $(SINOPIA)/lisp -L $(MESTIERE)/lisp -L $(SPOLVERO)/lisp -l $(SINOPIA)/tools/good-parts.el \
	  $(patsubst %,-l %,$(wildcard test/*-test.el)) -f ert-run-tests-batch-and-exit

# No warning is let through.
compile:
	$(EMACS) --batch -Q -L lisp -L $(ACP) -L $(MCP) -L $(SINOPIA)/lisp -L $(MESTIERE)/lisp -L $(SPOLVERO)/lisp --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el; \
	  status=$$?; rm -f lisp/*.elc; exit $$status

# The laws that are claims in docs/design.org, written again as tests.
laws:
	$(CAPITOLATO)/bin/capitolato-elisp docs/design.org ponteggio-laws yard > _laws.el
	mv _laws.el test/ponteggio-laws.el

# The site, in _build/ponteggio: the guide, a page a chapter, as Ocra writes a folder of Org.
site:
	$(EMACS) --batch -Q -L $(OCRA) -l ocra-libro -f ocra-libro-batch guida _build/ponteggio
	@echo "Open _build/ponteggio/index.html"
