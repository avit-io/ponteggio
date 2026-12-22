# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS   ?= emacs
# Sinopia (avit-io/sinopia): a clone beside this one, or SINOPIA=… its root. Its lisp/ is the
# library, and its tools/good-parts.el is the check of the subset this is written in.
SINOPIA ?= ../sinopia
# Ocra (avit-io/ocra): a clone beside this one, or OCRA=… its lisp/. Only for the site.
OCRA    ?= ../ocra/lisp
# acp (xenodium/acp.el), which a session speaks to its agent in: a clone beside this one, or
# ACP=… its root.  In the shell of Nix it is already there.
ACP     ?= ../acp.el
# mcp-server-lib (laurynas-biveinis/mcp-server-lib.el), which serves a session its tools: a clone
# beside this one, or MCP=… its root.  In the shell of Nix it is already there.
MCP     ?= ../mcp-server-lib.el

.PHONY: test compile site

# The laws, as tests of ERT. The ones of the effect give the frame of the batch a size.
test:
	$(EMACS) --batch -Q -L lisp -L $(ACP) -L $(MCP) -L $(SINOPIA)/lisp -l $(SINOPIA)/tools/good-parts.el \
	  $(patsubst %,-l %,$(wildcard test/*-test.el)) -f ert-run-tests-batch-and-exit

# No warning is let through.
compile:
	$(EMACS) --batch -Q -L lisp -L $(ACP) -L $(MCP) -L $(SINOPIA)/lisp --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el; \
	  status=$$?; rm -f lisp/*.elc; exit $$status

# The site, in _build/ponteggio: the guide (guida/), a page a chapter, with Org's own HTML export
# (tools/sito.el), in the colours of Ocra, which ocra writes.
site:
	mkdir -p _build/ponteggio
	$(EMACS) --batch -Q -L $(OCRA) -l ocra -f ocra-batch css > _build/ponteggio/ocra.css
	$(EMACS) --batch -Q -l tools/sito.el -f ponteggio-sito-build
	@echo "Open _build/ponteggio/index.html"
