# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS ?= emacs
# Ocra's palette is a data file of bottega: a clone beside this one, or OCRA=… its lisp/.
OCRA  ?= ../bottega/lisp

.PHONY: test compile libro site

# The book (libro/*.org): every example evaluated again, and what Emacs answers written under
# it. The test sinopia-libro-is-current checks it stays so.
libro:
	$(EMACS) --batch -Q -L lisp -l tools/libro.el -f sinopia-libro-update

# The laws, as tests of ERT.
test:
	$(EMACS) --batch -Q -L lisp -l test/sinopia-test.el -f ert-run-tests-batch-and-exit

# No warning is let through.
compile:
	$(EMACS) --batch -Q -L lisp --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile lisp/*.el
	rm -f lisp/*.elc

# The site, in _build/sinopia: the book, a page a chapter, with Org's own HTML export
# (tools/sito.el), in the colours of Ocra, which bottega writes.
site:
	mkdir -p _build/sinopia
	$(EMACS) --batch -Q -L $(OCRA) -l bottega-ocra -f bottega-ocra-batch css > _build/sinopia/ocra.css
	$(EMACS) --batch -Q -l tools/sito.el -f sinopia-sito-build
	@echo "Open _build/sinopia/index.html"
