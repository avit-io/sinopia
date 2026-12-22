# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS ?= emacs
# Ocra (avit-io/ocra): a clone beside this one, or OCRA=… its lisp/.
OCRA  ?= ../ocra/lisp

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

# The site, in _build/sinopia: the book, a page a chapter, as Ocra writes a folder of Org.
site:
	$(EMACS) --batch -Q -L $(OCRA) -l ocra-libro -f ocra-libro-batch libro _build/sinopia
	@echo "Open _build/sinopia/index.html"
