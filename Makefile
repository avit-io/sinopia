# Commands for working on the repository without Nix. With Nix: `nix flake check`.

EMACS ?= emacs

.PHONY: test compile libro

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
