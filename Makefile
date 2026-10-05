EMACS ?= emacs

.PHONY: compile-session-runtime
compile-session-runtime:
	$(EMACS) -Q --batch --script scripts/build/compile-session-runtime.el
