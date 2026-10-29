EMACS ?= emacs

.PHONY: compile-session-runtime compile-eliscript-runtime compile-runtime
compile-session-runtime:
	$(EMACS) -Q --batch --script scripts/build/compile-session-runtime.el

compile-eliscript-runtime:
	$(EMACS) -Q --batch --script scripts/build/compile-eliscript-runtime.el

compile-runtime: compile-session-runtime compile-eliscript-runtime
