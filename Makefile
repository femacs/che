EMACS ?= $(or $(shell command -v femacs 2>/dev/null),emacs)
ELISCRIPT ?= $(shell command -v eliscript 2>/dev/null)
UTF8_LANG := $(shell if echo "$${LANG:-}" | grep -qiE 'utf-?8'; then printf '%s' "$$LANG"; elif locale -a 2>/dev/null | grep -qiE '^C\.utf-?8$$'; then printf 'C.UTF-8'; else printf 'en_US.UTF-8'; fi)
EMACS_BATCH := LANG=$(UTF8_LANG) $(EMACS) -Q --batch -L . \
	-L lisp/assemblies \
	-L lisp/bases/cli -L lisp/bases/tui -L lisp/bases/emacs \
	-L lisp/bases/daemon -L lisp/bases/acp-server -L lisp/bases/webhook \
	-L lisp/components/host -L lisp/components/kernel -L lisp/components/self-model \
	-L lisp/components/types -L lisp/components/config -L lisp/components/session \
	-L lisp/components/telemetry -L lisp/components/markdown -L lisp/components/llm \
	-L lisp/components/policy -L lisp/components/spill -L lisp/components/rules \
	-L lisp/components/skills -L lisp/components/context -L lisp/components/tools -L lisp/components/patch \
	-L lisp/components/loop -L lisp/components/mcp -L lisp/components/mailbox \
	-L lisp/components/acp-client -L lisp/components/memory -L lisp/components/scheduler \
	-L lisp/components/bot

.PHONY: all check-boundaries check-compile test-conformance test-unit test-integration test clean

all: check-boundaries check-compile test

check-boundaries:
	$(EMACS_BATCH) --script tools/check-boundaries.el

check-compile:
	@if [ -d lisp ]; then \
		files=$$(find che.el lisp -name '*.el' 2>/dev/null | sort); \
		if [ -n "$$files" ]; then \
			LANG=$(UTF8_LANG) $(EMACS) -Q --batch -L . \
				-L lisp/assemblies \
				-L lisp/bases/cli -L lisp/bases/tui -L lisp/bases/emacs \
				-L lisp/bases/daemon -L lisp/bases/acp-server -L lisp/bases/webhook \
				-L lisp/components/host -L lisp/components/kernel -L lisp/components/self-model \
				-L lisp/components/types -L lisp/components/config -L lisp/components/session \
				-L lisp/components/telemetry -L lisp/components/markdown -L lisp/components/llm \
				-L lisp/components/policy -L lisp/components/spill -L lisp/components/rules \
				-L lisp/components/skills -L lisp/components/context -L lisp/components/tools -L lisp/components/patch \
				-L lisp/components/loop -L lisp/components/mcp -L lisp/components/mailbox \
				-L lisp/components/acp-client -L lisp/components/memory -L lisp/components/scheduler \
				-L lisp/components/bot \
				--eval "(setq byte-compile-error-on-warn t)" \
				-f batch-byte-compile $$files; \
		fi; \
	fi

test-conformance:
	@for f in $$(find tests/conformance -name 'test-*.el' 2>/dev/null | sort); do \
		echo "=== [Emacs] $$f ==="; \
		$(EMACS_BATCH) -l ert -l "$$f" -f ert-run-tests-batch-and-exit || exit 1; \
		if [ -x "$(ELISCRIPT)" ] && ! grep -q "che-emacs-only" "$$f"; then \
			echo "=== [Eliscript] $$f ==="; \
			$(ELISCRIPT) --load che.el --load "$$f" --eval "(ert-run-tests-batch-and-exit)" || exit 1; \
		fi; \
	done

test-unit:
	@for f in $$(find tests/unit -name 'test-*.el' 2>/dev/null | sort); do \
		echo "=== [Emacs] $$f ==="; \
		$(EMACS_BATCH) -l ert -l "$$f" -f ert-run-tests-batch-and-exit || exit 1; \
		if [ -x "$(ELISCRIPT)" ] && ! grep -q "che-emacs-only" "$$f"; then \
			echo "=== [Eliscript] $$f ==="; \
			$(ELISCRIPT) --load che.el --load "$$f" --eval "(ert-run-tests-batch-and-exit)" || exit 1; \
		fi; \
	done

test-integration:
	@for f in $$(find tests/integration -name 'test-*.el' 2>/dev/null | sort); do \
		echo "=== [Emacs] $$f ==="; \
		$(EMACS_BATCH) -l ert -l "$$f" -f ert-run-tests-batch-and-exit || exit 1; \
		if [ -x "$(ELISCRIPT)" ] && ! grep -q "che-emacs-only" "$$f"; then \
			echo "=== [Eliscript] $$f ==="; \
			$(ELISCRIPT) --load che.el --load "$$f" --eval "(ert-run-tests-batch-and-exit)" || exit 1; \
		fi; \
	done

test: test-conformance test-integration test-unit

clean:
	find . -path './.git' -prune -o \( -name '*.elc' -o -name '*.elc~' -o -name '*.mjs' -o -name '*.mjs.map' \) -exec rm -f {} +
	rm -rf .che-test-* tests/tmp tests/fixtures/output dist
