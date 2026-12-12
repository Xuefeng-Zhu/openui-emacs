EMACS ?= emacs
CHECKED = sh scripts/check-output.sh $(EMACS) -Q --batch
BATCH = $(CHECKED) -L .
PACKAGE_LINT_DIR ?= ../package-lint
SOURCES = $(wildcard openui*.el)

.PHONY: test conformance compile checkdoc smoke lint example clean
test:
	sh tests/ci-output.sh
	$(BATCH) -l tests/openui-test.el -l tests/openui-render-test.el -l tests/openui-prompt-test.el -l tests/openui-llm-test.el -l tests/openui-chat-test.el -f ert-run-tests-batch-and-exit
	$(MAKE) conformance

conformance:
	$(BATCH) -l tests/openui-conformance.el -f openui-conformance-run

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(SOURCES)

checkdoc:
	$(BATCH) -l tests/openui-checkdoc.el -- $(SOURCES) $(wildcard tests/*.el) $(wildcard examples/*.el) $(wildcard scripts/*.el)

smoke:
	$(CHECKED) -l scripts/smoke-install.el -f ert-run-tests-batch-and-exit

lint:
	$(CHECKED) -L $(PACKAGE_LINT_DIR) -l package-lint \
		--eval '(setq package-lint-main-file "openui.el")' \
		-f package-lint-batch-and-exit $(SOURCES)

example:
	$(EMACS) -Q --batch -L . -l examples/stream.el

clean:
	rm -f $(SOURCES:.el=.elc)
