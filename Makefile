EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L .
SOURCES = $(wildcard openui*.el)

.PHONY: test conformance compile checkdoc example clean
test:
	$(BATCH) -l tests/openui-test.el -l tests/openui-render-test.el -l tests/openui-prompt-test.el -l tests/openui-llm-test.el -l tests/openui-chat-test.el -f ert-run-tests-batch-and-exit
	$(MAKE) conformance

conformance:
	$(BATCH) -l tests/openui-conformance.el -f openui-conformance-run

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(SOURCES)

checkdoc:
	$(BATCH) -l tests/openui-checkdoc.el -- $(SOURCES) $(wildcard tests/*.el) $(wildcard examples/*.el) $(wildcard scripts/*.el)

example:
	$(BATCH) -l examples/stream.el

clean:
	rm -f $(SOURCES:.el=.elc)
