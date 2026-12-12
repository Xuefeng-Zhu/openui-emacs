# OpenUI Lang conformance

OpenUI Emacs 0.1.0 was tested on GNU Emacs 29.1, 30.1 and 31.1 with `make clean test compile checkdoc smoke lint`.

| ID | Behavior | Test | Status |
|---|---|---|---|
| C1 | OpenUI 1.0 programs and mounted interactions | [openui-conformance-run](tests/openui-conformance.el) (headless interactions) | Pass |
| C2 | Signup validation and scoped submission | [openui-view-docs-signup-streams-and-submits](tests/openui-render-test.el) | Pass |
| C6 | Rejected actions and the default Send action | [openui-view-rejected-actions-do-not-send-button-labels](tests/openui-render-test.el) | Pass |
| C15 | Completed streams match batch parsing across chunk boundaries | [openui-stream-every-byte-boundary](tests/openui-test.el) | Pass |
| C17 | Text and form controls appear before completion | [openui-view-docs-signup-streams-and-submits](tests/openui-render-test.el) | Pass |
| C24 | Ordered deltas complete once and interrupted streams report failure | [openui-llm-url-streams-loopback](tests/openui-llm-test.el) | Pass |
| C26 | Mixed children render in order and nullable lists preserve data and siblings | [openui-view-mixed-scalar-children-before-finish and openui-view-nullable-*](tests/openui-render-test.el#L1301) | Pass |
| H1 | Wrapped Stack rows apply `between` justification independently on each line | [openui-view-stack-wrap-between-*](tests/openui-render-test.el) | Pass |
| H2 | Custom component registration rejects invalid names, duplicates and malformed schemas while preserving the original renderer and defaults | [openui-view-component-*](tests/openui-render-test.el) | Pass |
| H3 | CI rejects errors on either output stream and nonzero exits while allowing warnings | [CI output probes](tests/ci-output.sh) | Pass |
| H4 | Standalone Hello, package installation and offline trail form with save, refresh and submission | [Installation checks](scripts/smoke-install.el) and [openui-view-trail-demo-saves-refreshes-and-submits](tests/openui-render-test.el) | Pass |
