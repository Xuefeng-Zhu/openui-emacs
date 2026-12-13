# OpenUI Lang conformance

OpenUI Emacs 0.1.0 was tested on GNU Emacs 29.1, 30.1 and 31.1 with `make clean test compile checkdoc smoke lint`.

| ID | Behavior | Test | Status |
|---|---|---|---|
| C1 | OpenUI 1.0 programs and mounted interactions | [openui-conformance-run](tests/openui-conformance.el) (headless interactions) | Unverified |
| C2 | Signup validation and scoped submission | [openui-view-docs-signup-streams-and-submits](tests/openui-render-test.el) | Unverified |
| C6 | Rejected actions and the default Send action | [openui-view-rejected-actions-do-not-send-button-labels](tests/openui-render-test.el) | Unverified |
| C15 | Completed streams match batch parsing across chunk boundaries | [openui-stream-every-byte-boundary](tests/openui-test.el) | Unverified |
| C17 | Text and form controls appear before completion | [openui-view-docs-signup-streams-and-submits](tests/openui-render-test.el) | Unverified |
| C24 | Ordered deltas complete once and interrupted streams report failure | [openui-llm-url-streams-loopback](tests/openui-llm-test.el) | Pass |
| C26 | Mixed children render in order and nullable lists preserve data and siblings | [openui-view-mixed-scalar-children-before-finish and openui-view-nullable-*](tests/openui-render-test.el) | Unverified |
| H1 | Wrapped Stack rows apply `between` justification independently on each line | [openui-view-stack-wrap-between-*](tests/openui-render-test.el) | Pass |
| H2 | Custom component registration rejects invalid names, duplicates and malformed schemas while preserving the original renderer and defaults | [openui-view-component-*](tests/openui-render-test.el) | Pass |
| H3 | CI rejects errors on either output stream and nonzero exits while allowing warnings | [CI output probes](tests/ci-output.sh) | Pass |
| H4 | Standalone Hello, package installation and offline trail form with save, refresh and submission | [Installation checks](scripts/smoke-install.el) and [openui-view-trail-demo-saves-refreshes-and-submits](tests/openui-render-test.el) | Unverified |
| H5 | Primary and secondary submissions validate fields, local cancellation and reset remain available | [openui-view-validates-submissions-but-allows-cancel-and-reset](tests/openui-render-test.el) | Unverified |
| H6 | Streamed edits defer tool calls and resume after completion, failure or cancellation | [openui-chat-patches-pause-tools-until-completion](tests/openui-chat-test.el) | Unverified |
| H7 | Fenced streams discard provisional defaults and retain user state | [openui-stream-fence-discards-only-provisional-state](tests/openui-test.el) | Unverified |
| H8 | Tool argument diagnostics reach the host and clear on recovery | [openui-tool-argument-errors-report-and-recover](tests/openui-test.el) | Unverified |
| H9 | Patches preserve implicit closing delimiters and reconcile pending mutations | [openui-merge-closes-truncated-base-before-append and openui-edit-retains-or-cancels-mutation-continuations](tests/openui-test.el) | Unverified |
| H10 | Named statements retain lexical scope and malformed expressions leave later statements intact | [openui-each-locals-do-not-escape-into-statements and openui-invalid-expressions-recover-before-next-statement](tests/openui-test.el) | Unverified |
| H11 | Custom functions and actions use public LibrarySpec schemas | [Sales and order examples](tests/openui-render-test.el) | Unverified |
