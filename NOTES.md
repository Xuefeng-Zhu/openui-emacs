# OpenUI for Emacs

Phase 1 implements the OpenUI Lang 1.0 core in Emacs Lisp. It requires Emacs
29.1 or later and uses built-in libraries.

## Install and run

From an existing Git checkout, evaluate the following with its local path.

```elisp
(require 'package-vc)
(package-vc-install-from-checkout "/path/to/openui-emacs" "openui")
(require 'openui)
```

To clone a Git source through `package-vc-install`, use its URL or local
path. The same source works with `use-package :vc` in Emacs 30 and later.

```elisp
(package-vc-install '(openui :url "/path/to/openui-emacs" :vc-backend Git))

(use-package openui
  :vc (:url "/path/to/openui-emacs" :vc-backend Git)
  :demand t)
```

With straight.el, include the bundled LibrarySpec directory in the recipe.

```elisp
(straight-use-package
 '(openui :type git :repo "/path/to/openui-emacs"
          :files ("*.el" "spec")))
(require 'openui)
```

Run `make example` or `emacs -Q --batch -L . -l examples/stream.el` from the
checkout. The example prints the frame after each chunk, enters a topic in a
bound field, then prints the event from activating the button.

## Core

`openui-library.el` reads positional parameters in LibrarySpec key order.
Arrays are vectors and objects are string-keyed hash tables. JSON null and
false use `:null` and `:false`. Absent or discarded values use `nil`. The
bundled LibrarySpec has 82 default components plus `FollowUpBlock` and
`FollowUpItem`. [LibrarySpec](spec/library.json), [MIT notice](spec/LICENSE).

`openui-lexer.el` prepares source and scans tokens. Create a parser with
`openui-parser-create`, feed decoded text or UTF-8 bytes to
`openui-parser-push`, and call `openui-parser-finish` when the source ends.
The parser reuses syntax and compilation results for completed statements,
scans the provisional tail, and invalidates the cache when fence or marker
extraction changes the completed prefix. `openui-parse` uses the same
finalization path. `openui-edit.el` uses the same statement boundaries and
reference graph when merging patches.

`openui-eval.el` materializes components, bindings, and action plans from a
program and its current state. An unresolved array entry is omitted. Each
element has a statement-derived ID and an occurrence identity based on its
source position in the tree. Named and inline components retain their
identity when an earlier pending sibling resolves. `@Each` occurrences are
positional. `openui-serialize.el` writes rendered trees back to source and
produces JSON summaries for the tests.

`openui-runtime.el` owns reactive state, form scopes, validation, action
dispatch, and tool lifecycles. Mount programs with `openui-runtime-load`
and subscribe to frames with `openui-runtime-subscribe`. A renderer uses
`openui-runtime-write-field` and `openui-runtime-activate` for controls.
The headless replay runner uses the same operations. A host provides tool
implementations as a map or a callback-based provider accepting a tool name,
arguments, and resolve and reject functions. It may return a cancellation
function. Call `openui-runtime-close` to release requests and timers.

## Verification

Run `make test`, `make compile`, and `make checkdoc`. Compilation treats
every byte-compiler warning as an error. The conformance runner verifies
vendored fixture paths and bytes when the upstream sibling checkout is
present. [Fixture MIT notice](tests/fixtures/LICENSE).

| Suite | Passing |
| --- | ---: |
| OpenUI Lang 1.0 Level 1 programs | 59 / 59 |
| OpenUI Lang 1.0 Level 2 headless interactions | 12 / 12 |
| Streaming fixtures across 410 chunkings | 4 / 4 |
| ERT tests | 13 / 13 |
| Upstream fixture paths and bytes | 144 / 144 |

## Phase 2

`openui-render.el`, `openui-llm.el`, and `openui-chat.el` are integration
stubs. Phase 2 will add the special-mode buffer with native controls and SVG
charts, the OpenAI-compatible SSE transport, and the interactive chat
workflow.
