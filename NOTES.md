# OpenUI for Emacs

OpenUI for Emacs implements the OpenUI Lang 1.0 core and renders its bundled
component library in native buffers. It requires Emacs 29.1 or later and uses
built-in libraries.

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

With straight.el, include the bundled LibrarySpec and examples in the recipe.

```elisp
(straight-use-package
 '(openui :type git :repo "/path/to/openui-emacs"
          :files ("*.el" "spec" "examples")))
(require 'openui)
```

Run `make example` or `emacs -Q --batch -L . -l examples/stream.el` from the
checkout. The example prints the frame after each chunk, enters a topic in a
bound field, then prints the event from activating the button.

After loading `openui`, run `M-x openui-demo` to replay a bundled response in
an interactive buffer. The header displays **Offline replay** throughout
the demo and **Streaming…** while chunks arrive.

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

## Native view

`openui-view-mount` subscribes an `openui-view-mode` buffer to an existing
runtime. For a stream, call `openui-runtime-load` with the program returned
from each `openui-parser-push` and again with `openui-parser-finish`. A
successful frame updates the changed text and controls by occurrence
identity. The view preserves point, window start, field edits, and panel
selection across chunks. Killing the buffer removes its subscriptions.
The host owns the runtime and calls `openui-runtime-close` when finished.

The bundled renderers cover all 84 components. They use Emacs faces, text
buttons, and editable widgets. Use **TAB** and **S-TAB** to focus controls,
**RET** to activate them, and **d** to toggle diagnostics. A render error
keeps the last successful presentation. Forms show validation messages
inline. Queries and mutations display loading and failure states with a
**Retry** button after a failure. The view sends `@OpenUrl` to `browse-url`
and calls `openui-to-assistant-functions` with the event from `@ToAssistant`.

Charts render as SVG on graphical displays with SVG support and use text
bars or sparklines in terminals. Images display their alt text in terminals
and when an image is unavailable. Charts and images also expose their text
descriptions in the buffer. Faces and the `openui-ascii` option are
customizable in the `openui` group.

### Custom components

Pass a component name, an object schema whose properties are in argument
order, and a renderer to `openui-define-component`. Pass the library used by
the runtime and parser as the optional fourth argument. Omitting it
registers the component with the bundled library. The renderer receives
evaluated props and can insert text with `openui-render-line`, render child
components with `openui-render-child`, or insert an interactive button with
`openui-render-button`.

```elisp
(let ((runtime (openui-runtime-create)))
  (openui-define-component
   "StatusBox"
   (openui-object "type" "object"
                  "properties" (openui-object "label" (openui-object "type" "string"))
                  "required" ["label"])
   (lambda (props)
     (openui-render-line (gethash "label" props) 'openui-heading))
   (openui-runtime-library runtime))
  (openui-runtime-load runtime "root = StatusBox(\"Ready\")")
  (pop-to-buffer (openui-view-mount runtime)))
```

## Verification

Run `make test`, `make compile`, and `make checkdoc`, or run their Emacs
commands directly. Compilation treats every
byte-compiler warning as an error. ERT exercises the nine form validation
rules, the parser's diagnostic codes, action dispatch, and tool retries.
Renderer tests exercise native controls, streaming identity, image
descriptions, terminal charts, and the generated SVG DOM. The offline demo
was also exercised in a terminal with forward and backward keyboard
navigation, field edits, and form submission. The conformance
runner verifies vendored fixture paths and bytes when the upstream sibling
checkout is present. [Makefile](Makefile), [Fixture MIT notice](tests/fixtures/LICENSE).

| Suite | Passing |
| --- | ---: |
| OpenUI Lang 1.0 Level 1 programs | 59 / 59 |
| OpenUI Lang 1.0 Level 2 headless interactions | 12 / 12 |
| Streaming fixtures across 410 chunkings | 4 / 4 |
| ERT tests | 48 / 48 |
| Upstream fixture paths and bytes | 144 / 144 |

## Remaining integration

`openui-llm.el` and `openui-chat.el` are stubs for the OpenAI-compatible SSE
transport and interactive chat workflow. The Phase 2 demo runs offline.
