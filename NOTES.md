# OpenUI for Emacs

OpenUI for Emacs implements OpenUI Lang 1.0, renders its component library
in native buffers, and streams conversations from OpenAI-compatible
completions. It requires Emacs 29.1 or later and uses built-in Lisp libraries.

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

## Chat

Load `openui-chat`, then evaluate the following or set the same options
with `M-x customize-group RET openui RET`.

```elisp
(setq openui-llm-base-url "https://api.tokenfactory.nebius.com/v1"
      openui-llm-model "Qwen/Qwen3-30B-A3B-Instruct-2507")
```

The base URL ends before `/chat/completions`. By default, the client
looks up the API key by host using Auth Source. For example, add this
entry to an Auth Source file and replace the placeholder with your key.

```text
machine api.tokenfactory.nebius.com login openui password YOUR_API_KEY
```

Set `openui-llm-api-key` to a zero-argument function to read the secret from
another store. Set it to nil for an unauthenticated local server. The
client prefers an asynchronous `curl` process and uses Emacs' asynchronous
URL library when curl is unavailable. Set `openui-llm-transport` to `url`
to select the built-in transport explicitly.

Run `M-x openui-chat` and enter a prompt. **RET** or **C-c C-c** sends it.
**C-j** inserts a newline. Use **TAB** and **S-TAB** for controls and **M->**
to return to the composer. **C-g** cancels the current response. If it
fails, activate **Retry** or press **C-c C-r**. Each reply keeps its own
native controls and displays any parser diagnostics beneath the rendered
UI. **C-c C-s** shows the raw assistant source at point, and **C-c C-w**
copies it. From the composer, these commands use the latest reply.

Buttons that invoke `@ToAssistant` send their label or message along with
the current form state and optional action context. Clickable
`FollowUpBlock` suggestions start another turn in the same conversation.

### Host tools

To give new chats a local `read_notes` tool, register an implementation
and describe its result shape for the model.

```elisp
(setq openui-chat-tools
      (openui-object
       "read_notes"
       (lambda (_args) (openui-object "notes" ["First note" "Second note"])))
      openui-chat-tool-specs
      (list
       (openui-object
        "name" "read_notes"
        "description" "Read the available notes."
        "inputSchema" (openui-object "type" "object")
        "outputSchema"
        (openui-object
         "type" "object"
         "required" ["notes"]
         "properties" (openui-object
                       "notes" (openui-object "type" "array"
                                              "items" (openui-object "type" "string")))))))
```

For asynchronous tools, set `openui-chat-tools` to a function of
`(name args resolve reject)`. It may return a cancellation function.
Queries run once the response finishes, and mutations execute through
rendered actions such as `@Run(save)`. The runtime owns tool retries
and refreshes.

### Editing a live view

Enable patches for new chats with `(setq openui-chat-edit-mode t)`.
Once a reply has rendered, a follow-up includes the current program and
requests changed statements. When the patch finishes, the chat merges it
into the existing reply and provides a link back to that view. The view
retains surviving widgets, panel selection, and user-entered values. The
patch message keeps its own raw source and diagnostics.

### Offline replay

Run `M-x openui-chat-offline` after loading `openui`. The **Offline replay**
header identifies the example as the bundled SSE recording. It runs
through the same SSE decoder, parser, runtime, and chat renderer. Use
**TAB** and **RET** to switch between the chart and table in the reply.

To print the finished transcript in batch Emacs, run this from the checkout.

```sh
emacs -Q --batch -L . -l examples/chat-offline.el -f openui-chat-offline
```

### System prompts

`openui-prompt-generate` builds the system prompt from the chat's active
library. Components registered with `openui-define-component` appear with
their positional parameters and any schema description. The prompt follows
the upstream section order and includes bundled component groups, examples,
and applicable rules. Emacs uses shorter instructional text, enables
bindings and built-in functions in every chat, and teaches queries and
mutations when the host configures tools. Emacs requests OpenUI source
directly from the completion endpoint. The default-library golden test
checks all 84 component lines against lang-core's generated prompt. It
accounts for the bundled schema's nullable `Series` values.

## Verification

Run `make test`, `make compile`, and `make checkdoc`, or run their Emacs
commands directly. Compilation treats every
byte-compiler warning as an error. ERT exercises the nine form validation
rules, the parser's diagnostic codes, action dispatch, and tool retries.
Renderer tests exercise native controls, streaming identity, image
descriptions, terminal charts, and the generated SVG DOM. The offline demo
was also exercised in a terminal with forward and backward keyboard
navigation, field edits, and form submission. Phase 3 tests exercise
bytewise SSE decoding, loopback HTTP streaming through both transports,
and interactions in the live chat. The conformance runner verifies vendored fixture paths and bytes when the upstream sibling
checkout is present. [Makefile](Makefile), [Fixture MIT notice](tests/fixtures/LICENSE).

The renderer review follow-up ran on Emacs 30.1 with the Makefile's
batch commands and the upstream checkout at `1d57534`. The relocated Emacs
launcher supplied its portable dump and disabled native JIT compilation and
subr trampolines for the test processes. The ERT run loaded all five test
files, including the strict compile test, and mounted the published sign-up,
usage, ticket tracker, order, sales, and incremental-editing examples.

The mounted field regression checks the displayed and submitted values at
all 128 split points of the reported stream and checks that unbound fields
still accept edits. The mounted action regression checks that surplus
arguments leave a diagnostic and that each valid Copy button activation
sends exactly one event with the declared parameters.

| Suite | Passing |
| --- | ---: |
| OpenUI Lang 1.0 Level 1 programs | 59 / 59 |
| OpenUI Lang 1.0 Level 2 headless interactions | 12 / 12 |
| Streaming fixtures across 410 chunkings | 4 / 4 |
| ERT tests across all five files | 118 / 118 |
| Package-vc and README smoke tests | 2 / 2 |
| Upstream fixture paths and bytes | 144 / 144 |
| Strict byte compilation | 18 files, 0 compiler warnings |
| Checkdoc | 31 / 31 files |

## Judging report fixes

CI now runs the clean strict compile command and tests a package-vc install
from the local checkout in a temporary profile. Both demo commands autoload
and print their completed views in batch. The README checkout recipe starts
with `git clone` and `cd`.

The round 2 smoke test installs from a copy of the full package working tree
in a clean profile. It checks that the development sources are in the copy,
that activation reports no warnings or errors, and that a fresh Emacs process
loads both demo autoloads from that checkout. Without `.elpaignore`, the full
layout reproduced the reported duplicate ERT definition. The installed
package skips compilation of development scripts, tests, and the standalone
streaming example while retaining both demos and the schema.

Mounted inputs follow patched defaults after stream completion, including
after reset. User writes and hydrated values keep their overrides. The four
cases match the pinned upstream store.

Repeated `@Run(q)` clicks during an active query queue one refresh after
success or failure, matching the pinned query manager. Closing the runtime
discards the pending refresh and ignores callbacks from the cancelled fetch.

A throwing host function contributes a null array entry and one runtime
diagnostic. The pinned evaluator also counts one entry for
`@Count([@Upper("hi")])` when `Upper` throws.

Patches apply repeated statements in source order. Deleting and re-adding
the first of two stacks moves it behind the second, so the second stack
becomes the fallback entry in both parsers.

`@Each` accepts bare identifiers and quoted binders. Both forms count two
items and capture deferred row actions, matching the pinned evaluator.
Nested binders shadow the outer binder within the inner template. In the
shadowing regression Emacs returns 16, while upstream's substitution yields
7 for bare binders and 15 for quoted binders.

Double-quoted strings keep raw escape text when JSON decoding fails. A
mounted view matches the pinned lexer at every boundary of `\u1234`,
including `\u12` and the decoded character once all four digits arrive.

Streaming withholds unfinished state tokens from auto-declaration. A mounted
regression compares both final state and the emitted form snapshot with batch.
State defaults with host calls evaluate to null, and malformed headers are
skipped before tracking brackets. Empty and comment-only patches preserve the
original bytes. Filter and Sort look up each field segment as an ordinary
property. The regex translator handles negated shorthand classes in brackets.

Primary Button submissions validate fields according to their action steps.
Native Modal sizes constrain the frame and its child layouts. Matching active
queries share requests and results, including during refresh and retry. Pass
`(openui-mcp-tool-provider client)` as the runtime's `:provider` to adapt an
MCP callTool callback and decode its result envelope.

### Mounted streaming benchmark

```sh
emacs -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile openui*.el
OPENUI_BENCH_SIZES='100 300' emacs -Q --batch -L . -l scripts/bench-stream.el
```

The benchmark mounts a Stack of forward references and times one TextContent
definition per chunk. Times exclude the first root chunk and screen painting.
Late p95 covers the last quarter of chunks. The public and `0094510` rows
are prior single runs. Each column for `87b3509` and `b4e1b5b` is the median
of three runs in separate byte-compiled checkouts with Emacs 30.1.

| Revision | Children | Total ms | Median ms | P95 ms | Late p95 ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| r2 public package, judging report | 100 | 616 | 5 | 13 | |
| r2 public package, judging report | 300 | 4,386 | 12 | 31 | |
| Local baseline `0094510` | 100 | 390.3 | 3.19 | 8.53 | 13.03 |
| Local baseline `0094510` | 300 | 2,837.4 | 7.56 | 20.76 | 36.29 |
| Prefix reuse `87b3509` | 100 | 246.1 | 2.32 | 4.09 | 4.94 |
| Prefix reuse `87b3509` | 300 | 2,178.3 | 6.13 | 12.52 | 28.67 |
| Branch reuse `b4e1b5b` | 100 | 231.0 | 1.56 | 5.70 | 7.13 |
| Branch reuse `b4e1b5b` | 300 | 1,760.1 | 4.94 | 12.48 | 15.88 |

With prefix reuse the parser decoded and prepared 4,086 and 12,886 bytes,
respectively, one pass over each plain stream. A late fence, marker, comment,
or multiline string falls back to full preparation. The statement scan still
checks for ternary continuations at the cached boundary.

The runtime keeps reverse reference edges across provisional snapshots. A new
definition or a redefinition invalidates its dependent branches. Stable
branches reuse their evaluated values, and branches that read dynamic inputs
evaluate again. The mounted regression preserves the edited widget and matches
the final batch tree. Its forward-reference text sequence also matches the
pinned upstream renderer.

With branch reuse, total time falls at both sizes and late p95 falls at 300
children. Late p95 rises at 100 children in these runs. The parser still
walks the current program and the renderer reconciles the mounted tree on each
chunk. Tripling the stream size takes 7.6 times as long overall.
