# OpenUI for Emacs

OpenUI renders model-generated [OpenUI Lang](https://github.com/thesysdev/openui/blob/1d57534/spec/language.md) in native Emacs buffers. Chat replies can include controls, forms, charts and tables that appear as the model streams them. The package requires Emacs 29.1 or later and uses built-in Elisp libraries.

## Install

These recipes track the public repository's latest revision. If you have a
newer local checkout, use the checkout instructions below.

**package-vc, Emacs 29.1 or later**

```elisp
(require 'package-vc)
(package-vc-install "https://github.com/Xuefeng-Zhu/openui-emacs" nil 'Git 'openui)
```

The last argument tells Emacs to use `openui.el` as the package's main file.

**use-package, Emacs 30 or later**

```elisp
(use-package openui
  :vc (:url "https://github.com/Xuefeng-Zhu/openui-emacs" :vc-backend Git :rev :newest)
  :defer t)
```

**straight.el**

```elisp
(straight-use-package
 '(openui :type git :host github :repo "Xuefeng-Zhu/openui-emacs"
          :files ("*.el" "spec" "examples")))
(require 'openui)
```

### Export the renderer and render Hello

Git is required for the checkout and package-vc recipes. For a standalone
installation, copy the Lisp sources, license and bundled LibrarySpec
(`spec/library.json`) from the checkout into a new consumer directory.
Keep `spec/` beside `openui.el`. The demos also need `examples/`, including
the recorded chat stream, which the standalone export omits.

```sh
mkdir -p ../consumer/openui
cp openui*.el LICENSE ../consumer/openui/
cp -R spec ../consumer/openui/
cd ../consumer
emacs -Q -L openui -l openui
```

Evaluate this with `M-:` to display **Hello** in a native OpenUI buffer.

```elisp
(let ((runtime (openui-runtime-create)))
  (openui-runtime-load runtime "root = TextContent(\"Hello\")")
  (pop-to-buffer (openui-view-mount runtime)))
```

## Try the demos

Run `M-x openui-demo` to watch a sample response populate a standalone view. Use **TAB** and **S-TAB** to move between controls and **RET** to activate them. Run `M-x openui-chat-offline` to replay a bundled chat response through the same streaming code as live chat. Both demos run without an API key.

In **Trail planning**, watch the heading appear before the form. Once the
header says **Done**, tab to **Your name**, type `Ada`, then activate
**Request a trail plan**. The button saves the name in memory, refreshes
**Last request** from **none** to **Ada**, and reports **Plan a trail day
for Ada** in the echo area. Closing the view discards the request.

### Try the demos from a checkout

Clone the repository, then launch either demo.

```sh
git clone https://github.com/Xuefeng-Zhu/openui-emacs
cd openui-emacs
emacs -Q -L . -l openui -f openui-demo
emacs -Q -L . -l openui -f openui-chat-offline
```

Add `--batch` to print the completed view to standard output.

```sh
emacs -Q --batch -L . -l openui -f openui-demo
emacs -Q --batch -L . -l openui -f openui-chat-offline
```

## Chat with Nebius

Add an entry to an Auth Source file such as `~/.authinfo.gpg`, replacing the placeholder with your API key.

```text
machine api.tokenfactory.nebius.com login openui password YOUR_API_KEY
```

Set the endpoint and model directly or use `M-x customize-group RET openui RET`.

```elisp
(setq openui-llm-base-url "https://api.tokenfactory.nebius.com/v1"
      openui-llm-model "Qwen/Qwen3-30B-A3B-Instruct-2507")
```

Run `M-x openui-chat` and type a request such as “Show weekly coffee sales as a chart and table, with a feedback form.” **RET** sends the request and **C-j** inserts a newline. Use **M->** to return to the composer. **C-g** cancels a response, **C-c C-r** retries a failure, and **C-c C-s** shows the assistant source for the reply at point.

OpenUI looks up the API key by endpoint host. It uses asynchronous curl when available and Emacs' built-in URL library otherwise. Set `openui-chat-edit-mode` to enable live patches to the previous view.

## Define a component

Load a separate LibrarySpec for each runtime that needs its own component registry. The schema's property order determines the component's positional arguments and appears in the generated prompt. In this example, only the status runtime can render `StatusBox`.

```elisp
(require 'openui)
(let* ((spec (expand-file-name "spec/library.json"
                               (file-name-directory (locate-library "openui"))))
       (status-library (openui-library-load spec))
       (plain-library (openui-library-load spec))
       (status-runtime (openui-runtime-create status-library))
       (plain-runtime (openui-runtime-create plain-library)))
  (openui-define-component
   "StatusBox"
   (openui-object "type" "object"
                  "properties" (openui-object "label" (openui-object "type" "string"))
                  "required" ["label"])
   (lambda (props)
     (openui-render-line (gethash "label" props) 'openui-heading))
   status-library)
  (openui-runtime-load status-runtime "root = StatusBox(\"Ready\")")
  (openui-runtime-load plain-runtime "root = TextContent(\"Separate library\")")
  (display-buffer (openui-view-mount plain-runtime))
  (pop-to-buffer (openui-view-mount status-runtime)))
```

A renderer can call `openui-render-child` for nested components and `openui-render-button` for native controls. See [Host tools](#host-tools) and [Custom functions and actions](#custom-functions-and-actions) for host integration.

## Host tools

A provider receives a tool name, an argument object and two callbacks. Call `resolve` with a JSON value or `reject` with a message. Asynchronous providers can return a function that cancels outstanding work. This offline example returns the rendered text and closes the runtime even on error.

```elisp
(require 'openui)
(let* ((provider (lambda (name args resolve reject)
                   (if (equal name "lookup")
                       (funcall resolve (openui-object "label" (gethash "id" args)))
                     (funcall reject "Unknown tool" "tool-not-found"))
                   nil))
       (runtime (openui-runtime-create nil :provider provider)))
  (unwind-protect
      (let ((frame (openui-runtime-load
                    runtime (concat "root = TextContent(item.label)\n"
                                    "item = Query(\"lookup\", {id:\"Ada\"}, {label:\"Waiting\"})"))))
        (gethash "text" (openui-element-props (openui-frame-root frame))))
    (openui-runtime-close runtime)))
```

For a mounted view, keep the runtime open until the view is finished. The [provider tests](tests/openui-test.el) show how to cancel a request when its arguments change and ignore late replies.

For streamed edits, call `openui-runtime-begin-edit` before the first delta. Finish with `openui-runtime-apply-patch` or `openui-runtime-cancel-edit`. During the edit the previous view remains visible, actions pause and overdue polls wait. A pending mutation can resume its action plan after a patch that preserves the mutation. Removing or replacing the mutation, or settling it while the edit is still streaming, ends the plan with a failed completion callback.

## Custom functions and actions

Start with a fresh copy of the bundled LibrarySpec. Declare parameters under `schema.functions` or `schema.actions`, then pass the positional order to `openui-library-from-spec`. Functions also declare a return schema and receive a synchronous implementation. Actions deliver their named parameters to the host's `:on-event` callback.

```elisp
(require 'openui)
(let* ((file (expand-file-name "spec/library.json"
                               (file-name-directory (locate-library "openui"))))
       (spec (openui-read-json file))
       (schema (gethash "schema" spec))
       (string-rule (openui-object "type" "string"))
       (params (openui-object "type" "object" "required" ["text"]
                              "properties" (openui-object "text" string-rule))))
  (puthash "functions" (openui-object "Upper" (openui-object "params" params "returns" string-rule)) schema)
  (puthash "actions" (openui-object "CopyToClipboard" (openui-object "params" params)) schema)
  (let* ((order (openui-object "Upper" ["text"] "CopyToClipboard" ["text"]))
         (library (openui-library-from-spec spec order))
         (runtime (openui-runtime-create
                   library :functions (openui-object "Upper" (lambda (args) (upcase (gethash "text" args))))
                   :on-event (lambda (event) (message "%S" (gethash "params" event))))))
    (unwind-protect
        (progn
          (openui-runtime-load runtime "root = Button(\"Copy\", @CopyToClipboard(@Upper(\"abc\")))")
          (openui-runtime-click runtime "root"))
      (openui-runtime-close runtime))))
```

The example logs the event parameters. The host decides how to handle clipboard access. See the [sales and order examples](tests/openui-render-test.el) for multi-argument schemas with defaults.

Form buttons validate assistant submissions and mutations in every visual variant. Use a local `@Set` or `@Reset` action for cancellation without submitting the form.

## Implemented

- Incremental parsing, diagnostics, state, bindings, actions, forms, and all nine validation rules.
- Native renderers for all 84 bundled components, with keyboard controls, SVG charts on graphical displays, and text alternatives in terminal Emacs.
- Sortable, paged tables with live component cells. Editable tables keep drafts until **Save Changes** and offer **Reset**.
- Charts accept tabular query results and preserve missing values as gaps. Modal dialogs contain keyboard navigation, close with **Escape**, and return focus to the opener.
- Markdown tables, task lists, autolinks, highlighted code, and keyboard-driven image previews.
- Query and mutation loading, errors and retry when a host provides tools.
- Live chat, patch merging, active-library system prompts, and offline replay.

## In progress

- Card grids use compact text rows. Mixed-height layouts, CSS stretch, and the complete Lucide icon collection remain incomplete.
- Markdown shows formulas as highlighted TeX source. Full CommonMark nesting, reference links, and mathematical typesetting remain incomplete.

## Tests

See [OpenUI Lang conformance](CONFORMANCE.md) for test coverage and results.

From a checkout, run `make smoke` for the standalone Hello and package-vc demo checks. Run `make test`, `make compile`, and `make checkdoc`. Set `EMACS=/path/to/emacs` to select a binary. To run the suites without Make, use these commands from the repository root.

```sh
emacs -Q --batch -L . -l tests/openui-test.el -l tests/openui-render-test.el \
  -l tests/openui-prompt-test.el -l tests/openui-llm-test.el \
  -l tests/openui-chat-test.el -f ert-run-tests-batch-and-exit
emacs -Q --batch -L . -l tests/openui-conformance.el -f openui-conformance-run
rm -f *.elc
emacs -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
  -f batch-byte-compile openui*.el
emacs -Q --batch -L . -l tests/openui-checkdoc.el -- openui*.el tests/*.el examples/*.el scripts/*.el
emacs -Q --batch -l scripts/smoke-install.el -f ert-run-tests-batch-and-exit
```

The conformance runner compares fixture paths and bytes when the upstream checkout is present as `../openui`. When the `CI` environment variable is set, a missing checkout fails the run instead of skipping the comparison. CI checks out `thesysdev/openui` at `1d57534` and runs ERT, conformance, strict byte compilation, Checkdoc, and package-lint offline in digest-pinned Emacs 29.1, 30.1, and 31.1 images.

| OpenUI Lang 1.0 suite | Passing |
| --- | ---: |
| Level 1 programs | 59 / 59 |
| Level 2 headless interactions | 12 / 12 |
| Streaming fixtures | 4 / 4 across 410 chunkings |
| Official fixture paths and bytes | 144 / 144 |

## Credits and licenses

OpenUI for Emacs is [MIT licensed](LICENSE). Thesys Inc. publishes the OpenUI Lang specification, LibrarySpec, and conformance fixtures under MIT. See the [upstream specification](https://github.com/thesysdev/openui/tree/1d57534/spec), [bundled spec notice](spec/LICENSE), and [fixture notice](tests/fixtures/LICENSE).
