;;; openui-prompt.el --- System prompts from OpenUI libraries -*- lexical-binding: t; -*-

;;; Commentary:
;; Teach OpenUI Lang with the positional signatures from the active library.
;; Include tool instructions when the host can execute the resulting calls.

;;; Code:

(require 'openui-library)

(defun openui-prompt--json (value)
  "Encode a JSON VALUE for use in a prompt."
  (json-serialize value :null-object :null :false-object :false))

(defun openui-prompt--type (schema library)
  "Format SCHEMA as a signature type in LIBRARY."
  (let ((ref (openui--ref-name schema))
        (options (openui--options schema))
        (type (openui--get schema "type"))
        (props (openui--get schema "properties"))
        (enum (openui--get schema "enum"))
        (const (openui--get schema "const"))
        (additional (openui--get schema "additionalProperties")))
    (cond
     (ref (if (and (eq (openui--slot library schema) 'action)
                   (not (equal ref "ActionExpression")))
              (concat "@" ref)
            ref))
     (options (mapconcat (lambda (item) (openui-prompt--type item library)) options " | "))
     (enum (mapconcat #'openui-prompt--json enum " | "))
     (const (openui-prompt--json const))
     ((vectorp type) (mapconcat #'identity type " | "))
     ((equal type "integer") "number")
     ((equal type "array")
      (let* ((items (openui--get schema "items"))
             (item (openui-prompt--type items library)))
        (concat (if (or (openui--options items)
                        (length> (openui--get items "enum") 1)
                        (vectorp (openui--get items "type")))
                    (concat "(" item ")")
                  item)
                "[]")))
     (props
      (concat "{" (openui-prompt--params (openui--signature schema nil) library) "}"))
     ((and (equal type "object") (hash-table-p additional))
      (format "Record<string, %s>" (openui-prompt--type additional library)))
     (t (or type "any")))))

(defun openui-prompt--params (signature library)
  "Format the parameters of SIGNATURE in the order used by LIBRARY."
  (mapconcat
   (lambda (param)
     (let ((type (openui-prompt--type (openui-param-schema param) library)))
       (concat (openui-param-name param)
               (if (and (openui-param-required param) (not (openui-param-default param)))
                   ": " "?: ")
               (if (openui-param-binding param) (format "$binding<%s>" type) type))))
   (openui-signature-params signature) ", "))

(defun openui-prompt--line (signature description)
  "Combine SIGNATURE and DESCRIPTION on one line."
  (if (and description (not (string-empty-p description)))
      (concat signature " — " (replace-regexp-in-string "[[:space:]\n\r]+" " " description))
    signature))

(defun openui-prompt--signature (name signature library description)
  "Format NAME and its SIGNATURE in LIBRARY with DESCRIPTION."
  (openui-prompt--line
   (concat name "(" (openui-prompt--params signature library) ")"
           (when-let* ((returns (openui-signature-returns signature)))
             (concat " → " (openui-prompt--type returns library))))
   description))

(defun openui-prompt--components (library tools)
  "List components and group notes for LIBRARY, enabling tool notes with TOOLS."
  (let* ((spec (openui-library-spec library))
         (components (openui-library-components library))
         (schema (gethash "schema" spec))
         (groups (gethash "componentGroups" spec))
         (seen (openui-object))
         (lines (list "## Component Signatures" ""
                      "Arguments marked with ? are optional. Sub-components can be inline or referenced; prefer references for better streaming.")))
    (when (seq-some (lambda (sig) (seq-some #'openui-param-binding (openui-signature-params sig)))
                    (hash-table-values components))
      (push "Props marked `$binding<type>` accept a `$variable` reference for two-way binding." lines))
    (cl-labels ((add (name)
                  (when-let* ((sig (and (not (gethash name seen)) (gethash name components))))
                    (puthash name t seen)
                    (push (openui-prompt--signature
                           name sig library
                           (or (openui--get (openui--get (gethash "components" spec) name) "description")
                               (openui--get (openui--get (gethash "$defs" schema) name) "description")))
                          lines))))
      (dolist (group (append groups nil))
        (push "" lines)
        (push (concat "### " (gethash "name" group)) lines)
        (mapc #'add (gethash "components" group))
        (dolist (note (append (gethash "notes" group) nil))
          (when (openui-prompt--applicable-p note tools) (push note lines))))
      (let ((other (seq-remove (lambda (name) (gethash name seen)) (hash-table-keys components))))
        (when other
          (push "" lines)
          (when groups (push "### Other" lines))
          (mapc #'add other))))
    (string-join (nreverse lines) "\n")))

(defun openui-prompt--applicable-p (text tools)
  "Check whether TEXT is suitable for a prompt with TOOLS enabled or disabled."
  (or tools
      (let ((case-fold-search nil))
        (not (string-match-p
              (rx (or (seq word-start (or "Query" "Queries" "Mutation" "Mutations") word-end)
                      "@Run"))
              text)))))

(defun openui-prompt--calls (library kind tools)
  "List the built-in and custom signatures of KIND in LIBRARY.
Include tool actions when TOOLS is non-nil."
  (let* ((actions (equal kind "actions"))
         (builtins (if actions "builtinActions" "builtinFunctions"))
         (spec (openui-library-spec library))
         (metadata (or (gethash builtins spec)
                       (gethash builtins (openui-library-spec (openui-library-default)))))
         (prefix (if actions "- @" "@"))
         lines)
    (maphash (lambda (name entry)
               (when (or tools (not (equal name "Run")))
                 (push (concat prefix (openui-prompt--line (gethash "signature" entry)
                                                          (gethash "description" entry)))
                       lines)))
             metadata)
    (maphash (lambda (name sig)
               (push (concat prefix
                             (openui-prompt--signature
                              name sig library
                              (or (openui--get (openui--get (gethash kind spec) name) "description")
                                  (openui--get (openui--get (openui--get (gethash "schema" spec) kind)
                                                           name) "description"))))
                     lines))
             (if actions (openui-library-actions library) (openui-library-functions library)))
    (string-join (nreverse lines) "\n")))

(defun openui-prompt--tool-default (schema)
  "Construct a minimal example value for a tool output SCHEMA."
  (or (openui--get schema "default")
      (openui--get schema "const")
      (pcase (openui--get schema "type")
        ("object"
         (let ((object (openui-object)))
           (when-let* ((props (gethash "properties" schema)))
             (maphash (lambda (key value) (puthash key (openui-prompt--tool-default value) object))
                      props))
           object))
        ("array" [])
        ("string" "")
        ((or "number" "integer") 0)
        ("boolean" :false)
        (_ :null))))

(defun openui-prompt--tool-list (tools library)
  "Format TOOLS and their output defaults using LIBRARY signature types."
  (let (lines defaults)
    (dolist (tool (append tools nil))
      (if (stringp tool)
          (push (concat "- " tool) lines)
        (let ((name (gethash "name" tool))
              (input (gethash "inputSchema" tool))
              (output (gethash "outputSchema" tool))
              (description (gethash "description" tool)))
          (push (concat "- " name "("
                        (openui-prompt--params (openui--signature input nil) library) ")"
                        (and output (concat " → " (openui-prompt--type output library)))
                        (and description (concat "\n  " description)))
                lines)
          (when output
            (push (format "- %s: `%s`" name (openui-prompt--json (openui-prompt--tool-default output)))
                  defaults)))))
    (when lines
      (concat "## Available Tools\n\nUse these names in Query and Mutation.\n\n"
              (string-join (nreverse lines) "\n")
              (when defaults
                (concat "\n\n### Default values for Query results\n\n"
                        (string-join (nreverse defaults) "\n")))))))

(defconst openui-prompt--tools
  "## Query — Live Data Fetching

`name = Query(tool, args, defaults, refreshSeconds?)`
Pass the tool name as a string and its arguments as an object.  Defaults render immediately.  Queries run after the response finishes and re-fetch when their arguments change.  The optional interval refreshes them in seconds.

## Mutation — Write Operations

`name = Mutation(tool, args)`
Mutations run when a button action calls `@Run(name)`, with arguments evaluated at that time.  Read the mutation's `status`, `data`, and `error` fields.  A failed mutation stops the remaining action steps.  Run a query reference to refresh it."
  "Instructions for host tools executed by the OpenUI runtime.")

;;;###autoload
(cl-defun openui-prompt-generate (&optional library &key tools tool-calls edit-mode)
  "Generate the system prompt for LIBRARY, defaulting to the bundled library.
TOOLS is a sequence of names or JSON objects with name, description,
inputSchema and outputSchema.  TOOL-CALLS enables tool syntax for a host
with a provider even if it has no descriptors.  EDIT-MODE requests a
patch against the current UI."
  (let* ((library (or library (openui-library-default)))
         (options (gethash "promptOptions" (openui-library-spec library)))
         (tool-calls (or tool-calls (length> tools 0)))
         (root (openui-library-root library))
         (examples (append (openui--get options "examples")
                           (and tool-calls (append (openui--get options "toolExamples") nil))))
         (rules (seq-filter (lambda (rule) (openui-prompt--applicable-p rule tool-calls))
                            (openui--get options "additionalRules"))))
    (string-join
     (delq nil
           (list
            (or (openui--get options "preamble")
                "Respond using OpenUI Lang 1.0. Return only valid OpenUI Lang code.")
            (concat
             "## Syntax Rules\n\n"
             "Write one `identifier = expression` statement per line. "
             (cond (edit-mode "Return only changed statements for the current program.")
                   (root (format "Define the entry point `root = %s(...)` first." root))
                   (t "Define the entry point `root` first."))
             "\nPass component arguments positionally. Omit trailing optional arguments or use null to skip an intermediate one."
             "\nUse double-quoted strings, numbers, booleans, null, arrays, objects, component calls, and references."
             "\nUse dot and index access, arithmetic, comparisons, &&, ||, ! and condition ? yes : no. Dot access on arrays plucks fields."
             "\nDeclare mutable state with `$name = defaultValue`; pass `$name` to a binding prop.")
            (openui-prompt--components library tool-calls)
            (concat "## Built-in Functions\n\n"
                    (openui-prompt--calls library "functions" tool-calls)
                    "\n\nInline the @Each template; its loop variable is local to the template.")
            (and tool-calls openui-prompt--tools)
            (concat "## Action — Button Behavior\n\n"
                    "An ActionExpression accepts one bare step, e.g. @ToAssistant(\"Tell me more\"), or Action([...]) for several steps. Steps execute in order. A restricted slot accepts the listed steps. Buttons without an action send their label.\n\n"
                    (openui-prompt--calls library "actions" tool-calls))
            (openui-prompt--tool-list tools library)
            (concat "## Hoisting & Streaming (CRITICAL)\n\n"
                    (unless edit-mode
                      "Write the root layout first using forward references. Define children in visual order so they appear as they stream in. ")
                    "Keep every UI statement reachable from root.")
            (when examples
              (concat "## Examples\n\n"
                      (string-join (seq-filter (lambda (example)
                                                 (openui-prompt--applicable-p example tool-calls))
                                               examples)
                                   "\n\n")))
            (when edit-mode
              (concat "## Edit Mode\n\n"
                      "The host supplies the current program. Return only statements to add, replace, or delete. Reuse existing identifiers and omit unchanged statements. Use `name = null` to delete a statement, and update references to it."))
            (concat "## Important Rules\n\n"
                    "- Choose components suited to the content, such as tables for comparisons and forms for input."
                    (when rules (concat "\n- " (string-join rules "\n- "))))))
     "\n\n")))

(provide 'openui-prompt)
;;; openui-prompt.el ends here
