;;; openui-test.el --- Unit and streaming tests for OpenUI -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Check chunk boundaries and the invariants relied on by the renderer.

;;; Code:

(require 'ert)
(require 'openui-conformance
         (expand-file-name "openui-conformance"
                           (file-name-directory (or (bound-and-true-p byte-compile-current-file)
                                                    load-file-name))))

(ert-deftest openui-stream-every-byte-boundary ()
  (let ((library (openui-conformance-library)) (splits 0) (fixtures 0))
    (dolist (file (directory-files-recursively openui-conformance-directory "chunks\\.json\\'"))
      (let* ((source (string-join (openui-read-json file)))
             (bytes (encode-coding-string source 'utf-8))
             (batch (openui-parse source library)))
        (dotimes (offset (1+ (length bytes)))
          (ert-info ((format "%s at byte %d" file offset))
            (let ((parser (openui-parser-create library)))
              (openui-parser-push parser (substring bytes 0 offset))
              (openui-parser-push parser (substring bytes offset))
              (should (openui-program-equal-p (openui-parser-finish parser) batch))))
          (cl-incf splits))
        (let ((parser (openui-parser-create library)))
          (dotimes (offset (length bytes))
            (openui-parser-push parser (substring bytes offset (1+ offset))))
          (should (openui-program-equal-p (openui-parser-finish parser) batch))
          (should (eq (openui-parser-finish parser) (openui-parser-finish parser))))
        (cl-incf splits)
        (cl-incf fixtures)))
    (should (= fixtures 4))
    (message "Streaming fixtures %d/4 (%d chunkings)" fixtures splits)))

(defun openui-test--prop (node key)
  "Return prop KEY from NODE."
  (gethash key (openui-element-props node)))

(defun openui-test--root (runtime)
  "Return the current root of RUNTIME."
  (openui-frame-root (openui-runtime-frame runtime)))

(ert-deftest openui-form-defaults-before-required-checks ()
  (let* ((runtime (openui-runtime-create))
         (frame (openui-runtime-load runtime "root = Form(\"signup\", Buttons([Button(\"Send\")]))")))
    (should-not (openui-frame-errors frame))
    (should (equal (openui-test--prop (openui-frame-root frame) "fields") []))
    (should (openui-test--prop (openui-frame-root frame) "buttons"))
    (let ((bad (openui-runtime-load runtime "root = Form(\"signup\")")))
      (should (equal (gethash "code" (car (openui-frame-errors bad))) "missing-required")))))

(ert-deftest openui-each-locals-do-not-escape-into-statements ()
  (dolist (definition '("y = x + 1" "y = alias + 1\nalias = x"))
    (let* ((runtime (openui-runtime-create))
           (frame (openui-runtime-load
                   runtime (concat "x = 100\n" definition "\n"
                                   "root = TextContent(\"\" + @Each([1,2], \"x\", x + y))"))))
      (should (equal (openui-test--prop (openui-frame-root frame) "text") "102,103")))))

(ert-deftest openui-invalid-expressions-recover-before-next-statement ()
  (let ((runtime (openui-runtime-create)) (parser (openui-parser-create)))
    (openui-parser-push parser "bad = TextContent(1 + )\nunfinished = true ? 1 :\n")
    (should (openui-program-incomplete
             (openui-parser-push parser "root = false ? TextContent(\"yes\") :\n")))
    (openui-parser-push parser "TextContent(\"no\")")
    (let ((frame (openui-runtime-load runtime (openui-parser-finish parser))))
      (should (equal (openui-test--prop (openui-frame-root frame) "text") "no"))
      (should (equal (mapcar (lambda (error) (gethash "statementId" error)) (openui-frame-errors frame))
                     '("bad" "unfinished"))))
    (openui-parser-push parser "root = TextContent(\"next\")")
    (should-not (openui-program-errors (openui-parser-finish parser)))))

(ert-deftest openui-merge-closes-truncated-base-before-append ()
  (let* ((source (concat "root = Stack([title,tail])\ntitle = TextContent(\"head\")\n"
                         "tail = TextContent(\"tail"))
         (patch "root = Stack([title,tail,extra])\nextra = TextContent(\"more\")")
         (frame (openui-runtime-load (openui-runtime-create) (openui-merge source patch))))
    (should-not (openui-frame-errors frame))
    (should-not (openui-program-incomplete (openui-frame-program frame)))
    (should (equal (mapcar (lambda (child) (openui-test--prop child "text"))
                           (openui-test--prop (openui-frame-root frame) "children"))
                   '("head" "tail" "more")))))

(ert-deftest openui-stream-fence-discards-only-provisional-state ()
  (let* ((prefix "$tmp = \"old\"\n")
         (block "```openui-lang\nroot = Button(\"Go\")\n```")
         (source (concat prefix block)))
    (dotimes (split (1+ (length source)))
      (let* (event (parser (openui-parser-create))
             (runtime (openui-runtime-create nil :on-event (lambda (value) (setq event value)))))
        (openui-runtime-load runtime (openui-parser-push parser (substring source 0 split)))
        (openui-runtime-load runtime (openui-parser-push parser (substring source split)))
        (openui-runtime-load runtime (openui-parser-finish parser))
        (should (openui-runtime-click runtime "root"))
        (should (openui-json-equal (gethash "formState" event) (openui-object)))))
    (let ((runtime (openui-runtime-create nil :state (openui-object "$saved" 1)))
          (parser (openui-parser-create)))
      (openui-runtime-load runtime "root = Button(\"Before\")\n$kept = 2")
      (openui-runtime-load runtime (openui-parser-push parser (concat prefix "$kept = 3\n$saved = 4\n")))
      (openui-runtime-set runtime "$tmp" "edited")
      (openui-parser-push parser block)
      (openui-runtime-load runtime (openui-parser-finish parser))
      (should (openui-json-equal (openui-runtime-state runtime)
                                 (openui-object "$saved" 1 "$kept" 2 "$tmp" "edited"))))))

(ert-deftest openui-provider-coalesces-overdue-polls-on-edit ()
  (let* (ticks calls cancelled
         (provider (lambda (name args resolve reject)
                     (push name calls)
                     (if (equal name "lookup")
                         (funcall resolve (openui-object "label" (gethash "id" args)))
                       (funcall reject "Unknown tool" "tool-not-found"))
                     nil))
         (runtime (openui-runtime-create
                   nil :provider provider
                   :schedule (lambda (_seconds tick)
                               (push tick ticks)
                               (lambda () (push tick cancelled))))))
    (unwind-protect
        (progn
          (openui-runtime-load runtime
                               (concat "root = TextContent(item.label)\n"
                                       "item = Query(\"lookup\", {id:\"Ada\"}, {label:\"Waiting\"}, 1)\n"
                                       "peer = Query(\"lookup\", {id:\"Ada\"}, {}, 1)"))
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "Ada"))
          (should (= (length ticks) 2))
          (openui-runtime-begin-edit runtime)
          (mapc #'funcall ticks)
          (should (equal calls '("lookup")))
          (openui-runtime-apply-patch runtime "root = TextContent(\"Hello \" + item.label)")
          (should (equal calls '("lookup" "lookup")))
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "Hello Ada")))
      (openui-runtime-close runtime))
    (should (= (length cancelled) 2))))

(ert-deftest openui-tool-argument-errors-report-and-recover ()
  (dolist (kind '("Query" "Mutation"))
    (let* ((fail t) reports
           (runtime (openui-runtime-create
                     (openui-conformance-library)
                     :functions (openui-object "Upper" (lambda (_) (if fail (error "Failure") "OK")))
                     :tools (openui-object "test" (lambda (_) t))
                     :on-errors (lambda (errors) (push errors reports)))))
      (openui-runtime-load runtime
                           (format "root = Button(\"Go\", @Run(job))\njob = %s(\"test\", {tag:@Upper(\"x\")})"
                                   kind))
      (when (equal kind "Mutation") (openui-runtime-click runtime "root"))
      (let ((errors (openui-frame-errors (openui-runtime-frame runtime))))
        (should (= (length errors) 1))
        (should (equal (gethash "statementId" (car errors)) "job"))
        (should (equal (gethash "code" (car errors)) "runtime-error")))
      (setq fail nil)
      (openui-runtime-click runtime "root")
      (should (equal (mapcar #'length reports) '(0 1)))
      (should-not (openui-frame-errors (openui-runtime-frame runtime))))))

(ert-deftest openui-edit-retains-or-cancels-mutation-continuations ()
  (dolist (remove '(nil t))
    (let* (reply events outcomes
           (runtime (openui-runtime-create
                     nil :provider (lambda (_tool _args resolve _reject) (setq reply resolve) nil)
                     :on-event (lambda (event) (push (gethash "humanFriendlyMessage" event) events)))))
      (openui-runtime-load runtime
                           (concat "root = Stack([title,save])\ntitle = TextContent(\"Before\")\n"
                                   "save = Button(\"Save\", Action([@Run(m),@ToAssistant(\"saved\")]))\n"
                                   "m = Mutation(\"write\", {})"))
      (openui-runtime-click runtime "save" (lambda (ok) (push ok outcomes)))
      (openui-runtime-apply-patch runtime (if remove "m = null" "title = TextContent(\"After\")"))
      (when remove (should (equal outcomes '(nil))))
      (funcall reply t)
      (should (equal outcomes (list (not remove))))
      (should (equal events (unless remove '("saved")))))))

(ert-deftest openui-new-program-clears-previous-render-diagnostic ()
  (let* (reports (runtime (openui-runtime-create nil :on-errors (lambda (errors) (push errors reports)))))
    (openui-runtime-load runtime "root = Button(\"Old\")")
    (openui-runtime-render-view runtime (lambda (_) (error "View failed")))
    (openui-runtime-load runtime "root = Button(\"New\")")
    (should (equal (mapcar #'length reports) '(0 1)))))

(ert-deftest openui-stream-reuses-plain-prefix-until-source-needs-preparation ()
  (let* ((parser (openui-parser-create))
         (runtime (openui-runtime-create))
         (source "root = Stack([first, second])\n")
         (first "first = TextContent(\"First\")\n")
         (second "second = TextContent(\"Café\")\n"))
    (openui-runtime-load runtime (openui-parser-push parser source))
    (openui-runtime-load runtime (openui-parser-push parser first))
    (let ((program (openui-parser-push parser second)))
      (openui-runtime-load runtime program)
      (let ((children (openui-test--prop (openui-test--root runtime) "children")))
        (should (equal (mapcar (lambda (child) (openui-test--prop child "text")) children)
                       '("First" "Café"))))
      (should (= (openui-parser-decoded-bytes parser) (string-bytes (concat source first second))))
      (should (= (openui-parser-prepared-bytes parser) (openui-parser-decoded-bytes parser))))
    (dolist (chunks '(("``" "`openui\nroot = TextContent(\"Fenced\")\n```\n")
                      ("]]" ">openui:content\nroot = TextContent(\"Marked\")\n")
                      ("root = true\n" "  ? TextContent(\"Ternary\") : TextContent(\"Other\")\n")))
      (let ((parser (openui-parser-create)))
        (openui-parser-push parser source)
        (openui-parser-push parser first)
        (openui-parser-push parser second)
        (dolist (chunk chunks)
          (openui-runtime-load runtime (openui-parser-push parser chunk)))
        (let ((batch (openui-parse (concat source first second (string-join chunks)))))
          (should (openui-program-equal-p (openui-parser-finish parser) batch))
          (should (member (openui-test--prop (openui-test--root runtime) "text")
                          '("Fenced" "Marked" "Ternary"))))))))

(ert-deftest openui-state-defaults-reject-actions-before-evaluating-arithmetic ()
  (let ((runtime (openui-runtime-create)))
    (unwind-protect
        (progn
          (openui-runtime-load
           runtime
           (concat "$total = 1 + @ToAssistant(\"hi\")\n"
                   "$builtin = 1 + @Count([1, 2])\n"
                   "$items = {values: [@Count([1]), false ? @ToAssistant(\"hi\") : 3]}\n"
                   "root = TextContent(\"Ready\")"))
          (let ((state (openui-runtime-state runtime)))
            (should (eq (gethash "$total" state) :null))
            (should (= (gethash "$builtin" state) 3))
            (should (openui-json-equal (gethash "$items" state)
                                       (openui-object "values" [1 :null])))))
      (openui-runtime-close runtime))))

(ert-deftest openui-merge-preserves-source-for-empty-and-comment-only-patches ()
  (let ((source "  # Keep this annotation\nroot = TextContent(\"Café\")\n\norphan = TextContent(\"Unused\")\n"))
    (dolist (patch '("" "# No changes\n" "// Nothing to update\n"))
      (should (equal (openui-merge source patch) source)))))

(ert-deftest openui-parser-skips-malformed-headers-before-bracket-depth ()
  (let* ((parser (openui-parser-create))
         (runtime (openui-runtime-create))
         (preface "Broken preface (")
         (root "\nroot = TextContent(\n  \"Survivor\"\n)")
         (batch (openui-parse (concat preface root))))
    (unwind-protect
        (progn
          (should-not (openui-program-errors batch))
          (should (equal (openui-program-order batch) '("root")))
          (openui-runtime-load runtime (openui-parser-push parser preface))
          (openui-runtime-load runtime (openui-parser-push parser root))
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "Survivor"))
          (should (openui-program-equal-p (openui-parser-finish parser) batch))
          (openui-runtime-load runtime batch)
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "Survivor")))
      (openui-runtime-close runtime))))

(ert-deftest openui-filter-and-sort-use-ordinary-field-path-properties ()
  (let ((runtime (openui-runtime-create)))
    (unwind-protect
        (progn
          (openui-runtime-load
           runtime
           (concat "$missing = @Count(@Filter([{a:[{b:2}]}], \"a.b\", \"contains\", \"2\"))\n"
                   "$nested = @Count(@Filter([{a:{b:2}}, {}], \"a.b\", \"contains\", \"2\"))\n"
                   "$indexed = @Count(@Filter([{a:[{b:2}]}], \"a.0.b\", \"contains\", \"2\"))\n"
                   "$sortMissing = @First(@Sort([{a:[{b:2}], id:1}, {a:[{b:1}], id:2}], \"a.b\")).id\n"
                   "$sortIndexed = @First(@Sort([{a:[{b:2}], id:1}, {a:[{b:1}], id:2}], \"a.0.b\")).id\n"
                   "$pluck = [{b:2}].b\n"
                   "root = TextContent(\"Ready\")"))
          (let ((state (openui-runtime-state runtime)))
            (should (= (gethash "$missing" state) 0))
            (should (= (gethash "$nested" state) 1))
            (should (= (gethash "$indexed" state) 1))
            (should (= (gethash "$sortMissing" state) 1))
            (should (= (gethash "$sortIndexed" state) 2))
            (should (equal (gethash "$pluck" state) [2]))))
      (openui-runtime-close runtime))))

(ert-deftest openui-throwing-function-is-one-null-array-entry ()
  ;; Like the host-call boundary in upstream 1d57534, Upper contributes null.
  (let* ((runtime (openui-runtime-create
                   (openui-conformance-library)
                   :functions (openui-object "Upper" (lambda (_) (error "Host failure")))))
         (frame (openui-runtime-load
                 runtime (concat "root = Stack([Text(\"\" + @Count([@Upper(\"hi\")])), "
                                 "Text(\"\" + @Count([unresolved]))])")))
         (children (openui-test--prop (openui-frame-root frame) "children"))
         (errors (openui-frame-errors frame)))
    (should (equal (openui-test--prop (aref children 0) "text") "1"))
    (should (equal (openui-test--prop (aref children 1) "text") "0"))
    (should (= (length errors) 1))
    (should (equal (gethash "code" (car errors)) "runtime-error"))
    (should (equal (gethash "message" (car errors)) "@Upper threw: Host failure"))))

(ert-deftest openui-stream-omits-pending-and-keeps-identities ()
  (let* ((library (openui-conformance-library))
         (parser (openui-parser-create library))
         (runtime (openui-runtime-create library))
         (first (openui-parser-push
                 parser "root = Stack([pending, kept, kept, null, Metric(\"Wait\", amount)])\nkept = Text(\"Original\")\np"))
         (frame (openui-runtime-load runtime first))
         (children (openui-test--prop (openui-frame-root frame) "children"))
         (left (openui-element-identity (aref children 0)))
         (right (openui-element-identity (aref children 1))))
    (should (= (length children) 3))
    (should (eq (aref children 2) :null))
    (should-not (equal left right))
    (should-not (openui-frame-errors frame))
    (let* ((next (openui-parser-push parser "ending = Text(\"New\")\namount = 4\nkept = Text(\"Par"))
           (frame (openui-runtime-load runtime next))
           (children (openui-test--prop (openui-frame-root frame) "children")))
      (should (eq (gethash "root" (openui-program-statements first))
                  (gethash "root" (openui-program-statements next))))
      (should (openui-program-incomplete next))
      (should (= (length children) 5))
      (should (equal (openui-test--prop (aref children 0) "text") "New"))
      (should (equal (openui-test--prop (aref children 1) "text") "Original"))
      (should (equal (openui-element-identity (aref children 1)) left))
      (should (equal (openui-element-identity (aref children 2)) right)))
    (openui-runtime-load runtime (openui-parser-finish parser))
    (should (equal (openui-test--prop (aref (openui-test--prop (openui-test--root runtime)
                                                            "children") 1)
                                     "text")
                   "Par"))
    (should (equal (openui-program-order (openui-parser-push parser "root = Text(\"Next\")"))
                   '("root")))))

(ert-deftest openui-stream-decodes-utf8-and-reconciles-message-markers ()
  (let* ((library (openui-conformance-library))
         (parser (openui-parser-create library))
         (runtime (openui-runtime-create library))
         (bytes (encode-coding-string
                 (concat "root = Text(\"discarded\")]]>openui:content?library=fixtures\r\n"
                         "root = Text(\"réservé 📝\")\r\n"
                         "]]>openui:context\r\nroot = Text(\"hidden\")\r\n]]>openui:end")
                 'utf-8-unix))
         (batch (openui-parse bytes library)))
    (dotimes (offset (length bytes))
      (openui-parser-push parser (substring bytes offset (1+ offset))))
    (should (openui-program-equal-p (openui-parser-finish parser) batch))
    (openui-runtime-load runtime batch)
    (should (equal (openui-test--prop (openui-test--root runtime) "text") "réservé 📝"))
    (let ((emoji (encode-coding-string "📝" 'utf-8-unix)))
      (openui-parser-push parser "root = Text(\"Hi ")
      (openui-runtime-load runtime (openui-parser-push parser (substring emoji 0 2)))
      (should (equal (openui-test--prop (openui-test--root runtime) "text") "Hi "))
      (openui-runtime-load runtime (openui-parser-push parser (substring emoji 2)))
      (should (equal (openui-test--prop (openui-test--root runtime) "text") "Hi 📝")))))

(ert-deftest openui-stream-updates-defaults-and-preserves-user-state ()
  (let* ((library (openui-conformance-library))
         (parser (openui-parser-create library))
         (runtime (openui-runtime-create library :state (openui-object "$host" :false))))
    (openui-runtime-load runtime (openui-parser-push parser "$name = \"pr"))
    (should (equal (gethash "$name" (openui-runtime-state runtime)) "pr"))
    (openui-runtime-load runtime (openui-parser-push parser "istine\"\n$edited = \"part"))
    (should (equal (gethash "$name" (openui-runtime-state runtime)) "pristine"))
    (openui-runtime-set runtime "$edited" "entered")
    (openui-parser-push parser "ial\"\n$host = true\nroot = Text($name)")
    (openui-runtime-load runtime (openui-parser-finish parser))
    (openui-runtime-apply-patch runtime "$name = \"new name\"\n$edited = \"new default\"")
    (should (equal (openui-test--prop (openui-test--root runtime) "text") "new name"))
    (should (equal (gethash "$edited" (openui-runtime-state runtime)) "entered"))
    (should (eq (gethash "$host" (openui-runtime-state runtime)) :false))
    (openui-runtime-reset runtime "$name" "$edited")
    (should (equal (gethash "$name" (openui-runtime-state runtime)) "new name"))
    (should (equal (gethash "$edited" (openui-runtime-state runtime)) "new default"))))

(ert-deftest openui-markers-delimit-stored-content ()
  (let ((runtime (openui-runtime-create (openui-conformance-library))))
    (openui-runtime-load runtime "]]>openui:content\nroot = Text(\"partial\r\n]]>openui:end")
    (should (equal (openui-test--prop (openui-test--root runtime) "text") "partial"))
    (openui-runtime-load runtime "root = Stack([body])\n]]>openui:end\nbody = Text(\"Body\")")
    (should (equal (openui-test--prop (aref (openui-test--prop (openui-test--root runtime)
                                                            "children") 0)
                                     "text")
                   "Body"))))

(ert-deftest openui-edit-readds-a-deleted-statement-at-the-end ()
  ;; The fallback entry follows statement order in upstream 1d57534.
  (let* ((first "first = Stack([TextContent(\"First\")])")
         (second "second = Stack([TextContent(\"Second\")])")
         (readded "first = Stack([TextContent(\"Re-added\")])")
         (source (concat first "\n" second))
         (patch (concat "first = null\n" readded))
         (runtime (openui-runtime-create)))
    (openui-runtime-load runtime source)
    (should (equal (openui-program-entry (openui-runtime-program runtime)) "first"))
    (should (equal (openui-merge source patch) (concat second "\n" readded)))
    (openui-runtime-apply-patch runtime patch)
    (should (equal (openui-program-entry (openui-runtime-program runtime)) "second"))
    (let ((children (openui-test--prop (openui-test--root runtime) "children")))
      (should (equal (openui-test--prop (aref children 0) "text") "Second")))))

(ert-deftest openui-edit-keeps-tool-declarations-and-their-dependencies ()
  (let* ((library (openui-conformance-library))
         (source (concat "root = Text(\"Before\")\n"
                         "data = Query(\"read\", {arg: filter}, {})\n"
                         "save = Mutation(\"save\", {arg: filter})\n"
                         "filter = \"all\"\nunused = \"remove\""))
         (merged (openui-merge source "root = Text(\"After\")" library)))
    (should (equal (openui-program-order (openui-parse merged library))
                   '("root" "data" "save" "filter")))
    (should (equal (openui-program-order (openui-parse (openui-merge merged
                                                                  "data = null\nsave = null" library)
                                                     library))
                   '("root")))))

(ert-deftest openui-each-captures-deferred-action-scope ()
  (dolist (binder '("item" "\"item\""))
    (let ((runtime (openui-runtime-create (openui-conformance-library))))
      (openui-runtime-load
       runtime (format (concat "root = Stack(@Each([{id: \"a\"}, {id: \"b\"}], %s, "
                               "Button(item.id, @Set($selected, item.id))))") binder))
      (should-not (openui-program-unresolved (openui-runtime-program runtime)))
      (let ((buttons (openui-test--prop (openui-test--root runtime) "children")))
        (should (= (length buttons) 2))
        (should-not (equal (openui-element-identity (aref buttons 0))
                           (openui-element-identity (aref buttons 1))))
        (should (openui-runtime-click runtime (openui-element-identity (aref buttons 1))))
        (should (equal (gethash "$selected" (openui-runtime-state runtime)) "b"))))))

(ert-deftest openui-each-bare-and-quoted-binders-have-lexical-scope ()
  ;; Both binder forms work in upstream 1d57534.
  (dolist (binder '("i" "\"i\""))
    (let* ((runtime (openui-runtime-create (openui-conformance-library)))
           (frame (openui-runtime-load
                   runtime
                   (format (concat "root = Stack([Text(\"\" + @Count(@Each([1,2], %1$s, i))), "
                                   "Text(\"\" + @First(@Each([7], %1$s, "
                                   "@First(@Each([i + 1], %1$s, i + 1)) + i)))])")
                           binder)))
           (children (openui-test--prop (openui-frame-root frame) "children")))
      (should-not (openui-program-unresolved (openui-frame-program frame)))
      (should (equal (openui-test--prop (aref children 0) "text") "2"))
      (should (equal (openui-test--prop (aref children 1) "text") "16")))))

(ert-deftest openui-mcp-provider-adapts-call-tool-and-result-envelopes ()
  (let* (request reply
         (client (openui-object "callTool" (lambda (args resolve _reject)
                                            (setq request args reply resolve)
                                            nil)))
         (runtime (openui-runtime-create nil :provider (openui-mcp-tool-provider client))))
    (unwind-protect
        (progn
          (openui-runtime-load runtime (concat "root = TextContent(result.label)\n"
                                               "result = Query(\"read\", {id:7}, {label:\"waiting\"})"))
          (should (openui-json-equal request (openui-object "name" "read" "arguments" (openui-object "id" 7))))
          (funcall reply (openui-object "structuredContent" (openui-object "label" "Structured")
                                        "content" (vector (openui-object "type" "text" "text" "ignored"))))
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "Structured"))
          (openui--run-tool runtime "result" nil)
          (funcall reply (openui-object "isError" t
                                        "content" (vector (openui-object "type" "text" "text" "Failed"))))
          (let ((error (openui--work-error (gethash "result" (openui-runtime-work runtime)))))
            (should (equal (gethash "code" error) "mcp-error"))
            (should (equal (gethash "message" error) "Failed")))
          (should (openui-runtime-retry runtime "result"))
          (funcall reply (openui-object "content" (vector (openui-object "type" "text"
                                                                       "text" "{\"label\":\"JSON\"}"))))
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "JSON")))
      (openui-runtime-close runtime))))

(ert-deftest openui-query-shares-identical-in-flight-and-settled-calls ()
  (let* (requests
         (cancelled 0)
         (runtime (openui-runtime-create
                   nil :provider (lambda (_tool _args resolve reject)
                                   (push (cons resolve reject) requests)
                                   (lambda () (cl-incf cancelled)))
                   :schedule nil))
         (source (concat "root = TextContent(\"\" + first.value + second.value)\n"
                         "first = Query(\"read\", {a:1,b:2}, {value:0})\n"
                         "second = Query(\"read\", {b:2,a:1}, {value:0})")))
    (unwind-protect
        (progn
          (openui-runtime-load runtime source)
          (should (= (length requests) 1))
          (funcall (caar requests) (openui-object "value" 7))
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "77"))
          (openui-runtime-load runtime (concat source "\nthird = Query(\"read\", {a:1,b:2}, {value:0})"))
          (should (= (length requests) 1))
          (openui--run-tool runtime "first" nil)
          (openui--run-tool runtime "second" nil)
          (should (= (length requests) 2))
          (funcall (caar requests) (openui-object "value" 7))
          (should (= (length requests) 3))
          (funcall (cdar requests) "Retry me")
          (should (openui-runtime-retry runtime "second"))
          (should (= (length requests) 4))
          (openui-runtime-load runtime (concat source "\nfirst = null"))
          (should (= cancelled 0))
          (funcall (caar requests) (openui-object "value" 8))
          (should (eq (openui--work-status (gethash "second" (openui-runtime-work runtime))) 'success))
          (should (= (length requests) 4)))
      (openui-runtime-close runtime))))

(ert-deftest openui-query-waits-and-ignores-cancelled-results ()
  (let* (requests
         (library (openui-conformance-library))
         (parser (openui-parser-create library))
         (runtime (openui-runtime-create
                   library :provider
                   (lambda (tool args resolve _reject)
                     (let ((request (list tool args resolve nil)))
                       (push request requests)
                       (lambda () (setf (nth 3 request) t)))))))
    (unwind-protect
        (progn
          (openui-runtime-load
           runtime (openui-parser-push
                    parser (concat "$selection = \"a\"\nroot = Text(child.label)\n"
                                   "child = Query(\"child\", {id: parent.id}, {label: \"waiting\"})\n"
                                   "parent = Query(\"parent\", {requested: $selection}, {id: \"default\"})")))
          (should-not requests)
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "waiting"))
          (openui-runtime-load runtime (openui-parser-finish parser))
          (should (= (length requests) 1))
          (let ((stale (car requests)))
            (should (equal (gethash "requested" (nth 1 stale)) "a"))
            (openui-runtime-set runtime "$selection" "b")
            (should (nth 3 stale))
            (funcall (nth 2 stale) (openui-object "id" "stale"))
            (should (= (length requests) 2))
            (should (equal (gethash "requested" (nth 1 (car requests))) "b")))
          (funcall (nth 2 (car requests)) (openui-object "id" "b"))
          (should (equal (caar requests) "child"))
          (should (equal (gethash "id" (nth 1 (car requests))) "b"))
          (funcall (nth 2 (car requests)) (openui-object "label" "B"))
          (openui-runtime-set runtime "$selection" "c")
          (should (equal (openui-test--prop (openui-test--root runtime) "text") "B"))
          (let ((parent (gethash "parent" (openui-frame-tools (openui-runtime-frame runtime)))))
            (should (eq (gethash "__openui_refetching" parent) t)))
          (openui-runtime-close runtime)
          (should (nth 3 (car requests)))
          (funcall (nth 2 (car requests)) (openui-object "id" "c"))
          (should (= (length requests) 4)))
      (openui-runtime-close runtime))))

(ert-deftest openui-dependent-query-waits-for-its-parent-in-any-order ()
  (dolist (async '(nil t))
    (dolist (order '(child-first parent-first))
      (ert-info ((format "%s %s" (if async "async" "sync") order))
        (let* (child-calls pending
               (child "child = Query(\"child\", {id: parent.id, f: $f}, {label: \"waiting\"})\n")
               (parent "parent = Query(\"parent\", {f: $f}, {id: \"none\"})\n")
               (provider
                (lambda (tool args resolve _reject)
                  (let ((value (if (equal tool "parent")
                                   (openui-object "id" (if (equal (gethash "f" args) 1) "A" "B"))
                                 (push (format "%s/%s" (gethash "id" args) (gethash "f" args))
                                       child-calls)
                                 (openui-object "label" "done"))))
                    (if async
                        (push (lambda () (funcall resolve value)) pending)
                      (funcall resolve value))
                    nil)))
               (runtime (openui-runtime-create (openui-conformance-library) :provider provider))
               (settle (lambda ()
                         (while pending
                           (let ((due (nreverse pending)))
                             (setq pending nil)
                             (mapc #'funcall due))))))
          (unwind-protect
              (progn
                (openui-runtime-load
                 runtime (concat "$f = 1\nroot = Text(child.label)\n"
                                 (if (eq order 'child-first) (concat child parent) (concat parent child))))
                (funcall settle)
                (openui-runtime-set runtime "$f" 2)
                (funcall settle)
                (should (equal (nreverse child-calls) '("A/1" "B/2"))))
            (openui-runtime-close runtime)))))))

(ert-deftest openui-query-keeps-last-result-when-an-edit-changes-arguments ()
  (let* (requests
         (runtime (openui-runtime-create
                   (openui-conformance-library)
                   :provider (lambda (_tool args resolve _reject)
                               (push (cons (gethash "id" args) resolve) requests)
                               nil)))
         (source "root = Text(item.label)\nitem = Query(\"lookup\", {id:%d}, {label:\"Default\"})")
         (text (lambda () (openui-test--prop (openui-test--root runtime) "text")))
         (item (lambda () (gethash "item" (openui-frame-tools (openui-runtime-frame runtime))))))
    (unwind-protect
        (progn
          (openui-runtime-load runtime (format source 1))
          (should (equal (funcall text) "Default"))
          (funcall (cdar requests) (openui-object "label" "One"))
          (should (equal (funcall text) "One"))
          (let ((first (cdar requests)))
            (openui-runtime-load runtime (format source 2))
            (should (equal (caar requests) 2))
            (should (equal (funcall text) "One"))
            (should (eq (gethash "__openui_refetching" (funcall item)) t))
            (should (eq (gethash "__openui_loading" (funcall item)) :false))
            (funcall first (openui-object "label" "Stale"))
            (should (equal (funcall text) "One"))
            (funcall (cdar requests) (openui-object "label" "Two"))
            (should (equal (funcall text) "Two"))
            (should (eq (gethash "__openui_refetching" (funcall item)) :false))
            (openui-runtime-load
             runtime "root = Text(item.label)\nitem = Query(\"other\", {id:2}, {label:\"Default\"})")
            (should (equal (funcall text) "Default"))))
      (openui-runtime-close runtime))))

(ert-deftest openui-source-trims-trailing-whitespace ()
  (dolist (source '("root = TextContent(\"Cut   " "root = TextContent(\"Cut   \n\t "))
    (let ((frame (openui-runtime-load (openui-runtime-create) source)))
      (should (equal (openui-test--prop (openui-frame-root frame) "text") "Cut")))
    (let ((parser (openui-parser-create)))
      (openui-parser-push parser "root = TextContent(\"Cut")
      (openui-parser-push parser (substring source (length "root = TextContent(\"Cut")))
      (should (openui-program-equal-p (openui-parser-finish parser) (openui-parse source)))))
  (let ((frame (openui-runtime-load (openui-runtime-create) "root = TextContent(\"Kept   \")  \n")))
    (should (equal (openui-test--prop (openui-frame-root frame) "text") "Kept   "))))

(ert-deftest openui-required-checkbox-group-needs-one-checked-option ()
  (let ((rules (openui-object "required" t)))
    (should (equal (openui-validate-field (openui-object "r" :false "b" :false) rules)
                   "At least one option is required"))
    (should-not (openui-validate-field (openui-object "r" :false "b" t) rules))
    (should-not (openui-validate-field (openui-object "r" "x") rules))
    (should (equal (openui-validate-field (openui-object) rules) "This field is required"))
    (should-not (openui-validate-field (openui-object "r" :false "b" :false) (openui-object)))))

(ert-deftest openui-conformance-integrity-fails-without-upstream-in-ci ()
  (let* ((root (make-temp-file "openui-fixtures-" t))
         (openui-conformance-directory (expand-file-name "a/b/c/d/" root))
         (standard-output #'ignore))
    (unwind-protect
        (progn
          (make-directory openui-conformance-directory t)
          (let ((process-environment (cons "CI=true" process-environment)))
            (should-not (openui-conformance-integrity)))
          (let ((process-environment (cons "CI" process-environment)))
            (should (openui-conformance-integrity))))
      (delete-directory root t))))

(ert-deftest openui-mutation-awaits-result-and-rejects-concurrent-run ()
  (let* (resolve reject events results
         (runtime (openui-runtime-create
                   (openui-conformance-library)
                   :on-event (lambda (event) (push event events))
                   :provider (lambda (_tool _args success failure)
                               (setq resolve success reject failure)
                               nil)))
         (done (lambda (success) (push success results))))
    (openui-runtime-load
     runtime (concat "root = Stack([submit, Text(save.status)])\n"
                     "submit = Button(\"Save\", Action([@Run(save), @ToAssistant(\"Saved\")]))\n"
                     "save = Mutation(\"save\", {})"))
    (should (openui-runtime-click runtime "submit" done))
    (should-not (openui-runtime-click runtime "submit" done))
    (should (equal results '(nil)))
    (should-not events)
    (funcall reject "offline" "mcp-error")
    (should (equal results '(nil nil)))
    (should (equal (gethash "code" (car (openui-frame-errors (openui-runtime-frame runtime))))
                   "mcp-error"))
    (should (openui-runtime-click runtime "submit" done))
    (funcall resolve :false)
    (should (equal results '(t nil nil)))
    (should (equal (gethash "humanFriendlyMessage" (car events)) "Saved"))
    (should (eq (gethash "data" (gethash "save" (openui-frame-tools
                                              (openui-runtime-frame runtime)))) :false))
    (should-not (openui-frame-errors (openui-runtime-frame runtime)))))

(ert-deftest openui-query-refresh-schedules-and-cancels ()
  (let* ((calls 0) timers
         (runtime (openui-runtime-create
                   (openui-conformance-library)
                   :tools (openui-object "read" (lambda (_args)
                                                  (openui-object "text" (number-to-string (cl-incf calls)))))
                   :schedule (lambda (seconds tick)
                               (should (= seconds 2))
                               (let ((timer (list tick nil)))
                                 (push timer timers)
                                 (lambda () (setcar (cdr timer) t)))))))
    (openui-runtime-load runtime "root = Text(data.text)\ndata = Query(\"read\", {}, {text: \"default\"}, 2)")
    (should (equal (openui-test--prop (openui-test--root runtime) "text") "1"))
    (funcall (caar timers))
    (should (equal (openui-test--prop (openui-test--root runtime) "text") "2"))
    (openui-runtime-close runtime)
    (should (cadar timers))
    (funcall (caar timers))
    (should (= calls 2))))

(ert-deftest openui-diagnostics-recover-and-deduplicate ()
  (let* (reports
         (library (openui-conformance-library))
         (runtime (openui-runtime-create library :on-errors (lambda (errors) (push errors reports))))
         (render-failure (lambda (_frame) (error "View failed"))))
    (openui-runtime-load runtime "root = $switch ? null : Text(\"First\")")
    (should (equal (openui-runtime-render-view runtime (lambda (_frame) "Visible")) "Visible"))
    (should (equal (openui-runtime-render-view runtime render-failure) "Visible"))
    (openui-runtime-render-view runtime render-failure)
    (should (= (length reports) 1))
    (should (equal (gethash "code" (aref (car reports) 0)) "render-error"))
    (openui-runtime-render-view runtime (lambda (_frame) "Recovered"))
    (should (equal (car reports) []))
    (openui-runtime-set runtime "$switch" t)
    (openui-runtime-set runtime "$switch" t)
    (should (= (length reports) 3))
    (should (equal (gethash "source" (aref (car reports) 0)) "runtime"))
    (openui-runtime-load runtime (openui-parser-push (openui-parser-create library) "root = Text(\"Next\""))
    (should (= (length reports) 4))
    (should (equal (car reports) []))))

(ert-deftest openui-parser-defers-enums-and-entry-warning ()
  (let* ((library (openui-conformance-library))
         (parser (openui-parser-create library))
         (source "page = Stack([Text(\"Hello\", \"bad\")])")
         (pending (openui-parser-push parser source))
         (final (openui-parser-finish parser))
         (errors (openui-program-errors final)))
    (should-not (openui-program-errors pending))
    (should (equal (mapcar (lambda (item) (gethash "code" item)) errors)
                   '("type-mismatch" "no-root")))
    (should (equal (gethash "severity" (cadr errors)) "warning"))))

(ert-deftest openui-library-preserves-order-bindings-and-json-sentinels ()
  (let* ((library (openui-library-default))
         (components (openui-library-components library))
         (params (openui-signature-params (gethash "Input" components)))
         (values (openui-json-parse "{\"a\": null, \"b\": false, \"c\": {}, \"d\": []}")))
    (should (= (hash-table-count components) 84))
    (should (gethash "FollowUpItem" components))
    (should (equal (mapcar #'openui-param-name params) '("name" "placeholder" "type" "rules" "value")))
    (should (openui-param-binding (car (last params))))
    (should (eq (gethash "a" values) :null))
    (should (eq (gethash "b" values) :false))
    (should (hash-table-p (gethash "c" values)))
    (should (equal (gethash "d" values) []))
    (should-not (gethash "absent" values))
    (should-not (openui-validate-field "AB-12" (openui-object "pattern" "^(AB|CD)-[0-9]{2,4}$")))
    (should (openui-validate-field "BC-12" (openui-object "pattern" "^(AB|CD)-[0-9]{2,4}$")))
    (should (openui-validate-field "📝" (openui-object "maxLength" 1)))
    (should-not (openui-validate-field "https://[::1]:8080/a" (openui-object "url" t)))))

(defmacro openui-test--validation (name key option invalid valid)
  "Define a form submission test named NAME for KEY and OPTION.
Submit INVALID, then correct the value to VALID."
  `(ert-deftest ,name ()
     (let* (events
            (runtime (openui-runtime-create
                      nil :on-event (lambda (event) (push event events)))))
       (unwind-protect
           (progn
             (openui-runtime-load
              runtime (format (concat "root = Form(\"form\", Buttons([submit]), [field])\n"
                                       "field = Input(\"field\", null, null, {%s: %s})\n"
                                       "submit = Button(\"Submit\", @ToAssistant(\"sent\"))")
                               ,key (json-serialize ,option)))
             (openui-runtime-write runtime "field" ,invalid)
             (should-not (openui-runtime-click runtime "submit"))
             (should (gethash "field" (gethash "form" (openui-runtime-field-errors runtime))))
             (should-not events)
             (openui-runtime-write runtime "field" ,valid)
             (should-not (gethash "field" (gethash "form" (openui-runtime-field-errors runtime))))
             (should (openui-runtime-click runtime "submit"))
             (should (= (length events) 1)))
         (openui-runtime-close runtime)))))

(openui-test--validation openui-validation-required "required" t "" "ok")
(openui-test--validation openui-validation-negated-class "pattern" "^[\\D]+$" "123" "abc")

(ert-deftest openui-regexp-negated-shorthands-compose-with-character-classes ()
  (should (openui--pattern-p "^[\\D0]+$" "abc0"))
  (should-not (openui--pattern-p "^[\\D0]+$" "abc1"))
  (should (openui--pattern-p "^[^\\D]+$" "123"))
  (should-not (openui--pattern-p "^[^\\D]+$" "abc"))
  (should (openui--pattern-p "^[\\W]+$" "!é"))
  (should-not (openui--pattern-p "^[\\W]+$" "_abc"))
  (should (openui--pattern-p "^[\\WA-C]+$" "!éCB"))
  (should-not (openui--pattern-p "^[\\WA-C]+$" "!éD"))
  (should (openui--pattern-p "^[^\\W0-9]+$" "_abc"))
  (should-not (openui--pattern-p "^[^\\W0-9]+$" "_abc1"))
  (should (openui--pattern-p "^[\\w\\W]+$" "a!é\n"))
  (should-not (openui--pattern-p "^[^\\w\\W]+$" "a!é\n"))
  (should (openui--pattern-p "^[\\S]+$" "abc"))
  (should-not (openui--pattern-p "^[\\S]+$" "a b")))

(ert-deftest openui-regexp-shorthands-use-ecmascript-character-sets ()
  (with-syntax-table (copy-syntax-table)
    (modify-syntax-entry ?_ ".")
    (modify-syntax-entry ?é "w")
    (modify-syntax-entry ?x " ")
    (pcase-dolist (`(,escape ,members ,nonmembers)
                  '(("d" "0123456789" "a_١９")
                    ("w" "AZaz09_" "é١Kſ!")
                    ("s" "\t\n\v\f\r \u00a0\u1680\u2000\u200a\u2028\u2029\u202f\u205f\u3000\ufeff"
                     "x\u0085\u180e\u200b")))
      (dolist (template '("^\\%s+$" "^[\\%s]+$" "^[^\\%s]+$"))
        (let* ((inverse (upcase escape))
               (negated (string-prefix-p "^[^" template))
               (positive (format template (if negated inverse escape)))
               (negative (format template (if negated escape inverse))))
          (should (openui--pattern-p positive members))
          (should-not (openui--pattern-p positive nonmembers))
          (should (openui--pattern-p negative nonmembers))
          (should-not (openui--pattern-p negative members)))))))

(openui-test--validation openui-validation-email "email" t "invalid@site" "a@site.test")
(openui-test--validation openui-validation-url "url" t "site.test" "https://site.test/path")
(openui-test--validation openui-validation-numeric "numeric" t "many" "1.25")
(openui-test--validation openui-validation-min "min" 3 "2" "3")
(openui-test--validation openui-validation-max "max" 3 "4" "3")
(openui-test--validation openui-validation-min-length "minLength" 2 "a" "ab")
(openui-test--validation openui-validation-max-length "maxLength" 2 "abc" "ab")
(openui-test--validation openui-validation-pattern "pattern" "^[A-Z]\\d{2}$" "a25" "A25")

(defmacro openui-test--parser-code (name code source &optional statement path)
  "Define a test NAME for CODE in SOURCE at optional STATEMENT and PATH."
  `(ert-deftest ,name ()
     (let* ((program (openui-parse ,source))
            (diagnostic (seq-find (lambda (item) (equal (gethash "code" item) ,code))
                                  (openui-program-errors program))))
       (should diagnostic)
       (should (equal (gethash "source" diagnostic) "parser"))
       (should (equal (gethash "statementId" diagnostic) ,statement))
       (should (equal (gethash "path" diagnostic) ,path))
       (should (stringp (gethash "message" diagnostic))))))

(openui-test--parser-code openui-parser-unknown-component "unknown-component"
                         "root = Stack([Missing()])" "root")
(openui-test--parser-code openui-parser-missing-required "missing-required"
                         "root = Stack([TextContent()])" "root" "/text")
(openui-test--parser-code openui-parser-null-required "null-required"
                         "root = Stack([TextContent(null)])" "root" "/text")
(openui-test--parser-code openui-parser-type-mismatch "type-mismatch"
                         "root = Stack([TextContent(123)])" "root" "/text")
(openui-test--parser-code openui-parser-excess-args "excess-args"
                         "root = Stack([TextContent(\"text\", null, \"extra\")])" "root")
(openui-test--parser-code openui-parser-inline-reserved "inline-reserved"
                         "root = Stack([Query(\"tool\", {}, [])])" "root")
(openui-test--parser-code openui-parser-unknown-function "unknown-function"
                         "root = Stack([@Missing()])" "root")
(openui-test--parser-code openui-parser-query-cycle "query-cycle"
                         "root = Stack([])\na = Query(\"a\", {b:b}, {})\nb = Query(\"b\", {a:a}, {})" "a")
(openui-test--parser-code openui-parser-no-root "no-root" "value = 10")
(openui-test--parser-code openui-parser-parse-failed "parse-failed" "???")

(ert-deftest openui-parser-parse-exception ()
  (cl-letf (((symbol-function 'openui--scan-source)
             (lambda (&rest _) (error "Injected parser failure"))))
    (let* ((program (openui-parse "root = Stack([])"))
           (error (car (openui-program-errors program))))
      (should (openui-program-final program))
      (should-not (openui-program-entry program))
      (should (equal (gethash "source" error) "parser"))
      (should (equal (gethash "code" error) "parse-exception"))
      (should (string-match-p "Injected parser failure" (gethash "message" error))))))

(ert-deftest openui-runtime-tool-error-and-retry ()
  (dolist (kind '(query mutation))
    (let* (requests
           (runtime (openui-runtime-create
                     nil :provider (lambda (_name _args resolve reject)
                                     (push (cons resolve reject) requests) nil)))
           (tool (lambda () (gethash "work" (openui-frame-tools (openui-runtime-frame runtime)))))
           (status (lambda () (gethash "status" (funcall tool)))))
      (unwind-protect
          (progn
            (openui-runtime-load
             runtime (concat "root = Button(\"Run\", @Run(work))\nwork = "
                             (if (eq kind 'query)
                                 "Query(\"fetch\", {}, {label: \"default\"})"
                               "Mutation(\"save\", {})")))
            (when (eq kind 'mutation)
              (should (equal (funcall status) "idle"))
              (should (openui-runtime-click runtime "root")))
            (should (equal (funcall status) "loading"))
            (should-not (openui-runtime-retry runtime "work"))
            (if (eq kind 'query)
                (progn
                  (should (eq (gethash "__openui_loading" (funcall tool)) t))
                  (should (equal (gethash "label" (gethash "data" (funcall tool))) "default")))
              (should (eq (gethash "data" (funcall tool)) :null)))
            (funcall (cdar requests) "Offline")
            (should (equal (funcall status) "error"))
            (let ((diagnostic (car (openui-frame-errors (openui-runtime-frame runtime)))))
              (should (equal (gethash "code" diagnostic) "tool-error"))
              (should (equal (gethash "source" diagnostic) (symbol-name kind))))
            (should (openui-runtime-retry runtime "work"))
            (should (= (length requests) 2))
            (should (equal (funcall status) "loading"))
            (should-not (openui-frame-errors (openui-runtime-frame runtime)))
            (funcall (caar requests) (openui-object "label" "done"))
            (should (equal (funcall status) "success"))
            (should (equal (gethash "label" (gethash "data" (funcall tool))) "done"))
            (should-not (openui-runtime-retry runtime "work")))
        (openui-runtime-close runtime)))))

(ert-deftest openui-runtime-action-set-reset-run-url-and-custom ()
  (let* ((library (openui-conformance-library))
         (spec (openui-library-spec library))
         (runtime-library
          (let* ((spec (copy-hash-table spec))
                 (schema (copy-hash-table (gethash "schema" spec)))
                 (actions (copy-hash-table (gethash "actions" schema))))
            (puthash "Trace" (openui-object "params" (openui-object "properties"
                                                                     (openui-object "mark" (openui-object "type" "string"))))
                     actions)
            (puthash "actions" actions schema)
            (puthash "schema" schema spec)
            (openui-library-from-spec spec)))
         events calls
         (runtime (openui-runtime-create
                   runtime-library :on-event (lambda (event) (push event events))
                   :tools (openui-object "save" (lambda (args) (push args calls) t)))))
    (unwind-protect
        (progn
          (openui-runtime-load
           runtime (concat "$state = \"default\"\nwork = Mutation(\"save\", {value: $state})\n"
                           "root = Button(\"Run\", Action([@Set($state, \"changed\"), @Run(work), "
                           "@OpenUrl(\"https://example.org\"), @Reset($state), @Trace($state)]))"))
          (should (openui-runtime-click runtime "root"))
          (should (equal (gethash "value" (car calls)) "changed"))
          (should (equal (gethash "$state" (openui-runtime-state runtime)) "default"))
          (should (equal (mapcar (lambda (event) (gethash "type" event)) events) '("Trace" "open_url")))
          (should (equal (gethash "mark" (gethash "params" (car events))) "default"))
          (should (equal (gethash "url" (gethash "params" (cadr events))) "https://example.org")))
      (openui-runtime-close runtime))))

(provide 'openui-test)
;;; openui-test.el ends here
