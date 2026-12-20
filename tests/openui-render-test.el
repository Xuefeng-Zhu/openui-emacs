;;; openui-render-test.el --- ERT tests for native OpenUI views -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Exercise the native buffer and its interactive commands in batch Emacs.

;;; Code:

(require 'ert)
(require 'openui)

(defconst openui-render-test--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing the renderer tests.")

(ert-deftest openui-view-strict-compile-from-source ()
  (let* ((source (expand-file-name ".." openui-render-test--directory))
         (files (file-expand-wildcards (expand-file-name "openui*.el" source) t))
         (emacs (expand-file-name invocation-name invocation-directory)))
    (dolist (order (list files (reverse files)))
      (let ((default-directory (file-name-as-directory (make-temp-file "openui-compile-" t))))
        (unwind-protect
            (with-temp-buffer
              (dolist (file files)
                (copy-file file (file-name-nondirectory file)))
              (let ((status
                     (apply #'call-process emacs nil t nil "-Q" "--batch" "-L" "."
                            "--eval" "(setq byte-compile-error-on-warn t)"
                            "-f" "batch-byte-compile" (mapcar #'file-name-nondirectory order))))
                ;; Ignore installation notices from relocated Emacs builds.
                (should (equal (list status
                                     (replace-regexp-in-string
                                      "^Warning: \\(?:arch-dependent data dir\\|Lisp directory\\) .*\n" ""
                                      (buffer-string)))
                               '(0 "")))))
          (delete-directory default-directory t))))))

(defmacro openui-render-test--view (source &rest body)
  "Mount SOURCE and evaluate BODY in a native buffer with RUNTIME available."
  (declare (indent 1))
  `(let* ((runtime (openui-runtime-create))
          (buffer (openui-view-mount runtime)))
     (unwind-protect
         (with-current-buffer buffer
           (openui-runtime-load runtime ,source)
           (goto-char (point-min))
           (should-not openui-view--diagnostics)
           ,@body)
       (kill-buffer buffer)
       (openui-runtime-close runtime))))

(ert-deftest openui-view-stream-does-not-declare-a-partial-state-token ()
  (dolist (prefix '("" "earlier = TextContent(\"\" + $d)\n"))
    (let* ((first (concat prefix "root = TextContent(\"\" + $d"))
           (last "ays)\n$days = 7")
           (parser (openui-parser-create))
           (stream (openui-runtime-create))
           (batch (openui-runtime-create))
           (buffer (openui-view-mount stream))
           (action (openui-object "type" "continue_conversation"))
           (expected (if (string-empty-p prefix)
                         (openui-object "$days" 7)
                       (openui-object "$d" :null "$days" 7)))
           stream-event batch-event)
      (unwind-protect
          (progn
            (openui-runtime-subscribe-events stream (lambda (event) (setq stream-event event)))
            (openui-runtime-subscribe-events batch (lambda (event) (setq batch-event event)))
            (openui-runtime-load stream (openui-parser-push parser first))
            (should (eq (gethash "$d" (openui-runtime-state stream))
                        (unless (string-empty-p prefix) :null)))
            (openui-runtime-load stream (openui-parser-push parser last))
            (openui-runtime-load stream (openui-parser-finish parser))
            (openui-runtime-load batch (concat first last))
            (should (openui-json-equal (openui-runtime-state batch) expected))
            (should (openui-json-equal (openui-runtime-state stream) (openui-runtime-state batch)))
            (should (openui-runtime-dispatch stream action))
            (should (openui-runtime-dispatch batch action))
            (should (openui-json-equal (gethash "formState" batch-event) expected))
            (should (openui-json-equal (gethash "formState" stream-event)
                                       (gethash "formState" batch-event))))
        (kill-buffer buffer)
        (openui-runtime-close stream)
        (openui-runtime-close batch)))))

(defun openui-render-test--search (text)
  "Find TEXT and return its starting position without moving point."
  (save-excursion
    (goto-char (point-min))
    (should (search-forward text nil t))
    (match-beginning 0)))

(ert-deftest openui-view-stream-keeps-undecodable-unicode-escape-visible ()
  ;; Each prefix matches the pinned upstream double-quoted lexer.
  (let* ((parser (openui-parser-create))
         (runtime (openui-runtime-create))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (with-current-buffer buffer
          (openui-runtime-load runtime (openui-parser-push parser "root = TextContent(\"Code "))
          (openui-render-test--search "Code")
          (cl-loop for chunk across "\\u1234"
                   for text in '("\\" "\\u" "\\u1" "\\u12" "\\u123" "ሴ")
                   do (openui-runtime-load runtime (openui-parser-push parser (char-to-string chunk)))
                   do (should (equal (string-trim (buffer-string)) (concat "Code " text))))
          (openui-runtime-load runtime (openui-parser-push parser "\")"))
          (openui-runtime-load runtime (openui-parser-finish parser))
          (should (equal (string-trim (buffer-string)) "Code ሴ"))
          (openui-runtime-load runtime "root = TextContent(\"Code \\u12x4\")")
          (should (equal (string-trim (buffer-string)) "Code \\u12x4")))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-stream-decodes-newlines-around-a-dangling-backslash ()
  (dolist (suffixes '(nil (("n" . "a\nb\n") ("c" . "a\nb\nc") ("\")" . "a\nb\nc"))
                         (("\\" . "a\nb\\") ("\")" . "a\nb\\"))))
    (let* ((parser (openui-parser-create))
           (runtime (openui-runtime-create))
           (buffer (openui-view-mount runtime))
           (expected "a\nb"))
      (unwind-protect
          (with-current-buffer buffer
            (dolist (chunk (append '(("root = TextContent(\"a\\nb" . "a\nb")
                                     ("\\" . "a\nb\\"))
                                   suffixes))
              (setq expected (cdr chunk))
              (openui-runtime-load runtime (openui-parser-push parser (car chunk)))
              (should (equal (buffer-string) (concat expected "\n"))))
            (openui-runtime-load runtime (openui-parser-finish parser))
            (should (equal (buffer-string) (concat expected "\n")))
            (openui-runtime-load runtime "root = TextContent(\"raw\nescaped\\nend\")")
            (should (equal (buffer-string) "raw\nescaped\nend\n")))
        (kill-buffer buffer)
        (openui-runtime-close runtime)))))

(defun openui-render-test--press (text)
  "Activate the control labelled TEXT through the view's command."
  (openui-view-activate (openui-render-test--search text)))

(defun openui-render-test--field (id)
  "Return the first live widget for component ID."
  (let ((identity (openui-element-identity (car (openui-runtime-find openui-view--runtime id)))))
    (seq-some (lambda (part)
                (and (equal identity (car (openui-render--part-key (openui-view--fragment-part part))))
                     (openui-view--fragment-widget part)))
              openui-view--fragments)))

(ert-deftest openui-view-stream-keeps-an-unfinished-binding-read-only ()
  (let* (event
         (runtime (openui-runtime-create nil :on-event (lambda (value) (setq event value))))
         (parser (openui-parser-create))
         (buffer (openui-view-mount runtime))
         (prefix (concat "$name = \"seed\"\n$other = \"\"\n"
                         "root = Stack([other, field, Button(\"Send\")])\n"
                         "other = Input(\"other\", \"Other\", \"text\", null, $other)\n"
                         "field = Input(\"name\", \"Name\", \"text\", null, $"))
         (keys '("$n" "$na" "$nam" "$name")))
    (unwind-protect
        (with-current-buffer buffer
          (openui-runtime-load runtime (openui-parser-push parser prefix))
          (cl-loop for char across "name"
                   for key in keys
                   do (openui-runtime-load runtime (openui-parser-push parser (char-to-string char)))
                   do (let ((position (openui-render-test--search "Name [")))
                        (should-not (openui-render-test--field "field"))
                        (should-error (openui-view-edit-field (+ position 6) "Wrong") :type 'user-error)
                        (openui-runtime-write runtime "field" "Wrong")
                        (should (equal (gethash key (openui-runtime-state runtime))
                                       (and (equal key "$name") "seed"))))
                   do (openui-view-edit-field (widget-field-start (openui-render-test--field "other"))
                                              "Typed"))
          (openui-runtime-load runtime (openui-parser-push parser " "))
          (should-not (openui-render-test--field "field"))
          (openui-runtime-load runtime (openui-parser-push parser ")"))
          (openui-view-edit-field (widget-field-start (openui-render-test--field "field")) "Ada")
          (openui-runtime-load runtime (openui-parser-finish parser))
          (should (button-at (openui-render-test--search "[Send]")))
          (openui-render-test--press "[Send]")
          (should (openui-json-equal (gethash "formState" event)
                                     (openui-object
                                      "$name" "Ada" "$other" "Typed"
                                      "name" (openui-object "value" "Ada" "componentType" "input")
                                      "other" (openui-object "value" "Typed" "componentType" "input")))))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-stream-keeps-a-possible-binding-read-only ()
  (let* ((root "root = Stack([f,TextContent(\"Echo: \"+$name), Button(\"Send\")])\n")
         (label (concat root "f = Input(\"name\", \"Your name\""))
         (closed (concat label ", \"text\", null, $name)"))
         (source (concat closed "\n$name = \"Bob\"")))
    (dotimes (split (1+ (length source)))
      (ert-info ((format "Split at %d" split))
        (let* (events
               (runtime (openui-runtime-create nil :on-event (lambda (event) (push event events))))
               (parser (openui-parser-create))
               (buffer (openui-view-mount runtime))
               (expected (if (< split (length closed)) "Bob" "Ada")))
          (unwind-protect
              (with-current-buffer buffer
                (openui-runtime-load runtime (openui-parser-push parser (substring source 0 split)))
                (when (openui-runtime-find runtime "f")
                  (if-let* ((widget (openui-render-test--field "f")))
                      (openui-view-edit-field (widget-field-start widget) "Ada")
                    (openui-runtime-write runtime "f" "Ada")))
                (openui-runtime-load runtime (openui-parser-push parser (substring source split)))
                (openui-runtime-load runtime (openui-parser-finish parser))
                (let ((displayed (widget-value (openui-render-test--field "f"))))
                  (openui-render-test--search (concat "Echo: " displayed))
                  (openui-render-test--press "[Send]")
                  (should (= (length events) 1))
                  (should (openui-json-equal (gethash "formState" (car events))
                                             (openui-object
                                              "$name" displayed
                                              "name" (openui-object "value" displayed "componentType" "input"))))
                  (should (equal displayed expected))))
            (kill-buffer buffer)
            (openui-runtime-close runtime)))))
    (dolist (binding-slot '(t nil))
      (let* (event
             (library (openui-library-load (expand-file-name "spec/library.json" openui--package-directory)))
             (runtime (openui-runtime-create library :on-event (lambda (value) (setq event value))))
             (parser (openui-parser-create library))
             (buffer (openui-view-mount runtime)))
        (unwind-protect
            (with-current-buffer buffer
              (unless binding-slot
                (let ((signature (gethash "Input" (openui-library-components library))))
                  (setf (openui-signature-params signature)
                        (cl-remove-if #'openui-param-binding (openui-signature-params signature)))))
              (openui-runtime-load runtime (openui-parser-push parser label))
              (when binding-slot
                (let* ((text "Your name [") (position (+ (openui-render-test--search text) (length text))))
                  (should-error (openui-view-edit-field position "Ada") :type 'user-error))
                (openui-runtime-load runtime (openui-parser-push parser ")")))
              (let ((widget (openui-render-test--field "f")))
                (openui-view-edit-field (widget-field-start widget) "Ada")
                (should (equal (widget-value widget) "Ada")))
              (openui-runtime-load runtime (openui-parser-finish parser))
              (openui-render-test--press "[Send]")
              (should (equal (openui--get (openui--get (gethash "formState" event) "name") "value") "Ada")))
          (kill-buffer buffer)
          (openui-runtime-close runtime))))))

(ert-deftest openui-view-patch-updates-untouched-and-reset-defaults ()
  ;; Compare createStore.initialize and reset at upstream 1d57534.
  (dolist (case '(untouched reset written hydrated))
    (let* ((state (and (eq case 'hydrated) (openui-object "$label" "before")))
           (runtime (openui-runtime-create nil :state state))
           (parser (openui-parser-create))
           (buffer (openui-view-mount runtime)))
      (unwind-protect
          (with-current-buffer buffer
            (openui-runtime-load
             runtime (openui-parser-push
                      parser (concat "$label = \"before\"\n"
                                     "root = Stack([label])\n"
                                     "label = Input(\"label\", \"\", \"text\", null, $label)\n")))
            (openui-runtime-load runtime (openui-parser-finish parser))
            (should (equal (widget-value (openui-render-test--field "label")) "before"))
            (when (memq case '(reset written))
              (openui-view-edit-field (widget-field-start (openui-render-test--field "label")) "typed")
              (should (equal (widget-value (openui-render-test--field "label")) "typed")))
            (when (eq case 'reset)
              (openui-runtime-reset runtime "$label")
              (should (equal (widget-value (openui-render-test--field "label")) "before")))
            (openui-runtime-apply-patch runtime "$label = \"after\"")
            (should (equal (widget-value (openui-render-test--field "label"))
                           (pcase case ('written "typed") ('hydrated "before") (_ "after")))))
        (kill-buffer buffer)
        (openui-runtime-close runtime)))))

(ert-deftest openui-view-run-coalesces-in-flight-query-refreshes ()
  ;; Two invalidations during a fetch coalesce in upstream 1d57534.
  (dolist (settlement '(resolve reject closed))
    (let* (requests
           (cancelled 0)
           (runtime (openui-runtime-create
                     nil :provider (lambda (_name _args resolve reject)
                                     (push (cons resolve reject) requests)
                                     (lambda () (cl-incf cancelled)))))
           (buffer (openui-view-mount runtime)))
      (unwind-protect
          (with-current-buffer buffer
            (openui-runtime-load
             runtime (concat "root = Stack([refresh, TextContent(q.label)])\n"
                             "refresh = Button(\"Refresh\", Action([@Run(q)]))\n"
                             "q = Query(\"read\", {}, {label:\"Waiting\"})"))
            (openui-render-test--search "Waiting")
            (openui-render-test--press "[Refresh]")
            (openui-render-test--press "[Refresh]")
            (should (= (length requests) 1))
            (when (eq settlement 'closed)
              (openui-runtime-close runtime)
              (should (= cancelled 1)))
            (if (eq settlement 'reject)
                (funcall (cdar requests) "Offline")
              (funcall (caar requests) (openui-object "label" "First result")))
            (if (eq settlement 'closed)
                (should (= (length requests) 1))
              (should (= (length requests) 2))
              (funcall (caar requests) (openui-object "label" "Refreshed result"))
              (openui-render-test--search "Refreshed result")
              (should (= (length requests) 2))))
        (kill-buffer buffer)
        (openui-runtime-close runtime)))))

(defconst openui-render-test--ticket-tracker
  "root = Stack([CardHeader(\"Tickets\"), form, createError, tbl])
$title = \"\"
$priority = \"medium\"
tickets = Query(\"list_tickets\", {}, {rows: []})
createResult = Mutation(\"create_ticket\", {title: $title, priority: $priority})
form = Form(\"create\", Buttons([submitBtn]), [titleField, priorityField])
titleField = FormControl(\"Title\", Input(\"title\", \"Ticket title\", \"text\", {required: true}, $title))
priorityField = FormControl(\"Priority\", Select(\"priority\", [SelectItem(\"low\", \"Low\"), SelectItem(\"medium\", \"Medium\"), SelectItem(\"high\", \"High\")], null, null, $priority))
submitBtn = Button(\"Create\", Action([@Run(createResult), @Run(tickets), @Reset($title, $priority)]), \"primary\")
createError = createResult.status == \"error\" ? Callout(\"error\", \"Could not create the ticket\", createResult.error) : null
tbl = Table([Col(\"Title\", tickets.rows.title), Col(\"Priority\", tickets.rows.priority)])"
  "Ticket tracker from the OpenUI queries and mutations documentation.")


(ert-deftest openui-view-empty-tables-charts-and-lists ()
  (openui-render-test--view
      "root = Stack([TextContent(\"ok\"),Table([Col(\"X\",[])])])"
    (openui-render-test--search "ok")
    (should (button-at (openui-render-test--search "X"))))
  (openui-render-test--view
      (concat "root = Stack([EditableTable(\"scores\", [{type:\"number\",key:\"Score\",header:\"\"}], []), "
              "BarChart([], [Series(\"Empty\", [])]), LineChart([], []), PieChart([], []), "
              "ScatterChart([ScatterSeries(\"Empty\", [])]), ListBlock([]), TextContent(\"Still here\")])")
    (should (button-at (openui-render-test--search "Score")))
    (openui-render-test--search "Still here")))

(ert-deftest openui-view-ticket-tracker-creates-first-ticket ()
  (let* ((rows [])
         (tools (openui-object
                 "list_tickets" (lambda (_args) (openui-object "rows" rows))
                 "create_ticket" (lambda (args) (setq rows (vector args)) (aref rows 0))))
         (runtime (openui-runtime-create nil :tools tools))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (with-current-buffer buffer
          (openui-runtime-load runtime openui-render-test--ticket-tracker)
          (should-not openui-view--diagnostics)
          (should (button-at (openui-render-test--search "[Create]")))
          (openui-view-next-control)
          (openui-view-edit-field (point) "First ticket")
          (openui-render-test--press "[Create]")
          (should-not openui-view--diagnostics)
          (openui-render-test--search "First ticket")
          (should (equal (gethash "title" (aref rows 0)) "First ticket"))
          (should (equal (gethash "priority" (aref rows 0)) "medium"))
          (should (equal (gethash "$title" (openui-runtime-state runtime)) "")))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-bundled-library-complete ()
  (let* ((components (openui-library-components (openui-library-default)))
         (known (hash-table-keys components)))
    (should (= (length known) 84))
    (should (= (hash-table-count openui-render--builtins) 84))
    (dolist (name known)
      (should (functionp (gethash name openui-render--builtins))))))

(ert-deftest openui-view-private-component-registries-are-isolated ()
  (let* ((spec (expand-file-name "spec/library.json"
                                 (file-name-directory (locate-library "openui"))))
         (status-library (openui-library-load spec))
         (plain-library (openui-library-load spec))
         (status-runtime (openui-runtime-create status-library))
         (plain-runtime (openui-runtime-create plain-library))
         (source "root = StatusBox(\"Ready\")")
         (status-buffer (openui-view-mount status-runtime))
         (plain-buffer (openui-view-mount plain-runtime)))
    (unwind-protect
        (progn
          (openui-define-component
           "StatusBox"
           (openui-object "type" "object" "required" ["label"]
                          "properties" (openui-object "label" (openui-object "type" "string")))
           (lambda (props) (openui-render-line (gethash "label" props) 'openui-heading))
           status-library)
          (openui-runtime-load status-runtime source)
          (with-current-buffer status-buffer
            (openui-render-test--search "Ready")
            (should-not openui-view--diagnostics))
          (openui-runtime-load plain-runtime source)
          (with-current-buffer plain-buffer
            (should (seq-some (lambda (diagnostic)
                                (equal (gethash "code" diagnostic) "unknown-component"))
                              openui-view--diagnostics)))
          (openui-runtime-load plain-runtime "root = TextContent(\"Separate library\")")
          (with-current-buffer plain-buffer
            (openui-render-test--search "Separate library")
            (should-not openui-view--diagnostics))
          (should-not (gethash "StatusBox" (openui-library-components (openui-library-default)))))
      (dolist (buffer (list status-buffer plain-buffer)) (kill-buffer buffer))
      (dolist (runtime (list status-runtime plain-runtime)) (openui-runtime-close runtime)))))

(ert-deftest openui-view-registered-field-participates-in-validation-and-events ()
  (let* (event
         (library (openui-library-load (expand-file-name "spec/library.json" openui--package-directory)))
         (runtime (openui-runtime-create library :on-event (lambda (value) (setq event value))))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (with-current-buffer buffer
          (openui-define-component
           "BadgeField"
           (openui-object "type" "object" "required" ["name"]
                          "properties" (openui-object "name" (openui-object "type" "string")
                                                      "rules" (openui-object "type" "object")))
           (lambda (props)
             (openui-render--editable 'value (openui-render--read-field)
                                      (list #'openui-render--write openui-render--id)
                                      (gethash "name" props)))
           library 'field)
          (openui-runtime-load
           runtime (concat "root = Form(\"badge\", Buttons([Button(\"Send\")]), [entry])\n"
                           "entry = BadgeField(\"badge_id\", {required: true})"))
          (should-not openui-view--diagnostics)
          (openui-render-test--press "[Send]")
          (should-not event)
          (should (equal (openui--get (gethash "badge" (openui-runtime-field-errors runtime)) "badge_id")
                         "This field is required"))
          (openui-view-edit-field (widget-field-start (openui-render-test--field "entry")) "42")
          (openui-render-test--press "[Send]")
          (should (openui-json-equal (openui--get (gethash "formState" event) "badge")
                                     (openui-object "badge_id" (openui-object "value" "42"
                                                                              "componentType" "badgefield")))))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-layout-prose-images-and-sortable-table ()
  (let ((openui-ascii t))
    (openui-render-test--view
        (concat "root = Card([CardHeader(\"Details\", \"Subtitle\"), doc, image, data])\n"
                "doc = MarkDownRenderer(\"# Heading\\n**bold** *italic* `code` [site](https://example.org)\\n- List\")\n"
                "image = Image(\"Sunrise\", \"photo.png\")\n"
                "data = Table([Col(\"Name\", [\"longer\", \"a\"]), Col(\"Count\", [12, 2], \"number\")])")
      (should (derived-mode-p 'special-mode))
      (should (string-prefix-p "+-" (buffer-string)))
      (let ((title (openui-render-test--search "Details")))
        (should (eq (get-text-property title 'face) 'openui-heading))
        (should (equal (substring-no-properties (get-text-property title 'line-prefix)) "| ")))
      (should (eq (get-text-property (openui-render-test--search "bold") 'face) 'bold))
      (should (eq (get-text-property (openui-render-test--search "italic") 'face) 'italic))
      (should (eq (get-text-property (openui-render-test--search "code") 'face) 'openui-code))
      (should (equal (get-text-property (openui-render-test--search "Sunrise") 'openui-description)
                     "Sunrise"))
      (openui-render-test--search "- List")
      (let (opened)
        (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url))))
          (openui-render-test--press "site")
          (should (equal opened "https://example.org"))))
      (let ((start (openui-render-test--search "longer")))
        (should (string-match-p "longer +| +12" (buffer-substring-no-properties start (point-max)))))
      (openui-render-test--press "Count")
      (should (< (openui-render-test--search "a      |") (openui-render-test--search "longer")))
      (openui-render-test--press "Count")
      (should (> (openui-render-test--search "a      |") (openui-render-test--search "longer"))))))

(ert-deftest openui-view-card-items-key-and-style-context-cards ()
  (openui-render-test--view
      (concat "root = ContextCardBlock(@Each($items, \"item\", ContextCardItem(item.id, item.id, \"**Body**\", \"gray\")), \"grid\", true)\n"
              "$items = [{id:\"Alpha\"}, {id:\"Beta\"}]")
    (let* ((items (openui--get (openui-element-props (openui-frame-root (openui-runtime-frame runtime))) "items"))
           (alpha (openui-element-identity (aref items 0)))
           (beta (openui-element-identity (aref items 1))))
      (should-not (equal alpha beta))
      (should (eq (get-text-property (point-min) 'face) 'openui-recessed))
      (should (eq (get-text-property (openui-render-test--search "Body") 'face) 'bold))
      (openui-runtime-set runtime "$items" (vector (openui-object "id" "Beta") (openui-object "id" "Alpha")))
      (let ((items (openui--get (openui-element-props (openui-frame-root (openui-runtime-frame runtime))) "items")))
        (should (equal beta (openui-element-identity (aref items 0))))
        (should (equal alpha (openui-element-identity (aref items 1))))))))

(ert-deftest openui-view-card-block-grid-responsive-and-carousel ()
  (let ((source "root = ContextCardBlock([ContextCardItem(\"a\", \"First\"), ContextCardItem(\"b\", \"Second\")], %s, %s, null, 24)"))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 24)))
      (openui-render-test--view (format source "\"grid\"" "true")
        (should-not (string-match-p "First.*Second" (buffer-string))))
      (openui-render-test--view (format source "\"grid\"" "false")
        (should (string-match-p "First]   \\[ Second" (buffer-string)))))
    (openui-render-test--view (format source "\"carousel\"" "true")
      (openui-render-test--search "First")
      (should-not (string-match-p "Second" (buffer-string)))
      (openui-render-test--press "[Next]")
      (openui-render-test--search "Second")
      (should-not (string-match-p "First" (buffer-string))))))

(ert-deftest openui-view-card-grid-reflows-when-window-width-changes ()
  (let ((width 24))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) width)))
      (openui-render-test--view
          (concat "root = ContextCardBlock([ContextCardItem(\"a\", \"First\"), "
                  "ContextCardItem(\"b\", \"Second\")], \"grid\", true)")
        (should-not (string-match-p "First.*Second" (buffer-string)))
        (save-window-excursion
          (set-window-buffer (selected-window) (current-buffer))
          (setq width 80)
          (openui-view--resize (selected-window))
          (should (string-match-p "First.*Second" (buffer-string))))))))

(ert-deftest openui-view-row-layout-honors-gap-and-justification ()
  (openui-render-test--view
      "root = Stack([TextContent(\"One\"), TextContent(\"Two\")], \"row\", \"none\")"
    (should (equal (buffer-substring-no-properties (point-min) (point-max)) "OneTwo\n")))
  (openui-render-test--view
      "root = Stack([TextContent(\"One\"), TextContent(\"Two\")], \"row\", \"xl\", null, \"end\")"
    (should (string-match-p "^ +One   Two$" (buffer-string)))))

(ert-deftest openui-view-containers-align-columns-and-keep-row-widgets ()
  (openui-render-test--view "root = Stack([TextContent(\"End\")], \"column\", null, \"end\")"
    (let ((prefix (get-text-property (openui-render-test--search "End") 'line-prefix)))
      (should (> (length prefix) 0))))
  (openui-render-test--view
      (concat "root = Stack([field, TextContent(\"Neighbor\")], \"row\", \"s\")\n"
              "$value = \"initial\"\nfield = Input(\"name\", null, null, null, $value)")
    (should (string-match-p "initial.*Neighbor" (buffer-string)))
    (openui-view-edit-field (widget-field-start (openui-render-test--field "field")) "edited")
    (should (string-match-p "edited.*Neighbor" (buffer-string)))
    (should (equal (gethash "$value" (openui-runtime-state runtime)) "edited"))))

(ert-deftest openui-view-text-content-renders-markdown-with-size ()
  (openui-render-test--view
      "root = TextContent(\"**Headline**\\n> A quote\\n1. ~~Old~~ <https://example.org>\", \"large-heavy\")"
    (let ((headline (openui-render-test--search "Headline"))
          (old (openui-render-test--search "Old")))
      (should (memq 'bold (get-text-property headline 'face)))
      (should (memq 'openui-large (get-text-property headline 'face)))
      (should (equal (car (get-text-property old 'face)) '(:strike-through t)))
      (should (button-at (openui-render-test--search "https://example.org")))
      (should-not (string-match-p "\\*\\*Headline\\*\\*" (buffer-string))))))

(ert-deftest openui-view-code-block-fontifies-known-languages ()
  (openui-render-test--view "root = CodeBlock(\"elisp\", \"(defun hello () nil)\")"
    (let ((faces (get-text-property (openui-render-test--search "hello") 'face)))
      (should (memq 'font-lock-function-name-face faces))
      (should (memq 'openui-code faces))))
  (openui-render-test--view "root = CodeBlock(\"unknown-language\", \"raw code\")"
    (should (eq (get-text-property (openui-render-test--search "raw code") 'face) 'openui-code))))

(ert-deftest openui-view-markdown-tables-tasks-math-and-nested-quotes ()
  (let ((openui-ascii t))
    (openui-render-test--view
        (format "root = MarkDownRenderer(%s)"
                (json-serialize
                 (concat "| Name | Qty |\n| --- | ---: |\n| [Docs](https://example.org) | 4 |\n\n"
                         "> > **Nested**\n- [x] Done\n- [ ] Waiting\n\n"
                         "Use $x^2$ and visit https://example.org.\n\n"
                         "```elisp\n(defun greet () nil)\n```")))
      (should (button-at (openui-render-test--search "Docs")))
      (should (string-match-p "Docs | +4$" (buffer-string)))
      (openui-render-test--search "> > Nested")
      (should (equal (get-text-property (openui-render-test--search "[x]") 'help-echo) "Completed task"))
      (should (equal (get-text-property (openui-render-test--search "[ ]") 'help-echo) "Incomplete task"))
      (should (equal (get-text-property (openui-render-test--search "x^2") 'openui-description) "x^2"))
      (should (button-at (openui-render-test--search "https://example.org")))
      (should (memq 'font-lock-function-name-face
                    (get-text-property (openui-render-test--search "greet") 'face))))))

(ert-deftest openui-view-table-buttons-activate-the-sorted-row ()
  (openui-render-test--view
      (concat "root = Table([Col(\"Priority\", [20, 3], \"number\"), "
              "Col(\"Task\", [Button(\"Review\"), IconButton(\"Archive\", Icon(\"box\"))], \"action\")])")
    (let (events)
      (add-hook 'openui-to-assistant-functions (lambda (event) (push event events)) nil t)
      (openui-render-test--press "Priority")
      (should (< (openui-render-test--search "[Archive (box)]") (openui-render-test--search "[Review]")))
      (openui-render-test--press "[Archive (box)]")
      (openui-render-test--press "[Review]")
      (should (equal (mapcar (lambda (event) (gethash "humanFriendlyMessage" event)) events)
                     '("Review" "Archive"))))))

(ert-deftest openui-view-table-renders-and-sorts-tag-cells ()
  (openui-render-test--view
      (concat "root = Table([Col(\"Status\", "
              "[Tag(\"Pending\"), Tag(\"Done\", Icon(\"check\"), \"sm\", \"success\")])])")
    (should-not (string-match-p "\\_<Tag\\_>" (buffer-string)))
    (should (equal (get-text-property (openui-render-test--search "[check Done]") 'face)
                   '(openui-success openui-small)))
    (openui-render-test--press "Status")
    (should (< (openui-render-test--search "[check Done]")
               (openui-render-test--search "[Pending]")))))

(ert-deftest openui-view-table-renders-nested-components-and-links ()
  (openui-render-test--view
      (concat "root = Table([Col(\"Notes\", "
              "[Stack([TextContent(\"**Ready**\"), MarkDownRenderer(\"[Details](https://example.org)\")])]), "
              "Col(\"Priority\", [2, 4], \"number\")])")
    (should (eq (get-text-property (openui-render-test--search "Ready") 'face) 'bold))
    (should (button-at (openui-render-test--search "Details")))
    (openui-render-test--search "4")))

(ert-deftest openui-view-validates-submissions-but-allows-cancel-and-reset ()
  (openui-render-test--view
      (concat "$didCancel = false\n$field = \"\"\n"
              "root = Form(\"contact\", Buttons([cancel, reset, set, submit, send]), "
              "[FormControl(\"Name\", Input(\"name\", null, \"text\", {required:true}, $field))])\n"
              "cancel = Button(\"Cancel\", @Set($didCancel,true), \"secondary\")\n"
              "reset = Button(\"Reset\", @Reset($didCancel), \"secondary\")\n"
              "set = Button(\"Set\", @Set($didCancel,true), \"primary\")\n"
              "send = Button(\"Send\", @ToAssistant(\"send\"), \"secondary\")\n"
              "submit = Button(\"Submit\", @ToAssistant(\"sent\"), \"primary\")")
    (let (events)
      (add-hook 'openui-to-assistant-functions (lambda (event) (push event events)) nil t)
      (openui-render-test--press "[Cancel]")
      (should (eq (gethash "$didCancel" (openui-runtime-state runtime)) t))
      (openui-render-test--press "[Reset]")
      (should (eq (gethash "$didCancel" (openui-runtime-state runtime)) :false))
      (openui-render-test--press "[Set]")
      (should (eq (gethash "$didCancel" (openui-runtime-state runtime)) t))
      (should-not (string-match-p "This field is required" (buffer-string)))
      (openui-render-test--press "[Send]")
      (openui-render-test--search "This field is required")
      (should-not events)
      (openui-render-test--press "[Submit]")
      (openui-render-test--search "This field is required")
      (should-not events))))

(ert-deftest openui-view-state-changes-clear-fixed-validation-errors ()
  (openui-render-test--view
      (concat "$field = \"\"\n"
              "root = Form(\"contact\", Buttons([fill, clear, submit]), "
              "[FormControl(\"Name\", Input(\"name\", null, \"text\", {required:true, minLength:3}, $field))])\n"
              "fill = Button(\"Fill\", @Set($field, \"Ada\"), \"secondary\")\n"
              "clear = Button(\"Clear\", @Reset($field), \"secondary\")\n"
              "submit = Button(\"Submit\", @ToAssistant(\"sent\"), \"primary\")")
    (openui-render-test--press "[Submit]")
    (openui-render-test--search "This field is required")
    (openui-render-test--press "[Fill]")
    (should-not (string-match-p "This field is required" (buffer-string)))
    (openui-render-test--press "[Clear]")
    (should-not (string-match-p "This field is required" (buffer-string)))
    (openui-render-test--press "[Submit]")
    (openui-render-test--search "This field is required")
    (openui-runtime-set runtime "$field" "Al")
    (should-not (string-match-p "This field is required" (buffer-string)))
    (openui-render-test--search "at least 3")
    (openui-runtime-set runtime "$field" "Alan")
    (should-not (string-match-p "at least 3" (buffer-string))))
  (let ((source (concat "$field = \"\"\nroot = Form(\"contact\", Buttons([submit]), "
                        "[FormControl(\"Name\", Input(\"name\", null, \"text\", %s, $field))])\n"
                        "submit = Button(\"Submit\", @ToAssistant(\"sent\"), \"primary\")")))
    (openui-render-test--view (format source "{required:true}")
      (openui-render-test--press "[Submit]")
      (openui-render-test--search "This field is required")
      (openui-runtime-load runtime (format source "{}"))
      (openui-render-test--press "[Submit]")
      (should-not (string-match-p "This field is required" (buffer-string))))))

(defun openui-render-test--extend-library (group name rule order)
  "Load the bundled spec with RULE for NAME in GROUP, using parameter ORDER."
  (let ((spec (openui-read-json (expand-file-name "spec/library.json" openui--package-directory))))
    (puthash group (openui-object name rule) (gethash "schema" spec))
    (openui-library-from-spec spec (openui-object name order))))

(defun openui-render-test--order-library ()
  "Create a private library with the documented CopyToClipboard action."
  (let ((schema (openui-object
                  "type" "object" "required" ["text"]
                  "properties" (openui-object "text" (openui-object "type" "string")
                                              "format" (openui-object "type" "string"
                                                                      "enum" ["plain" "markdown"]
                                                                      "default" "plain")))))
    (openui-render-test--extend-library
     "actions" "CopyToClipboard" (openui-object "params" schema) ["text" "format"])))

(ert-deftest openui-view-excess-args-keep-valid-actions-and-components ()
  (let* (events
         (runtime (openui-runtime-create (openui-render-test--order-library)
                                         :on-event (lambda (event) (push event events))))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (with-current-buffer buffer
          (openui-runtime-load
           runtime (concat "root = Stack([Button(\"Copy\", @CopyToClipboard(\"ID\",\"plain\",123)), "
                           "TextContent(\"Shown\", null, 123), "
                           "Button(\"Invalid\", @CopyToClipboard(\"ID\",\"html\",123)), "
                           "Button(\"Nested\", @CopyToClipboard("
                           "@Count([TextContent(\"Child\", null, 123)]) == 1 ? \"ID\" : \"Missing\",\"plain\"))])"))
          (dolist (name '("CopyToClipboard" "TextContent"))
            (should (seq-some (lambda (diagnostic)
                                (and (equal (gethash "code" diagnostic) "excess-args")
                                     (equal (gethash "component" diagnostic) name)))
                              openui-view--diagnostics)))
          (openui-render-test--search "Shown")
          (openui-render-test--press "[Invalid]")
          (should-not events)
          (dolist (label '("[Copy]" "[Nested]"))
            (ert-info (label)
              (setq events nil)
              (openui-render-test--press label)
              (should (= (length events) 1))
              (should (equal (gethash "type" (car events)) "CopyToClipboard"))
              (should (openui-json-equal (gethash "params" (car events))
                                         (openui-object "text" "ID" "format" "plain"))))))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-rejected-actions-do-not-send-button-labels ()
  (let* (events
         (runtime (openui-runtime-create (openui-render-test--order-library)
                                         :on-event (lambda (event) (push event events))))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (with-current-buffer buffer
          (openui-runtime-load
           runtime (concat "root = Stack([Button(\"Wrong type\", @CopyToClipboard(42)), "
                           "Button(\"Wrong enum\", @CopyToClipboard(\"id\", \"html\")), "
                           "Button(\"Missing value\", @CopyToClipboard($missing)), "
                           "Button(\"Runtime enum\", @CopyToClipboard(\"id\", $format)), "
                           "Button(\"Missing query\", @Run(missing)), "
                           "Button(\"Empty plan\", Action([])), Button(\"Send\")])\n"
                           "$format = \"html\""))
          (should (seq-some (lambda (diagnostic) (equal (gethash "code" diagnostic) "type-mismatch"))
                            openui-view--diagnostics))
          (dolist (label '("[Wrong type]" "[Wrong enum]" "[Missing value]" "[Runtime enum]"
                           "[Missing query]" "[Empty plan]"))
            (should (button-at (openui-render-test--search label)))
            (openui-render-test--press label)
            (should-not events))
          (should (button-at (openui-render-test--search "[Send]")))
          (openui-render-test--press "[Send]")
          (should (= (length events) 1))
          (should (equal (gethash "type" (car events)) "continue_conversation"))
          (should (equal (gethash "humanFriendlyMessage" (car events)) "Send")))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-loose-equality-compares-array-and-object-identity ()
  (dolist (case '(("[] == []" . "false") ("[] != []" . "true")
                  ("[1] == [1]" . "false") ("{} == {}" . "false")
                  ("$object == $object" . "true") ("$items == $items" . "true")
                  ("$empty == alias" . "true") ("$empty == []" . "false")
                  ("$items[0] == $items[0]" . "true")
                  ("$items[0] == $items[1]" . "false") ("[] == 0" . "true")))
    (ert-info ((car case))
      (openui-render-test--view
          (concat "root = TextContent(\"\" + (" (car case) "))\n"
                  "$object = {}\n$items = [[], []]\n$empty = []\nalias = $empty")
        (should (equal (string-trim (buffer-string)) (cdr case)))))))

(ert-deftest openui-view-serialization-preserves-deferred-value-statements ()
  (let ((source (concat "root = Stack([apply, dynamic, Button(\"Send\")])\n"
                        "apply = Button(\"Apply\", @Set($x, label))\n"
                        "dynamic = Button(\"Dynamic\", @Set($x, record.title + $suffix))\n"
                        "record = {title: label}\n"
                        "label = \"reference\"\n"
                        "$suffix = \" before click\"\n"
                        "unused = \"orphan\""))
        serialized)
    (dotimes (pass 2)
      (openui-render-test--view (if (zerop pass) source serialized)
        (when (zerop pass)
          (setq serialized (openui-serialize (openui-frame-root (openui-runtime-frame runtime))
                                             (openui-runtime-library runtime)
                                             (openui-runtime-state runtime)))
          (should (string-match-p "^label = \"reference\"$" serialized))
          (should-not (string-match-p "^unused =" serialized)))
        (let (event)
          (openui-runtime-subscribe-events runtime (lambda (value) (setq event value)))
          (should (button-at (openui-render-test--search "[Apply]")))
          (openui-render-test--press "[Apply]")
          (should (equal (gethash "$x" (openui-runtime-state runtime)) "reference"))
          (openui-runtime-set runtime "$suffix" " after click")
          (openui-render-test--press "[Dynamic]")
          (openui-render-test--press "[Send]")
          (should (equal (openui--get (gethash "formState" event) "$x") "reference after click")))))))

(ert-deftest openui-view-actions-and-inline-validation ()
  (openui-render-test--view
      (concat "root = Form(\"contact\", Buttons([send, link]), [FormControl(\"Address\", email, \"Hint\")])\n"
              "$email = \"\"\nemail = Input(\"email\", \"Email\", \"email\", {required:true, email:true}, $email)\n"
              "send = Button(\"Send\", @ToAssistant(\"Saved\"))\n"
              "link = Button(\"Open site\", @OpenUrl(\"https://example.org\"))")
    (let* (events opened
           (widget (openui-render-test--field "email"))
           (position (widget-field-start widget)))
      (add-hook 'openui-to-assistant-functions (lambda (event) (push event events)) nil t)
      (should (equal (widget-get widget :help-echo) "Address (Email), email"))
      (should (eq (key-binding (kbd "TAB")) #'openui-view-next-control))
      (openui-view-next-control)
      (should (= (point) position))
      (should (eq (key-binding (kbd "RET")) #'openui-view-activate))
      (openui-view-next-control)
      (should (button-at (point)))
      (openui-view-activate)
      (should (eq (get-text-property (openui-render-test--search "This field is required") 'face)
                  'openui-error))
      (should-not events)
      (call-interactively (key-binding (kbd "<backtab>")))
      (should (eq (openui-view--widget-at (point)) widget))
      (openui-view-edit-field (point) "bad")
      (openui-render-test--search "Please enter a valid email")
      (openui-view-edit-field (widget-field-start widget) "me@example.org")
      (should (equal (gethash "$email" (openui-runtime-state runtime)) "me@example.org"))
      (should-not (string-match-p "Please enter a valid email" (buffer-string)))
      (openui-render-test--press "[Send]")
      (should (equal (gethash "humanFriendlyMessage" (car events)) "Saved"))
      (should (equal (gethash "formName" (car events)) "contact"))
      (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (setq opened url))))
        (openui-render-test--press "[Open site]")
        (should (equal opened "https://example.org")))
      (goto-char (openui-render-test--search "[Open site]"))
      (call-interactively (key-binding (kbd "TAB")))
      (should (eq (openui-view--widget-at (point)) widget)))))

(ert-deftest openui-view-card-footer-icons-tags-and-metric-trends ()
  (let ((openui-ascii t))
    (openui-render-test--view
        (concat "root = CompositeCardItem(null, IconText(Icon(\"calendar\"), \"neutral\", \"md\", "
                "\"Schedule\", null, true, \"horizontal\"), "
                "[MetricIndicatorInline(\"42\", \"Visits\", {direction:\"up\",value:3}), TagBlock([\"Open\", \"Today\"])], "
                "{price:BoldText(\"text\", \"Free\", null, \"text\", \"md\"), button:Button(\"Reserve\")})")
      (let (event)
        (add-hook 'openui-to-assistant-functions (lambda (value) (setq event value)) nil t)
        (openui-render-test--search "[calendar]")
        (openui-render-test--search "42 ^ 3%")
        (openui-render-test--search "[Open] [Today]")
        (openui-render-test--search "Free")
        (openui-render-test--press "[Reserve]")
        (should (equal (gethash "humanFriendlyMessage" event) "Reserve"))))))

(ert-deftest openui-view-carousel-keeps-selected-slide-across-streaming ()
  (let* ((parser (openui-parser-create))
         (program (openui-parser-push
                   parser (concat "root = Carousel([earlierSlide, [TextContent(\"First\")], "
                                  "[earlierItem, TextContent(\"Second\")]])\n"))))
    (openui-render-test--view program
      (openui-render-test--search "First")
      (openui-render-test--press "[Next]")
      (openui-render-test--search "Second")
      (openui-runtime-load
       runtime (openui-parser-push
                parser (concat "earlierSlide = [TextContent(\"Incoming slide\")]\n"
                               "earlierItem = TextContent(\"Incoming item\")\n")))
      (openui-render-test--search "3/3")
      (openui-render-test--search "Incoming item")
      (openui-render-test--search "Second")
      (openui-render-test--press "[Previous]")
      (openui-render-test--search "First"))))

(ert-deftest openui-view-table-pages-and-edits-component-cells ()
  (openui-render-test--view
      (concat "root = Table([Col(\"Item\", [field, 2, 3, 4, 5, 6, 7, 8, 9, 10, \"Last row\"])])\n"
              "$text = \"First row\"\nfield = Input(\"item\", null, null, null, $text)")
    (let ((widget (openui-render-test--field "field")))
      (should widget)
      (openui-view-edit-field (widget-field-start widget) "Edited")
      (should (equal (gethash "$text" (openui-runtime-state runtime)) "Edited")))
    (should-not (string-match-p "Last row" (buffer-string)))
    (openui-render-test--press "[Next page]")
    (openui-render-test--search "Last row")
    (should-not (string-match-p "Edited" (buffer-string)))
    (openui-render-test--press "[Previous page]")
    (openui-render-test--search "Edited")))

(ert-deftest openui-view-list-block-uses-numbered-or-image-markers-and-size ()
  (let ((items "[ListItem(\"First\", null, {src:\"image.png\",alt:\"Preview\"}), ListItem(\"Second\")]"))
    (openui-render-test--view (format "root = ListBlock(%s, \"number\", \"small\")" items)
      (openui-render-test--search "1. First")
      (openui-render-test--search "2. Second")
      (should (memq 'openui-small (get-text-property (openui-render-test--search "First") 'face)))
      (should-not (string-match-p "Preview" (buffer-string))))
    (openui-render-test--view (format "root = ListBlock(%s, \"image\")" items)
      (openui-render-test--search "[Image: Preview]")
      (should-not (string-match-p "1. First" (buffer-string))))))

(ert-deftest openui-view-icons-use-native-glyphs-and-category-fallback ()
  (cl-letf (((symbol-function 'char-displayable-p) (lambda (&rest _) t)))
    (openui-render-test--view
        "root = Stack([Icon(\"circle-check\"), Icon(\"unknown-symbol\", \"finance\")])"
      (should (equal (get-text-property (openui-render-test--search "[circle-check]") 'display) "✓"))
      (let ((position (openui-render-test--search "[unknown-symbol]")))
        (should (equal (get-text-property position 'display) "$"))
        (should (equal (get-text-property position 'openui-description) "finance icon: unknown-symbol"))))))

(ert-deftest openui-view-modal-size-controls-frame-and-child-layout ()
  (let ((openui-ascii t)
        (label "Eighteen byte text"))
    (dolist (size '(("sm" . 24) ("md" . 42) ("lg" . 64)))
      (openui-render-test--view
          (format (concat "root = Modal(\"Dialog\", true, [row], %S)\n"
                          "row = Stack([TextContent(%S), TextContent(%S)], \"row\", \"s\", null, null, true)")
                  (car size) label label)
        (should (looking-at (concat (regexp-quote (concat "+" (make-string (cdr size) ?-))) "$")))
        (should (eq (not (null (string-match-p (concat label " +" label) (buffer-string))))
                    (not (equal (car size) "sm"))))))))

(ert-deftest openui-view-modal-traps-focus-and-restores-opener ()
  (openui-render-test--view
      (concat "root = Stack([Button(\"Launch\", @Set($open, true)), modal, Button(\"Outside\")])\n"
              "$open = false\nmodal = Modal(\"Dialog\", $open, [Button(\"Inside\")], \"sm\")")
    (goto-char (openui-render-test--search "Launch"))
    (openui-view-activate)
    (should (equal (button-label (button-at (point))) "[Close]"))
    (openui-view-next-control)
    (should (equal (button-label (button-at (point))) "[Inside]"))
    (openui-view-next-control)
    (should (equal (button-label (button-at (point))) "[Close]"))
    (openui-view-previous-control)
    (should (equal (button-label (button-at (point))) "[Inside]"))
    (call-interactively (key-binding (kbd "<escape>")))
    (should (eq (gethash "$open" (openui-runtime-state runtime)) :false))
    (should (equal (button-label (button-at (point))) "[Launch]"))))

(ert-deftest openui-view-choice-controls-and-editable-cells ()
  (openui-render-test--view
      (concat "root = Stack([choice, checks, radio, slider, sheets])\n"
              "$choice = \"red\"\n"
              "choice = Select(\"choice\", [SelectItem(\"red\", \"Red\"), SelectItem(\"blue\", \"Blue\")], null, null, $choice)\n"
              "checks = CheckBoxGroup(\"checks\", [CheckBoxItem(\"Accept\", \"Permission\", \"yes\", false)])\n"
              "radio = RadioGroup(\"radio\", [RadioItem(\"First\", \"One\", \"one\"), RadioItem(\"Second\", \"Two\", \"two\")])\n"
              "slider = Slider(\"volume\", \"discrete\", 0, 10, 2, [2])\n"
              "sheets = EditableTable(\"scores\", [{type:\"number\",key:\"a\",header:\"Score\"}], [{id:\"r\",values:[3]}])")
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Blue")))
      (openui-render-test--press "[Red]"))
    (should (equal (gethash "$choice" (openui-runtime-state runtime)) "blue"))
    (openui-render-test--press "[ ] Accept")
    (openui-render-test--search "[x] Accept")
    (openui-render-test--press "( ) Second")
    (openui-render-test--search "(*) Second")
    (openui-render-test--press "[+]")
    (openui-render-test--search "[-] 4 [+]")
    (let ((widget (openui-render-test--field "sheets")))
      (openui-view-edit-field (widget-field-start widget) "7")
      (openui-render-test--press "[Save Changes]")
      (let* ((element (car (openui-runtime-find runtime "sheets")))
             (rows (openui-runtime-read-field runtime (openui-element-field element) nil)))
        (should (openui-json-equal (gethash "values" (aref rows 0)) [7]))))))

(ert-deftest openui-view-slider-distinguishes-stepped-and-continuous-entry ()
  (openui-render-test--view "root = Slider(\"Volume\", \"discrete\", 0, 10, 3, [3])"
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (should (equal (mapcar #'car choices) '("0" "3" "6" "9")))
                 "6")))
      (openui-render-test--press "[-] 3" )
      (openui-render-test--search "[-] 0 [+]")
      (goto-char (+ 4 (openui-render-test--search "[-] 0")))
      (openui-view-activate)
      (openui-render-test--search "[-] 6 [+]")))
  (openui-render-test--view "root = Slider(\"Volume\", \"continuous\", 0, 10, 3, [3])"
    (cl-letf (((symbol-function 'read-number) (lambda (&rest _) 4.5)))
      (openui-view-activate (+ 4 (openui-render-test--search "[-] 3")))
      (openui-render-test--search "[-] 4.5 [+]"))))

(ert-deftest openui-view-input-types-apply-native-value-semantics ()
  (openui-render-test--view
      (concat "root = Stack([email, number])\n$email = \"\"\n$number = \"\"\n"
              "email = Input(\"email\", null, \"email\", null, $email)\n"
              "number = Input(\"number\", null, \"number\", null, $number)")
    (openui-view-edit-field (widget-field-start (openui-render-test--field "email")) " bad ")
    (openui-render-test--search "Please enter a valid email")
    (should (equal (gethash "$email" (openui-runtime-state runtime)) "bad"))
    (openui-view-edit-field (widget-field-start (openui-render-test--field "number")) "2junk")
    (should (equal (gethash "$number" (openui-runtime-state runtime)) ""))
    (openui-view-edit-field (widget-field-start (openui-render-test--field "number")) "-2.5e1")
    (should (equal (gethash "$number" (openui-runtime-state runtime)) "-2.5e1"))))

(ert-deftest openui-view-number-input-keeps-typed-text-key-by-key ()
  (dolist (case '(("1.5" "1" "" "1.5") ("-2" "" "-2") ("2e3" "2" "" "2e3")))
    (ert-info ((car case))
      (openui-render-test--view
          (concat "root = Stack([number, TextContent(\"Value: \" + $number)])\n$number = \"\"\n"
                  "number = Input(\"number\", null, \"number\", null, $number)")
        (goto-char (widget-field-start (openui-render-test--field "number")))
        (cl-loop for char across (car case)
                 for typed from 1
                 for expected in (cdr case)
                 do (let ((last-command-event char))
                      (call-interactively #'self-insert-command)
                      (run-hooks 'post-command-hook))
                 do (let ((widget (openui-render-test--field "number")))
                      (should (equal (openui-render--widget-text widget) (substring (car case) 0 typed)))
                      (should (= (point) (+ (widget-field-start widget) typed)))
                      (should (equal (gethash "$number" (openui-runtime-state runtime)) expected))))
        (openui-render-test--search (concat "Value: " (car case)))))))

(ert-deftest openui-view-editable-table-drafts-reset-and-save ()
  (openui-render-test--view
      (concat "root = EditableTable(\"scores\", [{type:\"number\",key:\"Score\",header:\"\"}, "
              "{type:\"date-single\",key:\"Date\",header:\"\"}], [{id:\"r\",values:[3,\"2025-01-01\"]}])")
    (let* ((element (openui-frame-root (openui-runtime-frame runtime)))
           (field (openui-element-field element))
           (read-values (lambda () (gethash "values" (aref (openui-runtime-read-field runtime field nil) 0))))
           event)
      (setf (openui-runtime-on-event runtime) (lambda (result) (setq event result)))
      (openui-view-edit-field (widget-field-start (openui-render-test--field "root")) "7")
      (should (openui-json-equal (funcall read-values) [3 "2025-01-01"]))
      (openui-render-test--press "[Reset]")
      (openui-render-test--search "[3")
      (should-not (string-match-p "Save Changes" (buffer-string)))
      (cl-letf (((symbol-function 'calendar-read-date) (lambda (&rest _) '(2 4 2026))))
        (openui-render-test--press "[2025-01-01]"))
      (openui-render-test--press "[Save Changes]")
      (should (openui-json-equal (funcall read-values) [3 "2026-02-04T00:00:00.000Z"]))
      (should (equal (gethash "humanFriendlyMessage" event) "Save Changes"))
      (should (equal (openui--get (gethash "params" event) "context") "scores"))
      (should-not (string-match-p "Save Changes" (buffer-string))))))

(ert-deftest openui-view-stream-reuses-unaffected-forward-reference-branches ()
  (let* ((runtime (openui-runtime-create))
         (parser (openui-parser-create))
         (buffer (openui-view-mount runtime))
         (source (concat "root = Stack([field, kept, mirror, middle, tail])\n"
                         "field = Input(\"name\", \"Name\", \"text\", null, $value)\n"
                         "kept = TextContent(\"Kept \" + @Count([1]))\n"
                         "mirror = TextContent(value)\n"
                         "value = $value\n"
                         "middle = TextContent(detail)\n"
                         "detail = pending\n"))
         (chunks '("tail = TextContent(\"Tail\")\n" "pending = \"Middle\"\n"
                   "detail = replacement\nreplacement = \"Updated\"\n"
                   "pending = \"Unused\"\n")))
    (unwind-protect
        (with-current-buffer buffer
          (openui-runtime-load runtime (openui-parser-push parser source))
          (openui-view-edit-field (widget-field-start (openui-render-test--field "field")) "typed")
          (let ((mirror (car (openui-runtime-find runtime "mirror"))))
            (should (equal (gethash "text" (openui-element-props mirror)) "typed")))
          (let ((widget (openui-render-test--field "field"))
                (kept (car (openui-runtime-find runtime "kept"))))
            (cl-loop for chunk in (butlast chunks)
                     for text in '("Tail" "Middle" "Updated")
                     do (openui-runtime-load runtime (openui-parser-push parser chunk))
                     do (openui-render-test--search text)
                     do (should (eq kept (car (openui-runtime-find runtime "kept"))))
                     do (should (eq widget (openui-render-test--field "field"))))
            (let ((middle (car (openui-runtime-find runtime "middle"))))
              (openui-runtime-load runtime (openui-parser-push parser (car (last chunks))))
              (should (eq middle (car (openui-runtime-find runtime "middle")))))
            (openui-runtime-load runtime (openui-parser-finish parser))
            (should (eq widget (openui-render-test--field "field")))
            (should (equal (widget-value widget) "typed"))
            (let* ((batch (openui-runtime-create nil :state (openui-object "$value" "typed")))
                   (frame (openui-runtime-load batch (concat source (string-join chunks)))))
              (should (openui-json-equal (openui-frame-root frame)
                                         (openui-frame-root (openui-runtime-frame runtime)))))))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-stream-host-callback-can-load-a-new-snapshot ()
  (let* ((library (openui-library-load
                   (expand-file-name "fixtures/1.0/library.json" openui-render-test--directory)))
         (parser (openui-parser-create library))
         runtime loaded)
    (setq runtime
          (openui-runtime-create
           library :functions
           (openui-object "Upper" (lambda (_)
                                    (unless loaded
                                      (setq loaded t)
                                      (openui-runtime-load
                                       runtime (openui-parser-push parser "leaf = Text(\"New\")\n")))
                                    "CALLBACK"))))
    (unwind-protect
        (progn
          (openui-runtime-load
           runtime (openui-parser-push parser (concat "root = Stack([Text(@Upper(\"callback\")), leaf])\n"
                                                     "leaf = Text(\"Old\")\n")))
          (let ((leaf (car (openui-runtime-find runtime "leaf"))))
            (should (equal (gethash "text" (openui-element-props leaf)) "New"))))
      (openui-runtime-close runtime))))

(ert-deftest openui-view-streaming-keeps-widget-point-window-and-panel ()
  (let* ((runtime (openui-runtime-create))
         (parser (openui-parser-create))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (openui-runtime-load
           runtime (openui-parser-push
                    parser (concat "root = Stack([before, input, tabs, after])\n$value = \"seed\"\n"
                                   "input = Input(\"name\", \"Name\", \"text\", null, $value)\n"
                                   "tabs = Tabs([early, TabItem(\"a\", \"One\", [TextContent(\"Kept tab\")]), "
                                   "TabItem(\"b\", \"Two\", [TextContent(\"Chosen tab\")])])\n")))
          (should openui-view--streaming)
          (should-not (string-match-p "before\\|early\\|after" (buffer-string)))
          (openui-render-test--press "[Two]")
          (let* ((widget (openui-render-test--field "input"))
                 (identity (openui-element-identity (car (openui-runtime-find runtime "input"))))
                 (overlay (gethash identity openui-view--regions))
                 (start (openui-render-test--search "Name")))
            (openui-view-edit-field (widget-field-start widget) "typed")
            (goto-char (+ 2 (widget-field-start widget)))
            (set-window-start (selected-window) start t)
            (openui-runtime-load
             runtime (openui-parser-push
                      parser (concat "before = TextContent(\"Arrived before\")\n"
                                     "early = TabItem(\"z\", \"Early\", [TextContent(\"Early body\")])\n"
                                     "after = TextContent(\"New tail\")\n")))
            (should (equal (widget-value widget) "typed"))
            (should (eq widget (openui-render-test--field "input")))
            (should (eq overlay (gethash identity openui-view--regions)))
            (should (= (point) (+ 2 (widget-field-start widget))))
            (should (= (window-start) (openui-render-test--search "Name")))
            (openui-render-test--search "[* Two]")
            (openui-render-test--search "Chosen tab")
            (openui-render-test--search "Arrived before")
            (openui-runtime-load runtime (openui-parser-finish parser))
            (should-not openui-view--streaming)
            (should (eq widget (openui-render-test--field "input")))))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-chart-terminal-and-svg-dom ()
  (let* ((source (concat "root = LineChart([\"Mon\", \"Tue\", \"Wed\"], "
                         "[Series(\"Sales\", [0, 1, 2])], \"linear\", \"Days\", \"Sales\")"))
         svg)
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
              ((symbol-function 'char-displayable-p) (lambda (&rest _) t)))
      (openui-render-test--view source
        (let ((position (openui-render-test--search "▁▄█")))
          (should (eq (get-text-property position 'face) 'openui-chart))
          (should (string-match-p "Wed 2" (get-text-property position 'openui-description))))))
    (openui-render-test--view
        "root = BarChart([\"Jan\", \"Feb\"], [Series(\"Sales\", [2, -4])])"
      (should (string-match-p "Jan" (buffer-string))))
    (openui-render-test--view
        (concat "root = BarChart([\"Monday\"], [Series(\"Number of Coffees Sold\", [120])], "
                "\"grouped\", \"Day\", \"Number of Coffees Sold\")")
      (should-not (string-match-p "^Bar chart$" (buffer-string)))
      (should (= 1 (how-many "Number of Coffees Sold" (point-min) (point-max))))
      (let ((description (get-text-property (point-min) 'openui-description)))
        (should (equal description "Bar chart. Day. Number of Coffees Sold. Monday 120"))))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'svg-image) (lambda (dom &rest _) (setq svg dom) '(image :type svg))))
      (openui-render-test--view source
        (should (eq (dom-tag svg) 'svg))
        (should (equal (dom-attr svg 'role) "img"))
        (should (string-match-p "Tue 1" (dom-text (car (dom-by-tag svg 'desc)))))
        (should (= (length (dom-by-tag svg 'polyline)) 1))
        (should (= (length (dom-by-tag svg 'circle)) 3))
        (should (equal (get-text-property (point-min) 'display) '(image :type svg)))))))

(ert-deftest openui-view-chart-variants-and-optional-coordinates ()
  (let (svg)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'svg-image) (lambda (dom &rest _) (setq svg dom) '(image :type svg))))
      (openui-render-test--view
          "root = LineChart([\"A\", \"B\"], [Series(\"Sales\", [4, 9])], \"step\", null, null, 240)"
        (should (= (dom-attr svg 'height) 240))
        (should (string-match-p " H .* V " (dom-attr (car (dom-by-tag svg 'path)) 'd))))
      (openui-render-test--view
          "root = AreaChart([\"A\", \"B\"], [Series(\"Sales\", [4, 9])], \"natural\")"
        (should (string-match-p " C .* Z\\'" (dom-attr (car (dom-by-tag svg 'path)) 'd))))
      (openui-render-test--view "root = PieChart([\"A\"], [7], \"pie\", \"semiCircular\")"
        (should-not (dom-by-tag svg 'circle))
        (should (string-prefix-p "M 210 133 L" (dom-attr (car (dom-by-tag svg 'path)) 'd))))))
  (openui-render-test--view "root = ScatterChart([ScatterSeries(\"A\", [Point(1, 2), Point(3, 4, 0)])])"
    (openui-render-test--search "(1, 2)")
    (openui-render-test--search "(3, 4, 0)"))
  (openui-render-test--view
      "root = HorizontalBarChart([\"Week\"], [Series(\"A\", [4]), Series(\"B\", [-3])], \"stacked\")"
    (openui-render-test--search "A: 4  B: -3")))

(ert-deftest openui-view-charts-keep-null-gaps-and-query-columns ()
  (dolist (kind '("BarChart" "HorizontalBarChart" "LineChart" "AreaChart" "RadarChart"))
    (openui-render-test--view
        (format "root = %s([\"Day\", \"Sales\"], [[\"Mon\", 0], [\"Tue\", null], [\"Wed\", \"4\"]])" kind)
      (let ((description (get-text-property (point-min) 'openui-description)))
        (should (string-match-p "Mon 0.*Tue No data.*Wed 4" description)))))
  (let (svg)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'svg-image) (lambda (dom &rest _) (setq svg dom) '(image :type svg))))
      (openui-render-test--view
          "root = LineChart([\"A\",\"B\",\"C\"], [Series(\"Sales\", [0, null, 2])], \"linear\")"
        (should (= (length (dom-by-tag svg 'circle)) 2))
        (should (= (length (dom-by-tag svg 'polyline)) 2))
        (should (string-match-p "B No data" (dom-attr svg 'aria-label)))))))

(ert-deftest openui-view-gallery-previews-images-and-preserves-details ()
  (openui-render-test--view
      (concat "root = ImageGallery([{src:\"a.png\",alt:\"First\",details:\"Description A\"}, "
              "{src:\"b.png\",alt:\"Second\",details:\"Description B\"}])")
    (openui-render-test--press "[Preview 1]")
    (openui-render-test--search "Description A")
    (should-not (string-match-p "Description B" (buffer-string)))
    (openui-render-test--press "[Next image]")
    (openui-render-test--search "Description B")
    (should-not (string-match-p "Description A" (buffer-string)))
    (openui-render-test--press "[Close preview]")
    (openui-render-test--search "Description A")
    (openui-render-test--search "Description B")))

(ert-deftest openui-view-graphic-image-keeps-description ()
  (let (source)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'create-image)
               (lambda (file &rest _) (setq source file) '(image :type png))))
      (openui-render-test--view "root = Image(\"Map legend\", \"map.png\")"
        (should (equal source "map.png"))
        (should (equal (get-text-property (point-min) 'display) '(image :type png)))
        (should (equal (get-text-property (point-min) 'help-echo) "Map legend"))))))

(ert-deftest openui-view-single-slice-svg-uses-a-complete-circle ()
  (let (svg)
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
              ((symbol-function 'svg-image) (lambda (dom &rest _) (setq svg dom) '(image :type svg))))
      (dolist (variant '("pie" "donut"))
        (openui-render-test--view (format "root = PieChart([\"All\", \"Other\"], [5, 0], \"%s\")" variant)
          (let ((circle (car (dom-by-tag svg 'circle))))
            (should circle)
            (should (equal (equal (dom-attr circle 'fill) "none") (equal variant "donut")))
            (should (string-match-p "All 5" (get-text-property (point-min) 'openui-description)))))))))

(ert-deftest openui-view-render-error-keeps-last-good-buffer ()
  (let* ((library (openui-library-load (expand-file-name "spec/library.json" openui--package-directory)))
         (runtime (openui-runtime-create library))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (with-current-buffer buffer
          (openui-define-component
           "StatusBox" (openui-object "properties" (openui-object "label" (openui-object "type" "string"))
                                      "required" ["label"])
           (lambda (props)
             (let ((label (gethash "label" props)))
               (openui-render-line label 'openui-heading)
               (when (equal label "Broken") (error "Failed custom layout")))) library)
          (openui-runtime-load runtime "root = StatusBox(\"Ready\")")
          (openui-render-test--search "Ready")
          (openui-runtime-load runtime "root = Stack([TextContent(\"Partial replacement\"), StatusBox(\"Broken\")])")
          (should (equal (buffer-string) "Ready\n"))
          (openui-view-toggle-diagnostics)
          (openui-render-test--search "render-error")
          (openui-render-test--search "Failed custom layout")
          (openui-runtime-load runtime "root = StatusBox(\"Recovered\")")
          (openui-render-test--search "Recovered")
          (openui-render-test--search "No diagnostics")
          (should-not openui-view--diagnostics))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-bound-callout-dismisses-and-cancels ()
  (let (callback cancelled
        (source "root = Callout(\"info\", \"Temporary\", \"Message\", $visible)\n$visible = true"))
    (openui-render-test--view source
      (openui--reconcile-dismissals runtime (current-buffer) nil)
      (setf (openui-runtime-schedule runtime)
            (lambda (delay function)
              (should (= delay 3))
              (setq callback function)
              (lambda () (setq cancelled t))))
      (openui-view-refresh)
      (openui-render-test--search "Temporary")
      (should callback)
      (let ((first callback))
        (openui-view-refresh)
        (should (eq first callback)))
      (funcall callback)
      (should (eq :false (gethash "$visible" (openui-runtime-state runtime))))
      (should-not (string-match-p "Temporary" (buffer-string)))
      (openui-runtime-set runtime "$visible" t)
      (openui-runtime-load runtime "root = TextContent(\"Replacement\")")
      (should cancelled)
      (funcall callback)
      (should (eq t (gethash "$visible" (openui-runtime-state runtime)))))))

(ert-deftest openui-view-stream-pending-callout-binding-schedules-nothing ()
  (let* ((head "$v = true\n$visible = true\nroot = Callout(\"info\", \"Temporary\", \"Message\", ")
         (name "$visible"))
    (cl-loop
     for cut from 1 below (length name)
     do (let* ((parser (openui-parser-create))
               (runtime (openui-runtime-create))
               callbacks buffer)
          (setf (openui-runtime-schedule runtime)
                (lambda (_delay function) (push function callbacks) #'ignore))
          (setq buffer (openui-view-mount runtime))
          (unwind-protect
              (with-current-buffer buffer
                (openui-runtime-load runtime (openui-parser-push parser (concat head (substring name 0 cut))))
                (when (> cut 1)
                  (should-not (string-match-p "Temporary" (buffer-string))))
                (mapc #'funcall callbacks)
                (setq callbacks nil)
                (should (eq t (gethash "$v" (openui-runtime-state runtime))))
                (openui-runtime-load runtime (openui-parser-push parser (concat (substring name cut) ")\n")))
                (openui-runtime-load runtime (openui-parser-finish parser))
                (should (eq t (gethash "$v" (openui-runtime-state runtime))))
                (openui-render-test--search "Temporary")
                (mapc #'funcall callbacks)
                (should (eq t (gethash "$v" (openui-runtime-state runtime))))
                (should (eq :false (gethash "$visible" (openui-runtime-state runtime)))))
            (kill-buffer buffer)
            (openui-runtime-close runtime))))))

(defconst openui-render-test--split-programs
  (list (concat "root = Stack([title, note, dialog, tabs, field])\n"
                "$v = true\n$visible = true\n$open = true\n$name = \"Ada\"\n"
                "title = TextContent(\"Hello \" + $name + \" \" + $v)\n"
                "note = Callout(\"info\", \"Saved\", \"Done\", $visible)\n"
                "dialog = Modal(\"Notice\", $open, [TextContent(\"Modal body\")])\n"
                "tabs = Tabs([one, two])\n"
                "one = TabItem(\"a\", \"First\", [TextContent(\"A body\")])\n"
                "two = TabItem(\"b\", \"Second\", [TextContent(\"B body\")])\n"
                "field = Input(\"name\", \"Name\", \"text\", null, $name)\n")
        (concat "root = Tabs([one, two])\n"
                "two = TabItem(\"b\", \"Second\", [TextContent(\"B body\")])\n"
                "one = TabItem(\"a\", \"First\", [TextContent(\"A body\")])\n"))
  "Programs whose mounted result must not depend on chunk boundaries.")

(defun openui-render-test--json (value)
  "Return VALUE in a form `equal' can compare."
  (cond ((hash-table-p value)
         (let (pairs)
           (maphash (lambda (key item)
                      (push (cons (format "%S" key) (openui-render-test--json item)) pairs))
                    value)
           (sort pairs (lambda (a b) (string< (car a) (car b))))))
        ((vectorp value) (mapcar #'openui-render-test--json value))
        ((consp value) (cons (openui-render-test--json (car value))
                             (openui-render-test--json (cdr value))))
        (t value)))

(defun openui-render-test--mounted-result (chunks)
  "Stream CHUNKS into a mounted view and return its observable final result.
Pending timers run after every chunk, as if the stream paused.  The result
holds the buffer text, display state and runtime state after the last chunk,
the same after the remaining timers have run, and the host events."
  (let* ((parser (openui-parser-create))
         (runtime (openui-runtime-create))
         timers events buffer)
    (setf (openui-runtime-schedule runtime)
          (lambda (_delay function)
            (let ((timer (list function)))
              (push timer timers)
              (lambda () (setcar timer nil)))))
    (openui-runtime-subscribe-events runtime (lambda (event) (push event events)))
    (setq buffer (openui-view-mount runtime))
    (unwind-protect
        (with-current-buffer buffer
          (let ((run-timers
                 (lambda ()
                   (while timers
                     (let ((due (nreverse timers)))
                       (setq timers nil)
                       (dolist (timer due)
                         (when (car timer) (funcall (car timer))))))))
                (snapshot
                 (lambda ()
                   (list (buffer-substring-no-properties (point-min) (point-max))
                         (openui-render-test--json openui-view--display-state)
                         (openui-render-test--json (openui-runtime-state runtime))))))
            (dolist (chunk chunks)
              (openui-runtime-load runtime (openui-parser-push parser chunk))
              (funcall run-timers))
            (openui-runtime-load runtime (openui-parser-finish parser))
            (let ((loaded (funcall snapshot)))
              (funcall run-timers)
              (openui-runtime-dispatch runtime (openui-object "type" "continue_conversation"))
              (list loaded (funcall snapshot)
                    (mapcar #'openui-render-test--json (nreverse events))))))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-stream-mounted-result-matches-single-push ()
  (dolist (source openui-render-test--split-programs)
    (let ((batch (openui-render-test--mounted-result (list source))))
      (dotimes (split (1+ (length source)))
        (ert-info ((format "split at %d" split))
          (should (equal (openui-render-test--mounted-result
                          (list (substring source 0 split) (substring source split)))
                         batch))))
      (ert-info ("one character per chunk")
        (should (equal (openui-render-test--mounted-result
                        (mapcar #'char-to-string source))
                       batch))))))

(ert-deftest openui-view-tools-offer-retry ()
  (let* (requests
         (runtime (openui-runtime-create
                   nil :provider (lambda (name _args resolve reject)
                                   (push (list name resolve reject) requests) nil)))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (with-current-buffer buffer
          (openui-runtime-load
           runtime (concat "root = Stack([TextContent(read.text), Button(\"Write\", @Run(write))])\n"
                           "read = Query(\"get\", {}, {text:\"Default\"})\nwrite = Mutation(\"put\", {})"))
          (openui-render-test--search "Default")
          (openui-render-test--search "read — Loading")
          (funcall (nth 2 (car requests)) "Disconnected")
          (openui-render-test--search "Disconnected")
          (openui-render-test--press "[Retry]")
          (should (= (length requests) 2))
          (should (equal (caar requests) "get"))
          (funcall (nth 1 (car requests)) (openui-object "text" "Fetched"))
          (openui-render-test--search "Fetched")
          (openui-render-test--press "[Write]")
          (openui-render-test--search "write — Loading")
          (funcall (nth 2 (car requests)) "Unable to write")
          (openui-render-test--search "Unable to write")
          (openui-render-test--press "[Retry]")
          (should (= (length requests) 4))
          (should (equal (caar requests) "put"))
          (funcall (nth 1 (car requests)) t)
          (should-not (string-match-p "Loading\\|Retry" (buffer-string))))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(defconst openui-render-test--docs-signup
  "root = Stack([title, form])
title = TextContent(\"Sign up\", \"large-heavy\")
form = Form(\"signup\", actions, [nameField, emailField])
nameField = FormControl(\"Name\", Input(\"name\", \"Your name\", \"text\", {required: true}))
emailField = FormControl(\"Email\", Input(\"email\", \"you@example.com\", \"email\", {required: true, email: true}))
actions = Buttons([submitBtn, cancelBtn], \"row\")
submitBtn = Button(\"Submit\", @ToAssistant(\"Sign me up\"), \"primary\")
cancelBtn = Button(\"Cancel\", @ToAssistant(\"Cancel sign up\"), \"secondary\")"
  "Sign-up form from the OpenUI syntax documentation.")

(defconst openui-render-test--docs-usage
  "root = Stack([header, filter, summary, chart])
header = CardHeader(\"Usage\")
$days = \"7\"
filter = FormControl(\"Date range\", Select(\"days\", [SelectItem(\"7\", \"7 days\"), SelectItem(\"30\", \"30 days\")], null, null, $days))
usage = Query(\"get_usage\", {days: $days}, {rows: []})
summary = TextContent(\"Showing last \" + $days + \" days, \" + @Sum(usage.rows.events) + \" events\")
chart = LineChart(usage.rows.day, [Series(\"Events\", usage.rows.events)])"
  "Usage dashboard from the OpenUI reactive-state documentation.")

(defconst openui-render-test--docs-order
  "root = Stack([card])
card = Card([CardHeader(\"Order ORD-1042\", \"3 items, $120\"), status, buttons])
approveOrder = Mutation(\"approve_order\", {orderId: \"ORD-1042\"})
status = approveOrder.status == \"success\" ? Callout(\"success\", \"Approved\", \"The order is approved.\") : null
buttons = Buttons([approveBtn, copyBtn])
approveBtn = Button(\"Approve\", Action([@Run(approveOrder), @ToAssistant(\"I approved order ORD-1042\")]), \"primary\")
copyBtn = Button(\"Copy ID\", @CopyToClipboard(\"ORD-1042\"), \"secondary\")"
  "Order card from the OpenUI actions documentation.")

(defconst openui-render-test--docs-sales
  "root = Stack([header, tbl, summary])
header = CardHeader(\"Q3 sales\")
regions = [\"North\", \"South\", \"West\"]
sales = [42, 75, 120]
targets = [120, 100, 100]
tbl = Table([Col(\"Region\", regions), Col(\"Sales\", sales, \"number\"), Col(\"Target\", targets, \"number\")])
summary = TextContent(\"North reached \" + @Percent(42, 120) + \" of its target. The team reached \" + @Percent(@Sum(sales), @Sum(targets)) + \".\")"
  "Sales summary from the OpenUI functions documentation.")

(defconst openui-render-test--docs-patch-base
  "root = Stack([header, tbl])
header = CardHeader(\"Tickets\")
tickets = Query(\"list_tickets\", {}, {rows: []})
tbl = Table([Col(\"Title\", tickets.rows.title), Col(\"Status\", tickets.rows.status)])"
  "Ticket list from the OpenUI incremental-editing documentation.")

(defconst openui-render-test--docs-chart-patch
  "root = Stack([header, chart, tbl])
chart = PieChart([\"Open\", \"Closed\"], [@Count(@Filter(tickets.rows, \"status\", \"==\", \"open\")), @Count(@Filter(tickets.rows, \"status\", \"==\", \"closed\"))], \"donut\")"
  "Ticket chart patch from the OpenUI incremental-editing documentation.")

(defmacro openui-render-test--docs-view (runtime &rest body)
  "Mount RUNTIME in a native buffer while running BODY."
  (declare (indent 1))
  `(let* ((runtime ,runtime)
          (buffer (openui-view-mount runtime)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (kill-buffer buffer)
       (openui-runtime-close runtime))))

(defun openui-render-test--press-live (label)
  "Assert LABEL belongs to a live native button and activate it."
  (let* ((case-fold-search nil)
         (position (openui-render-test--search label)))
    (should (button-at position))
    (openui-view-activate position)))

(ert-deftest openui-view-mixed-scalar-children-before-finish ()
  (openui-render-test--docs-view (openui-runtime-create)
    (openui-runtime-load
     runtime (openui-parser-push
              (openui-parser-create)
              "root = Stack([\"badge\", null, [42, missing, false], TextContent(\"tail\")])"))
    (goto-char (point-min))
    (dolist (text '("badge" "42" "false" "tail"))
      (should (search-forward text nil t)))))

(defmacro openui-render-test--nullable-block (source prop &rest body)
  "Check PROP in streamed SOURCE and run BODY after completion."
  (declare (indent 2))
  `(openui-render-test--docs-view (openui-runtime-create)
     (let ((parser (openui-parser-create))
           (source (concat "root = Stack([block,TextContent(\"OK\")])\nblock = " ,source)))
       (dolist (final '(nil t))
         (openui-runtime-load runtime (if final (openui-parser-finish parser)
                                        (openui-parser-push parser source)))
         (let* ((block (car (openui-runtime-find runtime "block")))
                (items (gethash ,prop (openui-element-props block))))
           (should (= (length items) 3))
           (should (eq (aref items 1) :null)))
         (should-not (openui-frame-errors (openui-runtime-frame runtime)))
         (should-not openui-view--diagnostics)
         (openui-render-test--search "OK"))
       ,@body)))

(ert-deftest openui-view-nullable-tags ()
  (openui-render-test--nullable-block "TagBlock([\"A\",null,\"B\"])" "tags"
    (openui-render-test--search "[A] [B]")))

(ert-deftest openui-view-nullable-images ()
  (openui-render-test--nullable-block
      "ImageGallery([{src:\"a.png\",alt:\"A\"},null,{src:\"b.png\",alt:\"B\"}])" "images"
    (openui-render-test--search "[Image: A]")
    (openui-render-test--search "[Image: B]")
    (should-not (string-match-p (regexp-quote "[Preview 3]") (buffer-string)))
    (openui-render-test--press-live "[Preview 2]")
    (openui-render-test--search "[Image: B]")))

(ert-deftest openui-view-nullable-slider ()
  (openui-render-test--nullable-block
      "Slider(\"score\",\"discrete\",0,10,1,[1,null,3],\"Scores\")" "defaultValue"
    (openui-render-test--search "[-] 1 [+]")
    (should (= (how-many (regexp-quote "[+]") (point-min) (point-max)) 2))
    (openui-view-activate (+ 6 (openui-render-test--search "[-] 3 [+]")))
    (openui-render-test--search "[-] 4 [+]")
    (openui-render-test--search "OK")
    (let ((field (openui-element-field (car (openui-runtime-find runtime "block")))))
      (should (equal (openui-runtime-read-field runtime field nil) [1 :null 4])))
    (should-not openui-view--diagnostics)))

(ert-deftest openui-view-trail-demo-saves-refreshes-and-submits ()
  (require 'openui-demo "examples/demo")
  (let ((parser (openui-parser-create)) events)
    (openui-render-test--docs-view (openui-demo--runtime)
      (add-hook 'openui-to-assistant-functions (lambda (event) (push event events)) nil t)
      (let ((chunks openui-demo--chunks))
        (while (and chunks (not (string-match-p "Trail planning" (buffer-string))))
          (openui-runtime-load runtime (openui-parser-push parser (pop chunks)))
          (should-not openui-view--diagnostics))
        (openui-render-test--search "Trail planning")
        (should-not (string-match-p "Your name" (buffer-string)))
        (dolist (chunk chunks)
          (openui-runtime-load runtime (openui-parser-push parser chunk))
          (should-not openui-view--diagnostics)))
      (should-not (button-at (openui-render-test--search "[Request a trail plan]")))
      (openui-runtime-load runtime (openui-parser-finish parser))
      (should-not openui-view--diagnostics)
      (goto-char (point-min))
      (openui-view-next-control)
      (openui-view-edit-field (point) "Ada")
      (openui-render-test--search "Last request: none")
      (openui-render-test--press-live "[Request a trail plan]")
      (should-not openui-view--diagnostics)
      (openui-render-test--search "Last request: Ada")
      (should (= (length events) 1))
      (let ((context (gethash "context" (gethash "params" (car events))))
            (fields (gethash "trail" (gethash "formState" (car events)))))
        (should (equal (gethash "name" context) "Ada"))
        (should (equal (gethash "value" (gethash "name" fields)) "Ada"))))))

(ert-deftest openui-view-incomplete-operand-keeps-visible-siblings ()
  (let ((parser (openui-parser-create)))
    (openui-render-test--docs-view (openui-runtime-create)
      (dolist (chunk '("root = Stack([TextContent(\"OK\"),TextContent(\"new\"" " +" " " "\"text\")])"))
        (openui-runtime-load runtime (openui-parser-push parser chunk))
        (openui-render-test--search "OK"))
      (openui-runtime-load runtime (openui-parser-finish parser))
      (openui-render-test--search "newtext"))))

(ert-deftest openui-view-docs-signup-streams-and-submits ()
  (let* (events
         (runtime (openui-runtime-create nil :on-event (lambda (event) (push event events))))
         (parser (openui-parser-create)))
    (openui-render-test--docs-view runtime
      (dolist (line (split-string openui-render-test--docs-signup "\n"))
        (openui-runtime-load runtime (openui-parser-push parser (concat line "\n")))
        (should-not openui-view--diagnostics))
      (openui-render-test--search "Sign up")
      (let ((submit (openui-render-test--search "[Submit]")))
        (should-not (button-at submit)))
      (openui-runtime-load runtime (openui-parser-finish parser))
      (openui-render-test--press-live "[Submit]")
      (openui-render-test--search "This field is required")
      (should-not events)
      (goto-char (point-min))
      (openui-view-next-control)
      (openui-view-edit-field (point) "Ada")
      (openui-view-next-control)
      (openui-view-edit-field (point) "ada@example.com")
      (openui-render-test--press-live "[Submit]")
      (should (equal (gethash "humanFriendlyMessage" (car events)) "Sign me up"))
      (should (equal (gethash "formName" (car events)) "signup"))
      (should (openui-json-equal
               (openui--get (gethash "formState" (car events)) "signup")
               (openui-object "name" (openui-object "componentType" "input" "value" "Ada")
                              "email" (openui-object "componentType" "input" "value" "ada@example.com"))))
      (openui-render-test--press-live "[Cancel]")
      (should (= (length events) 2))
      (should (equal (gethash "humanFriendlyMessage" (car events)) "Cancel sign up")))))

(ert-deftest openui-view-docs-usage-refetches-and-redraws ()
  (let* (days
         (tools (openui-object
                 "get_usage"
                 (lambda (args)
                   (let ((range (gethash "days" args)))
                     (push range days)
                     (openui-object "rows" (vector (openui-object
                                                     "day" "Monday"
                                                     "events" (if (equal range "7") 10 33)))))))))
    (openui-render-test--docs-view (openui-runtime-create nil :tools tools)
      (openui-runtime-load runtime openui-render-test--docs-usage)
      (should-not openui-view--diagnostics)
      (openui-render-test--search "Usage")
      (openui-render-test--search "Showing last 7 days, 10 events")
      (openui-render-test--search "Monday 10")
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "30 days")))
        (openui-render-test--press-live "[7 days]"))
      (should (equal days '("30" "7")))
      (should (equal (gethash "$days" (openui-runtime-state runtime)) "30"))
      (should (button-at (openui-render-test--search "[30 days]")))
      (openui-render-test--search "Showing last 30 days, 33 events")
      (openui-render-test--search "Monday 33"))))

(ert-deftest openui-view-docs-tickets-cover-tool-lifecycle ()
  (let* (requests events
         (provider (lambda (name args resolve reject)
                     (push (list name args resolve reject) requests) nil)))
    (openui-render-test--docs-view (openui-runtime-create nil :provider provider
                                                         :on-event (lambda (event) (push event events)))
      (openui-runtime-load runtime openui-render-test--ticket-tracker)
      (openui-render-test--search "Tickets")
      (openui-render-test--search "tickets — Loading")
      (should (button-at (openui-render-test--search "[Create]")))
      (funcall (nth 3 (car requests)) "Tickets are offline")
      (openui-render-test--search "Tickets are offline")
      (openui-render-test--press-live "[Retry]")
      (funcall (nth 2 (car requests)) (openui-object "rows" []))
      (should-not (string-match-p "Loading\\|Retry" (buffer-string)))
      (goto-char (point-min))
      (openui-view-next-control)
      (openui-view-edit-field (point) "Fix the lights")
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "High")))
        (openui-render-test--press-live "[Medium]"))
      (openui-render-test--press-live "[Create]")
      (openui-render-test--search "createResult — Loading")
      (let ((args (nth 1 (car requests))))
        (should (openui-json-equal args (openui-object "title" "Fix the lights" "priority" "high")))
        (funcall (nth 3 (car requests)) "Write failed")
        (openui-render-test--search "Could not create the ticket")
        (openui-render-test--search "Write failed")
        (should (equal (gethash "$title" (openui-runtime-state runtime)) "Fix the lights"))
        (should (= (length requests) 3))
        (openui-render-test--press-live "[Create]")
        (funcall (nth 2 (car requests)) args)
        (openui-render-test--search "tickets — Loading")
        (funcall (nth 2 (car requests)) (openui-object "rows" (vector args))))
      (should (equal (mapcar #'car (reverse requests))
                     '("list_tickets" "list_tickets" "create_ticket" "create_ticket" "list_tickets")))
      (should (equal (gethash "$title" (openui-runtime-state runtime)) ""))
      (should (equal (gethash "$priority" (openui-runtime-state runtime)) "medium"))
      (openui-render-test--search "Fix the lights")
      (openui-render-test--search "high")
      (should (button-at (openui-render-test--search "[Create]")))
      (should-not openui-view--diagnostics)
      (should-not events))))

(ert-deftest openui-view-docs-order-actions-reach-the-host ()
  (let* (request events
         (provider (lambda (name args resolve reject)
                     (setq request (list name args resolve reject)) nil)))
    (openui-render-test--docs-view (openui-runtime-create
                                    (openui-render-test--order-library) :provider provider
                                    :on-event (lambda (event) (push event events)))
      (openui-runtime-load runtime openui-render-test--docs-order)
      (openui-render-test--search "Order ORD-1042")
      (openui-render-test--press-live "[Copy ID]")
      (should (equal (gethash "type" (car events)) "CopyToClipboard"))
      (should (openui-json-equal (gethash "params" (car events))
                                 (openui-object "text" "ORD-1042" "format" "plain")))
      (openui-render-test--press-live "[Approve]")
      (should (equal (car request) "approve_order"))
      (should (openui-json-equal (nth 1 request) (openui-object "orderId" "ORD-1042")))
      (funcall (nth 3 request) "Approval failed")
      (should (= (length events) 1))
      (openui-render-test--press-live "[Approve]")
      (funcall (nth 2 request) (openui-object "ok" t))
      (openui-render-test--search "The order is approved.")
      (should (= (length events) 2))
      (should (equal (gethash "type" (car events)) "continue_conversation"))
      (should (equal (gethash "humanFriendlyMessage" (car events)) "I approved order ORD-1042")))))

(ert-deftest openui-view-docs-sales-renders-percent-and-sort-controls ()
  (let* ((number (openui-object "type" "number"))
         (schema (openui-object
                  "type" "object" "required" ["part"]
                  "properties" (openui-object "part" number "total" (openui-object
                                                                    "type" "number" "default" 100))))
         (library (openui-render-test--extend-library
                   "functions" "Percent" (openui-object "params" schema "returns" (openui-object "type" "string"))
                   ["part" "total"]))
         (functions (openui-object
                     "Percent" (lambda (args)
                                 (format "%.1f%%" (* 100 (/ (float (gethash "part" args))
                                                            (gethash "total" args))))))))
    (openui-render-test--docs-view (openui-runtime-create library :functions functions)
      (openui-runtime-load runtime openui-render-test--docs-sales)
      (should-not openui-view--diagnostics)
      (openui-render-test--search "Q3 sales")
      (openui-render-test--search "North reached 35.0% of its target. The team reached 74.1%.")
      (openui-render-test--press-live "Sales")
      (openui-render-test--press-live "Sales")
      (should (< (openui-render-test--search "West") (openui-render-test--search "South"))))))

(ert-deftest openui-view-docs-patch-adds-chart-without-refetching ()
  (let* ((reads 0)
         (tools (openui-object "list_tickets"
                               (lambda (_args)
                                 (cl-incf reads)
                                 (openui-object "rows" (vector
                                                        (openui-object "title" "Lights" "status" "open")
                                                        (openui-object "title" "Paint" "status" "closed")))))))
    (openui-render-test--docs-view (openui-runtime-create nil :tools tools)
      (openui-runtime-load runtime openui-render-test--docs-patch-base)
      (should (button-at (openui-render-test--search "Title")))
      (openui-runtime-apply-patch runtime openui-render-test--docs-chart-patch)
      (should-not openui-view--diagnostics)
      (should (= reads 1))
      (openui-render-test--search "Tickets")
      (let ((chart (openui-render-test--search "Open  ")))
        (should (< chart (openui-render-test--search "Lights")))
        (should (string-match-p "Open 1, Closed 1" (get-text-property chart 'openui-description))))
      (openui-render-test--press-live "Title")
      (openui-render-test--press-live "Title")
      (should (< (openui-render-test--search "Paint") (openui-render-test--search "Lights"))))))

(ert-deftest openui-view-component-invalid-registration-leaves-library-unchanged ()
  (let* ((library (openui-library-load (expand-file-name "spec/library.json" openui--package-directory)))
         (spec (openui-library-spec library))
         (properties (openui-object "item" (openui-object "type" "string")))
         (valid (openui-object "type" "object" "properties" properties)))
    (dolist (name '("inventorySlot" "_Inventory" "Query" "Count" "Set" "TextContent"))
      (should-error (openui-define-component name valid #'ignore library)))
    (dolist (schema (list (openui-object "type" "integer" "properties" (openui-object))
                          (openui-object "properties" (openui-object "item" "string"))
                          (openui-object "properties" properties "required" "item")
                          (openui-object "properties" properties "required" ["missing"])
                          (openui-object "properties" properties "required" ["item" "item"])))
      (should-error (openui-define-component "InventorySlot" schema #'ignore library))
      (should-not (gethash "InventorySlot" (openui-library-components library)))
      (should-not (gethash "InventorySlot" (openui-library-definitions library))))
    (should (eq spec (openui-library-spec library)))
    (should-not (gethash library openui-render--custom))))

(ert-deftest openui-view-component-duplicate-preserves-renderer-and-default ()
  (let* ((library (openui-library-load (expand-file-name "spec/library.json" openui--package-directory)))
         (schema (openui-object "type" "object" "required" ["item"]
                                "properties" (openui-object
                                              "item" (openui-object "type" "string")
                                              "quantity" (openui-object "type" "integer" "default" 1))))
         (runtime (openui-runtime-create library))
         (buffer (openui-view-mount runtime)))
    (unwind-protect
        (with-current-buffer buffer
          (openui-define-component
           "InventorySlot" schema
           (lambda (props)
             (openui-render-line (format "%s x%d" (gethash "item" props) (gethash "quantity" props))))
           library)
          (should-error
           (openui-define-component "InventorySlot" (openui-object "type" "object" "properties" (openui-object))
                                    #'ignore library))
          (should (eq schema (gethash "InventorySlot" (openui-library-definitions library))))
          (openui-runtime-load runtime "root = InventorySlot(\"Kit\")")
          (openui-render-test--search "Kit x1")
          (should-not openui-view--diagnostics))
      (kill-buffer buffer)
      (openui-runtime-close runtime))))

(ert-deftest openui-view-stack-wrap-between-fits-one-row ()
  (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 80)))
    (openui-render-test--view
        "root = Stack([TextContent(\"A\"),TextContent(\"B\")],\"row\",\"none\",\"start\",\"between\",true)"
      (should (equal (buffer-string) (concat "A" (make-string 78 ?\s) "B\n"))))))

(ert-deftest openui-view-stack-wrap-between-justifies-each-row ()
  (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 6)))
    (openui-render-test--view
        (concat "root = Stack([TextContent(\"AA\"),TextContent(\"BB\"),"
                "TextContent(\"CC\"),TextContent(\"DD\"),TextContent(\"EE\")],"
                "\"row\",\"s\",\"start\",\"between\",true)")
      (should (equal (buffer-string) "AA  BB\nCC  DD\nEE\n")))))

(provide 'openui-render-test)
;;; openui-render-test.el ends here
