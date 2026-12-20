;;; openui-runtime.el --- Reactive OpenUI state and interactions -*- lexical-binding: t; -*-

;;; Commentary:
;; Own program state, form scopes, subscriptions, and host tool lifecycles.
;; Both native controls and headless tests dispatch through these entry points.

;;; Code:

(require 'cl-lib)
(require 'openui-edit)
(require 'openui-eval)

(cl-defstruct openui-frame
  "A program, evaluated tree, state snapshot, diagnostics, and tool metadata."
  program root state errors tools evaluator)

(cl-defstruct (openui-runtime (:constructor openui--make-runtime))
  "Host-independent instance of a mounted OpenUI program."
  library program source frame state defaults state-overrides provisional
  forms field-errors functions provider tools work enabled dismissals
  on-event on-errors last-errors interaction-errors render-error last-view
  schedule collate listeners event-listeners epoch updating dirty closed
  reference-cache dependents)

(cl-defstruct openui--work
  "Lifecycle of a single query or mutation."
  kind expr status data error fingerprint request cancel refresh query needs-refresh argument-errors done)

(cl-defstruct openui--query
  "Shared request and result for the active queries with one fingerprint."
  fingerprint members request cancel result)

(cl-defstruct openui-field
  "A renderer's field descriptor, including a possible binding."
  name type value rules pending-binding)

(defun openui--field-pending-p (field)
  "Return non-nil while FIELD may still acquire or change its binding."
  (or (openui-field-pending-binding field)
      (openui--pending-binding-p (openui-field-value field))))

(define-error 'openui-tool-not-found "OpenUI tool not found")
(define-error 'openui-mcp-error "OpenUI MCP request failed")

(defun openui--mcp-resolve (result resolve reject)
  "Pass MCP RESULT data to RESOLVE or its error to REJECT."
  (let* ((structured (openui--get result "structuredContent"))
         (content (seq-filter (lambda (item) (equal (openui--get item "type") "text"))
                              (openui--get result "content")))
         (texts (mapcar (lambda (item) (openui--get item "text" "")) content)))
    (cond
     ((openui--truthy-p (openui--get result "isError"))
      (let ((message (string-join texts "\n")))
        (funcall reject (if (string-empty-p message) "Unknown error" message) "mcp-error")))
     ((not (memq structured '(nil :null))) (funcall resolve structured))
     (texts
      (let ((text (string-join texts)))
        (funcall resolve (condition-case nil
                             (json-parse-string text :object-type 'hash-table :array-type 'array
                                                :null-object :null :false-object :false)
                           (json-error text)))))
     (t (funcall resolve :null)))))

;;;###autoload
(defun openui-mcp-tool-provider (client)
  "Adapt CLIENT's callTool function for the runtime's :provider option.
CLIENT is a function or a hash table with a \"callTool\" function.
The function receives a request object, a result callback, and an error
callback.  It can return a cancellation function."
  (let ((call-tool (if (functionp client) client (openui--get client "callTool"))))
    (unless (functionp call-tool) (error "MCP client has no callTool function"))
    (lambda (name args resolve reject)
      (funcall call-tool (openui-object "name" name "arguments" args)
               (lambda (result) (openui--mcp-resolve result resolve reject))
               reject))))

(defun openui--timer (seconds callback)
  "Schedule CALLBACK after SECONDS and return a cancellation function."
  (let ((timer (run-at-time seconds nil callback)))
    (lambda () (cancel-timer timer))))

;;;###autoload
(cl-defun openui-runtime-create (&optional library &key functions provider tools state form-state
                                          on-event on-errors (schedule #'openui--timer) collate)
  "Create a runtime for LIBRARY with optional host callbacks.
FUNCTIONS maps custom function names to synchronous implementations.
PROVIDER receives NAME, ARGS, RESOLVE, and REJECT.  Call RESOLVE with
a JSON value or REJECT with a message and optional diagnostic code.
Return a cancellation function or nil.  TOOLS is a map of synchronous
tool implementations used when no PROVIDER is supplied.
STATE holds persisted variables and FORM-STATE holds persisted fields.
ON-EVENT receives host events and ON-ERRORS receives diagnostic changes.
SCHEDULE accepts seconds and a callback and returns a cancel function.
COLLATE compares two strings, returning a negative, zero, or positive number."
  (let ((library (or library (openui-library-default)))
        (state (if state (copy-hash-table state) (openui-object)))
        (overrides (openui-object))
        (forms (openui-object)))
    (maphash (lambda (name _) (puthash name t overrides)) state)
    (when form-state
      (maphash (lambda (scope fields) (puthash scope (copy-hash-table fields) forms)) form-state))
    (openui--make-runtime
     :library library :program (make-openui-program :statements (openui-object))
     :state state :provisional (openui-object) :state-overrides overrides :defaults (openui-object)
     :forms forms :field-errors (openui-object) :functions functions
     :provider provider :tools tools :work (openui-object) :enabled (or provider tools)
     :dismissals (make-hash-table :test #'eq)
     :on-event on-event :on-errors on-errors :last-errors [] :schedule schedule :collate collate
     :epoch 0)))

(defun openui--subscribe (runtime listener event)
  "Register LISTENER on RUNTIME for frames, or host events if EVENT is non-nil."
  (let ((subscription (list listener)))
    (if event
        (push subscription (openui-runtime-event-listeners runtime))
      (push subscription (openui-runtime-listeners runtime)))
    (lambda ()
      (setcar subscription nil)
      (if event
          (setf (openui-runtime-event-listeners runtime)
                (delq subscription (openui-runtime-event-listeners runtime)))
        (setf (openui-runtime-listeners runtime)
              (delq subscription (openui-runtime-listeners runtime)))))))

(defun openui-runtime-subscribe (runtime listener)
  "Register LISTENER for new frames from RUNTIME.
Return a function that removes the subscription."
  (openui--subscribe runtime listener nil))

(defun openui-runtime-subscribe-events (runtime listener)
  "Register LISTENER for host events from RUNTIME.
Return a function that removes the subscription."
  (openui--subscribe runtime listener t))

(defun openui--publish-errors (runtime errors)
  "Notify RUNTIME of changed ERRORS."
  (let ((errors (vconcat errors)))
    (unless (openui-json-equal errors (openui-runtime-last-errors runtime))
      (setf (openui-runtime-last-errors runtime) errors)
      (when-let* ((handler (openui-runtime-on-errors runtime)))
        (funcall handler errors)))))

(defun openui--runtime-evaluator (runtime)
  "Create an evaluator over the current frame inputs of RUNTIME."
  (let* ((program (openui-runtime-program runtime))
         (results (openui-object))
         (evaluator (make-openui--evaluator
                     :library (openui-runtime-library runtime) :program program
                     :state (copy-hash-table (openui-runtime-state runtime))
                     :functions (openui-runtime-functions runtime)
                     :collate (openui-runtime-collate runtime))))
    (maphash
     (lambda (name work)
       (when-let* ((result (if (eq (openui--work-kind work) 'mutation)
                               (openui-object "status" (symbol-name (openui--work-status work))
                                              "data" (or (openui--work-data work) :null)
                                              "error" (openui--get (openui--work-error work) "message" :null))
                             (openui--work-data work))))
         (puthash name result results)))
     (openui-runtime-work runtime))
    (setf (openui--evaluator-tool-result evaluator)
          (lambda (name)
            (or (gethash name results)
                (progn
                  ;; Reserve the key before evaluating a default that may refer back to it.
                  (puthash name :null results)
                  (puthash name
                           (or (openui--value
                                evaluator
                                (nth 2 (nth 3 (openui-statement-value
                                               (gethash name (openui-program-statements program)))))
                                (make-openui--context :statement name :active (list name)))
                               :null)
                           results)))))
    evaluator))

(defun openui--runtime-frame (runtime)
  "Evaluate and publish a frame for RUNTIME."
  (let* ((program (openui-runtime-program runtime)) (entry (openui-program-entry program))
         (evaluator (openui--runtime-evaluator runtime))
         (statement (and entry (gethash entry (openui-program-statements program))))
         (result (when (and statement (eq (openui-statement-kind statement) 'value))
                   (setf (openui--evaluator-reference-cache evaluator)
                         (openui-runtime-reference-cache runtime))
                   (unwind-protect
                       (openui--reference evaluator entry (make-openui--context :statement entry))
                     (setf (openui--evaluator-reference-cache evaluator) nil))))
         (root (and (openui-element-p result) result))
         (errors (copy-sequence (openui-program-errors program)))
         (tools (openui-object)))
    (when (and entry (not root) (openui-program-final program))
      (setq errors (cl-remove-if (lambda (item) (and (equal (gethash "code" item) "no-root")
                                                   (equal (gethash "severity" item) "warning")))
                                 errors))
      (unless (cl-find "no-root" errors :key (lambda (item) (gethash "code" item)) :test #'equal)
        (let ((source (if (memq (car (openui-statement-value statement))
                                '(ref literal discard unknown))
                          "parser" "runtime")))
          (setq errors (nconc errors (list (openui--diagnostic
                                           source "no-root" "Entry is not a component" entry)))))))
    (setq errors (nconc errors (reverse (openui--evaluator-errors evaluator))))
    (dolist (name (openui-program-order program))
      (when-let* ((work (gethash name (openui-runtime-work runtime))))
        (let ((diagnostic (openui--work-error work)) (data (openui--work-data work))
              (status (openui--work-status work)))
          (setq errors (nconc errors (copy-sequence (openui--work-argument-errors work))))
          (when diagnostic (setq errors (nconc errors (list diagnostic))))
          (puthash name
                   (if (eq (openui--work-kind work) 'query)
                       (openui-object "status" (symbol-name status)
                                      "data" (funcall (openui--evaluator-tool-result evaluator) name)
                                      "__openui_loading" (openui--boolean (and (eq status 'loading) (not data)))
                                      "__openui_refetching" (openui--boolean (and (eq status 'loading) data))
                                      "__openui_errors" (if diagnostic (vector diagnostic) []))
                     (funcall (openui--evaluator-tool-result evaluator) name))
                   tools))))
    (setq errors (nconc errors (copy-sequence (openui-runtime-interaction-errors runtime))
                        (when-let* ((error (openui-runtime-render-error runtime))) (list error))))
    (let ((frame (make-openui-frame :program program :root root :state (openui--evaluator-state evaluator)
                                    :errors errors :tools tools :evaluator evaluator)))
      (setf (openui-runtime-frame runtime) frame)
      (dolist (subscription (reverse (openui-runtime-listeners runtime)))
        (when (car subscription) (funcall (car subscription) frame)))
      (when (and (eq program (openui-runtime-program runtime)) (openui-program-final program))
        (openui--publish-errors runtime (openui-frame-errors (openui-runtime-frame runtime))))
      frame)))

(defun openui-runtime-render-view (runtime renderer)
  "Call RENDERER with the current frame of RUNTIME and retain its last good view."
  (when-let* ((frame (openui-runtime-frame runtime)))
    (let ((previous (openui-runtime-render-error runtime)) diagnostic result)
      (condition-case err
          (setq result (funcall renderer frame))
        (error (setq diagnostic (openui--diagnostic "runtime" "render-error" (error-message-string err)))))
      (when (eq frame (openui-runtime-frame runtime))
        (unless diagnostic (setf (openui-runtime-last-view runtime) result))
        (unless (openui-json-equal previous diagnostic)
          (let ((updated (copy-openui-frame frame)))
            (setf (openui-runtime-render-error runtime) diagnostic
                  (openui-runtime-frame runtime) updated
                  (openui-frame-errors updated)
                  (append (remq previous (openui-frame-errors frame)) (when diagnostic (list diagnostic))))
            (when (openui-program-final (openui-frame-program frame))
              (openui--publish-errors runtime (openui-frame-errors updated))))))))
  (openui-runtime-last-view runtime))

(defun openui--cancel (function)
  "Call a host cancellation FUNCTION if present."
  (when (functionp function)
    (condition-case nil (funcall function) (error nil))))

(defun openui--cancel-work (work)
  "Invalidate and cancel outstanding work and refresh for WORK."
  (let ((done (openui--work-done work))
        (cancel (openui--work-cancel work)) (refresh (openui--work-refresh work)))
    (setf (openui--work-done work) nil (openui--work-request work) nil (openui--work-cancel work) nil
          (openui--work-refresh work) nil (openui--work-needs-refresh work) nil)
    (when-let* ((query (openui--work-query work)))
      (setf (openui--work-query work) nil
            (openui--query-members query) (assq-delete-all work (openui--query-members query)))
      (unless (openui--query-members query)
        (let ((cancel (openui--query-cancel query)))
          (setf (openui--query-request query) nil (openui--query-cancel query) nil)
          (openui--cancel cancel))))
    (openui--cancel cancel)
    (openui--cancel refresh)
    (when done (funcall done nil))))

(defun openui--sync-work (runtime)
  "Reconcile in-flight tool records in RUNTIME with the current program."
  (let ((old (openui-runtime-work runtime))
        (program (openui-runtime-program runtime))
        (new (openui-object)))
    (dolist (name (openui-program-order program))
      (let* ((statement (gethash name (openui-program-statements program)))
             (kind (openui-statement-kind statement)) (expr (openui-statement-value statement))
             (work (gethash name old)))
        (when (openui--tool-p statement)
          (puthash name
                   (if (and work (openui-program-final program)
                            (eq kind (openui--work-kind work))
                            (openui-json-equal expr (openui--work-expr work)))
                       work
                     ;; An edited query on the same tool keeps showing its last
                     ;; result until the new request settles.
                     (make-openui--work
                      :kind kind :expr expr :status 'idle
                      :data (and work (eq kind 'query) (eq (openui--work-kind work) 'query)
                                 (openui-json-equal (nth 0 (nth 3 expr))
                                                    (nth 0 (nth 3 (openui--work-expr work))))
                                 (openui--work-data work))))
                   new))))
    (setf (openui-runtime-work runtime) new)
    (maphash (lambda (name work)
               (unless (eq work (gethash name new)) (openui--cancel-work work))) old)))

(defun openui--load-defaults (runtime)
  "Initialize and reconcile parsed defaults in RUNTIME."
  (let* ((program (openui-runtime-program runtime)) (defaults (openui-object))
         (evaluator (make-openui--evaluator
                     :library (openui-runtime-library runtime) :program program
                     :state defaults :defaults t :collate (openui-runtime-collate runtime))))
    (dolist (name (openui-program-order program))
      (let ((statement (gethash name (openui-program-statements program))))
        (when (eq (openui-statement-kind statement) 'state)
          (puthash name (or (openui--value evaluator (openui-statement-value statement)
                                           (make-openui--context :statement name :active (list name)))
                            :null)
                   defaults))))
    (dolist (name (openui-program-state-names program))
      (unless (gethash name defaults) (puthash name :null defaults)))
    ;; Undo speculative writes before applying the next snapshot.  A fence
    ;; can replace the entire prefix, including previously complete lines.
    (let ((state (openui-runtime-state runtime))
          (saved (openui-runtime-provisional runtime)))
      (maphash (lambda (name old)
                 (unless (gethash name (openui-runtime-state-overrides runtime))
                   (if old (puthash name old state) (remhash name state))))
               saved)
      (clrhash saved)
      (unless (openui-program-final program)
        (maphash (lambda (name _) (puthash name (gethash name state) saved)) defaults)))
    (setf (openui-runtime-defaults runtime) defaults)
    (maphash
     (lambda (name value)
       (unless (gethash name (openui-runtime-state-overrides runtime))
         (puthash name value (openui-runtime-state runtime))))
     defaults)))

(defun openui--sync-reference-cache (runtime program)
  "Invalidate branches of RUNTIME that depend on modified statements in PROGRAM."
  (let* ((old-program (openui-runtime-program runtime))
         (reads (openui-program-references program))
         (old-reads (and (openui-runtime-dependents runtime) (openui-program-references old-program)))
         (old (openui-program-statements old-program))
         (new (openui-program-statements program)))
    (if (or (openui-program-final program) (not reads))
        (setf (openui-runtime-reference-cache runtime) nil (openui-runtime-dependents runtime) nil)
      (let ((dependents (or (openui-runtime-dependents runtime)
                            (setf (openui-runtime-dependents runtime) (openui-object))))
            ;; A host callback can load a program while the old frame is evaluating.
            (cache (if (and (not (openui-runtime-updating runtime))
                            (openui-runtime-reference-cache runtime))
                       (openui-runtime-reference-cache runtime)
                     (setf (openui-runtime-reference-cache runtime) (openui-object))))
            (dirty (openui-object)) pending)
        (when old-reads
          (maphash
           (lambda (name statement)
             (unless (eq statement (gethash name new))
               (push name pending)
               (dolist (ref (gethash name old-reads))
                 (when-let* ((users (gethash ref dependents)))
                   (remhash name users)
                   (when (zerop (hash-table-count users)) (remhash ref dependents))))))
           old))
        (maphash
         (lambda (name statement)
           (unless (and old-reads (eq statement (gethash name old)))
             (push name pending)
             (dolist (ref (gethash name reads))
               (let ((users (or (gethash ref dependents)
                                (puthash ref (openui-object) dependents))))
                 (puthash name t users)))))
         new)
        (while pending
          (let ((name (pop pending)))
            (unless (gethash name dirty)
              (puthash name t dirty)
              (remhash name cache)
              (when-let* ((users (gethash name dependents)))
                (maphash (lambda (user _) (push user pending)) users)))))))))

(defun openui-runtime-load (runtime source &optional patch)
  "Mount SOURCE in RUNTIME and return the new frame.
SOURCE may be program text or an OpenUI program from a streaming parser.
For a merged PATCH, preserve continuations on unchanged mutations."
  (let ((program (if (stringp source) (openui-parse source (openui-runtime-library runtime)) source)))
    (when (openui-runtime-closed runtime) (error "OpenUI runtime is closed"))
    (when (and (openui-program-final (openui-runtime-program runtime)) (not (openui-program-final program)))
      (openui--publish-errors runtime nil))
    (setf (openui-runtime-render-error runtime) nil)
    (unless patch (cl-incf (openui-runtime-epoch runtime)))
    (openui--sync-reference-cache runtime program)
    (setf (openui-runtime-source runtime) (and (stringp source) source)
          (openui-runtime-program runtime) program (openui-runtime-interaction-errors runtime) nil)
    (openui--sync-work runtime)
    (openui--load-defaults runtime)
    (openui--runtime-update runtime)))

(defun openui--edit-status (runtime final)
  "Publish a copy of the current program in RUNTIME with completion flag FINAL."
  (let ((program (copy-openui-program (openui-runtime-program runtime))))
    (setf (openui-program-final program) final
          (openui-runtime-program runtime) program)
    (openui--runtime-update runtime)))

(defun openui-runtime-begin-edit (runtime)
  "Suspend actions and query refreshes in RUNTIME until patch or cancellation."
  (openui--edit-status runtime nil)
  (openui--publish-errors runtime nil))

(defun openui-runtime-cancel-edit (runtime)
  "Resume RUNTIME without applying a patch."
  (openui--edit-status runtime t))

(defun openui-runtime-apply-patch (runtime patch)
  "Apply completed PATCH text to the current program of RUNTIME."
  (let* ((program (openui-runtime-program runtime))
         (source (or (openui-runtime-source runtime)
                     (mapconcat (lambda (name)
                                  (openui-statement-source (gethash name (openui-program-statements program))))
                                (openui-program-order program) "\n"))))
    (openui-runtime-load runtime (openui-merge source patch (openui-runtime-library runtime)) t)))

(defun openui-runtime-start (runtime)
  "Enable tool execution in RUNTIME and refresh the current frame."
  (setf (openui-runtime-enabled runtime) t)
  (openui--runtime-update runtime))

(defun openui-runtime-close (runtime)
  "Close RUNTIME and invalidate pending callbacks and timers."
  (setf (openui-runtime-closed runtime) t
        (openui-runtime-listeners runtime) nil
        (openui-runtime-event-listeners runtime) nil
        (openui-runtime-reference-cache runtime) nil
        (openui-runtime-dependents runtime) nil)
  (cl-incf (openui-runtime-epoch runtime))
  (let ((dismissals (openui-runtime-dismissals runtime)))
    (maphash (lambda (_owner requests)
               (maphash (lambda (_name request) (openui--cancel (cdr request))) requests)
               (clrhash requests))
             dismissals)
    (clrhash dismissals))
  (maphash (lambda (_name work) (openui--cancel-work work)) (openui-runtime-work runtime)))

(defun openui--reconcile-dismissals (runtime owner names)
  "Schedule visible Callout bindings NAMES for view OWNER of RUNTIME."
  (let ((dismissals (openui-runtime-dismissals runtime))
        (schedule (openui-runtime-schedule runtime)))
    (when-let* ((requests (or (gethash owner dismissals)
                              (and names (puthash owner (openui-object) dismissals)))))
      (maphash (lambda (name request)
                 (unless (member name names)
                   (remhash name requests)
                   (openui--cancel (cdr request))))
               requests)
      (when (and schedule (not (openui-runtime-closed runtime)))
        (dolist (name names)
          (unless (gethash name requests)
            (let ((request (list nil)))
              (puthash name request requests)
              (setcdr request
                      (funcall schedule 3
                               (lambda ()
                                 (when (eq request (gethash name requests))
                                   (remhash name requests)
                                   (openui-runtime-set runtime name :false)))))))))
      (when (= 0 (hash-table-count requests))
        (remhash owner dismissals)))))

(defun openui--tool-args (runtime name work)
  "Evaluate the tool name and arguments of WORK named NAME in RUNTIME."
  (let* ((evaluator (openui--runtime-evaluator runtime)) (args (nth 3 (openui--work-expr work)))
         (context (make-openui--context :statement name :active (list name)))
         (tool (openui--value evaluator (nth 0 args) context))
         (params (openui--value evaluator (nth 1 args) context)))
    (setf (openui--work-argument-errors work) (reverse (openui--evaluator-errors evaluator)))
    (list (openui--string tool) (if (hash-table-p params) params (openui-object)))))

(defun openui--query-key (runtime name args)
  "Build a query fingerprint for NAME with ARGS and its dependencies in RUNTIME."
  (let* ((program (openui-runtime-program runtime))
         (deps (gethash name (openui-program-query-deps program)))
         (reads (gethash name (openui-program-state-reads program))))
    (list args
          (mapcar (lambda (state) (gethash state (openui-runtime-state runtime) :null)) reads)
          (mapcar (lambda (dep) (openui--work-data (gethash dep (openui-runtime-work runtime)))) deps))))

(defun openui--query-ready-p (runtime name)
  "Return non-nil when the query NAME in RUNTIME can execute."
  (let ((program (openui-runtime-program runtime)))
    (and (openui-runtime-enabled runtime) (openui-program-final program)
         (not (gethash name (openui-program-cyclic-queries program)))
         (seq-every-p (lambda (dep)
                        (eq (openui--work-status (gethash dep (openui-runtime-work runtime))) 'success))
                      (gethash name (openui-program-query-deps program))))))

(defun openui--schedule-query (runtime name work)
  "Schedule the next refresh for query WORK named NAME in RUNTIME."
  (let* ((schedule (openui-runtime-schedule runtime))
         (evaluator (openui--runtime-evaluator runtime))
         (seconds (openui--number
                   (openui--value evaluator (nth 3 (nth 3 (openui--work-expr work)))
                                  (make-openui--context :statement name :active (list name))))))
    (when (and schedule (< 0 seconds 1.0e+INF) (not (openui-runtime-closed runtime)))
      (setf (openui--work-refresh work)
            (funcall schedule seconds
                     (lambda ()
                       (when (and (not (openui-runtime-closed runtime))
                                  (eq work (gethash name (openui-runtime-work runtime))))
                         (setf (openui--work-refresh work) nil)
                         (if (openui-program-final (openui-runtime-program runtime))
                             (openui--run-tool runtime name nil)
                           (setf (openui--work-needs-refresh work) t)))))))))

(defun openui--tool-error (runtime work name tool code message)
  "Return a diagnostic with CODE and MESSAGE for TOOL in RUNTIME.
Use the kind of WORK and its statement NAME for the diagnostic location."
  (let* ((available (openui-runtime-tools runtime))
         (hint (when (equal code "tool-not-found")
                 (concat "Available tools: "
                         (if available (string-join (sort (hash-table-keys available) #'string<) ", ")
                           (if (openui-runtime-provider runtime) "see host provider" "none")))))
         (diagnostic (openui--diagnostic (symbol-name (openui--work-kind work)) code message name
                                         nil nil hint)))
    (puthash "toolName" tool diagnostic)
    diagnostic))

(defun openui--call-tool (runtime args resolve reject)
  "Invoke a tool in RUNTIME with ARGS and callbacks RESOLVE and REJECT."
  (let* ((tool (car args)) (params (cadr args))
         (provider (openui-runtime-provider runtime))
         (function (openui--get (openui-runtime-tools runtime) tool)))
    (condition-case err
        (cond (provider (funcall provider tool params resolve reject))
              (function (funcall resolve (funcall function params)) nil)
              (t (funcall reject (concat "Unknown tool " tool) "tool-not-found") nil))
      (openui-tool-not-found (funcall reject (error-message-string err) "tool-not-found") nil)
      (openui-mcp-error (funcall reject (error-message-string err) "mcp-error") nil)
      (error (funcall reject (error-message-string err)) nil))))

(defun openui--request-mutation (runtime name work args &optional done)
  "Request mutation WORK at NAME with ARGS in RUNTIME, and optionally call DONE."
  (openui--cancel-work work)
  (let ((token (list 'request)))
    (setf (openui--work-done work) done (openui--work-request work) token (openui--work-status work) 'loading
          (openui--work-error work) nil (openui--work-data work) nil)
    (cl-labels ((complete (value message &optional code)
                  (when (and (eq token (openui--work-request work))
                             (not (openui-runtime-closed runtime)))
                    (setf (openui--work-done work) nil
                          (openui--work-request work) nil (openui--work-cancel work) nil
                          (openui--work-status work) (if message 'error 'success)
                          (openui--work-error work)
                          (when message (openui--tool-error runtime work name (car args)
                                                           (or code "tool-error") message)))
                    (unless message (setf (openui--work-data work) (or value :null)))
                    (openui--runtime-update runtime)
                    (when done (funcall done (not message))))))
      (let ((cancel (openui--call-tool runtime args (lambda (value) (complete value nil))
                                      (lambda (message &optional code) (complete nil message code)))))
        (when (eq token (openui--work-request work))
          (setf (openui--work-cancel work) cancel))))
    (openui--runtime-update runtime)))

(defun openui--sync-query-result (runtime name work query tool)
  "Apply shared QUERY status for TOOL to WORK at NAME in RUNTIME."
  (pcase-let ((`(,value ,message ,code) (openui--query-result query)))
    (if (openui--query-request query)
        (progn
          (setf (openui--work-status work) 'loading (openui--work-error work) nil)
          (openui--cancel (openui--work-refresh work))
          (setf (openui--work-refresh work) nil))
      (setf (openui--work-status work) (if message 'error 'success)
            (openui--work-error work)
            (when message (openui--tool-error runtime work name tool (or code "tool-error") message)))
      (unless message (setf (openui--work-data work) (or value :null)))
      (openui--schedule-query runtime name work))))

(defun openui--request-query (runtime name work args &optional refresh)
  "Attach WORK at NAME in RUNTIME to the query for ARGS.
With REFRESH, start another request once the shared request has settled."
  (let* ((key (openui--work-fingerprint work))
         (current (openui--work-query work))
         (query (or (cl-loop for peer being the hash-values of (openui-runtime-work runtime)
                             for entry = (openui--work-query peer)
                             when (and entry (openui-json-equal key (openui--query-fingerprint entry)))
                             return entry)
                    (make-openui--query :fingerprint key))))
    (unless (eq current query)
      (openui--cancel-work work)
      (setf (openui--work-query work) query)
      (push (cons work name) (openui--query-members query)))
    (when (and refresh (openui--query-request query))
      (setf (openui--work-needs-refresh work) t))
    (cond
     ((and (not (openui--query-request query)) (or refresh (not (openui--query-result query))))
      (let ((token (list 'request)))
        (setf (openui--query-request query) token)
        (dolist (member (openui--query-members query))
          ;; One request covers every poll that came due during an edit.
          (setf (openui--work-needs-refresh (car member)) nil)
          (openui--sync-query-result runtime (cdr member) (car member) query (car args)))
        (cl-labels ((complete (value message &optional code)
                      (when (and (eq token (openui--query-request query))
                                 (not (openui-runtime-closed runtime)))
                        (setf (openui--query-request query) nil (openui--query-cancel query) nil
                              (openui--query-result query) (list value message code))
                        (let (refresh-member)
                          (dolist (member (openui--query-members query))
                            (let ((peer (car member)) (peer-name (cdr member)))
                              (when (and (openui--work-needs-refresh peer)
                                         (openui-program-final (openui-runtime-program runtime)))
                                (setq refresh-member member)
                                (setf (openui--work-needs-refresh peer) nil))
                              (openui--sync-query-result runtime peer-name peer query (car args))))
                          (if refresh-member
                              (openui--request-query runtime (cdr refresh-member) (car refresh-member) args t)
                            (openui--runtime-update runtime))))))
          (let ((cancel (openui--call-tool runtime args (lambda (value) (complete value nil))
                                          (lambda (message &optional code) (complete nil message code)))))
            (when (eq token (openui--query-request query))
              (setf (openui--query-cancel query) cancel))))))
     ((not (eq current query))
      (openui--sync-query-result runtime name work query (car args))))
    (openui--runtime-update runtime)))

(defun openui--query-order (program)
  "Return the statement names of PROGRAM with every query after its dependencies."
  (let ((deps (openui-program-query-deps program)) (seen (make-hash-table :test #'equal)) order)
    (cl-labels ((visit (name)
                  (unless (gethash name seen)
                    (puthash name t seen)
                    (mapc #'visit (gethash name deps))
                    (push name order))))
      (mapc #'visit (openui-program-order program)))
    (nreverse order)))

(defun openui--reconcile-queries (runtime)
  "Start newly ready queries and refresh invalidated inputs in RUNTIME.
Visit parents before dependents so that a dependent query never runs
with a parent result that is about to be refetched."
  (dolist (name (openui--query-order (openui-runtime-program runtime)))
    (when-let* ((work (gethash name (openui-runtime-work runtime))))
      (when (eq (openui--work-kind work) 'query)
        (if (openui--query-ready-p runtime name)
            (let* ((args (openui--tool-args runtime name work))
                   (key (openui--query-key runtime name args)))
              (cond
               ((not (openui-json-equal key (openui--work-fingerprint work)))
                (setf (openui--work-fingerprint work) key)
                (openui--request-query runtime name work args))
               ((and (openui--work-needs-refresh work)
                     (not (eq (openui--work-status work) 'loading)))
                (openui--request-query runtime name work args t))))
          (when (openui--work-query work)
            (openui--cancel-work work)
            (setf (openui--work-status work) 'idle (openui--work-fingerprint work) nil)))))))

(defun openui--runtime-update (runtime)
  "Recompute queries and publish a frame for RUNTIME.
Coalesce reentrant calls."
  (unless (openui-runtime-closed runtime)
    (setf (openui-runtime-dirty runtime) t)
    (unless (openui-runtime-updating runtime)
      (setf (openui-runtime-updating runtime) t)
      (unwind-protect
          (while (and (openui-runtime-dirty runtime) (not (openui-runtime-closed runtime)))
            (setf (openui-runtime-dirty runtime) nil)
            (when (openui-program-final (openui-runtime-program runtime))
              (openui--reconcile-queries runtime))
            (unless (openui-runtime-dirty runtime) (openui--runtime-frame runtime)))
        (setf (openui-runtime-updating runtime) nil))))
  (openui-runtime-frame runtime))

(defun openui--run-tool (runtime name done)
  "Run the tool statement NAME in RUNTIME, invoking DONE with its outcome."
  (let ((work (gethash name (openui-runtime-work runtime))))
    (cond
     ((or (not work) (openui-runtime-closed runtime)
          (not (openui-program-final (openui-runtime-program runtime))))
      (when done (funcall done nil)))
     ((eq (openui--work-kind work) 'query)
      (when (openui--query-ready-p runtime name)
        (let ((args (openui--tool-args runtime name work)))
          (setf (openui--work-fingerprint work) (openui--query-key runtime name args))
          (openui--request-query runtime name work args t)))
      (when done (funcall done t)))
     ((eq (openui--work-status work) 'loading) (when done (funcall done nil)))
     (t (openui--request-mutation runtime name work (openui--tool-args runtime name work) done)))))

(defun openui-runtime-retry (runtime name)
  "Retry the failed tool statement NAME in RUNTIME."
  (when-let* ((work (gethash name (openui-runtime-work runtime))))
    (when (and (openui-program-final (openui-runtime-program runtime))
               (eq (openui--work-status work) 'error))
      (openui--run-tool runtime name nil)
      t)))

(defun openui-runtime-set (runtime name value)
  "Write VALUE to state variable NAME and recompute RUNTIME."
  (unless (and (stringp name) (string-match-p "\\`\\$[A-Za-z_][A-Za-z_0-9]*\\'" name))
    (error "OpenUI state keys must be $identifiers"))
  (puthash name (or value :null) (openui-runtime-state runtime))
  (puthash name t (openui-runtime-state-overrides runtime))
  (openui--revalidate-errors runtime)
  (openui--runtime-update runtime))

(defun openui-runtime-reset (runtime &rest names)
  "Restore the defaults of NAMES in RUNTIME."
  (dolist (name names)
    (puthash name (gethash name (openui-runtime-defaults runtime) :null) (openui-runtime-state runtime))
    (remhash name (openui-runtime-state-overrides runtime)))
  (openui--revalidate-errors runtime)
  (openui--runtime-update runtime))

(defun openui--revalidate-errors (runtime)
  "Re-run the rules of every field in RUNTIME that currently shows an error."
  (maphash
   (lambda (scope errors)
     (when (< 0 (hash-table-count errors))
       (let ((form (unless (eq scope :null) scope)))
         (dolist (field (openui-runtime-fields runtime form))
           (let ((key (openui-field-name field)))
             (when (gethash key errors)
               (if-let* ((message (openui-validate-field (openui-runtime-read-field runtime field form)
                                                         (openui-field-rules field))))
                   (puthash key message errors)
                 (remhash key errors))))))))
   (openui-runtime-field-errors runtime)))

(defun openui-runtime-read (runtime value)
  "Resolve binding VALUE using RUNTIME or return a plain value as is."
  (if (openui-binding-p value)
      (gethash (openui-binding-name value) (openui-runtime-state runtime) :null)
    value))

(defun openui--field-number (value)
  "Read a possibly numeric form VALUE."
  (cond ((and (numberp value) (= value value)) value)
        ((stringp value) (openui--parse-float value))))

(defun openui--url-p (value)
  "Return non-nil if VALUE has an absolute URL scheme and a host."
  (and (stringp value)
       (let ((case-fold-search nil))
         (and (string-match "\\`[A-Za-z][A-Za-z0-9+.-]*://\\([^/?#]+\\)" value)
              (let* ((authority (match-string 1 value))
                     (host (car (last (split-string authority "@")))))
                (and (not (string-match-p "[[:space:]\\\\\0]" authority))
                     (or (string-match-p "\\`[^@:][^@:]*\\(?::[0-9]*\\)?\\'" host)
                         (string-match-p "\\`\\[[[:xdigit:]:.]+:[[:xdigit:]:.]*\\]\\(?::[0-9]*\\)?\\'" host))))))))

(defun openui-validate-field (value rules)
  "Return the first failing validation message for VALUE and RULES, or nil."
  (let ((empty (or (memq value '(nil :null)) (equal value "")
                   (and (vectorp value) (zerop (length value)))
                   (and (hash-table-p value) (zerop (hash-table-count value))))))
    (when (hash-table-p rules)
      (cl-loop for key being the hash-keys of rules using (hash-value option)
               unless (memq option '(nil :false :null))
               thereis
               (if empty
                   (and (equal key "required") "This field is required")
                 (pcase key
                   ("required"
                    ;; A checkbox group with every option unchecked is empty.
                    (when (and (hash-table-p value)
                               (cl-loop for item being the hash-values of value
                                        always (eq item :false)))
                      "At least one option is required"))
                   ("email" (unless (and (stringp value)
                                         (string-match-p
                                          (concat "\\`[^@" openui--js-space "]+@[^@" openui--js-space
                                                  "]+\\.[^@" openui--js-space "]+\\'") value))
                              "Please enter a valid email"))
                   ("url" (unless (openui--url-p value) "Please enter a valid URL"))
                   ("numeric" (unless (openui--field-number value) "Must be a number"))
                   ("pattern" (when (and (stringp value) (stringp option)
                                         (not (openui--pattern-p option value)))
                                "Invalid format"))
                   ((or "min" "max" "minLength" "maxLength")
                    (let* ((bound (openui--number option))
                           (measure (if (string-suffix-p "Length" key)
                                        (and (stringp value) (openui--utf16-length value))
                                      (openui--field-number value))))
                      (when measure
                        (if (string-prefix-p "min" key)
                            (when (< measure bound) (format "Must be at least %s" (openui--string option)))
                          (when (> measure bound) (format "Must be no more than %s" (openui--string option)))))))))))))

(defun openui-walk (root visit &optional form)
  "Walk ROOT, calling VISIT on each element and its enclosing FORM."
  (cond
   ((openui-element-p root)
    (funcall visit root form)
    (openui-walk (openui-element-props root) visit
                 (if (equal (openui-element-type root) "Form")
                     (gethash "name" (openui-element-props root)) form)))
   ((vectorp root) (seq-doseq (item root) (openui-walk item visit form)))
   ((hash-table-p root) (maphash (lambda (_key value) (openui-walk value visit form)) root))))

(defun openui--field-rules (type props)
  "Combine explicit rules in PROPS with the browser Input TYPE equivalents."
  (let* ((rules (gethash "rules" props))
         (format (and (equal type "Input") (gethash "type" props))))
    (if (member format '("email" "url"))
        (let ((combined (if (hash-table-p rules) (copy-hash-table rules) (openui-object))))
          (puthash format t combined)
          combined)
      rules)))

(defun openui-element-field (element)
  "Return the field descriptor of ELEMENT, if it is an input."
  (let* ((type (openui-element-type element)) (props (openui-element-props element))
         (name (gethash "name" props))
         (value (or (gethash "value" props) (gethash "defaultValue" props)
                    (and (equal type "EditableTable") (gethash "data" props)))))
    (when (and (stringp name) (eq (openui--element-interaction element) 'field))
      (when (and (not value) (member type '("CheckBoxGroup" "SwitchGroup")))
        (let ((defaults (openui-object)))
          (seq-doseq (item (gethash "items" props))
            (when-let* ((key (and (openui-element-p item) (gethash "name" (openui-element-props item)))))
              (puthash key (openui--boolean (eq (gethash "defaultChecked" (openui-element-props item)) t))
                       defaults)))
          (unless (zerop (hash-table-count defaults)) (setq value defaults))))
      (make-openui-field :name name :type (downcase type) :value value
                         :rules (openui--field-rules type props)
                         :pending-binding (openui-element-pending-binding element)))))

(defun openui-runtime-fields (runtime form)
  "Return all rendered fields in the FORM scope of RUNTIME."
  (let (fields)
    (when-let* ((frame (openui-runtime-frame runtime)))
      (openui-walk (openui-frame-root frame)
                   (lambda (element scope)
                     (when (equal form scope)
                       (when-let* ((field (openui-element-field element))) (push field fields))))))
    (nreverse fields)))

(defun openui-runtime-find (runtime id &optional predicate)
  "Find element ID in RUNTIME satisfying optional PREDICATE.
Return a pair of the matching element and its enclosing form."
  (when-let* ((frame (openui-runtime-frame runtime)))
    (catch 'openui-element
      (openui-walk (openui-frame-root frame)
                   (lambda (element scope)
                     (when (and (or (equal id (openui-element-identity element))
                                    (equal id (openui-element-id element))
                                    (equal id (openui-element-statement element)))
                                (or (not predicate) (funcall predicate element)))
                       (throw 'openui-element (cons element scope)))))
      nil)))

(defun openui-runtime-read-field (runtime field form)
  "Read FIELD scoped to FORM from RUNTIME."
  (let* ((value (openui-field-value field))
         (fields (gethash (or form :null) (openui-runtime-forms runtime)))
         (entry (openui--get fields (openui-field-name field))))
    (if (openui-binding-p value) (openui-runtime-read runtime value)
      (openui--get entry "value" value))))

(defun openui--form-scope (scopes form)
  "Return the FORM scope in SCOPES, creating it when needed."
  (let ((key (or form :null)))
    (or (gethash key scopes) (puthash key (openui-object) scopes))))

(defun openui-runtime-write-field (runtime field value &optional form)
  "Write VALUE to FIELD in FORM using RUNTIME."
  (let ((binding (openui-field-value field)))
    (unless (openui--field-pending-p field)
      (let* ((value (or value :null)) (key (openui-field-name field))
             (errors (openui--form-scope (openui-runtime-field-errors runtime) form))
             (diagnostic (openui-validate-field value (openui-field-rules field))))
        (if diagnostic (puthash key diagnostic errors) (remhash key errors))
        (if (openui-binding-p binding)
            (openui-runtime-set runtime (openui-binding-name binding) value)
          (puthash key (openui-object "value" value "componentType" (openui-field-type field))
                   (openui--form-scope (openui-runtime-forms runtime) form))
          (openui--runtime-update runtime))))))

(defun openui-runtime-write (runtime id value)
  "Write VALUE to the rendered field identified by ID in RUNTIME."
  (let ((match (openui-runtime-find runtime id #'openui-element-field)))
    (unless match (error "No rendered input named %s" id))
    (openui-runtime-write-field runtime (openui-element-field (car match)) value (cdr match))))

(defun openui--validate-form (runtime form fields)
  "Validate FIELDS in FORM using RUNTIME and return non-nil if they pass."
  (let ((errors (openui-object)))
    (dolist (field fields)
      (when-let* ((message (openui-validate-field (openui-runtime-read-field runtime field form)
                                                 (openui-field-rules field))))
        (puthash (openui-field-name field) message errors)))
    (let ((old (gethash (or form :null) (openui-runtime-field-errors runtime))))
      (puthash (or form :null) errors (openui-runtime-field-errors runtime))
      ;; Redraw when a passing submit clears messages that were on screen.
      (when (and old (< 0 (hash-table-count old)) (zerop (hash-table-count errors)))
        (openui--runtime-update runtime)))
    (zerop (hash-table-count errors))))

(defun openui--emit (runtime type message params form)
  "Send an event of TYPE with MESSAGE, PARAMS, and FORM through RUNTIME."
  (let ((handler (openui-runtime-on-event runtime))
        (listeners (openui-runtime-event-listeners runtime)))
    (when (or handler listeners)
      (let* ((saved (gethash (or form :null) (openui-runtime-forms runtime)))
             (fields (if saved (copy-hash-table saved) (openui-object)))
             (event (openui-object "type" type "humanFriendlyMessage" message "params" params)))
        (dolist (field (openui-runtime-fields runtime form))
          (when-let* ((value (openui-runtime-read-field runtime field form)))
            (puthash (openui-field-name field)
                     (openui-object "value" value "componentType" (openui-field-type field)) fields)))
        (if form
            (progn (puthash "formName" form event) (puthash "formState" (openui-object form fields) event))
          (let ((state (copy-hash-table (openui-runtime-state runtime))))
            (maphash (lambda (key field) (puthash key field state)) fields)
            (puthash "formState" state event)))
        (dolist (callback (cons handler (mapcar #'car (reverse listeners))))
          (when callback
            (condition-case err
                (funcall callback event)
              (error
               (push (openui--diagnostic "runtime" "runtime-error" (error-message-string err))
                     (openui-runtime-interaction-errors runtime))
               (openui--runtime-update runtime)))))))))

(defun openui--dispatch-object (runtime action form)
  "Dispatch the legacy action object ACTION from FORM using RUNTIME."
  (let* ((type (gethash "type" action)) (params (gethash "params" action))
         (params (if (hash-table-p params) (copy-hash-table params) (openui-object))))
    (when (and (stringp type) (not (gethash type (openui-library-actions (openui-runtime-library runtime)))))
      (dolist (key (cond ((equal type "open_url") '("url"))
                         ((equal type "continue_conversation") '("context"))))
        (when-let* ((value (gethash key action))) (puthash key value params)))
      (openui--emit runtime type (gethash "humanFriendlyMessage" action "") params form)
      t)))

(defun openui-runtime-dispatch (runtime action &optional form done)
  "Dispatch ACTION from FORM in RUNTIME, calling DONE with success or failure.
A pending mutation pauses the plan.  A query refresh and a host event do not."
  (let ((epoch (openui-runtime-epoch runtime))
        (steps (and (openui-action-p action) (openui-action-steps action))))
    (cl-labels
        ((finish (success) (when done (funcall done success)) success)
         (advance (success)
           (catch 'openui-suspended
             (unless (and success (openui-program-final (openui-runtime-program runtime)))
               (throw 'openui-suspended (finish nil)))
             (while (and steps (= epoch (openui-runtime-epoch runtime)))
               (let* ((step (pop steps)) (name (openui-step-name step)) (args (openui-step-args step)))
                 (pcase name
                   ("Set" (let* ((evaluator (openui--runtime-evaluator runtime))
                                 (value (openui--defer-value evaluator (nth 1 args))))
                            (setf (openui-runtime-interaction-errors runtime)
                                  (reverse (openui--evaluator-errors evaluator)))
                            (openui-runtime-set runtime (car args) value)))
                   ("Reset" (apply #'openui-runtime-reset runtime args))
                   ("Run"
                    (let ((result 'pending) suspended)
                      (openui--run-tool runtime (car args)
                                        (lambda (ok) (if suspended (advance ok) (setq result ok))))
                      (cond ((eq result 'pending)
                             (setq suspended t) (throw 'openui-suspended t))
                            ((not result) (throw 'openui-suspended (finish nil))))))
                   ("ToAssistant" (openui--emit runtime "continue_conversation" (car args)
                                                (if (cdr args) (openui-object "context" (nth 1 args))
                                                  (openui-object)) form))
                   ("OpenUrl" (openui--emit runtime "open_url" "" (openui-object "url" (car args)) form))
                   (_ (openui--emit runtime name "" (or (openui-step-params step) (openui-object)) form)))))
             (finish (= epoch (openui-runtime-epoch runtime))))))
      (cond
       ((or (openui-runtime-closed runtime) (not (openui-program-final (openui-runtime-program runtime)))
            (not (or (openui-action-p action) (hash-table-p action)))) (finish nil))
       (t
        (when (openui-runtime-interaction-errors runtime)
          (setf (openui-runtime-interaction-errors runtime) nil)
          (openui--runtime-update runtime))
        (if (hash-table-p action) (finish (openui--dispatch-object runtime action form))
          (advance t)))))))

(defun openui--button-validates-p (runtime element action)
  "Return non-nil if ELEMENT should validate before dispatching ACTION in RUNTIME."
  (and (eq (openui--element-interaction element) 'submit)
       (or (not (openui-action-p action))
           (seq-some
            (lambda (step)
              (pcase (openui-step-name step)
                ((or "Set" "Reset" "OpenUrl") nil)
                ("Run"
                 (let ((work (gethash (car (openui-step-args step)) (openui-runtime-work runtime))))
                   (and work (eq (openui--work-kind work) 'mutation))))
                (_ t)))
            (openui-action-steps action)))))

(defun openui--button-p (element)
  "Return non-nil if ELEMENT has a default button action."
  (memq (openui--element-interaction element) '(button submit)))

(defun openui-runtime-activate (runtime element &optional form done)
  "Activate the action on ELEMENT in FORM using RUNTIME and optional DONE callback."
  (let* ((props (openui-element-props element))
         (action (or (gethash "action" props) (gethash "share" props)
                     (and (openui--button-p element)
                          (openui--single-action
                           "ToAssistant" (list (openui--string (or (gethash "label" props)
                                                                  (gethash "text" props)
                                                                  (gethash "name" props)))))))))
    (cond
     ((and (not (openui-runtime-closed runtime))
           (openui-program-final (openui-runtime-program runtime))
           (openui--button-validates-p runtime element action)
           (not (openui--validate-form runtime form (openui-runtime-fields runtime form))))
      (openui--runtime-update runtime)
      (when done (funcall done nil))
      nil)
     (t (openui-runtime-dispatch runtime action form done)))))

(defun openui-runtime-click (runtime id &optional done)
  "Activate rendered button ID in RUNTIME and call DONE with the outcome."
  (let ((match (openui-runtime-find runtime id #'openui--button-p)))
    (unless match (error "No rendered button named %s" id))
    (openui-runtime-activate runtime (car match) (cdr match) done)))

(cl-defun openui-replay (source library steps &key functions state)
  "Mount SOURCE with LIBRARY and replay the supplied interactions.
STEPS is a sequence of input, activation, or tool fixture objects.
FUNCTIONS and STATE have the meanings used by the runtime constructor."
  (let* ((tools (openui-object)) events calls
         (runtime (openui-runtime-create library :functions functions :state state :tools tools
                                         :on-event (lambda (event) (push event events)))))
    (cl-labels ((register (step)
                  (let ((tool (gethash "tool" step)) (result (gethash "result" step)))
                    (puthash tool (lambda (args)
                                    (push (openui-object "tool" tool "args" args) calls)
                                    result)
                             tools))))
      (unwind-protect
          (let ((steps (append steps nil)))
            (while (and steps (gethash "tool" (car steps))) (register (pop steps)))
            (openui-runtime-load runtime source)
            (dolist (step steps)
              (cond ((gethash "tool" step) (register step))
                    ((gethash "type" step)
                     (let ((input (gethash "type" step)))
                       (openui-runtime-write runtime (aref input 0) (aref input 1))))
                    ((gethash "click" step) (openui-runtime-click runtime (gethash "click" step)))
                    (t (error "Unknown OpenUI interaction %S" step))))
            (openui-object "events" (vconcat (nreverse events)) "state" (openui-runtime-state runtime)
                           "toolCalls" (vconcat (nreverse calls))))
        (openui-runtime-close runtime)))))

(provide 'openui-runtime)
;;; openui-runtime.el ends here
