;;; openui-parser.el --- OpenUI syntax and streaming programs -*- lexical-binding: t; -*-

;;; Commentary:
;; Scan stable statement boundaries, parse expressions, and compile them
;; against a LibrarySpec.  The batch parser uses the same finalization path.

;;; Code:

(require 'cl-lib)
(require 'openui-lexer)
(require 'openui-library)

(cl-defstruct openui-statement
  "A single named statement with its kind, syntax, and prepared source."
  name kind value source)

(cl-defstruct openui-program
  "A parsed program and the metadata used by the runtime and editor."
  statements order entry errors unresolved orphans incomplete final
  state-names query-deps state-reads cyclic-queries references)

(cl-defstruct (openui-parser (:constructor openui--make-parser))
  "Streaming parser with a reusable cache of complete statements."
  library bytes prefix statements order compiled finished tail invalid
  (decoded "") (decoded-bytes 0) (prepared-bytes 0) (plain-prefix "") (plain-tail ""))

(cl-defstruct openui--reader
  "Expression parser over a vector of tokens."
  tokens index source library)

(cl-defstruct openui--scan
  "Completed statements and a provisional tail from one scan."
  completed tail consumed incomplete trailing-state invalid invalid-tail)

(defconst openui--brackets '(("(" . ")") ("[" . "]") ("{" . "}"))
  "Matching closing delimiters.")

(defconst openui--precedence
  '(("||" . 1) ("&&" . 2) ("==" . 3) ("!=" . 3) (">" . 4) ("<" . 4)
    (">=" . 4) ("<=" . 4) ("+" . 5) ("-" . 5) ("*" . 6) ("/" . 6) ("%" . 6))
  "Binding power of binary operators.")

(defun openui--peek (reader)
  "Return the kind of the next token in READER."
  (let ((index (openui--reader-index reader)) (tokens (openui--reader-tokens reader)))
    (when (< index (length tokens)) (openui--token-kind (aref tokens index)))))

(defun openui--take (reader &optional kind)
  "Read the next token in READER, requiring KIND when supplied."
  (unless (and (openui--peek reader) (or (not kind) (equal kind (openui--peek reader))))
    (throw 'openui-invalid nil))
  (let ((token (aref (openui--reader-tokens reader) (openui--reader-index reader))))
    (cl-incf (openui--reader-index reader))
    token))

(defun openui--accept (reader kind)
  "Consume a token of KIND from READER if present."
  (when (equal (openui--peek reader) kind) (openui--take reader)))

(defun openui--key (reader token)
  "Read TOKEN as an object key or field in READER."
  (let ((value (openui--token-value token)))
    (pcase (openui--token-kind token)
      ('state (substring value 1))
      ('name value)
      ((or 'number 'literal)
       (if (stringp value) value
         (substring (openui--reader-source reader)
                    (openui--token-start token) (openui--token-end token))))
      (_ "?"))))

(defun openui--synthetic-token-p (token)
  "Return non-nil if TOKEN was inserted to close a provisional expression."
  (= (openui--token-start token) (openui--token-end token)))

(defun openui--sequence (reader close)
  "Read delimited argument or array items from READER until CLOSE."
  (let (items)
    (while (not (openui--accept reader close))
      (unless (openui--accept reader ",")
        (let* ((expr (openui--expression reader 0))
               (next (and (equal close ")") (equal (openui--peek reader) close)
                          (aref (openui--reader-tokens reader) (openui--reader-index reader)))))
          ;; A synthetic close can still be preceded by more of the argument.
          (when (and next (openui--synthetic-token-p next)
                     (eq (car expr) 'ref) (openui--state-name-p (nth 1 expr)))
            (setq expr (append expr '(t))))
          (push expr items))))
    (nreverse items)))

(defun openui--function-name-p (library name)
  "Return non-nil when NAME requires an @ prefix in LIBRARY."
  (or (member name openui--builtins) (member name openui--actions)
      (gethash name (openui-library-functions library))
      (gethash name (openui-library-actions library))))

(defun openui--primary (reader)
  "Read a primary expression from READER."
  (let* ((token (openui--take reader))
         (kind (openui--token-kind token)) (value (openui--token-value token)))
    (pcase kind
      ((or 'literal 'number) (list 'literal value))
      ("(" (prog1 (openui--expression reader 0) (openui--take reader ")")))
      ("[" (cons 'array (openui--sequence reader "]")))
      ("{"
       (let (entries)
         (while (not (openui--accept reader "}"))
           (unless (openui--accept reader ",")
             (let ((key (openui--key reader (openui--take reader))))
               (openui--take reader ":")
               (push (cons key (openui--expression reader 0)) entries))))
         (cons 'object (nreverse entries))))
      ((or 'name 'state 'function)
       (cond
        ((and (eq kind 'state) (openui--accept reader "="))
         (list 'assign value (openui--expression reader 0)))
        ((and (not (eq kind 'state)) (openui--accept reader "("))
         (let* ((args (openui--sequence reader ")"))
                (close (aref (openui--reader-tokens reader) (1- (openui--reader-index reader)))))
           (if (or (eq kind 'function)
                   (and (<= ?A (aref value 0) ?Z)
                        (not (openui--function-name-p (openui--reader-library reader) value))))
               (list 'call value (eq kind 'function) args (openui--synthetic-token-p close))
             (list 'ref value))))
        ((not (eq kind 'function)) (list 'ref value))
        (t (throw 'openui-invalid nil))))
      (_ (throw 'openui-invalid nil)))))

(defun openui--expression (reader minimum)
  "Read an expression from READER with a binding power of at least MINIMUM."
  (let ((left (if (member (openui--peek reader) '("!" "-"))
                  (list 'unary (openui--token-kind (openui--take reader))
                        (openui--expression reader 7))
                (let ((primary (openui--primary reader)))
                  (while (member (openui--peek reader) '("." "["))
                    (setq primary
                          (if (openui--accept reader ".")
                              (list 'access primary
                                    (list 'literal (openui--key reader (openui--take reader))) t)
                            (openui--take reader "[")
                            (prog1 (list 'access primary (openui--expression reader 0) nil)
                              (openui--take reader "]")))))
                  primary)))
        op power)
    (while (and (setq op (openui--peek reader) power (cdr (assoc op openui--precedence)))
                (>= power minimum))
      (openui--take reader)
      (setq left (list 'binary op left (openui--expression reader (1+ power)))))
    (if (and (= minimum 0) (openui--accept reader "?"))
        (let ((yes (openui--expression reader 0)))
          (openui--take reader ":")
          (list 'conditional left yes (openui--expression reader 0)))
      left)))

(defun openui--parse-statement (tokens source end library)
  "Parse reversed TOKENS as a statement from SOURCE up to END using LIBRARY."
  (when (and (cdr tokens) (cddr tokens))
    (let* ((tokens (vconcat (nreverse tokens)))
           (first (aref tokens 0)) (name (openui--token-value first)))
      (when (and (memq (openui--token-kind first) '(name state))
                 (equal (openui--token-kind (aref tokens 1)) "="))
        (let ((expr (catch 'openui-invalid
                      (openui--expression
                       (make-openui--reader :tokens tokens :index 2 :source source :library library)
                       0))))
          (when expr
            (make-openui-statement
             :name name :value expr
             :kind (cond ((and (eq (car expr) 'call) (not (nth 2 expr))
                               (equal (nth 1 expr) "Query")) 'query)
                         ((and (eq (car expr) 'call) (not (nth 2 expr))
                               (equal (nth 1 expr) "Mutation")) 'mutation)
                         ((openui--state-name-p name) 'state)
                         (t 'value))
             :source (string-trim (substring source (openui--token-start first) end)))))))))

(defun openui--scan-source (source library)
  "Scan prepared SOURCE using LIBRARY for full statements and a pending tail."
  (pcase-let* ((`(,tokens . ,open-string) (openui--lex source))
               (consumed 0) (size (length source))
               (completed nil) (current nil) (brackets nil) (branches nil)
               (header nil) (invalid nil))
    (cl-loop for token across tokens for kind = (openui--token-kind token) do
             (cond
              ((eq kind 'newline)
               (let ((end (openui--token-end token)))
                 (cond
                  ((memq header '(equals malformed))
                   (setq header nil current nil consumed end))
                  ((not brackets)
                   (let ((next (string-match "[^ \t\r\n\f\v]" source end)))
                     (when (and next (/= (aref source next) ??)
                                (or (not branches)
                                    ;; A new assignment cannot finish a ternary.
                                    (string-match-p "\\`\\$?[A-Za-z_][A-Za-z_0-9]*[ \t]*=[^=]"
                                                    (substring source next))))
                       (let* ((name (and current (openui--token-value (car (last current)))))
                              (stmt (openui--parse-statement current source (openui--token-start token) library)))
                         (cond (stmt (push stmt completed))
                               ((eq header 'expression) (push name invalid))))
                       (setq header nil current nil branches nil consumed end)))))))
              ((null header)
               (if (memq kind '(name state))
                   (setq header 'equals current (list token))
                 (setq header 'malformed)))
              ((eq header 'equals)
               (if (equal kind "=")
                   (progn (setq header 'expression) (push token current))
                 (setq header 'malformed current nil)))
              ((eq header 'malformed))
              ((or (not (member kind '(")" "]" "}"))) (equal kind (car brackets)))
               (cond ((equal kind (car brackets)) (pop brackets))
                     ((assoc kind openui--brackets) (push (cdr (assoc kind openui--brackets)) brackets)))
               (unless brackets
                 (cond ((equal kind "?") (push 'yes branches))
                       ((and branches (equal kind ":")) (setcar branches 'no))
                       ((or (openui--value-token-p kind) (equal kind "}"))
                        (while (eq (car branches) 'no) (pop branches)))))
               (push token current))))
    (let* ((incomplete (and (eq header 'expression) (or brackets open-string branches) t))
           (last (car current))
           (trailing-state
            (when (and last (eq (openui--token-kind last) 'state)
                       (= (openui--token-end last) size))
              (let ((name (openui--token-value last)))
                (unless (cl-find-if (lambda (token)
                                      (and (eq (openui--token-kind token) 'state)
                                           (equal (openui--token-value token) name)))
                                    (cdr current))
                  name)))))
      (let* ((first (car (last current)))
             (name (and (eq header 'expression) (openui--token-value first))))
        (dolist (close brackets)
          (push (make-openui--token :kind close :start size :end size) current))
        (let ((tail (openui--parse-statement current source size library)))
          ;; Save the same closures the reader saw, so a later edit can
          ;; append statements without extending a string or argument list.
          (when (and tail incomplete)
            (let ((start (openui--token-start first)))
              (setf (openui-statement-source tail)
                    (concat (if open-string
                                (concat (substring source start (openui--token-start last))
                                        (json-serialize (openui--token-value last)))
                              (openui-statement-source tail))
                            (string-join brackets)))))
          (make-openui--scan :completed (nreverse completed) :consumed consumed
                             :trailing-state trailing-state :incomplete incomplete :tail tail
                             :invalid invalid :invalid-tail (and (not tail) name)))))))

(defun openui--map-children (fun expr)
  "Map FUN over the immediate children of EXPR."
  (pcase (car expr)
    ('array (cons 'array (mapcar fun (cdr expr))))
    ('object (cons 'object (mapcar (lambda (item) (cons (car item) (funcall fun (cdr item))))
                                   (cdr expr))))
    ('call (list 'call (nth 1 expr) (nth 2 expr) (mapcar fun (nth 3 expr)) (nth 4 expr)))
    ((or 'assign 'unary) (list (car expr) (nth 1 expr) (funcall fun (nth 2 expr))))
    ('binary (list 'binary (nth 1 expr) (funcall fun (nth 2 expr)) (funcall fun (nth 3 expr))))
    ('conditional (cons 'conditional (mapcar fun (cdr expr))))
    ('access (list 'access (funcall fun (nth 1 expr)) (funcall fun (nth 2 expr)) (nth 3 expr)))
    (_ expr)))

(defun openui--each-binder (expr)
  "Read the local name from an Each binder expression EXPR."
  (let ((name (nth 1 expr)))
    (when (and (stringp name) (not (string-empty-p name))
               (or (eq (car expr) 'literal)
                   (and (eq (car expr) 'ref) (not (openui--state-name-p name)))))
      name)))

(defun openui--references (expr &optional locals)
  "Return the free names referenced in EXPR under LOCALS."
  (pcase (car expr)
    ('ref (unless (member (nth 1 expr) locals) (list (nth 1 expr))))
    ('assign (cons (nth 1 expr) (openui--references (nth 2 expr) locals)))
    ('call
     (let* ((args (nth 3 expr))
            (binder (and (nth 2 expr) (equal (nth 1 expr) "Each")
                         (openui--each-binder (nth 1 args)))))
       (if binder
           (append (openui--references (nth 0 args) locals)
                   (openui--references (nth 2 args) (cons binder locals))
                   (cl-mapcan (lambda (arg) (openui--references arg locals)) (nthcdr 3 args)))
         (cl-mapcan (lambda (arg) (openui--references arg locals)) args))))
    (_ (let (names)
         (openui--map-children (lambda (child) (push (openui--references child locals) names)) expr)
         (apply #'append (nreverse names))))))

(defun openui--tool-p (statement)
  "Return non-nil for a query or mutation STATEMENT."
  (and statement (memq (openui-statement-kind statement) '(query mutation))))

(defun openui--reachable (statements order entry reads)
  "Walk STATEMENTS from ENTRY and from declarations in source ORDER.
Use READS for the cached references when supplied.
Return the visited statements and unresolved references."
  (let* ((roots (append (and entry (list entry))
                        (cl-remove-if (lambda (name)
                                        (eq (openui-statement-kind (gethash name statements)) 'value))
                                      order)))
         (pending (mapcar #'list roots))
         (active (openui-object)) (reached (openui-object))
         (reported (openui-object)) missing)
    (while pending
      (pcase-let* ((`(,name . ,finish) (pop pending))
                   (statement (gethash name statements)))
        (cond
         (finish (remhash name active))
         ((or (not statement) (gethash name active))
          (unless (or (openui--state-name-p name) (gethash name reported))
            (puthash name t reported)
            (push name missing)))
         ((not (gethash name reached))
          (puthash name t active)
          (puthash name t reached)
          (push (cons name t) pending)
          (dolist (child (reverse (if reads (gethash name reads)
                                          (openui--references (openui-statement-value statement)))))
            (unless (or (openui--state-name-p child) (openui--tool-p (gethash child statements)))
              (push (list child) pending)))))))
    (cons reached (nreverse missing))))

(defun openui--query-reads (statement statements reads)
  "Find the query and state dependencies of STATEMENT.
Follow STATEMENTS using the cached references in READS."
  (let* ((args (nth 3 (openui-statement-value statement)))
         (pending (append (openui--references (nth 0 args)) (openui--references (nth 1 args))))
         (seen (openui-object)) queries state)
    (while pending
      (let* ((name (pop pending)) (target (gethash name statements))
             (kind (and target (openui-statement-kind target))))
        (unless (gethash name seen)
          (puthash name t seen)
          (cond ((openui--state-name-p name) (push name state))
                ((eq kind 'query) (push name queries))
                ((eq kind 'value) (setq pending (append (gethash name reads) pending)))))))
    (cons (nreverse queries) (nreverse state))))

(defun openui--graph-visit (start graph)
  "Return the names reachable along GRAPH edges from START."
  (let ((pending (copy-sequence (gethash start graph))) (visited (openui-object)))
    (while pending
      (let ((name (pop pending)))
        (unless (gethash name visited)
          (puthash name t visited)
          (setq pending (append (gethash name graph) pending)))))
    visited))

(defun openui--query-cycles (graph order)
  "Find cyclic groups along GRAPH edges in source ORDER."
  (let ((reverse (openui-object)) (cyclic (openui-object)) groups)
    (maphash (lambda (name deps)
               (dolist (dep deps) (puthash dep (cons name (gethash dep reverse)) reverse)))
             graph)
    (dolist (name order)
      (when (and (gethash name graph) (not (gethash name cyclic)))
        (let ((forward (openui--graph-visit name graph)))
          (when (gethash name forward)
            (let ((backward (openui--graph-visit name reverse)) group)
              (dolist (child order)
                (when (and (gethash child forward) (gethash child backward))
                  (puthash child t cyclic)
                  (push child group)))
              (push (nreverse group) groups))))))
    (cons cyclic (nreverse groups))))

;; These bindings are local to a single statement compilation.
(defvar openui--compile-library)
(defvar openui--compile-final)
(defvar openui--compile-statement)
(defvar openui--compile-index)
(defvar openui--compile-errors)

(defun openui--report (code name &optional path signature)
  "Report parser CODE for NAME, optionally at PATH with a SIGNATURE hint."
  (let* ((library openui--compile-library)
         (names (if (equal code "unknown-component")
                    (hash-table-keys (openui-library-components library))
                  (append openui--builtins openui--actions
                          (hash-table-keys (openui-library-functions library))
                          (hash-table-keys (openui-library-actions library)))))
         (hint (if signature (openui--signature-hint name signature)
                 (string-join names ", "))))
    (push (openui--diagnostic "parser" code
                              (concat name ": " (string-replace "-" " " code)
                                      (and path (concat " at " path)))
                              openui--compile-statement name path hint)
          openui--compile-errors)))

(defun openui--known-value (expr)
  "Return the statically known shape or scalar value of EXPR."
  (pcase (car expr)
    ('literal (nth 1 expr))
    ('component (make-openui-element :type (nth 1 expr)))
    ('array [])
    ('object (openui-object))
    ('call (when (or (equal (nth 1 expr) "Action") (member (nth 1 expr) openui--actions)
                     (gethash (nth 1 expr) (openui-library-actions openui--compile-library)))
             (make-openui-action)))))

(defun openui--static-object (expr schema name path signature)
  "Check literal object EXPR against SCHEMA for NAME at PATH with SIGNATURE."
  (let ((fields (openui-object)) (props (openui--get schema "properties"))
        (required (append (openui--get schema "required") nil)) bad entries)
    (dolist (item (cdr expr)) (puthash (car item) (cdr item) fields))
    (catch 'openui-invalid-object
      (maphash
       (lambda (key value)
         (let* ((rule (openui--get props key (openui--get schema "additionalProperties")))
                (checked (openui--static-check value rule name (openui--path path key) signature))
                (default (openui--get rule "default")))
           (when (cdr checked) (setq bad t))
           (cond ((not (eq (caar checked) 'discard)) (push (cons key (car checked)) entries))
                 (default (push (list key 'literal default) entries))
                 ((member key required) (throw 'openui-invalid-object (cons '(discard) t))))))
       fields)
      (dolist (key required)
        (unless (gethash key fields)
          (openui--report "missing-required" name (openui--path path key) signature)
          (setq bad t)
          (let ((default (openui--get (openui--get props key) "default")))
            (unless default (throw 'openui-invalid-object (cons '(discard) t)))
            (push (list key 'literal default) entries))))
      (cons (cons 'object (nreverse entries)) bad))))

(defun openui--static-check (expr schema name path signature &optional keep-null)
  "Check literal EXPR against SCHEMA for NAME at PATH using SIGNATURE.
When KEEP-NULL is non-nil, preserve explicit null array elements."
  (let* ((value (openui--known-value expr)) (library openui--compile-library)
         (schema (openui--data-schema library schema)) (slot (openui--slot library schema))
         (items (openui--get schema "items")) (kind (car expr)))
    (cl-labels ((mismatch ()
                  (openui--report "type-mismatch" name path signature)
                  (cons '(discard) t)))
      (cond
       ((or (not value) (and keep-null (eq value :null))) (cons expr nil))
       ((and (eq slot 'action) (memq kind '(array object))) (cons expr nil))
       (slot (if (openui--matches-p library value schema openui--compile-final)
                 (cons expr nil) (mismatch)))
       ((memq kind '(array object))
        (cond
         ((not (openui--scalar-matches-p value (if (eq schema :false) :false
                                               (openui-object "type" (openui--get schema "type")))
                                         openui--compile-final)) (mismatch))
         ((openui--options schema) (cons expr nil))
         ((eq kind 'object) (openui--static-object expr schema name path signature))
         (items
          (let (bad values)
            (cl-loop for item in (cdr expr) for index from 0
                     for checked = (openui--static-check
                                    item items name (openui--path path index) signature t)
                     do (push (car checked) values)
                     when (cdr checked) do (setq bad t))
            (cons (cons 'array (nreverse values)) bad)))
         (t (cons expr nil))))
       ((openui--matches-p library value schema openui--compile-final) (cons expr nil))
       (t (mismatch))))))

(defun openui--compile-params (name args signature &optional action component)
  "Compile ARGS for NAME in SIGNATURE order.
Reject invalid arguments when ACTION is non-nil.  Use value position
for arguments when COMPONENT is non-nil."
  (let ((params (openui-signature-params signature)) errors-before failed result)
    (when (> (length args) (length params))
      (openui--report "excess-args" name nil signature))
    (setq errors-before openui--compile-errors)
    (dolist (param params)
      (let* ((arg (when args (openui--compile-expr (pop args) component)))
             (path (openui--path "" (openui-param-name param)))
             (required (openui-param-required param))
             (default (openui-param-default param)))
        (cond
         ((or (not arg) (equal arg '(literal :null)))
          (when (and required (not (and component default)))
            (openui--report (if arg "null-required" "missing-required") name path signature)
            (when (or (not default) (and action arg)) (setq failed t)))
          (setq arg (and default (list 'literal default))))
         (t
          (let* ((schema (if component (openui--component-param-schema name param)
                           (openui-param-schema param)))
                 (checked (openui--static-check arg schema name path signature)))
            (setq arg (car checked))
            (when (and action (cdr checked)) (setq failed t))
            (when (memq (car arg) '(discard unknown))
              (cond (default (setq arg (list 'literal default)))
                    ((and required (or (cdr checked) openui--compile-final)) (setq failed t)))))))
        (push (cons (openui-param-name param) arg) result)))
    ;; Surplus arguments also remain nonfatal in nested calls.
    (cons (nreverse result)
          (or failed
              (and action
                   (cl-loop for diagnostics on openui--compile-errors
                            until (eq diagnostics errors-before)
                            thereis (not (equal (gethash "code" (car diagnostics)) "excess-args"))))))))

(defun openui--compile-call (expr position top)
  "Compile call EXPR in POSITION, giving a TOP component its statement ID."
  (let* ((name (nth 1 expr)) (prefixed (nth 2 expr)) (args (nth 3 expr))
         (library openui--compile-library))
    (cond
     ((and (not prefixed) (member name '("Query" "Mutation")))
      (if position (progn (openui--report "inline-reserved" name) '(discard))
        '(literal :null)))
     ((or prefixed (equal name "Action"))
      (if (or (equal name "Action") (member name openui--builtins) (member name openui--actions))
          (openui--map-children #'openui--compile-expr expr)
        (let* ((action (gethash name (openui-library-actions library)))
               (signature (or action (gethash name (openui-library-functions library)))))
          (if (not signature)
              (progn (openui--report "unknown-function" name) '(literal :null))
            (let ((params (openui--compile-params name args signature action)))
              (if (cdr params)
                  (if action '(call "Action" nil ((array))) '(literal :null))
                (list 'call name prefixed (mapcar #'cdr (car params)))))))))
     (t
      (let ((signature (gethash name (openui-library-components library)))
            (id (if top openui--compile-statement
                  (prog1 (format "%s.%d" openui--compile-statement openui--compile-index)
                    (cl-incf openui--compile-index)))))
        (if (not signature)
            (progn (openui--report "unknown-component" name)
                   (if position '(discard) (list 'unknown name)))
          (let ((params (openui--compile-params name args signature nil t)))
            (if (cdr params) '(discard)
              (list 'component name id (car params)
                    (and (nth 4 expr) (not openui--compile-final)
                         (seq-some #'openui-param-binding (openui-signature-params signature))))))))))))

(defun openui--compile-expr (expr &optional position top)
  "Compile EXPR, distinguishing a value POSITION and the TOP expression."
  (pcase (car expr)
    ('call (openui--compile-call expr position top))
    ('array (cons 'array (mapcar (lambda (item) (openui--compile-expr item t)) (cdr expr))))
    (_ (openui--map-children #'openui--compile-expr expr))))

(defun openui--default-has-host-call-p (expr)
  "Check the state default expression EXPR for a host function call."
  (catch 'openui-host-call
    (cl-labels ((visit (node)
                  (when (and (eq (car node) 'call)
                             (not (member (nth 1 node) openui--builtins)))
                    (throw 'openui-host-call t))
                  (openui--map-children #'visit node)))
      (visit expr)
      nil)))

(defun openui--compile-default (expr)
  "Compile EXPR as a state default, checking each literal collection entry."
  (if (memq (car expr) '(array object))
      (openui--map-children #'openui--compile-default expr)
    (let ((compiled (openui--compile-expr expr nil t)))
      (if (openui--default-has-host-call-p expr) '(literal :null) compiled))))

(defun openui--compile (statement library final)
  "Compile STATEMENT with LIBRARY and FINAL validation policy."
  (let ((openui--compile-library library) (openui--compile-final final)
        (openui--compile-statement (openui-statement-name statement))
        (openui--compile-index 0) (openui--compile-errors nil)
        (result (copy-openui-statement statement)))
    (setf (openui-statement-value result)
          (let ((expr (openui-statement-value statement)))
            (cond ((openui--tool-p statement)
                   (openui--map-children #'openui--compile-expr expr))
                  ((eq (openui-statement-kind statement) 'state)
                   (openui--compile-default expr))
                  (t (openui--compile-expr expr nil t)))))
    (cons result (nreverse openui--compile-errors))))

(defun openui--unusable-entry-p (entry statements)
  "Test whether ENTRY in STATEMENTS is statically unusable."
  (let ((name entry) seen target)
    (while (and name (not (member name seen)) (not (openui--state-name-p name))
                (setq target (gethash name statements))
                (eq (car (openui-statement-value target)) 'ref))
      (push name seen)
      (setq name (nth 1 (openui-statement-value target))))
    (and (not (openui--state-name-p name)) (not (member name seen))
         (or (not (gethash name statements))
             (not (eq (openui-statement-kind target) 'value))
             (memq (car (openui-statement-value target)) '(literal array object))))))

(defun openui--build-program (parser statements order final incomplete has-text unfinished-state)
  "Build a program for PARSER from STATEMENTS in ORDER.
Enable post-stream diagnostics when FINAL is non-nil.
Use INCOMPLETE and HAS-TEXT to describe the source.
UNFINISHED-STATE pairs a pending statement with its trailing state token."
  (let* ((library (openui-parser-library parser)) (cache (openui-parser-compiled parser))
         (entry (and (gethash "root" statements) "root"))
         (reads (openui-object)) (compiled (openui-object)) (query-deps (openui-object))
         (state-reads (openui-object)) (stage (if final 2 1))
         state-names errors orphans)
    (dolist (name order)
      (let* ((statement (gethash name statements)) (expr (openui-statement-value statement))
             (cached (or (gethash statement cache)
                         (puthash statement (vector (openui--references expr) nil nil) cache))))
        (when (and (not entry) (eq (openui-statement-kind statement) 'value)
                   (eq (car expr) 'call) (not (nth 2 expr))
                   (equal (nth 1 expr) (openui-library-root library)))
          (setq entry name))
        (puthash name (aref cached 0) reads)
        (when (eq (openui-statement-kind statement) 'state)
          (cl-pushnew name state-names :test #'equal))
        (dolist (ref (aref cached 0))
          (when (and (openui--state-name-p ref)
                     (not (and (eq statement (car unfinished-state))
                               (equal ref (cdr unfinished-state)))))
            (cl-pushnew ref state-names :test #'equal)))))
    (let* ((reachable (openui--reachable statements order entry reads))
           (reached (car reachable)))
      (dolist (name order)
        (let* ((statement (gethash name statements)) (cached (gethash statement cache))
               (result (or (aref cached stage)
                           (aset cached stage (openui--compile statement library final)))))
          (puthash name (car result) compiled)
          (if (gethash name reached)
              (dolist (diagnostic (cdr result))
                ;; The next chunk can supply arguments to an unfinished call.
                (unless (and incomplete (not final)
                             (eq statement (openui-parser-tail parser))
                             (equal (gethash "code" diagnostic) "missing-required"))
                  (push diagnostic errors)))
            (when entry (push name orphans)))
          (when (eq (openui-statement-kind statement) 'query)
            (let ((deps (openui--query-reads statement statements reads)))
              (puthash name (car deps) query-deps)
              (puthash name (cdr deps) state-reads)))))
      (let ((cycles (openui--query-cycles query-deps order)))
        (dolist (group (cdr cycles))
          (push (openui--diagnostic "parser" "query-cycle"
                                    (concat "Cyclic query dependencies: " (string-join group ", "))
                                    (car group) "Query") errors))
        (when final
          (let ((diagnostic
                 (cond ((and (not order) has-text)
                        (openui--diagnostic "parser" "parse-failed" "No statements in the response"))
                       ((not entry) (openui--diagnostic "parser" "no-root" "No entry statement"))
                       ((openui--unusable-entry-p entry compiled)
                        (openui--diagnostic "parser" "no-root" "Entry is not a component" entry))
                       ((not (equal entry "root"))
                        (let ((warning (openui--diagnostic
                                        "parser" "no-root" (concat "Using " entry " as the entry") entry)))
                          (puthash "severity" "warning" warning)
                          warning)))))
            (when diagnostic (push diagnostic errors))))
        (make-openui-program
         :statements compiled :order order :entry entry :errors (nreverse errors)
         :unresolved (cdr reachable) :orphans (nreverse orphans) :incomplete incomplete
         :final final :state-names (nreverse state-names) :query-deps query-deps
         :state-reads state-reads :cyclic-queries (car cycles) :references reads)))))

;;;###autoload
(defun openui-parser-create (&optional library)
  "Create an empty streaming parser using LIBRARY or the bundled library."
  (openui--make-parser :library (or library (openui-library-default))
                       :bytes "" :prefix "" :statements (openui-object)
                       :compiled (make-hash-table :test #'eq :weakness 'key)))

(defun openui--parser-prepare (parser final)
  "Decode new bytes and prepare the source of PARSER for scanning.
Use FINAL when deciding whether to expose a partial byte or marker."
  (let* ((bytes (openui-parser-bytes parser))
         (start (openui-parser-decoded-bytes parser))
         (end (openui--utf8-prefix-end bytes final))
         (delta (decode-coding-string (substring bytes start end) 'utf-8-unix))
         (decoded (concat (openui-parser-decoded parser) delta))
         (prefix (openui-parser-plain-prefix parser)))
    (setf (openui-parser-decoded parser) decoded
          (openui-parser-decoded-bytes parser) end)
    (catch 'prepared
      (when prefix
        (let ((text (concat (openui-parser-plain-tail parser) delta)))
          (cl-incf (openui-parser-prepared-bytes parser) (string-bytes text))
          ;; A fence, marker, comment, or multiline string needs full preparation.
          (unless (or (string-match-p "[`#]\\|//\\|]]>\\|\\(?:\\`\\|\n\\)]]?\r?\\'" text)
                      (seq-some (lambda (line)
                                  (and (string-suffix-p "\n" line)
                                       (openui--fence-quote line nil t t)))
                                (openui--lines text)))
            (when (string-empty-p prefix)
              (setq text (string-trim-left text "[ \t\r\n]+")))
            (let ((end (1+ (or (cl-position ?\n text :from-end t) -1))))
              (setf (openui-parser-plain-prefix parser) (concat prefix (substring text 0 end))
                    (openui-parser-plain-tail parser) (substring text end)))
            (throw 'prepared (concat prefix text))))
        (setf (openui-parser-plain-prefix parser) nil))
      (cl-incf (openui-parser-prepared-bytes parser) (string-bytes decoded))
      (openui--prepare-source decoded final))))

(defun openui--parser-update (parser final)
  "Update PARSER, treating the pending statement as complete when FINAL."
  (let* ((source (openui--parser-prepare parser final))
         (source (if final (string-trim-right source "[ \t\r\n]+") source))
         (decoded (openui-parser-decoded parser))
         (prefix (openui-parser-prefix parser)))
    (unless (and (string-prefix-p prefix source)
                 (or (string-empty-p prefix)
                     (not (string-match-p "\\`[ \t\r\n]*[?]" (substring source (length prefix))))))
      (setf (openui-parser-statements parser) (openui-object)
            (openui-parser-order parser) nil
            (openui-parser-tail parser) nil (openui-parser-invalid parser) nil)
      (setq prefix ""))
    (let* ((scan (openui--scan-source (substring source (length prefix))
                                      (openui-parser-library parser)))
           (statements (openui-parser-statements parser))
           (order (openui-parser-order parser))
           (tail (openui--scan-tail scan)) (incomplete (openui--scan-incomplete scan))
           (previous-tail (openui-parser-tail parser))
           unfinished-state)
      (dolist (statement (openui--scan-completed scan))
        ;; Advancing the scan past the pending statement can leave its syntax intact.
        (when (equal statement previous-tail) (setq statement previous-tail))
        (let ((name (openui-statement-name statement)))
          (unless (gethash name statements) (push name order))
          (puthash name statement statements)))
      (when (equal tail previous-tail) (setq tail previous-tail))
      (setf (openui-parser-invalid parser) (nconc (openui--scan-invalid scan) (openui-parser-invalid parser))
            (openui-parser-prefix parser) (substring source 0 (+ (length prefix) (openui--scan-consumed scan)))
            (openui-parser-order parser) order
            (openui-parser-tail parser) tail)
      (when (and tail (or final (not incomplete) (not (gethash (openui-statement-name tail) statements))))
        (when-let* ((name (and (not final) (openui--scan-trailing-state scan))))
          (when (string-suffix-p name decoded)
            (setq unfinished-state (cons tail name))))
        (setq statements (copy-hash-table statements))
        (unless (gethash (openui-statement-name tail) statements)
          (push (openui-statement-name tail) order))
        (puthash (openui-statement-name tail) tail statements))
      (let ((program (openui--build-program parser statements (reverse order) final incomplete
                                            (not (string-blank-p source)) unfinished-state)))
        (when (and final order)
          (dolist (name (cons (openui--scan-invalid-tail scan) (openui-parser-invalid parser)))
            (when name
              (push (openui--diagnostic "parser" "parse-failed" "Invalid expression" name)
                    (openui-program-errors program)))))
        program))))

(defun openui--parser-snapshot (parser final)
  "Return a snapshot of PARSER, containing parser failures as diagnostics.
FINAL is non-nil after the host ends the stream."
  (condition-case err
      (openui--parser-update parser final)
    (error
     (make-openui-program
      :statements (openui-object) :final final
      :errors (list (openui--diagnostic "parser" "parse-exception" (error-message-string err)))))))

(defun openui--source-bytes (source)
  "Encode multibyte SOURCE as UTF-8 and preserve raw byte strings."
  (if (multibyte-string-p source) (encode-coding-string source 'utf-8-unix) source))

(defun openui--utf8-prefix-end (bytes final)
  "Find the end of UTF-8 BYTES, withholding a partial character until FINAL."
  (let ((end (length bytes)))
    (unless (or final (zerop end))
      (let ((lead (1- end)))
        (while (and (> lead 0) (<= #x80 (aref bytes lead) #xbf)
                    (< (- end lead) 4))
          (cl-decf lead))
        (let* ((byte (aref bytes lead))
               (width (cond ((<= #xc2 byte #xdf) 2)
                            ((<= #xe0 byte #xef) 3)
                            ((<= #xf0 byte #xf4) 4)
                            (t 1))))
          (when (< (- end lead) width) (setq end lead)))))
    end))

(defun openui--decode-source (bytes final)
  "Decode UTF-8 BYTES, withholding a trailing partial character until FINAL."
  (decode-coding-string (substring bytes 0 (openui--utf8-prefix-end bytes final)) 'utf-8-unix))

(defun openui-parser-push (parser chunk)
  "Append CHUNK to PARSER and return a provisional program.
CHUNK may be decoded Emacs text or unibyte UTF-8 data.  The first push
after finishing starts a new stream."
  (when (openui-parser-finished parser)
    (setf (openui-parser-bytes parser) "" (openui-parser-prefix parser) ""
          (openui-parser-decoded parser) "" (openui-parser-decoded-bytes parser) 0
          (openui-parser-prepared-bytes parser) 0
          (openui-parser-plain-prefix parser) "" (openui-parser-plain-tail parser) ""
          (openui-parser-order parser) nil (openui-parser-statements parser) (openui-object)
          (openui-parser-tail parser) nil (openui-parser-invalid parser) nil
          (openui-parser-finished parser) nil))
  (setf (openui-parser-bytes parser)
        (concat (openui-parser-bytes parser) (openui--source-bytes chunk)))
  (openui--parser-snapshot parser nil))

(defun openui-parser-finish (parser)
  "Finalize PARSER and return its completed program."
  (or (openui-parser-finished parser)
      (setf (openui-parser-finished parser) (openui--parser-snapshot parser t))))

;;;###autoload
(defun openui-parse (source &optional library)
  "Parse SOURCE in batch with LIBRARY or the bundled library."
  (let ((parser (openui-parser-create library)))
    (setf (openui-parser-bytes parser) (openui--source-bytes source))
    (openui-parser-finish parser)))

(defun openui-program-equal-p (left right)
  "Return non-nil if programs LEFT and RIGHT have equal syntax and metadata."
  (openui-json-equal left right))

(provide 'openui-parser)
;;; openui-parser.el ends here
