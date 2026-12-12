;;; openui-library.el --- OpenUI LibrarySpec and JSON values -*- lexical-binding: t; -*-

;;; Commentary:
;; Load LibrarySpecs and share their ordered signatures with the parser,
;; evaluator, and serializer.  JSON arrays are vectors, objects are hash
;; tables, and :null and :false are distinct from missing values (nil).

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'rx)
(require 'seq)
(require 'subr-x)

(defgroup openui nil
  "Native client for OpenUI Lang."
  :group 'applications)

(cl-defstruct openui-library
  "A loaded LibrarySpec with indexed signatures."
  root components functions actions definitions spec)

(cl-defstruct openui-signature
  "Positional parameters, optional return schema, and interaction metadata."
  params returns interaction)

(cl-defstruct openui-param
  "One named positional parameter."
  name schema required default binding)

(cl-defstruct openui-element
  "A rendered component with source ID and per-occurrence identity."
  type props id identity statement interaction pending-binding)

(defconst openui--builtin-controls
  '((openui-render--input field "Input" "TextArea" "Select" "DatePicker" "Slider"
                         "CheckBoxGroup" "RadioGroup" "Chips" "OptionCards")
    (openui-render--switch-group field "SwitchGroup")
    (openui-render--editable-table field "EditableTable")
    (openui-render--button submit "Button")
    (openui-render--button button "IconButton" "FollowUpItem"))
  "Native renderers and interaction roles for bundled controls.")

(defun openui--element-interaction (element)
  "Return the registered interaction role of ELEMENT."
  (or (openui-element-interaction element)
      (cadr (seq-find (lambda (entry) (member (openui-element-type element) (cddr entry)))
                      openui--builtin-controls))))

(cl-defstruct openui-binding
  "A reference to OpenUI state, pending while its name can still change."
  name pending)

(defun openui--pending-binding-p (value)
  "Return non-nil when VALUE is an unfinished state binding."
  (and (openui-binding-p value) (openui-binding-pending value)))

(cl-defstruct openui-action
  "A plan containing ordered OpenUI action steps."
  steps)

(cl-defstruct openui-step
  "An action's name, positional arguments and optional named parameters."
  name args params)

(defconst openui--builtins
  '("Count" "First" "Last" "Sum" "Avg" "Min" "Max" "Filter" "Sort"
    "Round" "Abs" "Floor" "Ceil" "Each")
  "Built-in function names.")

(defconst openui--actions '("Set" "Reset" "Run" "ToAssistant" "OpenUrl")
  "Built-in action names.")

(defconst openui--package-directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing the package source and bundled LibrarySpec.")

(defvar openui--default-library nil
  "Cached bundled LibrarySpec.")

(defun openui-object (&rest fields)
  "Construct a JSON object from alternating keys and values in FIELDS."
  (let ((object (make-hash-table :test #'equal)))
    (while fields
      (puthash (pop fields) (pop fields) object))
    object))

(defun openui--get (object key &optional default)
  "Read KEY from OBJECT, with DEFAULT for absent keys and non-objects."
  (if (hash-table-p object) (gethash key object default) default))

(defun openui-read-file (file &optional bytes)
  "Read FILE as UTF-8 text, or literally when BYTES is non-nil."
  (with-temp-buffer
    (if bytes
        (progn (set-buffer-multibyte nil) (insert-file-contents-literally file))
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents file)))
    (buffer-string)))

(defun openui-read-json (file)
  "Read a JSON value from FILE."
  (openui-json-parse (openui-read-file file)))

(defun openui-json-parse (source)
  "Decode JSON SOURCE with explicit null and false sentinels."
  (json-parse-string source :object-type 'hash-table :array-type 'array
                     :null-object :null :false-object :false))

(defun openui--object-keys (object)
  "Return the keys encountered while iterating over OBJECT."
  (let (keys)
    (maphash (lambda (key _value) (push key keys)) object)
    (nreverse keys)))

(defun openui--ordered-json (value orders)
  "Convert alist-decoded JSON VALUE to hash tables, recording keys in ORDERS."
  (cond
   ((listp value)
    (let ((object (openui-object)) keys)
      (dolist (field value)
        (let ((key (symbol-name (car field))))
          (unless (gethash key object) (push key keys))
          (puthash key (openui--ordered-json (cdr field) orders) object)))
      (puthash object (nreverse keys) orders)
      object))
   ((vectorp value)
    (vconcat (mapcar (lambda (item) (openui--ordered-json item orders)) value)))
   (t value)))

(defun openui-json-equal (left right)
  "Compare LEFT and RIGHT structurally, ignoring object key order."
  (cond
   ((eq left right) t)
   ((and (numberp left) (numberp right)) (= left right))
   ((and (hash-table-p left) (hash-table-p right))
    (and (= (hash-table-count left) (hash-table-count right))
         (cl-loop for key being the hash-keys of left using (hash-value value)
                  always (openui-json-equal value (gethash key right :openui-missing)))))
   ((and (consp left) (consp right))
    (and (openui-json-equal (car left) (car right))
         (openui-json-equal (cdr left) (cdr right))))
   ((or (and (vectorp left) (vectorp right))
        (and (recordp left) (recordp right)))
    (and (= (length left) (length right))
         (cl-loop for index below (length left)
                  always (openui-json-equal (aref left index) (aref right index)))))
   (t (equal left right))))

(defun openui--state-name-p (name)
  "Return non-nil if NAME names a state variable."
  (and (stringp name) (string-prefix-p "$" name)))

(defun openui--ref-name (schema)
  "Return the name in a local SCHEMA reference."
  (let ((ref (openui--get schema "$ref")))
    (when (and (stringp ref) (string-prefix-p "#/$defs/" ref))
      (string-replace "~0" "~" (string-replace "~1" "/" (substring ref 8))))))

(defun openui--signature (schema metadata &optional returns order)
  "Create a signature from SCHEMA and METADATA.
Use RETURNS as the return schema and ORDER as the parameter order."
  (let* ((props (openui--get schema "properties"))
         (required (append (openui--get schema "required") nil))
         (text (openui--get metadata "signature" "")))
    (make-openui-signature
     :returns returns
     :params (mapcar
              (lambda (name)
                (let ((rule (openui--get props name)))
                  (unless rule (error "Unknown positional parameter %s" name))
                  (make-openui-param
                   :name name :schema rule :required (member name required)
                   :default (openui--get rule "default")
                   :binding (or (eq (openui--get rule "x-openui-binding") t)
                                (string-match-p
                                 (concat "\\(?:\\`\\|[^A-Za-z_0-9]\\)" (regexp-quote name)
                                         "[?]?[[:space:]]*:[[:space:]]*\\$binding<")
                                 text)))))
              (or (append order nil) (and props (openui--object-keys props)))))))

;;;###autoload
(defun openui-library-load (file)
  "Load the LibrarySpec JSON in FILE."
  (let* ((orders (make-hash-table :test #'eq))
         (value (json-parse-string (openui-read-file file)
                                   :object-type 'alist :array-type 'array
                                   :null-object :null :false-object :false))
         (spec (openui--ordered-json value orders)))
    (openui--library-from-spec spec nil orders)))

(defun openui-library-from-spec (spec &optional order)
  "Build a library from decoded SPEC and optional parameter ORDER.
ORDER maps component, function, or action names to ordered parameter names."
  (openui--library-from-spec spec order nil))

(defun openui--library-from-spec (spec order json-orders)
  "Build a library from SPEC, overriding JSON-ORDERS with parameter ORDER."
  (let* ((schema (gethash "schema" spec))
         (defs (or (openui--get schema "$defs") (openui-object)))
         (components (openui-object)) (functions (openui-object))
         (actions (openui-object)) (names (openui-object))
         (root (gethash "root" spec)))
    (unless (hash-table-p schema) (error "LibrarySpec requires a schema"))
    (when (eq root :null) (setq root nil))
    (dolist (group '(("properties" "components") ("functions" "functions")
                     ("actions" "actions")))
      (let* ((kind (car group))
             (metadata (gethash (cadr group) spec))
             (entries (gethash kind schema))
             (table (cond ((equal kind "properties") components)
                          ((equal kind "functions") functions)
                          (t actions))))
        (when entries
          (maphash
           (lambda (name rule)
             (let ((case-fold-search nil))
               (when (or (gethash name names)
                         (not (string-match-p "\\`[A-Z][A-Za-z_0-9]*\\'" name))
                         (member name '("Action" "Query" "Mutation" "true" "false" "null"))
                         (member name openui--builtins)
                         (member name openui--actions))
                 (error "Invalid or duplicate library name %s" name)))
             (puthash name t names)
             (let* ((component (eq table components))
                    (params (if component
                                (gethash (or (openui--ref-name rule) name) defs rule)
                              (openui--get rule "params")))
                    (keys (or (openui--get order name)
                              (and json-orders
                                   (gethash (openui--get params "properties") json-orders)))))
               (puthash name
                        (openui--signature params (and component (openui--get metadata name))
                                           (unless component (openui--get rule "returns")) keys)
                        table)))
           entries))))
    (when (and root (not (gethash root components)))
      (error "Library root must be a component"))
    (make-openui-library :root root :components components :functions functions
                         :actions actions :definitions defs :spec spec)))

(defun openui-library-default ()
  "Return the bundled LibrarySpec."
  (or openui--default-library
      (setq openui--default-library
            (openui-library-load (expand-file-name "spec/library.json" openui--package-directory)))))

(defun openui--component-param-schema (name param)
  "Return the runtime schema for component NAME's PARAM.
Cartesian charts also accept query rows through their Series slot."
  (let ((schema (openui-param-schema param)))
    (if (and (equal (openui-param-name param) "series")
             (member name '("BarChart" "HorizontalBarChart" "LineChart" "AreaChart" "RadarChart"))
             (equal (openui--ref-name (openui--get schema "items")) "Series"))
        (openui-object "type" "array" "anyOf"
                       (vector schema (openui-object "type" "array" "items"
                                                     (openui-object "type" "array"))))
      schema)))

(defun openui--options (schema)
  "Return alternate rules for SCHEMA."
  (or (openui--get schema "anyOf") (openui--get schema "oneOf")))

(defun openui--slot (library schema)
  "Return the component or action slot kind of SCHEMA in LIBRARY."
  (let ((options (openui--options schema)) (name (openui--ref-name schema)))
    (cond
     ((and options (> (length options) 0))
      (let ((kind (openui--slot library (elt options 0))))
        (and kind (seq-every-p (lambda (option) (eq kind (openui--slot library option)))
                               options)
             kind)))
     ((gethash name (openui-library-components library)) 'component)
     ((or (gethash name (openui-library-actions library))
          (member name '("ActionExpression" "OpenUrl" "ToAssistant"))
          (member name openui--actions)) 'action))))

(defun openui--data-schema (library schema)
  "Resolve data references in SCHEMA against LIBRARY."
  (let (seen ref)
    (while (and (setq ref (openui--ref-name schema))
                (not (member ref seen)) (not (openui--slot library schema)))
      (push ref seen)
      (setq schema (gethash ref (openui-library-definitions library))))
    schema))

(defun openui--path (base key)
  "Append KEY to the JSON pointer BASE."
  (concat base "/" (string-replace "/" "~1" (string-replace "~" "~0" (format "%s" key)))))

(defun openui--signature-hint (name signature)
  "Describe the argument order of SIGNATURE for NAME."
  (format "Signature: %s(%s). * marks required" name
          (mapconcat (lambda (param)
                       (concat (openui-param-name param)
                               (if (openui-param-required param) "*" "")))
                     (openui-signature-params signature) ", ")))

(defun openui--diagnostic (source code message &optional statement component path hint)
  "Make a diagnostic with SOURCE, CODE, MESSAGE and optional location fields.
STATEMENT, COMPONENT, PATH, and HINT supply the location and recovery details."
  (let ((diagnostic (openui-object "source" source "code" code "message" message)))
    (cl-loop for key in '("statementId" "component" "path" "hint")
             for value in (list statement component path hint)
             when (and value (not (equal value ""))) do (puthash key value diagnostic))
    diagnostic))

(defun openui--type-p (value type)
  "Return non-nil if VALUE matches JSON Schema TYPE."
  (pcase type
    ("string" (stringp value))
    ("number" (numberp value))
    ("integer" (and (numberp value) (= value (truncate value))))
    ("boolean" (memq value '(t :false)))
    ("null" (eq value :null))
    ("array" (vectorp value))
    ("object" (hash-table-p value))
    (_ t)))

(defun openui--scalar-matches-p (value schema final)
  "Check VALUE against scalar constraints in SCHEMA.
Validate enumerated values only when FINAL is non-nil."
  (let* ((type (openui--get schema "type"))
         (enum (openui--get schema "enum"))
         (const (openui--get schema "const"))
         (pattern (openui--get schema "pattern"))
         (multiple (openui--get schema "multipleOf"))
         (suffix (cond ((stringp value) "Length") ((vectorp value) "Items")
                       ((hash-table-p value) "Properties")))
         (size (cond ((hash-table-p value) (hash-table-count value))
                     (suffix (length value)))))
    (and (not (eq schema :false))
         (cond ((stringp type) (openui--type-p value type))
               ((vectorp type) (seq-some (lambda (item) (openui--type-p value item)) type))
               (t t))
         (or (not final) (not enum)
             (seq-some (lambda (option) (openui-json-equal value option)) enum))
         (or (not final) (not const) (openui-json-equal value const))
         (or (not size)
             (<= (openui--get schema (concat "min" suffix) 0) size
                 (openui--get schema (concat "max" suffix) most-positive-fixnum)))
         (or (not (and pattern (stringp value))) (openui--pattern-p pattern value))
         (or (not (numberp value))
             (and (<= (openui--get schema "minimum" -1.0e+INF) value
                      (openui--get schema "maximum" 1.0e+INF))
                  (< (openui--get schema "exclusiveMinimum" -1.0e+INF) value
                     (openui--get schema "exclusiveMaximum" 1.0e+INF))
                  (or (not multiple)
                      (let ((units (/ (float value) multiple)))
                        (< (abs (- units (round units))) 1e-10))))))))

(defun openui--matches-p (library value schema final &optional keep-null)
  "Check VALUE against SCHEMA in LIBRARY.
Validate enumerated values only when FINAL is non-nil.
KEEP-NULL permits explicit null entries in component arrays."
  (let* ((schema (openui--data-schema library schema))
         (slot (openui--slot library schema))
         (options (openui--options schema))
         (props (openui--get schema "properties"))
         (items (openui--get schema "items")))
    (pcase slot
      ('component (openui-element-p value))
      ('action (or (openui-action-p value)
                   (and (vectorp value) (seq-every-p #'openui-action-p value))
                   (and (hash-table-p value) (stringp (gethash "type" value)))))
      (_
       (and (openui--scalar-matches-p value schema final)
            (or (not options) (seq-some (lambda (item)
                                         (openui--matches-p library value item final)) options))
            (seq-every-p (lambda (item) (openui--matches-p library value item final))
                         (openui--get schema "allOf"))
            (or (not (and items (vectorp value)))
                (seq-every-p
                 (lambda (item)
                   (or (and (eq item :null) (or keep-null (eq (openui--slot library items) 'component)))
                       (openui--matches-p library item items final)))
                 value))
            (or (not (hash-table-p value))
                (and (seq-every-p (lambda (name) (gethash name value))
                                  (openui--get schema "required"))
                     (cl-loop for name being the hash-keys of value using (hash-value item)
                              always (openui--matches-p
                                      library item
                                      (openui--get props name (openui--get schema "additionalProperties"))
                                      final)))))))))

(defconst openui--regexp-shorthands
  '((?d (?0 . ?9))
    (?w (?0 . ?9) (?A . ?Z) (?_ . ?_) (?a . ?z))
    ;; ECMAScript WhiteSpace and LineTerminator code points.
    (?s (?\t . ?\r) (?\s . ?\s) (?\u00a0 . ?\u00a0) (?\u1680 . ?\u1680)
        (?\u2000 . ?\u200a) (?\u2028 . ?\u2029) (?\u202f . ?\u202f)
        (?\u205f . ?\u205f) (?\u3000 . ?\u3000) (?\ufeff . ?\ufeff)))
  "Character ranges for ECMAScript regexp shorthands.")

(defun openui--regexp-class (pattern start)
  "Translate the class in PATTERN at START and return regexp and end index."
  (let* ((at (1+ start)) (size (length pattern))
         (negated (and (< at size) (= (aref pattern at) ?^)))
         (members (make-char-table nil 'excluded)))
    (when negated (cl-incf at))
    (cl-labels ((take ()
                  (let ((char (aref pattern at)))
                    (cl-incf at)
                    (if (and (= char ?\\) (< at size))
                        (let ((escaped (aref pattern at)))
                          (cl-incf at)
                          (if (assq (downcase escaped) openui--regexp-shorthands)
                              (list escaped)
                            (openui--regexp-control escaped)))
                      char))))
      (while (and (< at size) (/= (aref pattern at) ?\]))
        (let ((first (take)))
          (cond
           ((consp first)
            (let* ((escaped (car first)) (last 0)
                   (inverse (/= escaped (downcase escaped))))
              (dolist (range (alist-get (downcase escaped) openui--regexp-shorthands))
                (if inverse
                    (progn
                      (when (< last (car range))
                        (set-char-table-range members (cons last (1- (car range))) t))
                      (setq last (1+ (cdr range))))
                  (set-char-table-range members range t)))
              (when inverse (set-char-table-range members (cons last (max-char)) t))))
           ((and (< (1+ at) size) (= (aref pattern at) ?-)
                 (/= (aref pattern (1+ at)) ?\]))
            (cl-incf at)
            (let ((last (take)))
              (unless (and (integerp last) (<= first last))
                (signal 'invalid-regexp '("Invalid character range")))
              (set-char-table-range members (cons first last) t)))
           (t (set-char-table-range members first t))))))
    (when (= at size) (signal 'invalid-regexp '("Unclosed character class")))
    ;; Ranges from ASCII to raw bytes can skip non-ASCII Unicode in Emacs.
    ;; If the set reaches `max-char', describe it by its excluded ranges.
    (let* ((tail (aref members (max-char)))
           (complement (if (eq tail t) (not negated) negated))
           ranges)
      (map-char-table (lambda (range member)
                        (unless (eq member tail)
                          ;; Emacs reuses the range cons in the callback.
                          (push (if (consp range) (cons (car range) (cdr range)) range)
                                ranges)))
                      members)
      (let ((form (cons 'in ranges)))
        (cons (rx-to-string (if complement (list 'not form) form) t) at)))))

(defun openui--regexp-control (char)
  "Translate an escaped regexp control CHAR to its character code."
  (or (alist-get char '((?n . ?\n) (?t . ?\t) (?r . ?\r) (?f . ?\f) (?v . ?\v))) char))

(defun openui--pattern-p (pattern text)
  "Test ECMAScript PATTERN against TEXT using the common regexp subset."
  (condition-case nil
      (let ((case-fold-search nil) parts (index 0))
        (while (< index (length pattern))
          (let ((char (aref pattern index)))
            (push
             (cond
              ((and (= char ?\\) (< (1+ index) (length pattern)))
               (cl-incf index)
               (let ((escaped (aref pattern index)))
                 (if (assq (downcase escaped) openui--regexp-shorthands)
                     (car (openui--regexp-class (concat "[\\" (char-to-string escaped) "]") 0))
                   (regexp-quote (char-to-string (openui--regexp-control escaped))))))
              ((= char ?\[)
               (pcase-let ((`(,regexp . ,end) (openui--regexp-class pattern index)))
                 (setq index end)
                 regexp))
              ((and (= char ?\() (string-prefix-p "(?:" (substring pattern index)))
               (cl-incf index 2) "\\(?:")
              ((memq char '(?\( ?\) ?{ ?} ?|)) (concat "\\" (char-to-string char)))
              ((= char ?^) "\\`")
              ((= char ?$) "\\'")
              (t (char-to-string char)))
             parts))
          (cl-incf index))
        (string-match-p (apply #'concat (nreverse parts)) text))
    (invalid-regexp nil)))

(provide 'openui-library)
;;; openui-library.el ends here
