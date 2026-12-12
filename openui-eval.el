;;; openui-eval.el --- OpenUI values and expression evaluation -*- lexical-binding: t; -*-

;;; Commentary:
;; Evaluate a compiled program against a state and tool-result snapshot.
;; Actions carry a deferred expression and its lexical scope where needed.

;;; Code:

(require 'cl-lib)
(require 'ucs-normalize)
(require 'openui-parser)

(cl-defstruct openui--evaluator
  "Inputs and diagnostics for one evaluation."
  library program state functions tool-result defaults collate errors reference-cache)

(defvar openui--reference-status nil
  "Track whether a reference evaluation is `cacheable' or `volatile'.")

(cl-defstruct openui--context
  "Statement, environment and source path of an evaluation."
  statement locals active path position component)

(cl-defstruct openui--deferred
  "Action argument saved for later evaluation."
  expr context program)

(defconst openui--js-space
  " \t\n\r\f\v\u00a0\u1680\u2000-\u200a\u2028\u2029\u202f\u205f\u3000\ufeff"
  "ECMAScript whitespace and line terminators for string coercion.")

(defconst openui--decimal-pattern
  "[+-]?\\(?:Infinity\\|\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\(?:[eE][+-]?[0-9]+\\)?\\)"
  "ECMAScript signed decimal number pattern.")

(defun openui--decimal (text)
  "Convert a valid decimal number TEXT to an OpenUI number."
  (pcase text
    ((or "Infinity" "+Infinity") 1.0e+INF)
    ("-Infinity" -1.0e+INF)
    (_ (float (string-to-number text)))))

(defun openui--parse-float (text)
  "Parse the leading ECMAScript numeric substring of TEXT."
  (let ((case-fold-search nil))
    (when (string-match (concat "\\`[" openui--js-space "]*\\(" openui--decimal-pattern "\\)") text)
      (openui--decimal (match-string 1 text)))))

(defun openui--parse-number (text)
  "Convert all of TEXT to a number, returning nil for invalid numbers."
  (let* ((space (concat "[" openui--js-space "]+"))
         (text (string-trim text space space))
         (case-fold-search nil))
    (cond
     ((string-empty-p text) 0)
     ((string-match-p (concat "\\`" openui--decimal-pattern "\\'") text)
      (openui--decimal text))
     ((string-match-p "\\`0[xX][0-9a-fA-F]+\\'" text) (float (string-to-number (substring text 2) 16)))
     ((string-match-p "\\`0[bB][01]+\\'" text) (float (string-to-number (substring text 2) 2)))
     ((string-match-p "\\`0[oO][0-7]+\\'" text) (float (string-to-number (substring text 2) 8))))))

(defun openui--number (value)
  "Coerce VALUE to an OpenUI arithmetic operand."
  (cond ((eq value t) 1)
        ((and (numberp value) (= value value)) (float value))
        ((stringp value) (or (openui--parse-number value) 0))
        (t 0)))

(defun openui--truthy-p (value)
  "Return non-nil if VALUE is truthy in OpenUI."
  (not (or (memq value '(nil :null :false))
           (and (numberp value) (or (zerop value) (/= value value)))
           (equal value ""))))

(defun openui--boolean (flag)
  "Return the OpenUI boolean for FLAG."
  (if flag t :false))

(defun openui--number-text (value)
  "Format VALUE using ECMAScript's decimal and exponent cutoffs."
  (cond
   ((zerop value) "0")
   ((/= value value) "NaN")
   ((= value 1.0e+INF) "Infinity")
   ((= value -1.0e+INF) "-Infinity")
   (t
    (let ((value (float value)) text)
      (cl-loop for digits from 1 to 17
               do (setq text (format (format "%%.%dg" digits) value))
               until (= value (float (string-to-number text))))
      (if (not (string-match "\\`\\(.+\\)e\\([+-][0-9]+\\)\\'" text)) text
        (let* ((mantissa (match-string 1 text)) (power (string-to-number (match-string 2 text)))
               (sign (if (string-prefix-p "-" mantissa) "-" ""))
               (digits (replace-regexp-in-string "[.-]" "" mantissa))
               (point (1+ power)))
          (cond ((or (< power -6) (>= power 21)) (format "%se%+d" mantissa power))
                ((<= point 0) (concat sign "0." (make-string (- point) ?0) digits))
                ((>= point (length digits))
                 (concat sign digits (make-string (- point (length digits)) ?0)))
                (t (concat sign (substring digits 0 point) "." (substring digits point))))))))))

(defun openui--string (value)
  "Coerce VALUE to text, using an empty string for null."
  (cond ((memq value '(nil :null)) "")
        ((eq value t) "true")
        ((eq value :false) "false")
        ((numberp value) (openui--number-text value))
        ((stringp value) value)
        ((vectorp value) (mapconcat #'openui--string value ","))
        (t "[object Object]")))

(defun openui--object-like-p (value)
  "Return non-nil if VALUE has an object identity for loose equality."
  (or (vectorp value) (hash-table-p value) (recordp value)))

(defun openui--loosely-equal-p (left right &optional same-empty-array)
  "Compare LEFT and RIGHT using ECMAScript loose equality.
SAME-EMPTY-ARRAY identifies a shared reference to an empty vector."
  (let ((left (or left :null)) (right (or right :null)))
    (cond
     ((and (numberp left) (numberp right)) (= (float left) (float right)))
     ((and (eq left right) (vectorp left) (zerop (length left))) same-empty-array)
     ((eq left right) t)
     ((or (eq left :null) (eq right :null)) nil)
     ((and (stringp left) (stringp right)) (string= left right))
     ((memq left '(t :false)) (openui--loosely-equal-p (openui--number left) right))
     ((memq right '(t :false)) (openui--loosely-equal-p left (openui--number right)))
     ((and (numberp left) (stringp right))
      (when-let* ((number (openui--parse-number right))) (= (float left) number)))
     ((and (numberp right) (stringp left))
      (when-let* ((number (openui--parse-number left))) (= number (float right))))
     ((and (openui--object-like-p left) (or (numberp right) (stringp right)))
      (openui--loosely-equal-p (openui--string left) right))
     ((and (openui--object-like-p right) (or (numberp left) (stringp left)))
      (openui--loosely-equal-p left (openui--string right))))))

(defun openui--binary (op left right &optional same-empty-array)
  "Apply binary OP to LEFT and RIGHT.
SAME-EMPTY-ARRAY identifies a shared reference to an empty vector."
  (cond
   ((equal op "==") (openui--boolean (openui--loosely-equal-p left right same-empty-array)))
   ((equal op "!=") (openui--boolean (not (openui--loosely-equal-p left right same-empty-array))))
   ((and (equal op "+") (or (stringp left) (stringp right)))
    (concat (openui--string left) (openui--string right)))
   (t
    (let ((a (openui--number left)) (b (openui--number right)))
      (pcase op
        ("+" (+ a b)) ("-" (- a b)) ("*" (* a b))
        ("/" (if (zerop b) 0 (/ (float a) b)))
        ("%" (cond ((zerop b) 0)
                   ((= (abs b) 1.0e+INF) a)
                   ((< a 0) (- (mod (- a) (abs b))))
                   (t (mod a (abs b)))))
        (">" (openui--boolean (> a b))) ("<" (openui--boolean (< a b)))
        (">=" (openui--boolean (>= a b))) ("<=" (openui--boolean (<= a b))))))))

(defun openui--utf16-length (text)
  "Return the ECMAScript string length of TEXT in UTF-16 code units."
  (let ((size (length text)))
    (dotimes (index (length text))
      (when (> (aref text index) #xffff) (cl-incf size)))
    size))

(defconst openui--query-metadata
  '("__openui_loading" "__openui_refetching" "__openui_errors")
  "Reserved query metadata keys unavailable to expressions.")

(defun openui--property (value key)
  "Access property KEY on VALUE."
  (cond
   ((member key openui--query-metadata) :null)
   ((hash-table-p value) (gethash key value :null))
   ((and (equal key "length") (vectorp value)) (length value))
   ((and (equal key "length") (stringp value)) (openui--utf16-length value))
   ((and (or (vectorp value) (stringp value))
         (string-match-p "\\`\\(?:0\\|[1-9][0-9]*\\)\\'" key))
    (let ((index (string-to-number key)))
      (if (vectorp value)
          (if (< index (length value)) (aref value index) :null)
        (or (cl-loop for char across value
                     for wide = (> char #xffff)
                     when (= index 0) return (char-to-string
                                              (if wide (+ #xd800 (ash (- char #x10000) -10)) char))
                     when (and (= index 1) wide)
                     return (char-to-string (+ #xdc00 (logand (- char #x10000) 1023)))
                     do (cl-decf index (if wide 2 1)))
            :null))))
   (t :null)))

(defun openui--access (value key member)
  "Read KEY from VALUE, using pluck semantics when MEMBER is non-nil."
  (cond
   ((memq key '(nil :null)) :null)
   ((and (vectorp value) member (not (equal key "length")))
    (let ((name (openui--string key))) (vconcat (mapcar (lambda (item) (openui--property item name)) value))))
   ((and (vectorp value) (not member) (not (numberp key))) :null)
   (t (openui--property value (openui--string key)))))

(defun openui--field-path (value field)
  "Read the dot-separated FIELD path from VALUE."
  (unless (string-empty-p field)
    (dolist (key (split-string field "\\."))
      (setq value (openui--property value key))))
  value)

(defun openui--collate (left right)
  "Order LEFT and RIGHT with locale collation and a portable fallback."
  (or (condition-case nil
          (cond ((equal left right) 0)
                ((string-collate-lessp left right "en_US.UTF-8") -1)
                ((string-collate-lessp right left "en_US.UTF-8") 1)
                (t 0))
        (error nil))
      (let ((a (downcase (ucs-normalize-NFD-string left)))
            (b (downcase (ucs-normalize-NFD-string right))))
        (cond ((string< a b) -1) ((string< b a) 1)
              ((string< right left) -1) ((string< left right) 1) (t 0)))))

(defun openui--sort (items field descending collate)
  "Stably sort ITEMS by FIELD, using COLLATE for text and DESCENDING for direction."
  (let ((decorated
         (mapcar (lambda (item)
                   (let* ((value (openui--field-path item field)) (text (openui--string value))
                          (number (cond ((numberp value) value)
                                        ((and (stringp value) (not (string-empty-p value)))
                                         (openui--parse-number value)))))
                     (list number text item)))
                 items)))
    (vconcat
     (mapcar (lambda (entry) (nth 2 entry))
             (cl-stable-sort decorated
                             (lambda (a b)
                               (let ((order (if (and (car a) (car b))
                                                (cond ((< (car a) (car b)) -1)
                                                      ((> (car a) (car b)) 1) (t 0))
                                              (funcall collate (nth 1 a) (nth 1 b)))))
                                 (if descending (> order 0) (< order 0)))))))))

(defun openui--elementwise (name value places)
  "Apply numeric builtin NAME to VALUE, using PLACES for rounding."
  (if (vectorp value)
      (vconcat (mapcar (lambda (item) (openui--elementwise name item places)) value))
    (let ((number (openui--number value)))
      (if (>= (abs number) 1.0e+INF) number
        (pcase name
          ("Abs" (abs number))
          ("Floor" (floor number))
          ("Ceil" (ceiling number))
          ("Round"
           (let* ((factor (expt 10.0 places)) (scaled (* number factor)))
             (if (or (zerop factor) (not (< (abs scaled) 1.0e+INF))) number
               (let ((lower (floor scaled)))
                 (/ (+ lower (if (>= (- scaled lower) 0.5) 1 0)) factor))))))))))

(defun openui--builtin (name args collate)
  "Evaluate builtin NAME over ARGS, with optional text COLLATE function."
  (let* ((first (car args)) (items (if (vectorp first) first []))
         (field (nth 1 args)) (option (nth 2 args)) (target (nth 3 args)))
    (pcase name
      ("Count" (length items))
      ("First" (if (> (length items) 0) (aref items 0) :null))
      ("Last" (if (> (length items) 0) (aref items (1- (length items))) :null))
      ((or "Sum" "Avg" "Min" "Max")
       (if (zerop (length items)) 0
         (let ((numbers (mapcar #'openui--number items)))
           (pcase name
             ("Min" (seq-reduce #'min (cdr numbers) (car numbers)))
             ("Max" (seq-reduce #'max (cdr numbers) (car numbers)))
             ("Avg" (/ (seq-reduce #'+ numbers 0.0) (length numbers)))
             (_ (seq-reduce #'+ numbers 0))))))
      ("Sort" (if (vectorp first)
                  (openui--sort items (openui--string field) (equal option "desc")
                                (or collate #'openui--collate))
                (or first :null)))
      ("Filter"
       (let ((field (openui--string field)) (op (if (memq option '(nil :null)) "==" option)) out)
         (seq-doseq (item items)
           (let ((value (openui--field-path item field)))
             (when (cond ((equal op "contains") (string-search (openui--string target)
                                                                (openui--string value)))
                         ((member op '("==" "!=" "<" ">" "<=" ">="))
                          (eq t (openui--binary op value target))))
               (push item out))))
         (vconcat (nreverse out))))
      (_ (openui--elementwise name first (openui--number field))))))

(defun openui--context-at (context key)
  "Make a child of CONTEXT at KEY."
  (let ((child (copy-openui--context context)))
    (setf (openui--context-path child) (openui--path (openui--context-path context) key)
          (openui--context-position child) (cons key (openui--context-position context)))
    child))

(defun openui--runtime-error (evaluator context message &optional hint)
  "Report MESSAGE and optional HINT from CONTEXT using EVALUATOR."
  (when (and (not (openui--evaluator-defaults evaluator))
             (openui-program-final (openui--evaluator-program evaluator)))
    (push (openui--diagnostic "runtime" "runtime-error" message
                              (openui--context-statement context) (openui--context-component context)
                              (openui--context-path context) hint)
          (openui--evaluator-errors evaluator))))

(defun openui--value (evaluator expr context)
  "Evaluate EXPR in CONTEXT using EVALUATOR, containing runtime errors."
  (when expr
    (condition-case err
        (openui--eval evaluator expr context)
      (error
       (openui--runtime-error evaluator context (error-message-string err))
       nil))))

(defun openui--reference (evaluator name context)
  "Resolve NAME in CONTEXT using EVALUATOR."
  (let ((cache (openui--evaluator-reference-cache evaluator)))
    (if (or (not cache) (openui--context-locals context))
        (openui--resolve-reference evaluator name context)
      (let* ((occurrences (gethash name cache))
             (previous (if occurrences (gethash context occurrences 'uncached) 'uncached)))
        (if (not (eq previous 'uncached)) previous
          (let (value status)
            (let ((openui--reference-status 'cacheable))
              (setq value (openui--resolve-reference evaluator name context)
                    status openui--reference-status))
            (if (eq status 'volatile)
                (when openui--reference-status (setq openui--reference-status 'volatile))
              ;; Occurrences have distinct component identities and cycle guards.
              (puthash context value (or (gethash name cache)
                                         (puthash name (openui-object) cache))))
            value))))))

(defun openui--resolve-reference (evaluator name context)
  "Evaluate the statement or local NAME in EVALUATOR and CONTEXT."
  (let ((statements (openui-program-statements (openui--evaluator-program evaluator)))
        (active (openui--context-active context)) value)
    (while name
      (let* ((local (assoc name (openui--context-locals context)))
             (stmt (gethash name statements)) (current name))
        (setq name nil)
        (cond
         (local (setq value (cdr local)))
         ((openui--state-name-p current)
          (when openui--reference-status (setq openui--reference-status 'volatile))
          (setq value (gethash current (openui--evaluator-state evaluator) :null)))
         ((or (not stmt) (member current active)))
         ((openui--tool-p stmt)
          (when openui--reference-status (setq openui--reference-status 'volatile))
          (setq value (if-let* ((result (openui--evaluator-tool-result evaluator)))
                          (funcall result current) :null)))
         (t
          (push current active)
          (let ((expr (openui-statement-value stmt)))
            (if (eq (car expr) 'ref)
                (setq name (nth 1 expr))
              (let ((child (copy-openui--context context)))
                (setf (openui--context-statement child) current (openui--context-active child) active)
                (setq value (openui--value evaluator expr child)))))))))
    value))

(defun openui--reference-path (evaluator expr context)
  "Identify the reference read by EXPR in CONTEXT using EVALUATOR.
Emacs uses one empty vector, so its identity comes from the reference."
  (pcase (car expr)
    ('ref (let ((name (nth 1 expr))
                (statements (openui-program-statements (openui--evaluator-program evaluator))))
            (while (and (not (assoc name (openui--context-locals context)))
                        (not (openui--state-name-p name))
                        (let ((target (gethash name statements)))
                          (and target (eq (car (openui-statement-value target)) 'ref)
                               (setq name (nth 1 (openui-statement-value target)))))))
            (list name)))
    ('access (when (eq (car (nth 2 expr)) 'literal)
               (when-let* ((parent (openui--reference-path evaluator (nth 1 expr) context)))
                 (cons (nth 1 (nth 2 expr)) parent))))))

(defun openui--eval (evaluator expr context)
  "Evaluate the compiled EXPR in CONTEXT using EVALUATOR."
  (cl-labels ((value (form) (openui--value evaluator form context)))
    (pcase (car expr)
      ('literal (nth 1 expr))
      ((or 'discard 'unknown) nil)
      ('ref (openui--reference evaluator (nth 1 expr) context))
      ('array (let (items)
                (cl-loop for item in (cdr expr) for index from 0
                         for value = (openui--value evaluator item (openui--context-at context index))
                         when value do (push value items))
                (vconcat (nreverse items))))
      ('object (let ((result (openui-object)))
                 (dolist (item (cdr expr) result)
                   (puthash (car item)
                            (or (openui--value evaluator (cdr item) (openui--context-at context (car item)))
                                :null)
                            result))))
      ('assign (value (nth 2 expr)))
      ('access (openui--access (value (nth 1 expr)) (value (nth 2 expr)) (nth 3 expr)))
      ('conditional (value (if (openui--truthy-p (value (nth 1 expr))) (nth 2 expr) (nth 3 expr))))
      ('unary (let ((value (value (nth 2 expr))))
                (if (equal (nth 1 expr) "!") (openui--boolean (not (openui--truthy-p value)))
                  (- (openui--number value)))))
      ('binary (let ((op (nth 1 expr)) (left (value (nth 2 expr))))
                 (pcase op
                   ("&&" (or (if (openui--truthy-p left) (value (nth 3 expr)) left) :null))
                   ("||" (or (if (openui--truthy-p left) left (value (nth 3 expr))) :null))
                   (_ (let* ((right (value (nth 3 expr)))
                             (path (and (member op '("==" "!=")) (eq left right)
                                        (vectorp left) (zerop (length left))
                                        (openui--reference-path evaluator (nth 2 expr) context))))
                        (openui--binary op left right
                                        (and path (equal path (openui--reference-path
                                                               evaluator (nth 3 expr) context)))))))))
      ('component (openui--eval-component evaluator expr context))
      ('call (openui--eval-call evaluator expr context)))))

(defun openui--runtime-check (evaluator value schema context keep-null)
  "Check VALUE against SCHEMA in CONTEXT using EVALUATOR.
Preserve explicit null array elements when KEEP-NULL is non-nil."
  (let* ((library (openui--evaluator-library evaluator))
         (schema (openui--data-schema library schema))
         (items (openui--get schema "items"))
         (props (openui--get schema "properties"))
         (additional (openui--get schema "additionalProperties"))
         (final (openui-program-final (openui--evaluator-program evaluator)))
         invalid)
    (cond
     ((or (not value) (and keep-null (eq value :null))) (cons value nil))
     (t
      (when (and items (vectorp value) (not (openui--options schema)) (not (openui--slot library schema)))
        (let (filtered)
          (cl-loop for item across value for index from 0
                   for checked = (openui--runtime-check evaluator item items
                                                       (openui--context-at context index)
                                                       (and keep-null
                                                            (or (eq (openui--slot library items) 'component)
                                                                (openui--matches-p library :null items final))))
                   when (cdr checked) do (setq invalid t)
                   when (car checked) do (push (car checked) filtered))
          (setq value (vconcat (nreverse filtered)))))
      (when (and (hash-table-p value) (or props additional) (not (openui--slot library schema))
                 (not (openui--options schema)))
        (let ((filtered (openui-object)))
          (maphash (lambda (key item)
                     (let* ((rule (openui--get props key additional))
                            (checked (openui--runtime-check evaluator item rule
                                                            (openui--context-at context key) nil))
                            (chosen (or (car checked) (openui--get rule "default"))))
                       (when (cdr checked) (setq invalid t))
                       (when chosen (puthash key chosen filtered))))
                   value)
          (seq-doseq (key (openui--get schema "required"))
            (when-let* ((default (and (not (gethash key filtered))
                                      (openui--get (openui--get props key) "default"))))
              (puthash key default filtered)))
          (setq value filtered)))
      (if (openui--matches-p library value schema final) (cons value invalid)
        (openui--runtime-error evaluator context "Value does not match the schema")
        (cons nil t))))))

(defun openui--eval-parameter (evaluator expr param context keep-null &optional component)
  "Evaluate EXPR for PARAM in CONTEXT using EVALUATOR.
KEEP-NULL preserves explicit null entries in component arrays.
Use COMPONENT to select the schema for a component parameter."
  (let* ((value (openui--value evaluator expr context))
         (result (openui--runtime-check evaluator (unless (eq value :null) value)
                                       (if component (openui--component-param-schema component param)
                                         (openui-param-schema param))
                                       context keep-null)))
    (cons (or (car result) (openui-param-default param)) (cdr result))))

(defun openui--eval-component (evaluator expr context)
  "Materialize component EXPR in CONTEXT using EVALUATOR."
  (let* ((name (nth 1 expr)) (id (nth 2 expr)) (args (nth 3 expr))
         (statement (openui--context-statement context))
         (signature (gethash name (openui-library-components (openui--evaluator-library evaluator))))
         (context (copy-openui--context context))
         (props (openui-object))
         (card (member name '("SnippetCardItem" "OverviewCardItem" "ContextCardItem"
                              "CompositeCardItem" "VisualCardItem")))
         (card-id (and card (openui--value evaluator (cdr (assoc "id" args)) context))))
    (setf (openui--context-path context) "" (openui--context-component context) name)
    (when (and (stringp card-id) (not (string-empty-p card-id))
               (integerp (car (openui--context-position context))))
      (setf (openui--context-position context)
            (cons (cons 'card card-id) (cdr (openui--context-position context)))))
    (catch 'openui-invalid-component
      (dolist (param (openui-signature-params signature))
        (let* ((key (openui-param-name param)) (arg (cdr (assoc key args)))
               (child (openui--context-at context key))
               (binding (and (openui-param-binding param)
                             (or (eq (car arg) 'assign)
                                 (and (eq (car arg) 'ref) (openui--state-name-p (nth 1 arg))))))
               (result (cond (binding
                              (cons (make-openui-binding
                                     :name (nth 1 arg)
                                     :pending (and (eq (car arg) 'ref) (nth 2 arg)
                                                   (not (openui-program-final
                                                         (openui--evaluator-program evaluator)))))
                                    nil))
                             ((and card (equal key "id") (or (not card-id) (stringp card-id)))
                              (cons card-id nil))
                             (t (openui--eval-parameter evaluator arg param child t name))))
               (value (car result)))
          (when (and (not value) (openui-param-required param))
            (when (and (not (cdr result)) arg (not (memq (car arg) '(discard unknown))))
              (openui--runtime-error evaluator child (format "Required prop %s evaluated to null" key)
                                     (openui--signature-hint name signature)))
            (throw 'openui-invalid-component nil))
          (when value (puthash key value props))))
      (make-openui-element :type name :props props :id id :statement statement
                           :interaction (openui-signature-interaction signature)
                           :pending-binding (nth 4 expr)
                           :identity (cons id (reverse (openui--context-position context)))))))

(defun openui--single-action (name args &optional params)
  "Build a single-step action named NAME with ARGS and optional PARAMS."
  (make-openui-action :steps (list (make-openui-step :name name :args args :params params))))

(defun openui--eval-action (evaluator name args context)
  "Build a built-in action NAME from ARGS under EVALUATOR and CONTEXT."
  (if (member name '("Set" "Reset" "Run"))
      (let* ((targets (if (equal name "Reset") args (and args (list (car args)))))
             (names (mapcar (lambda (expr) (and (eq (car expr) 'ref) (nth 1 expr))) targets)))
        (if (and names
                 (if (equal name "Run")
                     (openui--tool-p (gethash (car names)
                                              (openui-program-statements (openui--evaluator-program evaluator))))
                   (seq-every-p #'openui--state-name-p names))
                 (or (not (equal name "Set")) (nth 1 args)))
            (openui--single-action name
                                   (if (equal name "Set")
                                       (list (car names)
                                             (make-openui--deferred
                                              :expr (nth 1 args) :context context
                                              :program (openui--evaluator-program evaluator)))
                                     names))
          (make-openui-action)))
    (if (not (car args)) (make-openui-action)
      (let ((message (openui--string (openui--value evaluator (car args) context)))
            (data (and (equal name "ToAssistant") (openui--value evaluator (nth 1 args) context))))
        (openui--single-action name (if (memq data '(nil :null)) (list message) (list message data)))))))

(defun openui--eval-custom (evaluator name args context)
  "Evaluate custom function or action NAME with ARGS under EVALUATOR and CONTEXT."
  (let* ((library (openui--evaluator-library evaluator))
         (final (openui-program-final (openui--evaluator-program evaluator)))
         (action (gethash name (openui-library-actions library)))
         (signature (or action (gethash name (openui-library-functions library))))
         (context (copy-openui--context context))
         (params (openui-object)))
    (setf (openui--context-component context) name)
    (catch 'openui-invalid-call
      (unless signature (throw 'openui-invalid-call :null))
      (dolist (param (openui-signature-params signature))
        (let* ((key (openui-param-name param))
               (result (openui--eval-parameter evaluator (pop args) param
                                                (openui--context-at context key) nil)))
          (when (or (and (cdr result) (or action (not final)))
                    (and (not (car result)) (openui-param-required param)))
            (throw 'openui-invalid-call (if action (make-openui-action) :null)))
          (when (car result) (puthash key (car result) params))))
      (if action
          (openui--single-action name
                                 (mapcar (lambda (param) (gethash (openui-param-name param) params :null))
                                         (openui-signature-params signature))
                                 params)
        (let ((fn (openui--get (openui--evaluator-functions evaluator) name)))
          (if (not fn)
              (progn (openui--runtime-error evaluator context (concat "No implementation for @" name)) :null)
            (let ((result
                   (condition-case err
                       (or (funcall fn params) :null)
                     (error
                      (openui--runtime-error evaluator context
                                             (format "@%s threw: %s" name (error-message-string err)))
                      (throw 'openui-invalid-call :null)))))
              (if (openui--matches-p library result (openui-signature-returns signature) final) result
                (openui--runtime-error evaluator context (concat "Invalid return value from @" name))
                :null))))))))

(defun openui--eval-call (evaluator expr context)
  "Evaluate call EXPR in CONTEXT using EVALUATOR."
  (let ((name (nth 1 expr)) (args (nth 3 expr))
        (collate (openui--evaluator-collate evaluator)))
    (when (and openui--reference-status
               (or (not (member name openui--builtins))
                   (and collate (equal name "Sort"))))
      (setq openui--reference-status 'volatile))
    (cond
     ((equal name "Each")
      (let ((items (openui--value evaluator (nth 0 args) context))
            (variable (openui--each-binder (nth 1 args))) out)
        (when (and (vectorp items) variable)
          (cl-loop for item across items for index from 0 do
                   (let ((child (openui--context-at context index)))
                     (push (cons variable item) (openui--context-locals child))
                     (when-let* ((value (openui--value evaluator (nth 2 args) child)))
                       (push value out)))))
        (vconcat (nreverse out))))
     ((member name openui--builtins)
      (openui--builtin name (mapcar (lambda (arg) (or (openui--value evaluator arg context) :null)) args)
                       collate))
     ((openui--evaluator-defaults evaluator) :null)
     ((equal name "Action")
      (let ((actions (openui--value evaluator (car args) context)) steps)
        (when (vectorp actions)
          (seq-doseq (action actions)
            (when (openui-action-p action)
              (dolist (step (openui-action-steps action)) (push step steps)))))
        (make-openui-action :steps (nreverse steps))))
     ((member name openui--actions) (openui--eval-action evaluator name args context))
     (t (openui--eval-custom evaluator name args context)))))

(defun openui--defer-value (evaluator value)
  "Evaluate a deferred VALUE against EVALUATOR or return it unchanged."
  (if (openui--deferred-p value)
      (or (openui--value evaluator (openui--deferred-expr value) (openui--deferred-context value)) :null)
    value))

(provide 'openui-eval)
;;; openui-eval.el ends here
