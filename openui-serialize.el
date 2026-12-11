;;; openui-serialize.el --- OpenUI source and canonical tree output -*- lexical-binding: t; -*-

;;; Commentary:
;; Serialize rendered trees to source or to the canonical fixture shape.

;;; Code:

(require 'openui-runtime)

(defun openui--canonical (value evaluator)
  "Convert VALUE into canonical JSON using EVALUATOR for deferred arguments."
  (cl-labels ((convert (item) (openui--canonical item evaluator)))
    (cond
     ((openui-element-p value)
      (let ((props (openui-object)))
        (maphash (lambda (key item) (unless (eq item :null) (puthash key (convert item) props)))
                 (openui-element-props value))
        (openui-object "type" (openui-element-type value) "props" props)))
     ((openui-binding-p value) (openui-object "$binding" (openui-binding-name value)))
     ((openui--deferred-p value) (convert (openui--defer-value evaluator value)))
     ((openui-action-p value)
      (openui-object "actions" (vconcat
                                (mapcar (lambda (step)
                                          (openui-object "action" (openui-step-name step)
                                                         "args" (vconcat (mapcar #'convert (openui-step-args step)))))
                                        (openui-action-steps value)))))
     ((vectorp value) (vconcat (mapcar #'convert value)))
     ((hash-table-p value)
      (let ((result (openui-object)))
        (maphash (lambda (key item) (puthash key (convert item) result)) value)
        result))
     ((or (not value) (and (numberp value) (not (< (abs value) 1.0e+INF)))) :null)
     (t value))))

(defun openui-frame-summary (frame)
  "Return the canonical fixture-shaped JSON value for FRAME."
  (let ((program (openui-frame-program frame)) (evaluator (openui-frame-evaluator frame)))
    (openui-object
     "root" (openui--canonical (openui-frame-root frame) evaluator)
     "state" (openui--canonical (openui-frame-state frame) evaluator)
     "errors" (vconcat (openui-frame-errors frame))
     "unresolved" (vconcat (openui-program-unresolved program))
     "orphans" (vconcat (openui-program-orphans program))
     "incomplete" (openui--boolean (openui-program-incomplete program))
     "statements" (vconcat (openui-program-order program)))))

(defun openui--serialize-key (key)
  "Write KEY as an OpenUI object key."
  (if (string-match-p "\\`[A-Za-z_][A-Za-z_0-9]*\\'" key) key (json-serialize key)))

;;;###autoload
(defun openui-serialize (root &optional library state)
  "Serialize rendered ROOT with LIBRARY as OpenUI source.
Optional STATE supplies state declarations written after the tree."
  (if (not root) ""
    (let ((library (or library (openui-library-default)))
          (used (openui-object)) (preserved (openui-object)) statements dependencies)
      (cl-labels
          ((arguments (name lookup render)
             (let* ((signature (gethash name (openui-library-components library)))
                    (params (reverse (openui-signature-params signature))) args)
               (while (and params (not (openui-param-required (car params)))
                           (memq (funcall lookup (openui-param-name (car params))) '(nil :null)))
                 (pop params))
               ;; Visit the original parameter order to keep child definitions in tree order.
               (dolist (param (nreverse params))
                 (push (funcall render (funcall lookup (openui-param-name param))) args))
               (concat name "(" (string-join (nreverse args) ", ") ")")))
           (element-call (item)
             (arguments (openui-element-type item)
                        (lambda (key) (gethash key (openui-element-props item))) #'value))
           (preserve (name program)
             (when-let* ((statement (and (not (equal name "root")) (not (gethash name preserved))
                                         (gethash name (openui-program-statements program))))
                         ((eq (openui-statement-kind statement) 'value)))
               (puthash name t preserved)
               (dolist (reference (gethash name (openui-program-references program)))
                 (preserve reference program))
               (push (openui-statement-source statement) dependencies)))
           (action (item)
             (let ((steps
                    (mapcar
                     (lambda (step)
                       (let ((name (openui-step-name step)))
                         (concat "@" name "("
                                 (string-join
                                  (cl-loop for arg in (openui-step-args step) for index from 0
                                           collect (if (or (member name '("Run" "Reset"))
                                                           (and (equal name "Set") (zerop index)))
                                                       arg (value arg)))
                                  ", ")
                                 ")")))
                     (openui-action-steps item))))
               (if (= (length steps) 1) (car steps)
                 (concat "Action([" (string-join steps ", ") "])"))))
           (value (item)
             (cond
              ((openui-element-p item)
               (let* ((call (element-call item)) (id (openui-element-id item))
                      (existing (gethash id used)))
                 (if (and id (not (member id '("root" "true" "false" "null")))
                          (string-match-p "\\`[A-Za-z_][A-Za-z_0-9]*\\'" id)
                          (or (not existing) (equal existing call)))
                     (progn
                       (unless existing (push (cons id call) statements))
                       (puthash id call used)
                       id)
                   call)))
              ((openui-binding-p item) (openui-binding-name item))
              ((openui--deferred-p item)
               (let ((expr (openui--deferred-expr item))
                     (locals (openui--context-locals (openui--deferred-context item))))
                 (dolist (name (openui--references expr (mapcar #'car locals)))
                   (preserve name (openui--deferred-program item)))
                 (expression expr locals)))
              ((openui-action-p item) (action item))
              ((vectorp item) (concat "[" (mapconcat #'value item ", ") "]"))
              ((hash-table-p item)
               (concat "{" (mapconcat (lambda (key)
                                        (concat (openui--serialize-key key) ": " (value (gethash key item))))
                                      (openui--object-keys item) ", ") "}"))
              ((and (numberp item) (< (abs item) 1.0e+INF)) (openui--number-text item))
              ((or (stringp item) (memq item '(t :false))) (json-serialize item :false-object :false))
              (t "null")))
           (expression (expr locals)
             (cl-labels ((render (form) (expression form locals)))
               (pcase (car expr)
                 ('literal (value (nth 1 expr)))
                 ('ref (if-let* ((local (assoc (nth 1 expr) locals))) (value (cdr local)) (nth 1 expr)))
                 ('array (concat "[" (mapconcat #'render (cdr expr) ", ") "]"))
                 ('object (concat "{" (mapconcat (lambda (item)
                                                    (concat (openui--serialize-key (car item)) ": "
                                                            (render (cdr item))))
                                                  (cdr expr) ", ") "}"))
                 ('call (concat (if (nth 2 expr) "@" "") (nth 1 expr) "("
                                (mapconcat #'render (nth 3 expr) ", ") ")"))
                 ('component (arguments (nth 1 expr) (lambda (key) (cdr (assoc key (nth 3 expr))))
                                         #'render))
                 ('unary (concat (nth 1 expr) "(" (render (nth 2 expr)) ")"))
                 ('binary (format "(%s %s %s)" (render (nth 2 expr)) (nth 1 expr) (render (nth 3 expr))))
                 ('conditional (format "(%s ? %s : %s)" (render (nth 1 expr)) (render (nth 2 expr))
                                       (render (nth 3 expr))))
                 ('access (if (nth 3 expr) (format "(%s).%s" (render (nth 1 expr)) (render (nth 2 expr)))
                            (format "(%s)[%s]" (render (nth 1 expr)) (render (nth 2 expr)))))
                 ('assign (format "(%s = %s)" (nth 1 expr) (render (nth 2 expr))))
                 (_ "null")))))
        (let ((entry (concat "root = " (element-call root))) state-lines)
          (when state
            (maphash (lambda (name item) (push (concat name " = " (value item)) state-lines)) state))
          (string-join
           (append (list entry) (nreverse dependencies)
                   (cl-loop for (name . call) in (nreverse statements)
                            unless (gethash name preserved) collect (concat name " = " call))
                   (nreverse state-lines))
           "\n"))))))

(provide 'openui-serialize)
;;; openui-serialize.el ends here
