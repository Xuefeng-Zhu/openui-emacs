;;; openui-render-controls.el --- Native OpenUI controls -*- lexical-binding: t; -*-

;;; Commentary:
;; Editable chrome uses widget.el and choices use text buttons.  Every
;; interaction resolves its current field or action through the runtime.

;;; Code:

(require 'openui-render-core)

(defvar-local openui-view--pending-fields nil)

(declare-function openui-render--write-cell "openui-render-table" (id row column kind value))
(declare-function openui-view-activate "openui-render" (&optional position))
(declare-function openui-view-next-control "openui-render" ())
(declare-function openui-view-previous-control "openui-render" ())

(defvar openui-view-field-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map widget-field-keymap)
    (define-key map (kbd "TAB") #'openui-view-next-control)
    (define-key map (kbd "<backtab>") #'openui-view-previous-control)
    (define-key map (kbd "S-<tab>") #'openui-view-previous-control)
    (define-key map (kbd "RET") #'openui-view-activate)
    (define-key map (kbd "<return>") #'openui-view-activate)
    (define-key map (kbd "C-j") #'newline)
    ;; These keys have navigation bindings in special-mode-map.
    (dolist (key '("q" "g" "h" "n" "p" "d" "?" "SPC" "DEL"))
      (define-key map (kbd key)
                  (if (equal key "DEL") #'backward-delete-char-untabify #'self-insert-command)))
    map)
  "Keymap for text entry in an OpenUI view.")

(defun openui-render--field-label ()
  "Return a usable label for the current field."
  (or openui-render--label (openui-render--prop "label") (openui-render--prop "placeholder")
      (openui-render--prop "name") (openui-element-type openui-render--element)))

(defun openui-render--read-field ()
  "Read the current component's value from the runtime."
  (when-let* ((field (openui-element-field openui-render--element)))
    (openui-runtime-read-field openui-render--runtime field openui-render--form)))

(defun openui-render--field-pending-p ()
  "Return non-nil while the current field may still acquire or change its binding."
  (when-let* ((field (openui-element-field openui-render--element)))
    (openui--field-pending-p field)))

(defun openui-render--field-error (runtime field form)
  "Return the RUNTIME validation message for FIELD in FORM."
  (openui--get (gethash (or form :null) (openui-runtime-field-errors runtime))
               (openui-field-name field)))

(defun openui-render--write (id value)
  "Write VALUE to the rendered field at occurrence ID."
  (openui-runtime-write openui-view--runtime id value))

(defun openui-render--notify (widget &rest _)
  "Queue WIDGET for publication once the buffer edit command ends."
  (cl-pushnew widget openui-view--pending-fields :test #'eq))

(defun openui-render--widget-text (widget)
  "Return the current text of WIDGET."
  (widget-field-value-get widget (not (widget-get widget :openui-table-cell))))

(defun openui-render--flush-fields ()
  "Publish edited widgets through their field or cell callbacks."
  (let ((pending (prog1 (nreverse openui-view--pending-fields)
                   (setq openui-view--pending-fields nil))))
    ;; Read edits before publishing, since a write can replace another widget.
    (dolist (edit (cl-loop for widget in pending
                          when (and (overlayp (widget-get widget :field-overlay))
                                    (overlay-buffer (widget-get widget :field-overlay)))
                          collect (append (widget-get widget :openui-target)
                                          (list (openui-render--widget-text widget)))))
      (apply #'funcall edit))))

(defun openui-render--editable (key value target help &optional secret width)
  "Plan an editable widget at KEY for VALUE, invoking TARGET after edits.
HELP describes the widget.  SECRET masks characters.  WIDTH is its minimum
display width when used in an aligned column."
  (if (openui-render--field-pending-p)
      (openui-render--insert (format "[%s]" (if secret "" (openui-render--text value))) 'openui-muted)
    (openui-render--save-text)
    (push (make-openui-render--part
           :key (cons openui-render--id (list 'field key))
           :kind 'field
           :value (list :value (openui-render--text value) :target target :help help
                        :prefix openui-render--prefix :secret secret :width width))
          openui-render--slots)))

(defun openui-render--mount-field (options)
  "Mount a widget for OPTIONS at point and return it."
  (let* ((prefix (plist-get options :prefix))
         (widget-field-add-space t)
         (help (plist-get options :help))
         (target (plist-get options :target))
         (start (point))
         widget)
    (insert "[")
    (setq widget (widget-create 'editable-field :format "%v" :keymap openui-view-field-map
                                :value (plist-get options :value)
                                :size (or (plist-get options :width) 1)
                                :secret (and (plist-get options :secret) ?*)
                                :help-echo help :notify #'openui-render--notify
                                :value-face 'openui-field
                                :openui-target (if openui-view--section
                                                   (append (list #'openui-view--call openui-view--section)
                                                           target)
                                                 target)
                                :openui-table-cell (plist-get options :width)))
    (insert "]")
    (add-text-properties start (point)
                         (list 'line-prefix prefix 'wrap-prefix prefix 'help-echo help))
    (add-text-properties start (1+ start) '(read-only t rear-nonsticky t))
    (add-text-properties (1- (point)) (point) '(read-only t rear-nonsticky t))
    widget))

(defun openui-render--write-input (id type value)
  "Publish input VALUE of TYPE for occurrence ID as a string."
  (let ((value (replace-regexp-in-string "[\r\n]" "" value)))
    (when (member type '("email" "url"))
      (setq value (string-trim value)))
    (when (equal type "number")
      (let ((case-fold-search nil))
        ;; Keep unfinished text such as "1." or "-" in the field while
        ;; the bound value stays empty.
        (if (string-match-p (rx string-start (? "-")
                                (or (+ digit) (seq (* digit) "." (+ digit)))
                                (? (in "Ee") (? (in "+-")) (+ digit)) string-end)
                            value)
            (remhash (cons 'number-draft id) openui-view--display-state)
          (unless (string-empty-p value)
            (puthash (cons 'number-draft id) value openui-view--display-state))
          (setq value ""))))
    (openui-render--write id value)))

(defun openui-render--number-draft (value)
  "Return unfinished number text for the current Input, or VALUE.
The draft applies only while the bound VALUE is still empty."
  (let ((key (cons 'number-draft openui-render--id)))
    (if (member value '(nil :null ""))
        (or (gethash key openui-render--display-state) value)
      (remhash key openui-render--display-state)
      value)))

(defun openui-render--text-field ()
  "Render an input, text area, or date entry."
  (let* ((label (openui-render--field-label))
         (date (equal (openui-element-type openui-render--element) "DatePicker"))
         (range (and date (equal (openui-render--prop "mode") "range")))
         (value (openui-render--read-field))
         (placeholder (openui-render--prop "placeholder"))
         (type (openui-render--prop "type"))
         (rows (openui-render--prop "rows"))
         (help (cond (range (format "%s (YYYY-MM-DD / YYYY-MM-DD)" label))
                     (date (format "%s (YYYY-MM-DD)" label))
                     ((and placeholder (not (equal placeholder label))) (format "%s (%s)" label placeholder))
                     (t label))))
    (openui-render--insert (concat (if date help label) " ") 'openui-heading)
    (openui-render--editable 'value
                             (cond ((hash-table-p value)
                                    (mapconcat (lambda (key) (openui-render--text (gethash key value)))
                                               '("from" "to") " / "))
                                   ((and (equal type "number")
                                         (equal (openui-element-type openui-render--element) "Input"))
                                    (openui-render--number-draft value))
                                   (t value))
                             (cond (range (list #'openui-render--write-date-range openui-render--id))
                                   ((equal (openui-element-type openui-render--element) "Input")
                                    (list #'openui-render--write-input openui-render--id type))
                                   (t (list #'openui-render--write openui-render--id)))
                             (if (member type '("email" "url" "number"))
                                 (format "%s, %s" help type) help)
                             (equal type "password"))
    (openui-render--end-line)
    (when (and (numberp rows) (< 1 rows 1.0e+INF))
      (insert (make-string (max 0 (- (min (truncate rows) 40)
                                     (length (split-string (openui-render--text value) "\n"))))
                           ?\n)))))

(defun openui-render--write-date-range (id value)
  "Write a date range entered as VALUE for field ID."
  (let ((dates (split-string value "[[:space:]]*/[[:space:]]*")))
    (openui-render--write id
                          (if (string-blank-p value) :null
                            (openui-object "from" (car dates) "to" (or (cadr dates) ""))))))

(defun openui-render--choose (id title choices)
  "Read a choice for field ID with TITLE from label-value pairs CHOICES."
  (when choices
    (let ((label (completing-read (concat title " ") choices nil t)))
      (when-let* ((entry (assoc label choices)))
        (openui-render--write id (cdr entry))))))

(defun openui-render--select ()
  "Render a select with a completion button."
  (let* ((value (openui-render--read-field))
         (label (openui-render--field-label))
         (choices (mapcar (lambda (item)
                            (let* ((props (openui-render--props item))
                                   (value (openui--get props "value")))
                              (cons (or (openui--get props "label") value) value)))
                          (seq-filter #'openui-element-p (openui-render--prop "items"))))
         (current (or (car (rassoc value choices)) (openui-render--prop "placeholder") "Choose")))
    (openui-render--insert (concat label " ") 'openui-heading)
    (if (openui-render--field-pending-p)
        (openui-render--insert (format "[%s]" current) 'openui-muted)
      (openui-render-button (format "[%s]" current)
                            (list #'openui-render--choose openui-render--id label choices) label
                            (when-let* ((size (openui-render--size-face (openui-render--prop "size"))))
                              (list 'button size))))
    (openui-render--end-line)))

(defun openui-render--change-selection (id key multiple object)
  "Change option KEY at ID, allowing MULTIPLE values or an OBJECT of booleans."
  (when-let* ((found (openui-runtime-find openui-view--runtime id #'openui-element-field)))
    (let* ((field (openui-element-field (car found)))
           (value (openui-runtime-read-field openui-view--runtime field (cdr found)))
           (items (cond ((vectorp value) (append value nil))
                        ((memq value '(nil :null)) nil)
                        (t (list value)))))
      (openui-runtime-write-field
       openui-view--runtime field
       (cond
        (object (let ((copy (if (hash-table-p value) (copy-hash-table value) (openui-object))))
                  (puthash key (openui--boolean (not (eq (gethash key copy) t))) copy)
                  copy))
        (multiple (vconcat (if (member key items) (remove key items) (append items (list key)))))
        (t key))
       (cdr found)))))

(defun openui-render--choices ()
  "Render checkbox, switch, radio, chip, or card choices."
  (let* ((type (openui-element-type openui-render--element))
         (object (member type '("CheckBoxGroup" "SwitchGroup")))
         (multiple (or object (equal (openui-render--prop "type") "multiple")))
         (current (openui-render--read-field)))
    (openui-render-line (openui-render--field-label) 'openui-heading)
    (seq-doseq (item (openui-render--prop "items"))
      (when-let* ((props (openui-render--props item)))
        (let* ((key (gethash (if object "name" "value") props))
               (title (or (gethash "label" props) (gethash "title" props) key))
               (detail (or (gethash "description" props) (gethash "subtitle" props)))
               (selected (cond (object (eq (openui--get current key) t))
                               ((vectorp current) (seq-contains-p current key))
                               (t (equal key current))))
               (mark (if multiple (if selected "[x]" "[ ]") (if selected "(*)" "( )")))
               (icon (openui--get (openui-render--props (gethash "icon" props)) "name"))
               (label (if icon (format "%s %s (%s)" mark title icon) (format "%s %s" mark title))))
          (cond ((eq (gethash "disabled" props) t)
                 (openui-render--insert (concat label " (disabled)") 'openui-muted))
                ((openui-render--field-pending-p) (openui-render--insert label 'openui-muted))
                (t (openui-render-button label (list #'openui-render--change-selection
                                                    openui-render--id key multiple object)
                                         (or detail title) (and selected 'openui-selected))))
          (openui-render--end-line)
          (when detail (openui-render-line detail 'openui-muted))
          (openui-render-child (gethash "topContent" props)))))))

(defun openui-render--slider-bound (values index direction fallback)
  "Find the next number in VALUES from INDEX in DIRECTION, or FALLBACK."
  (or (cl-loop for next = (+ index direction) then (+ next direction)
               while (and (<= 0 next) (< next (length values)))
               when (numberp (aref values next)) return (aref values next))
      fallback))

(defun openui-render--slide (id index min max amount &optional absolute)
  "Adjust slider ID at INDEX by AMOUNT, bounded by MIN and MAX.
When ABSOLUTE is non-nil, use AMOUNT as the new value."
  (when-let* ((found (openui-runtime-find openui-view--runtime id #'openui-element-field)))
    (let* ((current (openui-runtime-read-field openui-view--runtime
                                               (openui-element-field (car found)) (cdr found)))
           (values (if (and (vectorp current) (> (length current) index))
                       (copy-sequence current) (vector min)))
           (lower (openui-render--slider-bound values index -1 min))
           (upper (openui-render--slider-bound values index 1 max))
           (number (if absolute amount (+ (aref values index) amount))))
      (aset values index (min upper (max lower number)))
      (openui-render--write id values))))

(defun openui-render--choose-slider (id index low high min max step discrete current)
  "Choose a value for slider ID at INDEX.
LOW and HIGH bound this handle.  MIN and MAX bound the whole slider.
STEP sets the spacing when DISCRETE is non-nil.  Start with CURRENT."
  (let* ((first (ceiling (- low min) step))
         (last (floor (- high min) step))
         (prompt (format "Value (%s to %s): " low high))
         (options (and discrete (<= (- last first) 1000)
                       (cl-loop for i from first to last
                                for value = (+ min (* i step))
                                collect (cons (openui--string value) value))))
         (value (cond (options (cdr (assoc (completing-read prompt options nil t) options)))
                      (t (read-number prompt current)))))
    (when value
      (unless (<= low value high)
        (user-error "Choose a value from %s to %s" low high))
      (when (and discrete (not options))
        (let ((steps (/ (- value min) (float step))))
          (unless (< (abs (- steps (round steps))) 1e-8)
            (user-error "Choose a multiple of %s above %s" step min))))
      (openui-render--slide id index min max value t))))

(defun openui-render--slider ()
  "Render stepped choices or continuous entry with adjustment buttons."
  (let* ((min (openui-render--prop "min"))
         (max (openui-render--prop "max"))
         (discrete (equal (openui-render--prop "variant") "discrete"))
         (step (openui-render--prop "step" 1))
         (step (if (and (numberp step) (< 0 step 1.0e+INF))
                   (if discrete step (max 1 step)) 1))
         (end (if discrete (+ min (* step (floor (- max min) step))) max))
         (value (openui-render--read-field))
         (values (if (and (vectorp value) (> (length value) 0)) value (vector min)))
         (label (openui-render--field-label))
         (final (openui-program-final (openui-frame-program openui-render--frame))))
    (openui-render-line (format "%s (%s to %s)" label min max) 'openui-heading)
    (cl-loop for number across values for index from 0
             count (numberp number) into handle
             when (numberp number)
             do (if (not final)
                    (openui-render-line number 'openui-muted)
                  (openui-render-button "[-]" (list #'openui-render--slide openui-render--id index min end (- step))
                                        (format "Decrease %s (%d)" label handle))
                  (insert " ")
                  (openui-render-button
                   (openui--string number)
                   (list #'openui-render--choose-slider openui-render--id index
                         (openui-render--slider-bound values index -1 min)
                         (openui-render--slider-bound values index 1 end)
                         min end step discrete number)
                   (format "Set %s (%d), %s" label handle (if discrete "stepped choices" "numeric entry")))
                  (insert " ")
                  (openui-render-button "[+]" (list #'openui-render--slide openui-render--id index min end step)
                                        (format "Increase %s (%d)" label handle))
                  (openui-render--end-line)))))

(defun openui-render--input ()
  "Render the current field and its inline validation error."
  (pcase (openui-element-type openui-render--element)
    ("Select" (openui-render--select))
    ("Slider" (openui-render--slider))
    ((or "Input" "TextArea" "DatePicker") (openui-render--text-field))
    (_ (openui-render--choices)))
  (openui-render-line
   (when-let* ((field (openui-element-field openui-render--element)))
     (openui-render--field-error openui-render--runtime field openui-render--form))
   'openui-error))

(provide 'openui-render-controls)
;;; openui-render-controls.el ends here
