;;; openui-render-table.el --- Tabular OpenUI layouts -*- lexical-binding: t; -*-

;;; Commentary:
;; Draw column-oriented data and editable spreadsheets with aligned cells.

;;; Code:

(require 'openui-render-controls)
(require 'calendar)

(declare-function openui-render--inline-text "openui-render" (element))

(defun openui-render--table-pad (text width &optional left)
  "Pad TEXT to display WIDTH, on the LEFT when non-nil."
  (let ((pad (make-string (max 0 (- width (string-width text))) ?\s)))
    (if left (concat pad text) (concat text pad))))

(defun openui-render--table-status (column)
  "Return the sort suffix for COLUMN."
  (when (equal (car openui-render--local) column)
    (if (cdr openui-render--local)
        (openui-render--glyph " ↓" " v")
      (openui-render--glyph " ↑" " ^"))))

(defun openui-render--table-sort (id column)
  "Sort the table ID by COLUMN, reversing a repeated sort."
  (let ((previous (gethash id openui-view--display-state)))
    (openui-render--local-set id (cons column (and (equal column (car previous))
                                                   (not (cdr previous)))))))

(defun openui-render--table-less-p (left right)
  "Compare table cells LEFT and RIGHT in ascending order."
  (cond ((memq left '(nil :null)) (not (memq right '(nil :null))))
        ((memq right '(nil :null)) nil)
        ((and (numberp left) (numberp right)) (< left right))
        ((numberp left) t)
        ((numberp right) nil)
        (t (string-lessp (downcase (openui-render--one-line left))
                         (downcase (openui-render--one-line right))))))

(defun openui-render--table-grid (headers rows cell width)
  "Draw HEADERS and ROWS using CELL to insert values and WIDTH to measure them.
Both functions receive a row and a column index; CELL also receives its width."
  (when headers
    (let* ((widths (cl-loop for title in headers for col from 0
                            collect (cl-loop for row in rows
                                             maximize (funcall width row col) into cells
                                             finally return (max cells (+ 2 (string-width title))))))
           (column (car openui-render--local))
           (separator (openui-render--glyph " │ " " | ")))
      (cl-loop for title in headers for index from 0 for size in widths do
               (when (> index 0) (openui-render--insert separator 'openui-border))
               (let ((label (concat title (openui-render--table-status index))))
                 (openui-render-button label (list #'openui-render--table-sort openui-render--id index)
                                       (format "Sort by %s" title)
                                       (if (equal index column) 'openui-selected 'openui-heading))
                 (insert (make-string (max 0 (- size (string-width label))) ?\s))))
      (insert "\n")
      (openui-render-line
       (mapconcat (lambda (size)
                    (make-string size (string-to-char (openui-render--glyph "─" "-"))))
                  widths (openui-render--glyph "─┼─" "-+-")) 'openui-border)
      (dolist (row rows)
        (cl-loop for size in widths for index from 0 do
                 (when (> index 0) (openui-render--insert separator 'openui-border))
                 (funcall cell row index size))
        (insert "\n")))))

(defun openui-render--table-sorted (rows cell)
  "Return ROWS in display order, obtaining sort values through CELL."
  (let ((column (car openui-render--local)) (descending (cdr openui-render--local)))
    (if (integerp column)
        (sort (copy-sequence rows)
              (lambda (a b)
                (when descending (cl-rotatef a b))
                (openui-render--table-less-p (funcall cell a column) (funcall cell b column))))
      rows)))

(defun openui-render--table-action (id column row)
  "Dispatch the action in table ID at COLUMN and ROW."
  (when-let* ((match (openui-runtime-find openui-view--runtime id))
              (element (car match))
              (columns (gethash "columns" (openui-render--props element)))
              (props (openui-render--props (seq-elt columns column)))
              (value (gethash "data" props))
              (action (if (vectorp value) (and (< row (length value)) (aref value row)) value)))
    (openui-runtime-dispatch openui-view--runtime action (cdr match))))

(defun openui-render--table-page (id page)
  "Show PAGE of the table with occurrence ID."
  (openui-render--local-set (cons 'table-page id) page))

(defun openui-render--table ()
  "Render a sortable column-oriented table."
  (let* ((columns (vconcat (delq nil (mapcar #'openui-render--props
                                             (openui-render--prop "columns")))))
         (headers (mapcar (lambda (props) (openui-render--one-line (gethash "label" props))) columns))
         (values (vconcat (mapcar (lambda (props)
                                    (let ((data (gethash "data" props)))
                                      (if (vectorp data) data (vector data))))
                                  columns)))
         (count (apply #'max 0 (mapcar #'length values)))
         (rows (and (> count 0) (number-sequence 0 (1- count))))
         (page-size 10)
         (pages (max 1 (ceiling count page-size)))
         (page (min (1- pages) (gethash (cons 'table-page openui-render--id)
                                        openui-render--display-state 0)))
         (first (* page page-size))
         (cell (lambda (row column)
                 (when-let ((column (and (< column (length values)) (aref values column))))
                   (when (< row (length column)) (aref column row)))))
         (labels (vconcat
                  (mapcar (lambda (column)
                            (vconcat (mapcar
                             (lambda (value)
                               (cond ((openui-element-p value) (openui-render--inline-text value))
                                     ((or (openui-action-p value) (stringp (openui--get value "type")))
                                      (openui-render--one-line (openui--get value "label" "[Run]")))
                                     (t (openui-render--one-line value))))
                             column)))
                          values)))
         (display (lambda (row index)
                    (let ((column (aref labels index)))
                      (if (< row (length column)) (aref column row) "")))))
    (openui-render--table-grid
     headers (seq-subseq
              (openui-render--table-sorted rows (lambda (row index)
                     (let ((value (funcall cell row index)))
                       (if (openui-element-p value)
                           (or (openui--get (openui-element-props value) "text")
                               (funcall display row index))
                         value))))
              first (min count (+ first page-size)))
     (lambda (row index size)
       (let* ((value (funcall cell row index))
              (type (openui--get (aref columns index) "type"))
              (label (funcall display row index))
              (action (and (openui-program-final (openui-frame-program openui-render--frame))
                           (or (openui-action-p value) (stringp (openui--get value "type")))
                           (list #'openui-render--table-action openui-render--id index row))))
         (cond
          (action
           (openui-render-button label action)
           (insert (openui-render--table-pad "" (- size (string-width label)))))
          ((openui-element-p value)
           (let ((openui-render--inline 'cell))
             (openui-render-child value))
           (insert (openui-render--table-pad "" (- size (string-width label)))))
          (t (insert (openui-render--table-pad label size (equal type "number")))))))
     (lambda (row index) (string-width (funcall display row index))))
    (when (> pages 1)
      (when (> page 0)
        (openui-render-button "[Previous page]" (list #'openui-render--table-page openui-render--id (1- page)))
        (insert "  "))
      (insert (format "Page %d of %d" (1+ page) pages))
      (when (< (1+ page) pages)
        (insert "  ")
        (openui-render-button "[Next page]" (list #'openui-render--table-page openui-render--id (1+ page))))
      (insert "\n"))))

(defun openui-render--editable-data (id baseline state)
  "Read the draft for table ID from STATE when it matches BASELINE."
  (let ((draft (gethash (cons 'editable-draft id) state)))
    (if (and draft (openui-json-equal (car draft) baseline)) (cdr draft) baseline)))

(defun openui-render--reset-table (id)
  "Discard pending changes to table ID."
  (remhash (cons 'editable-draft id) openui-view--display-state)
  (openui-view-refresh))

(defun openui-render--save-table (id)
  "Save pending changes to table ID and emit the assistant event."
  (when-let* ((match (openui-runtime-find openui-view--runtime id #'openui-element-field))
              (field (openui-element-field (car match)))
              (baseline (openui-runtime-read-field openui-view--runtime field (cdr match)))
              (draft (openui-render--editable-data id baseline openui-view--display-state)))
    (unless (openui-json-equal baseline draft)
      (remhash (cons 'editable-draft id) openui-view--display-state)
      (openui-runtime-write-field openui-view--runtime field draft (cdr match))
      (openui-runtime-dispatch
       openui-view--runtime
       (openui-object "type" "continue_conversation" "humanFriendlyMessage" "Save Changes"
                      "context" (openui-field-name field))
       (cdr match)))))

(defun openui-render--date-cell (id row index value)
  "Choose a date for table ID at ROW and INDEX, starting with VALUE."
  (let* ((default (when (string-match
                        (rx string-start (group (= 4 digit)) "-" (group (= 2 digit)) "-" (group (= 2 digit)))
                        value)
                    (mapcar (lambda (group) (string-to-number (match-string group value))) '(2 3 1))))
         (date (calendar-read-date nil default)))
    (pcase-let ((`(,month ,day ,year) date))
      (openui-render--write-cell id row index "date-single"
                                 (format "%04d-%02d-%02dT00:00:00.000Z" year month day)))))

(defun openui-render--write-cell (id row column kind value)
  "Write VALUE of KIND in COLUMN of ROW in editable table ID."
  (when-let* ((match (openui-runtime-find openui-view--runtime id #'openui-element-field))
              (field (openui-element-field (car match)))
              (baseline (openui-runtime-read-field openui-view--runtime field (cdr match)))
              (data (openui-render--editable-data id baseline openui-view--display-state))
              (index (cl-position row data :key (lambda (item) (openui--get item "id")) :test #'equal))
              (value (if (and (equal kind "number") (not (string-blank-p value)))
                         (openui--parse-number value) value)))
    (when (or (stringp value) (and (numberp value) (< (abs value) 1.0e+INF)))
      (let* ((copy (copy-sequence data)) (item (copy-hash-table (aref data index)))
             (values (vconcat (gethash "values" item)))
             (values (if (> (length values) column) values
                       (vconcat values (make-vector (- (1+ column) (length values)) "")))))
        (aset values column value)
        (puthash "values" values item)
        (aset copy index item)
        (openui-render--local-set (cons 'editable-draft id) (cons baseline copy))))))

(defun openui-render--choose-cell (id row index help choices)
  "Choose a value for editable table ID at ROW and INDEX.
Present HELP as the prompt and offer labelled CHOICES."
  (when-let ((choice (and choices (assoc (completing-read (concat help " ") choices nil t) choices))))
    (openui-render--write-cell id row index "select" (cdr choice))))

(defun openui-render--editable-table ()
  "Render a sortable editable table with labelled cells."
  (let* ((columns (openui-render--prop "columns"))
         (baseline (openui-render--read-field))
         (data (openui-render--editable-data openui-render--id baseline openui-render--display-state))
         (rows (append data nil))
         (headers (mapcar (lambda (col)
                            (let ((header (gethash "header" col "")))
                              (openui-render--one-line (if (string-empty-p header) (gethash "key" col) header))))
                          columns))
         (cell (lambda (row index)
                 (let ((values (openui--get row "values")))
                   (when (< index (length values)) (aref values index)))))
         (choices (mapcar (lambda (col)
                            (mapcar (lambda (option)
                                      (cons (gethash "label" option) (gethash "value" option)))
                                    (gethash "options" col)))
                          columns))
         (display (lambda (row index)
                    (let ((value (funcall cell row index)))
                      (openui-render--one-line (or (car (rassoc value (nth index choices))) value))))))
    (openui-render--table-grid
     headers (openui-render--table-sorted rows cell)
     (lambda (row index size)
       (let* ((key (gethash "id" row)) (kind (gethash "type" (aref columns index)))
              (value (funcall display row index))
              (help (format "%s, row %s, %s" (openui-render--field-label) key (nth index headers))))
         (if (member kind '("select" "date-single"))
             (progn
               (openui-render-button
                (format "[%s]" (if (string-empty-p value) (if (equal kind "select") "Select" "Date") value))
                (if (equal kind "select")
                    (list #'openui-render--choose-cell openui-render--id key index help (nth index choices))
                  (list #'openui-render--date-cell openui-render--id key index value))
                help)
               (insert (make-string (max 0 (- size 2 (max (string-width value)
                                                       (if (string-empty-p value) 4 0)))) ?\s)))
           (openui-render--editable (cons key index) value
                                    (list #'openui-render--write-cell openui-render--id key index kind)
                                    (if (equal kind "url") (concat help " (URL)") help)
                                    nil (max 1 (- size 2))))))
     (lambda (row index)
       (let ((width (gethash "width" (aref columns index))))
         (max (+ 2 (string-width (funcall display row index)))
              (if (and (numberp width) (< 0 width 1.0e+INF))
                  (min 120 (ceiling (/ width 8.0))) 0)))))
    (unless (openui-json-equal baseline data)
      (openui-render-button "[Reset]" (list #'openui-render--reset-table openui-render--id)
                            "Discard unsaved table changes")
      (insert "  ")
      (openui-render-button "[Save Changes]" (list #'openui-render--save-table openui-render--id))
      (insert "\n"))))

(defun openui-render--entities ()
  "Draw the aligned left and right entries of an entity list."
  (let* ((header (openui-render--prop "header"))
         (footer (openui-render--prop "footer"))
         (compact (equal (openui-render--prop "size") "small"))
         (rows (delq nil (append (list header) (openui-render--prop "rows") (list footer))))
         (width (apply #'max 0 (mapcar (lambda (row)
                                        (string-width (openui-render--one-line (openui--get row "left"))))
                                      rows))))
    (dolist (row rows)
      (let ((heading (and (or (eq row header) (eq row footer)) 'openui-heading))
            (size (and compact 'openui-small)))
        (openui-render--insert (openui-render--table-pad
                                (openui-render--one-line (openui--get row "left")) width)
                               (delq nil (list heading size)))
        (insert (if compact " " "   "))
        (openui-render-line (openui--get row "right")
                            (delq nil (list heading size
                                            (when (equal (openui--get row "rightVariant") "number")
                                              'openui-code))))))))

(provide 'openui-render-table)
;;; openui-render-table.el ends here
