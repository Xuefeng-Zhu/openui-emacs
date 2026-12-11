;;; openui-render-chart.el --- SVG and terminal OpenUI charts -*- lexical-binding: t; -*-

;;; Commentary:
;; Normalize chart series, then draw an SVG or a textual chart from the same
;; data.  The accessible description includes values, including scatter points.

;;; Code:

(require 'openui-render-core)
(require 'svg)

(defconst openui-render--chart-types
  '("BarChart" "HorizontalBarChart" "LineChart" "AreaChart" "RadarChart"
    "PieChart" "RadialChart" "SingleStackedBarChart" "ScatterChart")
  "Chart components with both SVG and terminal renderers.")

(defconst openui-render--chart-colors
  ["#4272ba" "#c95c3b" "#30846c" "#955eab" "#a7771a" "#41819c"]
  "Series colors, used with chart labels and the textual description.")

(defun openui-render--chart-number (value)
  "Return a finite chart number from VALUE."
  (if (and (numberp value) (< (abs value) 1.0e+INF)) value 0))

(defun openui-render--chart-series-number (value)
  "Convert VALUE from query or series data, preserving missing values."
  (let ((number (cond ((numberp value) value)
                      ((eq value t) 1)
                      ((eq value :false) 0)
                      ((and (stringp value) (not (string-blank-p value)))
                       (openui--parse-number value)))))
    (and number (< (abs number) 1.0e+INF) number)))

(defun openui-render--chart-tabular (props)
  "Convert tabular query data in PROPS to labels and Series elements."
  (let ((rows (gethash "series" props)) (columns (gethash "labels" props)))
    (if (not (and (> (length rows) 0) (vectorp (aref rows 0))))
        props
      (let ((result (copy-hash-table props)))
        (puthash "labels" (vconcat (mapcar (lambda (row)
                                            (openui-render--text (seq-elt row 0)))
                                          rows))
                 result)
        (puthash "series"
                 (vconcat
                  (cl-loop for column across columns for index from 0 when (> index 0)
                           collect
                           (make-openui-element
                            :type "Series"
                            :props (openui-object
                                    "category" column
                                    "values"
                                    (vconcat (mapcar (lambda (row) (seq-elt row index)) rows))))))
                 result)
        result))))

(defun openui-render--chart-data (kind props)
  "Return labelled series for chart KIND and PROPS."
  (cond
   ((equal kind "ScatterChart")
    (cl-loop for item across (vconcat (gethash "datasets" props))
             for series = (openui-render--props item) when series collect
             (cons (gethash "name" series)
                   (cl-loop for item across (vconcat (gethash "points" series))
                            for point = (openui-render--props item) when point collect
                            (let ((z (gethash "z" point)))
                              (list (openui-render--chart-number (gethash "x" point))
                                    (openui-render--chart-number (gethash "y" point))
                                    (and (numberp z) (openui-render--chart-number z))))))))
   ((member kind '("PieChart" "RadialChart" "SingleStackedBarChart"))
    (list (cons "" (mapcar #'openui-render--chart-number (gethash "values" props)))))
   (t (cl-loop for item across (vconcat (gethash "series" props))
               for series = (openui-render--props item) when series collect
               (cons (gethash "category" series)
                     (cl-loop for index below (length (gethash "labels" props))
                              collect (openui-render--chart-series-number
                                       (seq-elt (gethash "values" series) index))))))))

(defun openui-render--chart-title (kind)
  "Return a readable title for chart KIND."
  (or (cdr (assoc kind '(("BarChart" . "Bar chart") ("HorizontalBarChart" . "Horizontal bar chart")
                         ("LineChart" . "Line chart") ("AreaChart" . "Area chart")
                         ("RadarChart" . "Radar chart") ("PieChart" . "Pie chart")
                         ("RadialChart" . "Radial chart") ("ScatterChart" . "Scatter chart")
                         ("SingleStackedBarChart" . "Stacked bar chart"))))
      kind))

(defun openui-render--chart-point-label (point)
  "Format the coordinates of scatter POINT."
  (format "(%s, %s%s)" (nth 0 point) (nth 1 point)
          (if (nth 2 point) (format ", %s" (nth 2 point)) "")))

(defun openui-render--chart-description (kind props data)
  "Describe chart KIND using PROPS and normalized DATA."
  (let ((labels (append (gethash "labels" props) nil))
        (axes (openui-render--chart-axis-labels props)))
    (string-join
     (delq nil
           (cons (openui-render--chart-title kind)
                 (append axes
                         (mapcar
                          (lambda (series)
                            (let ((name (car series))
                                  (values (cl-loop for value in (cdr series) for index from 1
                                                   for label = (nth (1- index) labels)
                                                   collect
                                                   (cond ((consp value) (openui-render--chart-point-label value))
                                                         (label (format "%s %s" label (or value "No data")))
                                                         (t (format "%d: %s" index (or value "No data")))))))
                              (string-join
                               (delq nil (cons (unless (or (string-empty-p name)
                                                           (and (null (cdr data)) (member name axes)))
                                                 name)
                                               values))
                               ", ")))
                          data))))
     ". ")))

(defun openui-render--chart-axis-labels (props)
  "Return the nonempty, distinct axis labels in PROPS."
  (delete-dups (seq-filter (lambda (label) (and (stringp label) (not (string-empty-p label))))
                           (list (gethash "xLabel" props) (gethash "yLabel" props)))))

(defun openui-render--sparkline (values)
  "Return a Unicode sparkline (or ASCII) for VALUES."
  (let* ((numbers (or (delq nil (copy-sequence values)) '(0)))
         (min (apply #'min numbers))
         (max (apply #'max numbers))
         (range (- (float max) min))
         (glyphs (openui-render--glyph "▁▂▃▄▅▆▇█" "._:-=+*#")))
    (mapconcat (lambda (value)
                 (if value
                     (char-to-string (aref glyphs (if (zerop range) 3
                                                    (floor (* 7 (/ (- value min) range))))))
                   " "))
               values "")))

(defun openui-render--chart-terminal-stacked (labels data)
  "Show stacked bar DATA by category in LABELS."
  (let* ((rows (cl-loop for label in labels for index from 0
                        collect (cons label (mapcar (lambda (series) (nth index (cdr series)))
                                                    data))))
         (peak (apply #'max 1 (mapcar (lambda (row) (apply #'+ (mapcar #'abs (delq nil (copy-sequence (cdr row)))))) rows)))
         (glyphs (openui-render--glyph "█▓▒░" "#+=.")))
    (dolist (row rows)
      (insert (format "%s  " (car row)))
      (cl-loop for value in (cdr row) for index from 0
               when (and value (not (zerop value)))
               do (openui-render--insert
                   (make-string (max 1 (round (* 18 (/ (abs value) (float peak)))))
                                (aref glyphs (mod index (length glyphs))))
                   'openui-chart))
      (insert "  ")
      (openui-render-line (string-join
                           (cl-mapcar (lambda (series value) (format "%s: %s" (car series) (or value "No data")))
                                      data (cdr row))
                           "  ")))))

(defun openui-render--chart-terminal (kind props data)
  "Insert a terminal chart for KIND, PROPS, and DATA."
  (let ((labels (append (gethash "labels" props) nil))
        (axes (openui-render--chart-axis-labels props)))
    (dolist (axis axes)
      (openui-render-line axis 'openui-muted))
    (if (and (member kind '("BarChart" "HorizontalBarChart"))
             (equal (gethash "variant" props) "stacked"))
        (openui-render--chart-terminal-stacked labels data)
      (dolist (series data)
      (unless (and (null (cdr data)) (member (car series) axes))
        (openui-render-line (car series) 'openui-heading))
      (let ((values (cdr series)))
        (cond
         ((equal kind "ScatterChart")
          (dolist (value values)
            (openui-render-line (openui-render--chart-point-label value) 'openui-chart)))
         ((and values (member kind '("LineChart" "AreaChart" "RadarChart")))
          (openui-render-line (openui-render--sparkline values) 'openui-chart)
          (openui-render-line
           (cl-loop for value in values for index from 0
                    collect (format "%s%s" (if-let* ((label (nth index labels))) (concat label " ") "") (or value "No data"))
                    into entries finally return (string-join entries "  "))
           'openui-muted))
         (t
          (let ((peak (apply #'max 1 (mapcar #'abs (delq nil (copy-sequence values))))))
            (cl-loop for value in values for index from 0
                     do (insert (format "%s  " (or (nth index labels) (1+ index))))
                     do (openui-render--insert
                         (make-string (if (or (null value) (zerop value)) 0 (max 1 (round (* 18 (/ (abs value) (float peak))))))
                                      (string-to-char (if (and value (< value 0))
                                                          (openui-render--glyph "░" "-")
                                                        (openui-render--glyph "█" "#"))))
                         'openui-chart)
                     do (insert (format " %s\n" (or value "No data"))))))))))))

(defun openui-render--chart-color (index)
  "Return series color for INDEX."
  (aref openui-render--chart-colors (mod index (length openui-render--chart-colors))))

(defun openui-render--chart-scale (values target-min target-max &optional zero)
  "Return a function scaling VALUES to TARGET-MIN and TARGET-MAX.
Include ZERO in the range when it is non-nil."
  (let* ((low (apply #'min (or (and zero (cons 0 values)) values '(0))))
         (high (apply #'max (or (and zero (cons 0 values)) values '(0))))
         (width (- (float high) low)))
    (lambda (value)
      (if (zerop width) (/ (+ target-min target-max) 2.0)
        (+ target-min (* (- target-max target-min) (/ (- value low) width)))))))

(defun openui-render--chart-polar (angle radius &optional cx cy)
  "Return a point at ANGLE and RADIUS from optional CX and CY."
  (cons (+ (or cx 210) (* radius (cos angle)))
        (+ (or cy 90) (* radius (sin angle)))))

(defun openui-render--chart-pie (svg kind props values)
  "Draw chart KIND in SVG using PROPS and VALUES."
  (let* ((magnitudes (mapcar (lambda (v) (max 0 v)) values))
         (total (apply #'+ magnitudes))
         (semi (and (equal kind "PieChart") (equal (gethash "appearance" props) "semiCircular")))
         (cy (if semi 133 90))
         (span (if semi float-pi (* 2 float-pi)))
         (angle (if semi float-pi (- (/ float-pi 2))))
         (wedge (and (equal kind "PieChart") (not (equal (gethash "variant" props) "donut"))))
         (offset 22.0))
    (when (> total 0)
      (cl-loop for value in magnitudes for index from 0 when (> value 0) do
               (let* ((fraction (/ value (float total)))
                      (color (openui-render--chart-color index)))
                 (cond
                  ((equal kind "SingleStackedBarChart")
                   (let ((width (* fraction 376)))
                     (svg-rectangle svg offset 62 width 54 :fill color)
                     (cl-incf offset width)))
                  (t
                   (let* ((radius (if (equal kind "RadialChart")
                                      (- 73 (* index (/ 48.0 (max 1 (length magnitudes))))) 70))
                          (to (+ angle (* fraction span)))
                          (fill (if wedge color "none"))
                          (stroke-width (if wedge 1 7)))
                     ;; An SVG arc with identical endpoints draws nothing.
                     (if (and (not semi) (= fraction 1.0))
                         (svg-circle svg 210 cy radius :fill fill :stroke color :stroke-width stroke-width)
                       (let* ((start (openui-render--chart-polar angle radius 210 cy))
                              (end (openui-render--chart-polar to radius 210 cy))
                              (path (format "%s %.6f %.6f A %.2f %.2f 0 %d 1 %.6f %.6f%s"
                                            (if wedge (format "M 210 %d L" cy) "M")
                                            (car start) (cdr start) radius radius
                                            (if (> (* fraction span) float-pi) 1 0) (car end) (cdr end)
                                            (if wedge " Z" ""))))
                         (dom-append-child svg (dom-node 'path (list (cons 'd path) (cons 'fill fill)
                                                                    (cons 'stroke color)
                                                                    (cons 'stroke-width stroke-width))))))
                     (unless (equal kind "RadialChart") (setq angle to))))))))))

(defun openui-render--chart-scatter (svg data)
  "Add scatter points for DATA to SVG."
  (let* ((points (apply #'append (mapcar #'cdr data)))
         (x (openui-render--chart-scale (mapcar #'car points) 26 395))
         (y (openui-render--chart-scale (mapcar #'cadr points) 151 16)))
    (cl-loop for series in data for index from 0 do
             (dolist (point (cdr series))
               (svg-circle svg (funcall x (car point)) (funcall y (cadr point))
                           (+ 3 (min 8 (sqrt (abs (or (nth 2 point) 0)))))
                           :fill (openui-render--chart-color index))))))

(defun openui-render--chart-path (svg points variant color baseline)
  "Plot POINTS in SVG using VARIANT and COLOR.
Close the path against BASELINE if it is non-nil."
  (let* ((first (car points))
         (last (car (last points)))
         (commands (list (format "M %s %s" (car first) (cdr first))))
         (delta (cl-loop for (a b) on points while b collect (- (cdr b) (cdr a))))
         ;; Points are evenly spaced horizontally.  Limit the tangent to the
         ;; lesser adjacent slope, so a smooth line never overshoots a sample.
         (tangents (when (and delta (equal variant "natural"))
                     (let* ((inner (cl-loop for (a b) on delta while b
                                            collect (if (<= (* a b) 0) 0
                                                      (* (if (< a 0) -1 1)
                                                         (min (* 2 (abs a)) (* 2 (abs b))
                                                              (/ (+ (abs a) (abs b)) 2.0))))))
                            (first-inner (or (car inner) (car delta)))
                            (last-inner (or (car (last inner)) (car delta))))
                       (append (list (/ (- (* 3 (car delta)) first-inner) 2.0))
                               inner
                               (list (/ (- (* 3 (car (last delta))) last-inner) 2.0)))))))
    (cl-loop for (a b) on points for (ta tb) on (or tangents points)
             while b do
             (push (pcase variant
                     ("step"
                      (let ((middle (/ (+ (car a) (car b)) 2.0)))
                        (format "H %s V %s H %s" middle (cdr b) (car b))))
                     ("natural"
                      (let ((third (/ (- (car b) (car a)) 3.0)))
                        (format "C %s %s %s %s %s %s"
                                (+ (car a) third) (+ (cdr a) (/ ta 3.0))
                                (- (car b) third) (- (cdr b) (/ tb 3.0))
                                (car b) (cdr b)))))
                   commands))
    (when baseline
      (push (format "L %s %s L %s %s Z" (car last) baseline (car first) baseline) commands))
    (dom-append-child
     svg (dom-node 'path
                   `((d . ,(string-join (nreverse commands) " "))
                     (stroke . ,color) (stroke-width . 2)
                     (fill . ,(if baseline color "none")) (fill-opacity . 0.3))))))

(defun openui-render--chart-run (svg kind points variant color scale)
  "Draw contiguous POINTS in SVG for chart KIND.
Use VARIANT for interpolation, COLOR for marks, and SCALE for the baseline."
  (cond
   ((and (member kind '("LineChart" "AreaChart")) (member variant '("step" "natural")))
    (openui-render--chart-path svg points variant color
                               (when (equal kind "AreaChart") (funcall scale 0))))
   ((equal kind "AreaChart")
    (let ((base (funcall scale 0)))
      (svg-polygon svg (append (list (cons (caar points) base)) points
                               (list (cons (caar (last points)) base)))
                   :fill color :fill-opacity 0.3 :stroke color)))
   ((equal kind "RadarChart")
    (svg-polygon svg points :fill color :fill-opacity 0.15 :stroke color))
   (t (svg-polyline svg points :fill "none" :stroke color :stroke-width 2)))
  (dolist (point points)
    (svg-circle svg (car point) (cdr point) 3 :fill color)))

(defun openui-render--chart-cartesian (svg kind data labels variant)
  "Add cartesian or radar series to SVG for KIND, DATA, LABELS, and VARIANT."
  (let* ((count (apply #'max 1 (length labels) (mapcar (lambda (series) (length (cdr series))) data)))
         (horizontal (equal kind "HorizontalBarChart"))
         (bar (member kind '("HorizontalBarChart" "BarChart")))
         (stacked (and bar (equal variant "stacked")))
         (positive (make-vector count 0)) (negative (make-vector count 0))
         (numbers (delq nil (mapcan (lambda (series) (copy-sequence (cdr series))) data)))
         (scale (openui-render--chart-scale
                 (if stacked
                     (cl-loop for i below count append
                              (let ((column (delq nil (mapcar (lambda (series) (nth i (cdr series))) data))))
                                (list (apply #'+ (seq-filter (lambda (n) (> n 0)) column))
                                      (apply #'+ (seq-filter (lambda (n) (< n 0)) column)))))
                   numbers)
                 (cond (horizontal 24) ((equal kind "RadarChart") 0) (t 150))
                 (cond (horizontal 398) ((equal kind "RadarChart") 72) (t 18))
                 t))
         (group-size (/ (if horizontal 134.0 374.0) count))
         (mark-size (/ (* group-size 0.8) (if stacked 1 (max (length data) 1)))))
    (cl-loop for series in data for index from 0
             for color = (openui-render--chart-color index) do
             (if bar
                 (cl-loop for value in (cdr series) for i from 0
                          for pos = (+ (if horizontal 18 24) (* i group-size) (* group-size 0.1)
                                       (if stacked 0 (* index mark-size)))
                          when value
                          do (let* ((track (if (< value 0) negative positive))
                                    (initial (if stacked (aref track i) 0))
                                    (a (funcall scale initial))
                                    (b (funcall scale (+ initial value))))
                               (when stacked (aset track i (+ initial value)))
                               (if horizontal
                                   (svg-rectangle svg (min a b) pos (abs (- a b)) mark-size :fill color)
                                 (svg-rectangle svg pos (min a b) mark-size (abs (- a b)) :fill color))))
               (let (points)
                 (cl-loop for value in (append (cdr series) '(nil)) for i from 0
                          do (if value
                                 (push (if (equal kind "RadarChart")
                                           (openui-render--chart-polar
                                            (- (* (/ i (float count)) 2 float-pi) (/ float-pi 2))
                                            (funcall scale value))
                                         (cons (+ 24 (* (+ i 0.5) group-size)) (funcall scale value)))
                                       points)
                               (when points
                                 (openui-render--chart-run svg kind (nreverse points) variant color scale)
                                 (setq points nil)))))))
    (if (equal kind "RadarChart")
        (cl-loop for label in labels for index from 0
                 for point = (openui-render--chart-polar
                              (- (* (/ index (float count)) 2 float-pi) (/ float-pi 2)) 85)
                 do (svg-text svg label :x (car point) :y (cdr point) :font-size 9
                              :text-anchor "middle"
                              :fill (or (face-foreground 'default nil t) "#606060")))
      (cl-loop for label in labels for i from 0 while (< i 12)
               do (svg-text svg (truncate-string-to-width label 13)
                            :x (if horizontal 2 (+ 24 (* i group-size)))
                            :y (if horizontal (+ 27 (* i group-size)) 165)
                            :font-size 9
                            :fill (or (face-foreground 'default nil t) "#606060"))))))

(defun openui-render--chart-svg (kind props data description)
  "Return the SVG DOM for chart KIND with PROPS, DATA, and DESCRIPTION."
  (let* ((height (gethash "height" props))
         (svg (svg-create 420 (if (and (numberp height) (< 0 height 1.0e+INF))
                                  (max 1 (round height)) 192)))
         (title (openui-render--chart-title kind)))
    (dom-set-attribute svg 'role "img")
    (dom-set-attribute svg 'viewBox "0 0 420 192")
    (dom-set-attribute svg 'aria-label description)
    (dom-append-child svg (dom-node 'title nil title))
    (dom-append-child svg (dom-node 'desc nil description))
    (cond ((member kind '("PieChart" "RadialChart" "SingleStackedBarChart"))
           (openui-render--chart-pie svg kind props (cdar data)))
          ((equal kind "ScatterChart") (openui-render--chart-scatter svg data))
          (t (openui-render--chart-cartesian svg kind data (append (gethash "labels" props) nil)
                                             (or (gethash "variant" props) "natural"))))
    (let ((foreground (or (face-foreground 'default nil t) "#606060")))
      (svg-text svg (or (gethash "xLabel" props) title) :x 24 :y 184 :font-size 11 :fill foreground)
      (when-let* ((label (gethash "yLabel" props)))
        (svg-text svg label :x 24 :y 12 :font-size 11 :fill foreground))
      (cl-loop for label in (if (member kind '("PieChart" "RadialChart" "SingleStackedBarChart"))
                                (append (gethash "labels" props) nil)
                              (mapcar #'car data))
               for index from 0 while (< index 6)
               do (svg-text svg (truncate-string-to-width label 11)
                            :x (+ 115 (* index 50)) :y 184 :font-size 9
                            :fill (openui-render--chart-color index))))
    svg))

(defun openui-render--chart ()
  "Render the current chart, with accessible text in both display modes."
  (let* ((element openui-render--element) (kind (openui-element-type element))
         (props (openui-render--chart-tabular (openui-render--props element)))
         (data (openui-render--chart-data kind props))
         (description (openui-render--chart-description kind props data))
         (start (point))
         (image (and openui-render--graphic
                     (let ((svg (openui-render--chart-svg kind props data description)))
                       (ignore-errors (svg-image svg :alt description))))))
    (if image
        (progn (insert (propertize description 'display image 'face 'openui-chart))
               (insert "\n"))
      (openui-render--chart-terminal kind props data))
    (add-text-properties start (point) (list 'help-echo description 'openui-description description))))

(provide 'openui-render-chart)
;;; openui-render-chart.el ends here
