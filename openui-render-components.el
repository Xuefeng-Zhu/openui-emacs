;;; openui-render-components.el --- Bundled OpenUI component layouts -*- lexical-binding: t; -*-

;;; Commentary:
;; Map the bundled LibrarySpec to headings, panels, prose, images, and
;; specialized chart, table, and input renderers.

;;; Code:

(require 'image)
(require 'openui-markdown)
(require 'openui-render-chart)
(require 'openui-render-table)
(require 'url)
(require 'url-http)

(declare-function openui-view-refresh "openui-render" ())
(declare-function openui-render--inline-text "openui-render" (element))

(defvar openui-render--image-cache nil)
(defvar openui-view--images nil)
(defvar openui-render--image-requests nil)
(defvar openui-render--box-width 30)

(defun openui-render--children (key)
  "Render the child slot KEY of the current component."
  (openui-render-child (openui-render--prop key)))

(defun openui-render--box-edge (top face)
  "Insert the TOP or bottom border of a box using FACE."
  (openui-render-line (concat (if top (openui-render--glyph "┌" "+")
                                (openui-render--glyph "└" "+"))
                              (make-string openui-render--box-width (string-to-char (openui-render--glyph "─" "-"))))
                      face))

(defun openui-render--box (draw &optional clear sunk)
  "Call DRAW in a box, unless CLEAR is non-nil.
Use a recessed border when SUNK is non-nil."
  (let ((face (if sunk 'openui-recessed 'openui-border)))
    (unless clear
      (openui-render--box-edge t face)
      (openui-render--save-text))
    (let ((openui-render--prefix
           (if clear openui-render--prefix
             (concat openui-render--prefix
                     (propertize (openui-render--glyph "│ " "| ") 'face face)))))
      (funcall draw)
      (openui-render--save-text))
    (unless clear (openui-render--box-edge nil face))))

(defun openui-render--flow (children row gap)
  "Draw CHILDREN in a ROW when their text fits inline, or in a column with GAP."
  (let* ((children (seq-remove (lambda (child) (memq child '(nil :null))) children))
         (inline (and row children
                      (seq-every-p
                       (lambda (child)
                         (and (openui-element-p child)
                              (member (openui-element-type child)
                                      '("Button" "IconButton" "Tag" "Icon" "Label"))))
                       children))))
    (let ((openui-render--inline inline))
      (cl-loop for child in (append children nil) for first = t then nil do
               (unless (or first inline) (insert gap))
               (openui-render-child child)))
    (when inline (insert "\n"))))

(defun openui-render--row-padding (index count spare justify)
  "Return added padding before INDEX of COUNT for SPARE cells and JUSTIFY."
  (pcase justify
    ("center" (if (zerop index) (/ spare 2) 0))
    ("end" (if (zerop index) spare 0))
    ("between" (if (and (> count 1) (> index 0)) (/ spare (1- count)) 0))
    ("around" (if (zerop index) (/ spare (* 2 count)) (/ spare count)))
    ("evenly" (/ spare (1+ count)))
    (_ 0)))

(defun openui-render--layout-width (child)
  "Measure CHILD in native text columns."
  (string-width (if (openui-element-p child) (openui-render--inline-text child)
                  (openui-render--one-line child))))

(defun openui-render--row-text (children gap justify wrap)
  "Lay out live CHILDREN with GAP, JUSTIFY, and optional WRAP."
  (let ((width (max 1 (- openui-render--width (string-width openui-render--prefix))))
        (used 0) row rows)
    (dolist (child children)
      (let ((size (openui-render--layout-width child)))
        (when (and wrap row (> (+ used gap size) width))
          (push (cons used (nreverse row)) rows)
          (setq row nil used 0))
        (cl-incf used (+ size (if row gap 0)))
        (push child row)))
    (when row (push (cons used (nreverse row)) rows))
    (dolist (row (nreverse rows))
      (let* ((items (cdr row))
             (count (length items))
             (spare (max 0 (- width (car row)))))
        (cl-loop for child in items for index from 0 do
                 (insert (make-string (+ (if (zerop index) 0 gap)
                                         (openui-render--row-padding index count spare justify))
                                      ?\s))
                 (let ((openui-render--inline 'cell)) (openui-render-child child)))
        (insert "\n")))))

(defun openui-render--column (children gap align)
  "Lay out CHILDREN vertically with GAP and horizontal ALIGN."
  (let ((width (- openui-render--width (string-width openui-render--prefix))))
    (cl-loop for child in children for first = t then nil do
             (unless first (insert gap))
             (if (member align '("center" "end"))
                 (let ((spare (max 0 (- width (openui-render--layout-width child)))))
                   (openui-render--indent child (make-string (if (equal align "center") (/ spare 2) spare) ?\s)))
               (openui-render-child child)))))

(defun openui-render--container ()
  "Draw a card or stack with the specified flow."
  (openui-render--box
   (lambda ()
     (let* ((children (append (seq-remove (lambda (child) (memq child '(nil :null)))
                                          (openui-render--prop "children")) nil))
            (row (equal (openui-render--prop "direction") "row"))
            (gap (openui-render--prop "gap"))
            (justify (openui-render--prop "justify"))
            (wrap (eq t (openui-render--prop "wrap"))))
       (if row
           (openui-render--row-text
            children (pcase gap ("none" 0) ((or "xs" "s") 1) ("xl" 3) ("2xl" 4) (_ 2))
            (if (and wrap (equal justify "between")
                     (equal (openui-element-type openui-render--element) "Stack"))
                "start" justify)
            wrap)
         (openui-render--column children
                                (pcase gap ("2xl" "\n\n") ((or "l" "xl") "\n") (_ ""))
                                (openui-render--prop "align")))))
   (or (equal (openui-element-type openui-render--element) "Stack")
       (equal (openui-render--prop "variant") "clear"))
   (equal (openui-render--prop "variant") "sunk")))

(defun openui-render--heading ()
  "Draw a heading and its subtitle."
  (openui-render-line (or (openui-render--prop "title") (openui-render--prop "heading"))
                      'openui-heading)
  (openui-render-line (or (openui-render--prop "subtitle") (openui-render--prop "description"))
                      'openui-muted))

(defun openui-render--text-content ()
  "Draw Markdown content with its text size and weight."
  (let ((start (point))
        (face (pcase (openui-render--prop "size")
                ("small" 'openui-small)
                ("small-heavy" '(bold openui-small))
                ("large" 'openui-large)
                ("large-heavy" '(bold openui-large)))))
    (openui-markdown-insert (openui-render--prop "text" ""))
    (dolist (entry (ensure-list face))
      (add-face-text-property start (point) entry t))))

(defun openui-render--markdown ()
  "Draw Markdown content in its chosen variant."
  (openui-render--box
   (lambda () (openui-markdown-insert (openui-render--prop "textMarkdown")))
   (not (member (openui-render--prop "variant") '("card" "sunk")))
   (equal (openui-render--prop "variant") "sunk")))

(defun openui-render--code ()
  "Draw a code block with its language."
  (openui-render--box
   (lambda ()
     (openui-render-line (openui-render--prop "language") 'openui-heading)
     (openui-markdown--code (openui-render--prop "codeString" "")
                           (openui-render--prop "language"))
     (openui-render--end-line))))

(defun openui-render--callout ()
  "Draw a callout with its tone and description."
  (when (openui-render--callout-visible-p (openui-render--prop "visible"))
    (let* ((variant (openui-render--prop "variant" "info"))
           (face (pcase variant
                   ("success" 'openui-success)
                   ("warning" 'openui-notice)
                   ((or "error" "danger") 'openui-error)
                   (_ 'openui-heading))))
      (openui-render--box
       (lambda ()
         (openui-render-line (string-join (delq nil (list (capitalize variant) (openui-render--prop "title")))
                                          " — ") face)
         (when-let* ((body (openui-render--prop "description")))
           (openui-markdown-insert body)))))))

(defun openui-render--callout-visible-p (binding)
  "Return whether a Callout with BINDING is visible."
  (or (not (openui-binding-p binding))
      (member (openui-runtime-read openui-render--runtime binding) '(t "true"))))

(defun openui-render--image-received (status view cache url section)
  "Save image bytes from URL in CACHE owned by VIEW, using retrieval STATUS.
Refresh SECTION if the image belongs to an embedded view."
  (let ((bytes (and (not (plist-get status :error))
                    (bound-and-true-p url-http-end-of-headers)
                    (buffer-substring-no-properties url-http-end-of-headers (point-max)))))
    (unwind-protect
        (when (buffer-live-p view)
          (with-current-buffer view
            (openui-view--call
             section
             (lambda ()
               (when (eq openui-view--images cache)
                 (puthash url (if bytes (or (ignore-errors (create-image bytes nil t)) :failed) :failed)
                          cache)
                 (openui-view-refresh))))))
      (kill-buffer (current-buffer)))))

(defun openui-render--request-image (view cache url section)
  "Start fetching URL into CACHE for VIEW and its optional SECTION."
  (unless (gethash url cache)
    (puthash url :pending cache)
    (condition-case nil
        (url-retrieve url #'openui-render--image-received (list view cache url section) t t)
      (error (puthash url :failed cache)))))

(defun openui-render--image-object (source)
  "Return the graphic for image SOURCE, queuing remote sources as needed."
  (when (and openui-render--graphic (stringp source) (not (string-empty-p source)))
    (cond
     ((string-match-p (rx string-start (or "https://" "http://")) source)
      (pcase (gethash source openui-render--image-cache)
        ('nil (cl-pushnew source openui-render--image-requests :test #'equal) nil)
        ((or :pending :failed) nil)
        (image image)))
     ((string-match (rx string-start "data:image/" (+ (not (in ";,"))) ";base64," (group (+ nonl))) source)
      (ignore-errors (create-image (base64-decode-string (match-string 1 source)) nil t)))
     (t (ignore-errors (create-image source))))))

(defun openui-render--insert-image (alt source &optional size)
  "Draw an image from SOURCE with ALT as its text description.
Constrain its display to SIZE pixels when provided."
  (when (or alt source)
    (let* ((alt (if (and (stringp alt) (not (string-empty-p alt))) (openui-render--one-line alt) "Image"))
           (description (format "[Image: %s]" alt))
           (image (openui-render--image-object source)))
      (when (and image (numberp size) (< 0 size 1.0e+INF))
        (setq image (cons 'image
                          (plist-put (plist-put (copy-sequence (cdr image)) :max-width size)
                                     :max-height size))))
      (insert (propertize description 'face 'openui-image 'help-echo alt
                          'openui-description alt 'display image))
      (openui-render--end-line))))

(defun openui-render--image ()
  "Draw the current image component."
  (openui-render--insert-image (openui-render--prop "alt") (openui-render--prop "src")))

(defun openui-render--gallery ()
  "Draw image thumbnails or the selected keyboard-navigable preview."
  (let* ((items (vconcat (openui-render--prop "images")))
         (count (length items))
         (selected (and (integerp openui-render--local) (< openui-render--local count)
                        openui-render--local)))
    (if selected
        (let ((item (aref items selected)))
          (when (> count 1)
            (openui-render-button "[Previous image]"
                                  (list #'openui-render--local-set openui-render--id (mod (1- selected) count)))
            (insert (format " %d/%d " (1+ selected) count))
            (openui-render-button "[Next image]"
                                  (list #'openui-render--local-set openui-render--id (mod (1+ selected) count)))
            (insert "  "))
          (openui-render-button "[Close preview]" (list #'openui-render--local-set openui-render--id nil))
          (insert "\n")
          (openui-render--insert-image (openui--get item "alt") (openui--get item "src"))
          (openui-render-line (openui--get item "details") 'openui-muted))
      (cl-loop for item across items for index from 0 do
               (if (openui-element-p item) (openui-render-child item)
                 (let ((alt (openui--get item "alt")))
                   (openui-render--insert-image alt (openui--get item "src") 112)
                   (openui-render-line (openui--get item "details") 'openui-muted)
                   (openui-render-button (format "[Preview %d]" (1+ index))
                                         (list #'openui-render--local-set openui-render--id index)
                                         (format "Preview %s" (or alt "image")))
                   (insert "\n")))))))

(defun openui-render--separator ()
  "Draw the horizontal or vertical separator."
  (let* ((vertical (equal (openui-render--prop "orientation") "vertical"))
         (decorative (eq (openui-render--prop "decorative" t) t))
         (rule (if vertical (openui-render--glyph "│" "|")
                 (make-string openui-render--box-width (string-to-char (openui-render--glyph "─" "-"))))))
    (openui-render-line
     (propertize rule 'help-echo (unless decorative (if vertical "Vertical separator" "Separator"))
                 'openui-decorative decorative)
     'openui-border)))

(defun openui-render--form ()
  "Draw form fields and actions in their own runtime scope."
  (let ((openui-render--form (openui-render--prop "name")))
    (openui-render--children "fields")
    (openui-render--children "buttons")))

(defun openui-render--form-control ()
  "Draw a field with its semantic label and hint."
  (let ((openui-render--label (openui-render--prop "label")))
    (openui-render--children "input"))
  (openui-render-line (openui-render--prop "hint") 'openui-muted))

(defun openui-render--button ()
  "Draw a component with a default runtime action."
  (let ((label (openui-render--button-caption openui-render--element))
        (face (delq nil (list (when (equal (openui-render--prop "type") "destructive") 'openui-error)
                             (openui-render--size-face (openui-render--prop "size"))
                             (pcase (openui-render--prop "variant")
                               ("primary" 'openui-primary-button)
                               ("tertiary" 'link)
                               (_ 'button))))))
    (openui-render--component-button label label face
                                      (equal (openui-render--prop "shape") "circle"))
    (openui-render--end-line)))

(defun openui-render--buttons ()
  "Draw a group of action buttons."
  (openui-render--flow (openui-render--prop "buttons")
                       (not (equal (openui-render--prop "direction") "column")) ""))

(defun openui-render--switch-group ()
  "Draw a switch group with its container variant."
  (let ((variant (openui-render--prop "variant")))
    (openui-render--box #'openui-render--input (not (member variant '("card" "sunk")))
                        (equal variant "sunk"))))

(defun openui-render--tabs ()
  "Draw tab triggers and the selected panel."
  (let* ((items (seq-filter #'openui-element-p (openui-render--prop "items")))
         (selected (or (seq-find (lambda (item)
                                  (equal openui-render--local (gethash "value" (openui-render--props item))))
                                items)
                       (seq-first items))))
    (when selected
      (puthash openui-render--id (gethash "value" (openui-render--props selected))
               openui-render--display-state)
      (seq-doseq (item items)
        (let* ((props (openui-render--props item))
               (label (gethash "trigger" props))
               (active (eq item selected)))
          (openui-render-button (format (if active "[* %s]" "[%s]") label)
                                (list #'openui-render--local-set openui-render--id (gethash "value" props))
                                (format "Show %s tab" label) (and active 'openui-selected))
          (insert " ")))
      (insert "\n")
      (openui-render--indent selected))))

(defun openui-render--accordion ()
  "Draw the items of an accordion."
  (openui-render--children "items"))

(defun openui-render--accordion-item ()
  "Draw one accordion trigger and its expanded content."
  (let* ((label (openui-render--prop "trigger"))
         (open (eq openui-render--local t)))
    (openui-render-button (format "[%s %s]" (if open "-" "+") label)
                          (list #'openui-render--local-set openui-render--id (if open :false t))
                          (format "%s %s" (if open "Collapse" "Expand") label)
                          (and open 'openui-selected))
    (insert "\n")
    (when open (openui-render--indent (openui-render--prop "content")))))

(defun openui-render--modal-close (id binding)
  "Close the modal at ID by clearing BINDING or marking it dismissed."
  (if (openui-binding-p binding)
      (openui-runtime-set openui-view--runtime (openui-binding-name binding) :false)
    (openui-render--local-set id :closed)))

(defun openui-render--modal-visible-p (open)
  "Return non-nil when OPEN activates the current modal."
  (and (not (eq openui-render--local :closed))
       (not (openui--pending-binding-p open))
       (member (openui-runtime-read openui-render--runtime open) '(t "true"))))

(defun openui-render--modal ()
  "Draw an open modal with a title, sized frame, and close control."
  (let ((open (openui-render--prop "open"))
        (openui-render--box-width (min (max 1 (- openui-render--width
                                               (string-width openui-render--prefix) 2))
                                      (pcase (openui-render--prop "size")
                                        ("sm" 24) ("lg" 64) (_ 42)))))
    (when (openui-render--modal-visible-p open)
      (openui-render--box
       (lambda ()
         (let ((title (openui-render--one-line (openui-render--prop "title"))))
           (openui-render--insert title 'openui-heading)
           (insert " ")
           (openui-render-button "[Close]" (list #'openui-render--modal-close openui-render--id open)
                                 (format "Close dialog %s" title)))
         (insert "\n")
         (openui-render-child (openui-render--prop "children")
                              (+ (string-width openui-render--prefix) openui-render--box-width)))))))

(defun openui-render--carousel ()
  "Draw the current slide with next and previous controls."
  (let* ((slides (vconcat (seq-filter #'vectorp (openui-render--prop "children"))))
         (count (length slides)))
    (when (> count 0)
      (let* ((keys (cl-loop for slide across slides for i from 0
                            collect (cons i (mapcar #'openui-element-identity
                                                    (seq-filter #'openui-element-p slide)))))
             ;; Keep a selected slide when earlier references resolve.
             (index (or (seq-position keys (cdr openui-render--local)
                                      (lambda (key ids) (seq-some (lambda (id) (member id ids)) (cdr key))))
                        (min (or (car openui-render--local) 0) (1- count)))))
        (puthash openui-render--id (nth index keys) openui-render--display-state)
        (when (> count 1)
          (openui-render-button "[Previous]" (list #'openui-render--local-set openui-render--id
                                                   (nth (mod (1- index) count) keys)) "Previous slide")
          (insert (format " %d/%d " (1+ index) count))
          (openui-render-button "[Next]" (list #'openui-render--local-set openui-render--id
                                               (nth (mod (1+ index) count) keys)) "Next slide")
          (insert "\n"))
        (if-let* ((variant (openui-render--prop "variant")))
            (openui-render--box (lambda () (openui-render--indent (aref slides index)))
                                nil (equal variant "sunk"))
          (openui-render--indent (aref slides index)))))))

(defun openui-render--steps ()
  "Draw the numbered stages of a procedure."
  (cl-loop for item across (vconcat (openui-render--prop "items"))
           for index from 1 do
           (openui-render--insert (format "%d.\n" index) 'openui-muted)
           (openui-render--indent item)))

(defun openui-render--step ()
  "Draw the title and content of a step."
  (openui-render-line (openui-render--prop "title") 'openui-heading)
  (openui-render--indent (openui-render--prop "details")))

(defun openui-render--tag ()
  "Draw a tag with an optional icon."
  (openui-render-line (openui-render--tag-caption openui-render--element)
                      (openui-render--tag-face openui-render--element)))

(defun openui-render--tag-block ()
  "Draw the tag labels in the current group."
  (when-let* ((tags (seq-filter #'stringp (openui-render--prop "tags"))))
    (openui-render-line (mapconcat (lambda (tag) (format "[%s]" tag)) tags " ")
                        (delq nil (list 'openui-selected
                                        (openui-render--size-face (openui-render--prop "size")))))))

(defun openui-render--list-item (&optional index compact)
  "Draw a list item with optional numeric INDEX and COMPACT sizing."
  (let ((image (openui-render--prop "image"))
        (title (openui-render--prop "title"))
        (subtitle (openui-render--prop "subtitle"))
        (action (openui-render--prop "action"))
        (size (and compact 'openui-small)))
    (cond (index (openui-render--insert (format "%d. " index) 'openui-muted))
          (image (let ((openui-render--inline t))
                   (openui-render--insert-image (openui--get image "alt") (openui--get image "src")
                                                (if compact 20 32))))
          (t (openui-render--insert (openui-render--glyph "• " "- ") 'openui-muted)))
    (openui-render-line title (delq nil (list 'openui-heading size)))
    (openui-render-line subtitle (delq nil (list 'openui-muted size)))
    (when action
      (openui-render--component-button (openui-render--prop "actionLabel" title))
      (openui-render--end-line))))

(defun openui-render--list-block ()
  "Draw a numbered or image list at the requested size."
  (let ((numbered (equal (openui-render--prop "variant" "number") "number"))
        (compact (equal (openui-render--prop "size") "small")))
    (cl-loop for item across (vconcat (openui-render--prop "items")) for index from 1
             when (openui-element-p item) do
             (let ((openui-render--element item) (openui-render--id (openui-element-identity item)))
               (openui-render--list-item (and numbered index) compact)))))

(defun openui-render--variant-text ()
  "Draw value and subtext using their sizes and variants."
  (let* ((size (openui-render--size-face (openui-render--prop "size")))
         (subtext (openui-render--prop "subtext"))
         (tone (pcase (openui-render--prop "subtextVariant")
                 ("number" 'openui-code)
                 ("metric" (cond ((and subtext (string-prefix-p "+" subtext)) 'openui-success)
                                  ((and subtext (string-prefix-p "-" subtext)) 'openui-error))))))
    (openui-render-line (openui-render--prop "value")
                        (delq nil (list (when (equal (openui-element-type openui-render--element) "BoldText")
                                          'bold)
                                        (when (equal (openui-render--prop "variant") "number") 'openui-code)
                                        size)))
    (openui-render-line subtext (delq nil (list (or tone 'openui-muted) size)))))

(defconst openui-render--icon-glyphs
  '(("check" . "✓") ("circle-check" . "✓") ("x" . "×") ("plus" . "+")
    ("minus" . "−") ("arrow-right" . "→") ("arrow-left" . "←")
    ("arrow-up" . "↑") ("arrow-down" . "↓") ("chevron-right" . "›")
    ("chevron-left" . "‹") ("star" . "★") ("heart" . "♥") ("info" . "ⓘ")
    ("triangle-alert" . "⚠") ("circle" . "○") ("circle-dot" . "⊙")
    ("mail" . "✉") ("clock" . "◷") ("house" . "⌂") ("lock" . "🔒")
    ("shield" . "♢") ("users" . "♟") ("user" . "♟") ("search" . "⌕")
    ("settings" . "⚙") ("chart-line" . "↗") ("dollar-sign" . "$")
    ("plane" . "✈") ("sun" . "☀") ("cloud" . "☁") ("music" . "♫")
    ("bell" . "♬") ("file" . "▤") ("code" . "⌘") ("map-pin" . "⚲")
    ("camera" . "▣") ("shopping-cart" . "🛒") ("leaf" . "♧"))
  "Native glyph equivalents for common named icons.")

(defconst openui-render--icon-fallbacks
  '(("account" . "user") ("arrows" . "arrow-right") ("charts" . "chart-line")
    ("development" . "code") ("files" . "file") ("finance" . "dollar-sign")
    ("home" . "house") ("mail" . "mail") ("multimedia" . "music")
    ("navigation" . "map-pin") ("notifications" . "bell") ("people" . "users")
    ("photography" . "camera") ("seasons" . "sun") ("security" . "shield")
    ("shapes" . "circle") ("shopping" . "shopping-cart") ("sustainability" . "leaf")
    ("time" . "clock") ("tools" . "settings") ("travel" . "plane") ("weather" . "cloud"))
  "Topical glyphs to use for names missing a native equivalent.")

(defun openui-render--icon-text (props)
  "Return an icon glyph and textual alternative for PROPS."
  (let* ((name (gethash "name" props))
         (category (gethash "category" props))
         (fallback (cdr (assoc-string (string-trim (or category "")) openui-render--icon-fallbacks t)))
         (glyph (or (cdr (assoc-string name openui-render--icon-glyphs t))
                    (cdr (assoc fallback openui-render--icon-glyphs))
                    "⊙"))
         (label (if category (format "%s icon: %s" category name) name)))
    (unless (string-empty-p name)
      ;; Keep the descriptive text in the buffer for copying and speech.
      (let ((text (format "[%s]" name))
            (display (openui-render--glyph glyph "")))
        (propertize text 'display (unless (string-empty-p display) display)
                    'help-echo label 'openui-description label)))))

(defun openui-render--icon ()
  "Draw the icon and preserve its name for assistive technologies."
  (openui-render-line (openui-render--icon-text (openui-render--props openui-render--element))
                      'openui-muted))

(defun openui-render--media-text ()
  "Draw a titled icon or image with its subtitle."
  (let ((openui-render--inline (equal (openui-render--prop "layout") "horizontal"))
        (icon (openui-render--props (openui-render--prop "icon"))))
    (when icon
      (openui-render-line
       (openui-render--icon-text icon)
       (delq nil (list (pcase (openui-render--prop "iconVariant")
                         ("success" 'openui-success) ("warning" 'openui-notice)
                         ("danger" 'openui-error) ("info" 'openui-heading)
                         ((or "filled" "inverted") 'openui-selected) (_ 'openui-muted))
                       (openui-render--size-face (openui-render--prop "iconSize"))))))
    (openui-render--insert-image (openui-render--prop "alt") (openui-render--prop "src")
                                 (openui-render--prop "imageSize")))
  (openui-render-line (openui-render--prop "title")
                      (if (eq (openui-render--prop "bold") t) 'bold 'openui-heading))
  (openui-render-line (openui-render--prop "subtitle") 'openui-muted))

(defun openui-render--metric ()
  "Draw a metric with its trend and optional previous value."
  (let* ((trend (openui-render--prop "trend"))
         (direction (openui--get trend "direction"))
         (change (openui--get trend "value"))
        (previous (openui-render--prop "previousValue")))
    (openui-render--insert (openui-render--text (openui-render--prop "value")) 'openui-heading)
    (when previous
      (insert " ")
      (openui-render--insert (openui-render--text previous) '(:strike-through t)))
    (when (numberp change)
      (insert " ")
      (openui-render--insert
       (concat (pcase direction ("up" (openui-render--glyph "↑" "^"))
                      ("down" (openui-render--glyph "↓" "v")) (_ ""))
               " " (openui-render--text change) "%")
       (pcase direction ("up" 'openui-success) ("down" 'openui-error))))
    (insert "\n")
    (openui-render-line (openui-render--prop "subtext") 'openui-muted)))

(defun openui-render--card-gap (value)
  "Convert the card gap VALUE to a character-cell count."
  (let ((number (cond ((numberp value) value)
                      ((stringp value) (openui--parse-float value)))))
    (if (and number (< 0 number 1.0e+INF))
        (min 40 (ceiling (/ number (if (and (stringp value) (string-suffix-p "rem" value))
                                       0.5 8.0))))
      (if (or (equal value 0) (equal value "0")) 0 2))))

(defun openui-render--card-block ()
  "Draw a responsive card grid or a keyboard-driven carousel."
  (let* ((items (seq-filter #'openui-element-p (openui-render--prop "items")))
         (gap (openui-render--card-gap (openui-render--prop "gap")))
         (count (length items))
         (action (openui-render--prop "action")))
    (when (> count 0)
      (if (equal (openui-render--prop "layout") "carousel")
          (let* ((keys (mapcar #'openui-element-identity items))
                 (index (or (seq-position keys openui-render--local #'equal) 0)))
            (when (> count 1)
              (openui-render-button "[Previous]"
                                    (list #'openui-render--local-set openui-render--id
                                          (nth (mod (1- index) count) keys)) "Previous card")
              (insert (format "%s%d/%d%s" (make-string gap ?\s) (1+ index) count (make-string gap ?\s)))
              (openui-render-button "[Next]"
                                    (list #'openui-render--local-set openui-render--id
                                          (nth (mod (1+ index) count) keys)) "Next card")
              (insert "\n"))
            (openui-render-child (elt items index)))
        (let* ((width (- openui-render--width (string-width openui-render--prefix)))
               (columns (cond ((equal (openui-element-type openui-render--element) "SnippetCardBlock") 2)
                              (t 3)))
               (columns (if (eq (openui-render--prop "responsive") :false) columns
                          (min columns (max 1 (/ (+ width gap) (+ 28 gap)))))))
          (cl-loop for item across (vconcat items) for i from 0 do
                   (if (= columns 1)
                       (progn
                         (when (and (> i 0) (> gap 0)) (insert "\n"))
                         (openui-render-child item))
                     (unless (zerop (mod i columns)) (insert (make-string gap ?\s)))
                     (let ((openui-render--inline 'cell)) (openui-render-child item))
                     (when (or (= (mod i columns) (1- columns)) (= i (1- count)))
                       (insert "\n")))))))
    (when action
      (openui-render--component-button "Open" "Open card group action")
      (openui-render--end-line))))

(defun openui-render--card-item ()
  "Draw one snippet, overview, context, composite, or visual card."
  (let ((context (equal (openui-element-type openui-render--element) "ContextCardItem"))
        (compact (eq openui-render--inline 'cell)))
    (openui-render--box
     (lambda ()
       (when compact
         (openui-render--insert "[" (if (equal (openui-render--prop "bgColor") "gray")
                                        'openui-recessed 'openui-border)))
       (openui-render--insert-image (openui-render--prop "bgImageAlt") (openui-render--prop "bgImageSrc"))
       (dolist (key '("title" "lhs" "rhs" "top" "bottom" "header" "body" "tag"))
         (when-let* ((value (openui-render--prop key)))
           (when compact (insert " "))
           (if (and context (equal key "body") (stringp value))
               (openui-markdown-insert value)
             (openui-render-child value))))
       (when-let* ((footer (openui-render--prop "footer")))
         (dolist (key '("price" "button"))
           (when-let* ((value (gethash key footer)))
             (when compact (insert " "))
             (openui-render-child value))))
       (when compact (openui-render--insert "]" 'openui-border)))
     compact (equal (openui-render--prop "bgColor") "gray"))))

(defun openui-render--option ()
  "Draw a choice item used as a standalone component."
  (openui-render-line (or (openui-render--prop "label") (openui-render--prop "title")
                          (openui-render--prop "name") (openui-render--prop "value")) 'openui-heading)
  (openui-render-line (or (openui-render--prop "description") (openui-render--prop "subtitle"))
                      'openui-muted)
  (openui-render--children "topContent"))

(defun openui-render--series ()
  "Draw a standalone series, slice, point, or column."
  (let ((title (or (openui-render--prop "category") (openui-render--prop "name")
                   (openui-render--prop "label"))))
    (openui-render-line title 'openui-heading)
    (pcase (openui-element-type openui-render--element)
      ("Point" (openui-render-line
                (format "(%s, %s%s)" (openui-render--prop "x") (openui-render--prop "y")
                        (if-let* ((z (openui-render--prop "z"))) (format ", %s" z) ""))))
      (_ (dolist (key '("values" "value" "points" "data")) (openui-render--children key))))))

(defconst openui-render--builtin-groups
  '((openui-render--container "Card" "Stack")
    (openui-render--heading "CardHeader" "InlineHeader")
    (openui-render--text-content "TextContent")
    (openui-render--markdown "MarkDownRenderer")
    (openui-render--callout "Callout" "TextCallout")
    (openui-render--image "Image" "ImageBlock")
    (openui-render--gallery "ImageGallery")
    (openui-render--code "CodeBlock")
    (openui-render--table "Table")
    (openui-render--editable-table "EditableTable")
    (openui-render--form "Form")
    (openui-render--form-control "FormControl")
    ((lambda () (openui-render-line (openui-render--prop "text") 'openui-heading)) "Label")
    (openui-render--input "Input" "TextArea" "Select" "DatePicker" "Slider" "CheckBoxGroup"
                          "RadioGroup" "Chips" "OptionCards")
    (openui-render--switch-group "SwitchGroup")
    (openui-render--option "SelectItem" "CheckBoxItem" "RadioItem" "SwitchItem" "ChipItem" "OptionCard")
    (openui-render--button "Button" "IconButton" "FollowUpItem")
    (openui-render--buttons "Buttons")
    (openui-render--tabs "Tabs")
    ((lambda () (openui-render--children "content")) "TabItem")
    (openui-render--accordion "Accordion")
    (openui-render--accordion-item "AccordionItem")
    (openui-render--steps "Steps")
    (openui-render--step "StepsItem")
    (openui-render--carousel "Carousel")
    (openui-render--separator "Separator")
    (openui-render--tag-block "TagBlock")
    (openui-render--tag "Tag")
    (openui-render--icon "Icon")
    (openui-render--entities "EntityList")
    (openui-render--list-block "ListBlock")
    ((lambda () (openui-render--children "items")) "FollowUpBlock")
    (openui-render--list-item "ListItem")
    (openui-render--variant-text "Text" "BoldText")
    (openui-render--media-text "IconText" "ImageText" "ImageTextLarge")
    (openui-render--metric "MetricIndicatorInline" "MetricIndicatorWithStrikethrough")
    (openui-render--card-block "SnippetCardBlock" "OverviewCardBlock" "ContextCardBlock"
                               "CompositeCardBlock" "VisualCardBlock")
    (openui-render--card-item "SnippetCardItem" "OverviewCardItem" "ContextCardItem"
                              "CompositeCardItem" "VisualCardItem")
    (openui-render--modal "Modal")
    (openui-render--series "Series" "ScatterSeries" "Slice" "Point" "Col"))
  "Layout functions and the bundled components they implement.")

(defconst openui-render--builtins
  (let ((table (openui-object)))
    (dolist (entry openui-render--builtin-groups)
      (dolist (type (cdr entry)) (puthash type (car entry) table)))
    (dolist (type openui-render--chart-types) (puthash type #'openui-render--chart table))
    table)
  "Native renderer for each bundled component.")

(provide 'openui-render-components)
;;; openui-render-components.el ends here
