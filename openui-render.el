;;; openui-render.el --- Native OpenUI view buffers -*- lexical-binding: t; -*-

;;; Commentary:
;; Subscribe an Emacs buffer to an OpenUI runtime.  Reconcile component
;; occurrences against the preceding frame and preserve live controls.

;;; Code:

(require 'openui-render-components)

(defcustom openui-to-assistant-functions nil
  "Functions called with the OpenUI event for an assistant action.
The event includes the human-friendly message, parameters, and form state.
Functions run in the OpenUI view buffer."
  :type 'hook
  :group 'openui)

(cl-defstruct openui-view--plan
  "Presentation of a complete frame, including occurrence boundaries."
  parts regions cache display-state image-requests dismissals modal width)

(cl-defstruct openui-view--fragment
  "A live fragment with its planned contents, bounds, and optional widget."
  part start end widget index)

(cl-defstruct openui-view--section
  "A rendered runtime embedded in a region of a host buffer."
  buffer start runtime display-state regions fragments plan diagnostics show-diagnostics images)

(defvar openui-render--custom (make-hash-table :test #'eq :weakness 'key)
  "Render functions indexed by library and component name.")

(defvar openui-view--event-bridges (make-hash-table :test #'eq)
  "Runtime to event subscription and live views.")

(defvar-local openui-view--runtime nil)
(defvar-local openui-view--unsubscribe nil)
(defvar-local openui-view--display-state nil)
(defvar-local openui-view--regions nil)
(defvar-local openui-view--fragments nil)
(defvar-local openui-view--plan nil)
(defvar-local openui-view--diagnostics nil)
(defvar-local openui-view--show-diagnostics nil)
(defvar-local openui-view--streaming nil)
(defvar-local openui-view--label nil)
(defvar-local openui-view--images nil)

(defvar openui-render--old-cache)
(defvar openui-render--new-cache)
(defvar openui-render--parts)
(defvar openui-render--regions)
(defvar openui-render--count)
(defvar openui-render--dismissals)
(defvar openui-render--modal)

(defvar-local openui-view--active-modal-section nil)
(defvar-local openui-view--modal-return nil)

(defun openui-render--check-component-schema (name props)
  "Check component NAME for a valid positional argument schema PROPS."
  (let ((properties (openui--get props "properties"))
        (required (openui--get props "required" [])))
    (unless (and (equal (openui--get props "type" "object") "object")
                 (hash-table-p properties))
      (error "OpenUI component %s requires an object schema with properties" name))
    (maphash
     (lambda (key rule)
       (unless (and (stringp key) (or (hash-table-p rule) (memq rule '(t :false))))
         (error "Invalid property schema for %s.%s" name key)))
     properties)
    (unless (and (vectorp required)
                 (= (length required) (length (seq-uniq required)))
                 (seq-every-p (lambda (key) (gethash key properties)) required))
      (error "Invalid required list for %s (expected a vector of unique declared properties)" name))))

;;;###autoload
(defun openui-define-component (name props renderer &optional library interaction)
  "Register component NAME in LIBRARY with PROPS and RENDERER.
PROPS is an object schema with ordered \"properties\" and optional
\"required\" entries.  RENDERER is called with the evaluated props in a
scratch buffer.  It may insert text or use the OpenUI rendering primitives.
LIBRARY defaults to the bundled library.  INTERACTION can be the symbol
`field' to collect and validate a named field, `button' for a default
action, or `submit' to also validate primary submissions.  Return NAME.
Signal an error if NAME is already registered in LIBRARY."
  (let* ((library (or library (openui-library-default)))
         (components (openui-library-components library))
         (case-fold-search nil))
    (unless (and (stringp name) (string-match-p (rx string-start (in "A-Z") (* (in "A-Za-z0-9_")) string-end) name)
                 (not (member name (append '("Action" "Query" "Mutation") openui--builtins openui--actions)))
                 (not (gethash name (openui-library-functions library)))
                 (not (gethash name (openui-library-actions library)))
                 (not (gethash name components))
                 (not (gethash name (openui-library-definitions library))))
      (error "Invalid or duplicate OpenUI component %s" name))
    (openui-render--check-component-schema name props)
    (unless (functionp renderer)
      (error "OpenUI component %s requires a renderer function" name))
    (unless (memq interaction '(nil field button submit))
      (error "Invalid OpenUI interaction role %s" interaction))
    (let* ((signature (openui--signature props nil))
           (spec (copy-hash-table (openui-library-spec library)))
           (schema (copy-hash-table (gethash "schema" spec)))
           (entries (copy-hash-table (or (gethash "properties" schema) (openui-object))))
           (definitions (copy-hash-table (openui-library-definitions library)))
           (custom (or (gethash library openui-render--custom) (openui-object))))
      (setf (openui-signature-interaction signature) interaction)
      (puthash name signature components)
      (puthash name props definitions)
      (puthash name (openui-object "$ref" (concat "#/$defs/" name)) entries)
      (puthash "properties" entries schema)
      (puthash "$defs" definitions schema)
      (puthash "schema" schema spec)
      (setf (openui-library-definitions library) definitions (openui-library-spec library) spec)
      (puthash name renderer custom)
      (puthash library custom openui-render--custom))
    name))

(defun openui-render--push-part (part)
  "Append PART to the pending frame."
  (push part openui-render--parts)
  (cl-incf openui-render--count))

(defun openui-render--binding-values (props)
  "Read the current values of direct bindings in PROPS."
  (cl-loop for value being the hash-values of props
           when (openui-binding-p value)
           collect (openui-runtime-read openui-render--runtime value)))

(defun openui-render--image-state (type props)
  "Return cached graphic state for image props in component TYPE and PROPS."
  (append
   (mapcar (lambda (key) (gethash (gethash key props) openui-render--image-cache)) '("src" "bgImageSrc"))
   (when (equal type "ImageGallery")
     (mapcar (lambda (item) (gethash (openui--get item "src") openui-render--image-cache))
             (gethash "images" props)))
   (when (equal type "ListBlock")
     (mapcar (lambda (item)
               (gethash (openui--get (openui--get (openui-render--props item) "image") "src")
                        openui-render--image-cache))
             (gethash "items" props)))
   (when (equal type "ListItem")
     (list (gethash (openui--get (gethash "image" props) "src") openui-render--image-cache)))))

(defun openui-render--template (element)
  "Return render slots for ELEMENT, reusing the preceding frame's template."
  (let* ((openui-render--element element)
         (type (openui-element-type element))
         (props (openui-render--props element))
         (openui-render--id (openui-element-identity element))
         (openui-render--local (gethash openui-render--id openui-render--display-state))
         (library (openui-runtime-library openui-render--runtime))
         (custom (openui--get (gethash library openui-render--custom) type))
         (render (or custom (gethash type openui-render--builtins)))
         (field (openui-element-field element))
         (stamp (list render props openui-render--local openui-render--prefix openui-render--form
                      openui-render--inline openui-render--graphic openui-ascii openui-render--label
                      (when (memq render '(openui-render--container openui-render--card-block openui-render--modal)) openui-render--width)
                      (openui-render--binding-values props)
                      (when (and openui-render--graphic
                                 (memq render '(openui-render--image openui-render--card-item
                                                 openui-render--media-text openui-render--gallery
                                                 openui-render--list-item openui-render--list-block)))
                        (openui-render--image-state type props))
                      (when (eq render 'openui-render--editable-table)
                        (gethash (cons 'editable-draft openui-render--id) openui-render--display-state))
                      (when field (list (openui--field-pending-p field)
                                        (openui-render--read-field)
                                        (openui-render--field-error openui-render--runtime field
                                                                    openui-render--form)))
                      (when (or custom (memq render '(openui-render--button openui-render--list-item openui-render--list-block openui-render--input
                                                       openui-render--table openui-render--container openui-render--card-block)))
                        (openui-program-final (openui-frame-program openui-render--frame)))))
         (previous (gethash openui-render--id openui-render--old-cache))
         (entry (if (and previous (not (memq render '(openui-render--table openui-render--container)))
                         (eq render (caar previous))
                         (openui-json-equal stamp (car previous)))
                    previous
                  (let ((openui-render--slots nil)
                        (openui-render--text-index 0))
                    (with-temp-buffer
                      (if render
                          (if custom (funcall render props) (funcall render))
                        (openui-render-line (format "No renderer for %s" type) 'openui-error))
                      (openui-render--save-text))
                    (cons stamp (nreverse openui-render--slots))))))
    (puthash openui-render--id entry openui-render--new-cache)
    (cdr entry)))

(defun openui-render--flatten (element)
  "Add ELEMENT and its visible descendants to the frame plan."
  (when (equal (openui-element-type element) "Callout")
    (let ((binding (gethash "visible" (openui-element-props element))))
      (when (and (openui-binding-p binding) (not (openui--pending-binding-p binding))
                 (openui-render--callout-visible-p binding))
        (cl-pushnew (openui-binding-name binding) openui-render--dismissals :test #'equal))))
  (when (equal (openui-element-type element) "Modal")
    (let* ((id (openui-element-identity element))
           (openui-render--local (gethash id openui-render--display-state))
           (open (gethash "open" (openui-element-props element))))
      (when (openui-render--modal-visible-p open)
        (setq openui-render--modal (cons id open)))))
  (let ((start openui-render--count))
    (dolist (slot (openui-render--template element))
      (if (openui-render--part-p slot) (openui-render--push-part slot)
        (let ((openui-render--form (nth 1 slot))
              (openui-render--prefix (nth 2 slot))
              (openui-render--inline (nth 3 slot))
              (openui-render--label (nth 4 slot))
              (openui-render--width (or (nth 5 slot) openui-render--width)))
          (openui-render--flatten (car slot)))))
    (when (< start openui-render--count)
      (push (list (openui-element-identity element) start (1- openui-render--count))
            openui-render--regions))))

(defun openui-render--inline-text (element)
  "Render ELEMENT as one line of attributed text."
  (let ((openui-render--parts nil)
        (openui-render--regions nil)
        (openui-render--count 0)
        (openui-render--modal nil)
        (openui-render--prefix "")
        (openui-render--inline 'cell))
    (openui-render--flatten element)
    (let ((text (mapconcat
                 (lambda (part)
                   (pcase (openui-render--part-kind part)
                     ('text (openui-render--part-value part))
                     ('field (let ((props (openui-render--part-value part)))
                               (if (plist-get props :secret) "[Password]"
                                 (format "[%s]" (plist-get props :value)))))))
                 (nreverse openui-render--parts) "")))
      (remove-list-of-text-properties
       0 (length text) '(line-prefix wrap-prefix openui-component read-only rear-nonsticky) text)
      (string-trim (openui-render--one-line text)))))

(defun openui-render--tool-retry (name)
  "Retry tool statement NAME in the current OpenUI runtime."
  (openui-runtime-retry openui-view--runtime name))

(defun openui-render--tool-status ()
  "Plan status and retry controls for active tool statements."
  (dolist (name (openui-program-order (openui-frame-program openui-render--frame)))
    (let* ((tool (gethash name (openui-frame-tools openui-render--frame)))
           (status (openui--get tool "status"))
           (error (or (openui--get tool "error")
                      (openui--get (car (append (openui--get tool "__openui_errors") nil)) "message"))))
      (when (member status '("loading" "error"))
        (let ((openui-render--id (cons 'tool name)) (openui-render--text-index 0)
              (openui-render--slots nil))
          (with-temp-buffer
            (if (equal status "loading")
                (openui-render-line (format "%s — Loading…" name) 'openui-muted)
              (openui-render--insert (format "%s — %s " name (or error "Tool failed")) 'openui-error)
              (openui-render-button "[Retry]" (list #'openui-render--tool-retry name)
                                    (format "Retry %s" name))
              (insert "\n"))
            (openui-render--save-text))
          (mapc #'openui-render--push-part (nreverse openui-render--slots)))))))

(defun openui-render--stage (frame)
  "Plan FRAME before changing any part of the live buffer."
  (let ((openui-render--frame frame)
        (openui-render--runtime openui-view--runtime)
        (openui-render--graphic (display-graphic-p))
        (openui-render--width (window-body-width (get-buffer-window (current-buffer))))
        (openui-render--display-state (copy-hash-table openui-view--display-state))
        (openui-render--image-cache openui-view--images)
        (openui-render--image-requests nil) (openui-render--dismissals nil) (openui-render--modal nil)
        (openui-render--old-cache (and openui-view--plan (openui-view--plan-cache openui-view--plan)))
        (openui-render--new-cache (openui-object))
        (openui-render--parts nil) (openui-render--regions nil) (openui-render--count 0)
        (openui-render--modal nil)
        (openui-render--prefix "") (openui-render--form nil) (openui-render--label nil)
        (openui-render--inline nil))
    (unless openui-render--old-cache
      (setq openui-render--old-cache (openui-object)))
    (when-let* ((root (openui-frame-root frame)))
      (openui-render--flatten root))
    (openui-render--tool-status)
    (make-openui-view--plan :parts (nreverse openui-render--parts)
                            :regions openui-render--regions :cache openui-render--new-cache
                            :display-state openui-render--display-state
                            :image-requests openui-render--image-requests
                            :dismissals openui-render--dismissals :modal openui-render--modal
                            :width openui-render--width)))

(defun openui-view--diagnostic-text (diagnostic)
  "Format DIAGNOSTIC for an OpenUI view."
  (let ((statement (gethash "statementId" diagnostic))
        (path (gethash "path" diagnostic)))
    (format "%s%s%s — %s" (gethash "code" diagnostic)
            (if statement (concat " in " statement) "") (or path "")
            (gethash "message" diagnostic))))

(defun openui-view--diagnostic-parts ()
  "Plan the visible diagnostics footer."
  (when openui-view--show-diagnostics
    (let ((openui-render--id 'diagnostics) (openui-render--slots nil)
          (openui-render--text-index 0) (openui-render--prefix ""))
      (let ((errors openui-view--diagnostics))
        (with-temp-buffer
          (insert "\n")
          (openui-render-line "Diagnostics" 'openui-heading)
          (unless errors (openui-render-line "No diagnostics" 'openui-muted))
          (dolist (diagnostic errors)
            (openui-render-line (openui-view--diagnostic-text diagnostic) 'openui-error))
          (openui-render--save-text)))
      (nreverse openui-render--slots))))

(defun openui-view--same-part-p (fragment part)
  "Return non-nil when FRAGMENT can be retained for planned PART."
  (let* ((old (openui-view--fragment-part fragment))
         (previous (openui-render--part-value old))
         (next (openui-render--part-value part)))
    (and (eq (openui-render--part-kind old) (openui-render--part-kind part))
         (if-let* ((widget (openui-view--fragment-widget fragment)))
             (and (or (equal (plist-get previous :value) (plist-get next :value))
                      (equal (openui-render--widget-text widget) (plist-get next :value))
                      (memq widget openui-view--pending-fields))
                  (equal (cddr previous) (cddr next)))
           (equal-including-properties previous next)))))

(defun openui-view--anchor (position)
  "Record POSITION relative to its live fragment and a fallback marker."
  (let ((fragment (seq-find (lambda (fragment)
                              (<= (openui-view--fragment-start fragment)
                                  position (1- (openui-view--fragment-end fragment))))
                            openui-view--fragments)))
    (list (and fragment (openui-render--part-key (openui-view--fragment-part fragment)))
          (and fragment (- position (openui-view--fragment-start fragment)))
          (copy-marker position))))

(defun openui-view--position (anchor fragments)
  "Resolve ANCHOR relative to surviving FRAGMENTS."
  (let* ((marker (nth 2 anchor))
         (fragment (gethash (car anchor) fragments))
         (position (if fragment
                       (min (+ (openui-view--fragment-start fragment) (nth 1 anchor))
                            (openui-view--fragment-end fragment))
                     (marker-position marker))))
    (set-marker marker nil)
    position))

(defun openui-view--delete-fragment (fragment)
  "Remove FRAGMENT and its widget, if present."
  (when-let* ((widget (openui-view--fragment-widget fragment)))
    (widget-delete widget)
    (setq openui-view--pending-fields (delq widget openui-view--pending-fields)))
  (let ((start (openui-view--fragment-start fragment))
        (end (openui-view--fragment-end fragment)))
    (delete-region start end)
    (set-marker start nil)
    (set-marker end nil)))

(defun openui-view--insert-fragment (part)
  "Insert the planned PART at point and return its live fragment."
  (let ((start (point)) widget)
    (pcase (openui-render--part-kind part)
      ('text (insert (openui-render--part-value part)))
      ('field (setq widget (openui-render--mount-field (openui-render--part-value part)))))
    (make-openui-view--fragment :part part :start (copy-marker start t)
                                :end (copy-marker (point)) :widget widget)))

(defun openui-view--update-regions (regions)
  "Update occurrence overlays for planned REGIONS."
  (let ((previous openui-view--regions)
        (next (openui-object)))
    (dolist (entry regions)
      (pcase-let* ((`(,id ,first ,last) entry)
                   (start (openui-view--fragment-start (aref openui-view--fragments first)))
                   (end (openui-view--fragment-end (aref openui-view--fragments last)))
                   (overlay (or (gethash id previous) (make-overlay start end nil t nil))))
        (unless (and (equal (overlay-start overlay) (marker-position start))
                     (equal (overlay-end overlay) (marker-position end)))
          (move-overlay overlay start end))
        (overlay-put overlay 'openui-component id)
        (puthash id overlay next)))
    (maphash (lambda (id overlay) (unless (gethash id next) (delete-overlay overlay))) previous)
    (setq openui-view--regions next)))

(defun openui-view--apply-plan (&optional focus)
  "Reconcile the staged plan and diagnostics, restoring FOCUS when given."
  (let* ((parts (append (and openui-view--plan (openui-view--plan-parts openui-view--plan))
                        (openui-view--diagnostic-parts)))
         (old (openui-object)) (retained (openui-object)) (live (openui-object))
         (index -1) mounted result
         (point-anchor (openui-view--anchor (point)))
         (windows (cl-loop for window in (get-buffer-window-list (current-buffer) nil t)
                           collect (list window (openui-view--anchor (window-start window))
                                         (unless (eq window (selected-window))
                                           (openui-view--anchor (window-point window)))))))
    (seq-doseq (fragment openui-view--fragments)
      (puthash (openui-render--part-key (openui-view--fragment-part fragment)) fragment old))
    ;; Keep fragments whose relative order is still valid.  The common
    ;; streaming cases, insertion and deletion, preserve every other fragment.
    (dolist (part parts)
      (let* ((key (openui-render--part-key part))
             (candidate (gethash key old)))
        (when (and candidate (> (openui-view--fragment-index candidate) index)
                   (openui-view--same-part-p candidate part))
          (setq index (openui-view--fragment-index candidate))
          (puthash key candidate retained))))
    (let ((inhibit-read-only t) (inhibit-modification-hooks t) (buffer-undo-list t))
      (seq-doseq (fragment openui-view--fragments)
        (unless (gethash (openui-render--part-key (openui-view--fragment-part fragment)) retained)
          (openui-view--delete-fragment fragment)))
      (goto-char (if openui-view--section (openui-view--section-start openui-view--section)
                   (point-min)))
      (cl-loop for part in parts for index from 0 do
               (let* ((key (openui-render--part-key part))
                      (fragment (gethash key retained)))
                 (if fragment (goto-char (openui-view--fragment-end fragment))
                   (setq fragment (openui-view--insert-fragment part)
                         mounted (or mounted (openui-view--fragment-widget fragment))))
                 (setf (openui-view--fragment-index fragment) index
                       (openui-view--fragment-part fragment) part)
                 (puthash key fragment live)
                 (push fragment result)))
      (when mounted (widget-setup))
      (set-buffer-modified-p nil))
    (setq openui-view--fragments (vconcat (nreverse result)))
    (openui-view--update-regions (and openui-view--plan (openui-view--plan-regions openui-view--plan)))
    (goto-char (openui-view--position point-anchor live))
    (when focus (goto-char (openui-view--position focus live)))
    (dolist (entry windows)
      (pcase-let ((`(,window ,start ,window-point) entry))
        (set-window-start window (openui-view--position start live) t)
        (when window-point (set-window-point window (openui-view--position window-point live)))))))

(defun openui-view--receive (frame)
  "Present FRAME, retaining the preceding presentation on renderer failure."
  (let ((old-modal (and openui-view--plan (openui-view--plan-modal openui-view--plan)))
        plan modal focus)
    ;; An unfinished operand can temporarily invalidate the whole root.
    (unless (and openui-view--streaming (not (openui-frame-root frame))
                 (openui-program-incomplete (openui-frame-program frame))
                 (not (openui-program-final (openui-frame-program frame))))
      (openui-runtime-render-view openui-view--runtime
                                  (lambda (_frame) (setq plan (openui-render--stage frame)))))
    (when plan
      (setq modal (openui-view--plan-modal plan))
      (cond ((and modal (not old-modal))
             (setq openui-view--modal-return (openui-view--anchor (point))
                   openui-view--active-modal-section openui-view--section))
            ((and old-modal (not modal)
                  (eq openui-view--active-modal-section openui-view--section))
             (setq focus openui-view--modal-return
                   openui-view--modal-return nil
                   openui-view--active-modal-section nil)))
      (setq openui-view--plan plan
            openui-view--display-state (openui-view--plan-display-state plan)))
    (setq openui-view--streaming (not (openui-program-final (openui-frame-program frame)))
          openui-view--diagnostics (openui-frame-errors (openui-runtime-frame openui-view--runtime)))
    (openui-view--apply-plan focus)
    (when (and modal (not (equal (car modal) (car old-modal))))
      (when-let* ((region (gethash (car modal) openui-view--regions))
                  (button (next-button (overlay-start region) t)))
        (goto-char (button-start button))))
    (force-mode-line-update)
    (when plan
      (openui--reconcile-dismissals openui-view--runtime (or openui-view--section (current-buffer))
                                    (openui-view--plan-dismissals plan))
      (dolist (url (openui-view--plan-image-requests plan))
        (openui-render--request-image (current-buffer) openui-view--images url
                                     openui-view--section)))))

(defun openui-view--call (section function &rest args)
  "Invoke FUNCTION with ARGS in the renderer context for SECTION."
  (if (or (not section) (eq section openui-view--section))
      (apply function args)
    (when (buffer-live-p (openui-view--section-buffer section))
      (with-current-buffer (openui-view--section-buffer section)
        (let ((openui-view--section section)
              (openui-view--runtime (openui-view--section-runtime section))
              (openui-view--display-state (openui-view--section-display-state section))
              (openui-view--regions (openui-view--section-regions section))
              (openui-view--fragments (openui-view--section-fragments section))
              (openui-view--plan (openui-view--section-plan section))
              (openui-view--diagnostics (openui-view--section-diagnostics section))
              (openui-view--show-diagnostics (openui-view--section-show-diagnostics section))
              (openui-view--images (openui-view--section-images section))
              (openui-view--streaming nil))
          (unwind-protect (apply function args)
            (setf (openui-view--section-display-state section) openui-view--display-state
                  (openui-view--section-regions section) openui-view--regions
                  (openui-view--section-fragments section) openui-view--fragments
                  (openui-view--section-plan section) openui-view--plan
                  (openui-view--section-diagnostics section) openui-view--diagnostics
                  (openui-view--section-show-diagnostics section) openui-view--show-diagnostics)))))))

(defun openui-view--embed (runtime start)
  "Render RUNTIME starting at START in the current buffer.
The host owns the runtime and must close it when the buffer is discarded."
  (let ((section (make-openui-view--section
                  :buffer (current-buffer) :start (copy-marker start) :runtime runtime
                  :display-state (openui-object) :regions (openui-object) :images (openui-object))))
    (openui-runtime-subscribe runtime (apply-partially #'openui-view--call section #'openui-view--receive))
    section))

(defun openui-view-refresh ()
  "Refresh the current OpenUI view from its runtime frame."
  (interactive)
  (when-let* ((frame (and openui-view--runtime (openui-runtime-frame openui-view--runtime))))
    (openui-view--receive frame)))

(defun openui-view--resize (window)
  "Reflow a standalone OpenUI view after a width change in its primary WINDOW."
  (when (and openui-view--runtime openui-view--plan
             (eq window (get-buffer-window (current-buffer)))
             (/= (window-body-width window) (openui-view--plan-width openui-view--plan)))
    (openui-view-refresh)))

(defun openui-view-toggle-diagnostics ()
  "Toggle the diagnostics footer."
  (interactive)
  (setq openui-view--show-diagnostics (not openui-view--show-diagnostics))
  (openui-view--apply-plan)
  (force-mode-line-update))

(defun openui-view--header ()
  "Format the label, streaming state, and diagnostic count."
  (let ((count (length openui-view--diagnostics)))
    (propertize
     (string-join
      (delq nil (list openui-view--label
                      (and openui-view--streaming "Streaming…")
                      (and (> count 0) (format "%d diagnostic%s (d)" count (if (= count 1) "" "s")))))
      "   ")
     'face 'openui-muted)))

(defun openui-view--widget-at (position)
  "Return the OpenUI field widget at POSITION."
  (let ((widget (widget-field-at position)))
    (when (and widget (widget-get widget :openui-target)) widget)))

(defun openui-view-edit-field (position value)
  "Replace the editable field at POSITION with VALUE and publish the edit.
Use the same widget notification and runtime binding as keyboard edits."
  (let ((widget (or (openui-view--widget-at position) (user-error "No editable OpenUI field here"))))
    (goto-char (widget-field-start widget))
    (delete-region (point) (widget-field-end widget))
    (insert value)
    (openui-render--flush-fields)))

(defun openui-view--modal-region ()
  "Return the currently active dialog region, if any."
  (let* ((section openui-view--active-modal-section)
         (plan (if section (openui-view--section-plan section) openui-view--plan))
         (regions (if section (openui-view--section-regions section) openui-view--regions)))
    (when-let* ((modal (and plan (openui-view--plan-modal plan))))
      (gethash (car modal) regions))))

(defun openui-view--modal-allows-p (position)
  "Return non-nil when POSITION is in the current dialog or no dialog is open."
  (let ((region (openui-view--modal-region)))
    (or (not region) (<= (overlay-start region) position (1- (overlay-end region))))))

(defun openui-view-close-modal ()
  "Dismiss the active OpenUI dialog and restore the previous focus."
  (interactive)
  (let* ((section openui-view--active-modal-section)
         (plan (if section (openui-view--section-plan section) openui-view--plan))
         (modal (and plan (openui-view--plan-modal plan))))
    (if modal (openui-view--call section #'openui-render--modal-close (car modal) (cdr modal))
      (keyboard-escape-quit))))

(defun openui-view-activate (&optional position)
  "Activate the button or editable field at POSITION, defaulting to point."
  (interactive)
  (let* ((position (or position (point)))
         (button (button-at position)))
    (cond ((not (openui-view--modal-allows-p position)) (openui-view-close-modal))
          (button (button-activate button))
          ((openui-view--widget-at position)
           (openui-render--flush-fields)
           (openui-view-next-control))
          (t (user-error "No OpenUI control here")))))

(defun openui-view--step-control (backward)
  "Move focus forward, or BACKWARD when non-nil, wrapping at the ends."
  (let* ((widget (openui-view--widget-at (point)))
         (button (button-at (point)))
         (current (cond (widget (widget-field-start widget))
                        (button (button-start button))
                        (t (point))))
         (positions (cl-loop for field in widget-field-list
                             when (widget-get field :openui-target)
                             collect (widget-field-start field))))
    (let ((next (next-button (point-min) t)))
      (while next
        (push (button-start next) positions)
        (setq next (next-button (button-end next) t))))
    (setq positions (seq-filter #'openui-view--modal-allows-p positions))
    (unless positions (user-error "No controls in this OpenUI view"))
    (setq positions (sort positions (if backward #'> #'<)))
    (goto-char (or (seq-find (lambda (pos) (if backward (< pos current) (> pos current)))
                            positions)
                   (car positions)))
    (when-let* ((help (or (and (button-at (point)) (button-get (button-at (point)) 'help-echo))
                           (and (openui-view--widget-at (point))
                                (widget-get (openui-view--widget-at (point)) :help-echo)))))
      (when (stringp help) (message "%s" help)))))

(defun openui-view-next-control ()
  "Focus the next OpenUI button or editable field."
  (interactive)
  (openui-view--step-control nil))

(defun openui-view-previous-control ()
  "Focus the preceding OpenUI button or editable field."
  (interactive)
  (openui-view--step-control t))

(defun openui-view--host-event (runtime event)
  "Handle the native actions from RUNTIME for EVENT."
  (let* ((buffers (cdr (gethash runtime openui-view--event-bridges)))
         (view (if (memq (current-buffer) buffers) (current-buffer) (car buffers))))
    (when (buffer-live-p view)
      (with-current-buffer view
        (pcase (gethash "type" event)
          ("open_url" (openui-render--browse (openui--get (gethash "params" event) "url")))
          ("continue_conversation" (run-hook-with-args 'openui-to-assistant-functions event)))))))

(defun openui-view--detach ()
  "Remove this view's subscriptions."
  (when openui-view--runtime
    (openui--reconcile-dismissals openui-view--runtime (current-buffer) nil))
  (when openui-view--unsubscribe
    (funcall openui-view--unsubscribe)
    (setq openui-view--unsubscribe nil))
  (when-let* ((bridge (and openui-view--runtime
                           (gethash openui-view--runtime openui-view--event-bridges))))
    (setcdr bridge (delq (current-buffer) (cdr bridge)))
    (unless (cdr bridge)
      (funcall (car bridge))
      (remhash openui-view--runtime openui-view--event-bridges))))

(defvar-keymap openui-view-mode-map
  :doc "Keymap for native OpenUI views."
  "TAB" #'openui-view-next-control
  "<backtab>" #'openui-view-previous-control
  "S-<tab>" #'openui-view-previous-control
  "<remap> <forward-button>" #'openui-view-next-control
  "<remap> <backward-button>" #'openui-view-previous-control
  "RET" #'openui-view-activate
  "<return>" #'openui-view-activate
  "<escape>" #'openui-view-close-modal
  "d" #'openui-view-toggle-diagnostics
  "g" #'openui-view-refresh)

(define-derived-mode openui-view-mode special-mode "OpenUI"
  "Major mode for native OpenUI views."
  (setq-local buffer-read-only nil)
  (setq-local header-line-format '(:eval (openui-view--header)))
  (setq-local openui-view--display-state (openui-object))
  (setq-local openui-view--regions (openui-object))
  (setq-local openui-view--images (openui-object))
  (buffer-disable-undo)
  (add-hook 'post-command-hook #'openui-render--flush-fields nil t)
  (add-hook 'window-size-change-functions #'openui-view--resize nil t)
  (add-hook 'change-major-mode-hook #'openui-view--detach nil t)
  (add-hook 'kill-buffer-hook #'openui-view--detach nil t))

;;;###autoload
(defun openui-view-mount (runtime &optional buffer label)
  "Subscribe BUFFER to RUNTIME and return the OpenUI view buffer.
Create a buffer if BUFFER is nil.  Display optional LABEL in the header.
The caller owns RUNTIME; killing the view removes its subscriptions."
  (let ((buffer (get-buffer-create (or buffer (generate-new-buffer-name "*OpenUI*")))))
    (with-current-buffer buffer
      (when openui-view--runtime (openui-view--detach))
      (let ((inhibit-read-only t) (inhibit-modification-hooks t))
        (remove-overlays)
        (erase-buffer))
      (openui-view-mode)
      (setq openui-view--runtime runtime openui-view--label (or label "OpenUI"))
      (setq openui-view--unsubscribe
            (openui-runtime-subscribe
             runtime (lambda (frame)
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer (openui-view--receive frame))))))
      (let ((bridge (or (gethash runtime openui-view--event-bridges)
                        (puthash runtime
                                 (list (openui-runtime-subscribe-events
                                        runtime (apply-partially #'openui-view--host-event runtime)))
                                 openui-view--event-bridges))))
        (push buffer (cdr bridge)))
      (openui-view-refresh)
      (goto-char (point-min)))
    buffer))

(provide 'openui-render)
;;; openui-render.el ends here
