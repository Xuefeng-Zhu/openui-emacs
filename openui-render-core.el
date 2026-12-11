;;; openui-render-core.el --- Native OpenUI rendering primitives -*- lexical-binding: t; -*-

;;; Commentary:
;; Component renderers build a plan of attributed text, editable widgets,
;; and child slots.  Only a complete plan is applied to the live view.

;;; Code:

(require 'browse-url)
(require 'button)
(require 'openui-runtime)
(require 'wid-edit)

(defcustom openui-ascii nil
  "Use ASCII for boxes and charts even when Unicode is displayable."
  :type 'boolean
  :group 'openui)

(defgroup openui-faces nil
  "Faces for OpenUI views."
  :group 'openui)

(defface openui-heading '((t :inherit bold))
  "Face for titles and headings."
  :group 'openui-faces)
(defface openui-muted '((t :inherit shadow))
  "Face for secondary text and progress."
  :group 'openui-faces)
(defface openui-border '((t :inherit shadow))
  "Face for borders and table separators."
  :group 'openui-faces)
(defface openui-error '((t :inherit error))
  "Face for form, tool, and renderer errors."
  :group 'openui-faces)
(defface openui-notice '((t :inherit warning))
  "Face for warning callouts."
  :group 'openui-faces)
(defface openui-success '((t :inherit success))
  "Face for successful callouts and positive trends."
  :group 'openui-faces)
(defface openui-code '((t :inherit fixed-pitch))
  "Face for code and preformatted text."
  :group 'openui-faces)
(defface openui-selected '((t :inherit highlight))
  "Face for selected controls and panels."
  :group 'openui-faces)
(defface openui-field '((t :inherit widget-field))
  "Face for editable fields."
  :group 'openui-faces)
(defface openui-chart '((t :inherit font-lock-keyword-face))
  "Face for chart marks."
  :group 'openui-faces)
(defface openui-image '((t :inherit shadow))
  "Face for text descriptions of images."
  :group 'openui-faces)
(defface openui-small '((t :height 0.9))
  "Face for compact component text."
  :group 'openui-faces)
(defface openui-large '((t :height 1.2))
  "Face for large component text."
  :group 'openui-faces)
(defface openui-recessed '((t :inherit shadow :inverse-video t))
  "Face for the border of a recessed container."
  :group 'openui-faces)
(defface openui-primary-button '((t :inherit (button bold)))
  "Face for primary action controls."
  :group 'openui-faces)

(defun openui-render--size-face (size)
  "Return the presentation face for SIZE."
  (pcase size
    ((or "xs" "s" "sm" "small" "extra-small") 'openui-small)
    ((or "l" "xl" "lg" "large") 'openui-large)))

(defvar openui-render--runtime nil)
(defvar openui-render--frame nil)
(defvar openui-render--form nil)
(defvar openui-render--label nil)
(defvar openui-render--prefix "")
(defvar openui-render--element nil)
(defvar openui-render--id nil)
(defvar openui-render--local nil)
(defvar openui-render--display-state nil)
(defvar openui-render--graphic nil)
(defvar openui-render--width 80)
(defvar openui-render--inline nil)
(defvar openui-render--slots nil)
(defvar openui-render--text-index nil)
(declare-function openui-view--call "openui-render" (section function &rest args))
(defvar openui-view--section nil)
(defvar openui-view--runtime nil)
(defvar openui-view--display-state nil)
(declare-function openui-view-refresh "openui-render" ())
(declare-function openui-view--modal-allows-p "openui-render" (position))
(declare-function openui-view-close-modal "openui-render" ())

(cl-defstruct openui-render--part
  "A planned fragment, keyed by its owning occurrence and local slot."
  key kind value)

(defun openui-render--glyph (unicode ascii)
  "Return UNICODE if displayable, or ASCII."
  (if (and (not openui-ascii) (seq-every-p #'char-displayable-p unicode))
      unicode ascii))

(defun openui-render--props (element)
  "Return the evaluated props of ELEMENT."
  (and (openui-element-p element) (openui-element-props element)))

(defun openui-render--prop (key &optional default)
  "Return KEY from the current component, or DEFAULT."
  (openui--get (openui-render--props openui-render--element) key default))

(defun openui-render--text (value)
  "Return display text for VALUE, using the empty string for absent values."
  (if (memq value '(nil :null)) "" (openui--string value)))

(defun openui-render--one-line (value)
  "Display VALUE on one line."
  (replace-regexp-in-string "[\n\r\t]+" " " (openui-render--text value)))

(defun openui-render--insert (text &optional face)
  "Insert TEXT, optionally with FACE."
  (insert (if face (propertize text 'face face) text)))

(defun openui-render--end-line ()
  "End the line, or separate consecutive inline items."
  (insert (pcase openui-render--inline ('cell "") ('nil "\n") (_ "  "))))

(defun openui-render-line (value &optional face)
  "Insert VALUE as a display line with optional FACE."
  (let ((text (openui-render--text value)))
    (unless (string-empty-p text)
      (openui-render--insert text face)
      (openui-render--end-line))))

(defun openui-render--button-action (button)
  "Run the action descriptor attached to BUTTON."
  (cond ((not (openui-view--modal-allows-p (button-start button))) (openui-view-close-modal))
        ((button-get button 'openui-section)
         (apply #'openui-view--call (button-get button 'openui-section) (button-get button 'openui-action)))
        (t (apply #'funcall (button-get button 'openui-action)))))

(defun openui-render-button (label callback &optional help face)
  "Insert a button with LABEL, CALLBACK, and optional HELP.
CALLBACK can be a function of no arguments or a list of a function and
its arguments.  FACE defaults to the usual button face."
  (let ((label (openui-render--one-line label)))
    (unless (string-empty-p label)
      (insert-text-button label
                          'action #'openui-render--button-action
                          'openui-section openui-view--section
                          'openui-action (if (functionp callback) (list callback) callback)
                          'follow-link t 'help-echo (or help label)
                          'face (or face 'button)))))

(defun openui-render--browse (url)
  "Open URL in the user's browser."
  (when (and (stringp url) (not (string-empty-p url)))
    (browse-url url)))

(defun openui-render--link (label url)
  "Insert a link labelled LABEL to URL."
  (openui-render-button label (list #'openui-render--browse url)
                        (format "Open %s" url) 'link))

(defun openui-render--save-text ()
  "Store the accumulated attributed text as a plan fragment."
  (unless (= (point-min) (point-max))
    (let ((text (if (eq openui-render--inline 'cell)
                    (replace-regexp-in-string "[\n\r\t]+" " "
                                              (string-trim-right (buffer-string) "[\n\r]+"))
                  (buffer-string))))
      (unless (string-empty-p text)
        (let ((start 0)
              (help (if openui-render--element (openui-element-type openui-render--element) "OpenUI")))
          (while (< start (length text))
            (let ((end (or (next-single-property-change start 'help-echo text) (length text))))
              (unless (get-text-property start 'help-echo text)
                (put-text-property start end 'help-echo help text))
              (setq start end))))
        (add-text-properties 0 (length text)
                             (list 'openui-component openui-render--id
                                   'line-prefix openui-render--prefix
                                   'wrap-prefix openui-render--prefix
                                   'read-only t 'rear-nonsticky t)
                             text)
        (push (make-openui-render--part :key (cons openui-render--id
                                                 (cl-incf openui-render--text-index))
                                       :kind 'text :value text)
              openui-render--slots)))
    (erase-buffer)))

(defun openui-render-child (value &optional width)
  "Arrange to render VALUE using the current form and indentation.
VALUE may be an OpenUI component or a vector of child values.
WIDTH optionally limits the columns available to child layouts.
Renderers can insert attributed text and call this function in any order."
  (cond
   ((openui-element-p value)
    (openui-render--save-text)
    (push (list value openui-render--form openui-render--prefix openui-render--inline openui-render--label width)
          openui-render--slots))
   ((vectorp value) (seq-doseq (child value) (openui-render-child child width)))
   (t (openui-render-line value))))

(defun openui-render--indent (value &optional prefix)
  "Arrange to render VALUE with the additional line PREFIX."
  (openui-render--save-text)
  (let ((openui-render--prefix (concat openui-render--prefix (or prefix "  "))))
    (openui-render-child value)
    (openui-render--save-text)))

(defun openui-render--local-set (id value)
  "Set display state VALUE for occurrence ID and refresh the view."
  (puthash id value openui-view--display-state)
  (openui-view-refresh))

(defun openui-render--activate (id)
  "Activate the current component with occurrence ID."
  (when-let* ((element (openui-runtime-find openui-view--runtime id)))
    (openui-runtime-activate openui-view--runtime (car element) (cdr element))))

(defun openui-render--button-caption (element)
  "Return the label of button ELEMENT, including the icon name if present."
  (let* ((props (openui-element-props element))
         (label (or (gethash "label" props) (gethash "text" props) (gethash "name" props)
                    (openui-element-type element)))
         (icon (openui--get (openui-render--props (gethash "icon" props)) "name")))
    (if (and icon (not (equal icon label))) (concat label " (" icon ")") label)))

(defun openui-render--tag-caption (element)
  "Return the visible label of tag ELEMENT, including its icon name."
  (let* ((props (openui-element-props element))
         (icon (openui-render--props (gethash "icon" props)))
         (label (gethash "text" props)))
    (format "[%s]" (string-join (delq nil (list (openui--get icon "name") label)) " "))))

(defun openui-render--tag-face (element)
  "Return the face for the variant and size of tag ELEMENT."
  (let* ((props (openui-element-props element))
         (size (openui-render--size-face (gethash "size" props)))
         (tone (pcase (gethash "variant" props)
                 ("success" 'openui-success)
                 ("warning" 'openui-notice)
                 ("danger" 'openui-error)
                 ("info" 'openui-heading)
                 (_ 'openui-selected))))
    (if size (list tone size) tone)))

(defun openui-render--action (label &optional help face)
  "Insert the current component's action with LABEL, HELP, and FACE."
  (openui-render-button label (list #'openui-render--activate openui-render--id) help face))

(defun openui-render--component-button (label &optional help face circle)
  "Display LABEL with optional HELP and FACE, enabling it on a final frame.
Render rounded brackets when CIRCLE is non-nil."
  (let ((caption (format (if circle "(%s)" "[%s]") (openui-render--one-line label))))
    (if (openui-program-final (openui-frame-program openui-render--frame))
        (openui-render--action caption help face)
      (openui-render--insert caption 'openui-muted))))

(provide 'openui-render-core)
;;; openui-render-core.el ends here
