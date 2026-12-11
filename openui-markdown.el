;;; openui-markdown.el --- Display common Markdown in OpenUI buffers -*- lexical-binding: t; -*-

;;; Commentary:
;; Display Markdown with native faces, list labels, and link buttons.

;;; Code:

(require 'openui-render-core)

(defconst openui-markdown--code-modes
  '(("bash" . sh-mode) ("c" . c-mode) ("cpp" . c++-mode)
    ("css" . css-mode) ("elisp" . emacs-lisp-mode) ("html" . html-mode)
    ("java" . java-mode) ("javascript" . js-mode) ("js" . js-mode)
    ("json" . js-mode) ("latex" . latex-mode) ("lisp" . lisp-mode)
    ("py" . python-mode) ("python" . python-mode) ("sh" . sh-mode)
    ("shell" . sh-mode) ("sql" . sql-mode) ("xml" . nxml-mode))
  "Built-in major modes used to fontify known code languages.")

(defun openui-markdown--code (code language)
  "Insert CODE with native syntax faces for LANGUAGE when available."
  (let* ((mode (cdr (assoc-string (or language "") openui-markdown--code-modes t)))
         (styled
          (when mode
            (with-temp-buffer
              (insert code)
              (let ((enable-local-variables nil) (enable-local-eval nil))
                (delay-mode-hooks (funcall mode)))
              (font-lock-ensure)
              (buffer-string))))
         (start (point)))
    (insert (substring-no-properties code))
    (when styled
      (let ((offset 0))
        (while (< offset (length styled))
          (let ((end (or (next-single-property-change offset 'face styled) (length styled))))
            (when-let ((face (get-text-property offset 'face styled)))
              (add-face-text-property (+ start offset) (+ start end) face))
            (setq offset end)))))
    (add-face-text-property start (point) 'openui-code t)))

(defconst openui-markdown--inline
  (rx (or (seq "`" (group (+ (not (in "`\n")))) "`")
          (seq "[" (group (+ (not (in "]\n")))) "]("
               (group (+ (not (in ")\n")))) ")")
          (seq "**" (group (+ (not (in "*\n")))) "**")
          (seq "__" (group (+ (not (in "_\n")))) "__")
          (seq "*" (group (+ (not (in "*\n")))) "*")
          (seq "_" (group (+ (not (in "_\n")))) "_")
          (seq "~~" (group (+ (not (in "~\n")))) "~~")
          (seq "<" (group (or "http://" "https://") (+ (not (in ">\n ")))) ">")
          (seq "!" "[" (group (* (not (in "]\n")))) "]("
               (group (+ (not (in ")\n")))) ")")
          (seq "\\" (group (in "\\`*_{}[]()#+-.!>~|")))))
  "Inline code, links, emphasis, strikethrough, images, and escapes.")

(defun openui-markdown--inline (text)
  "Insert native inline markup for TEXT."
  (let ((cursor 0))
    (while (string-match openui-markdown--inline text cursor)
      (let ((start (match-beginning 0))
            (end (match-end 0)))
        (insert (substring text cursor start))
        (cond ((match-string 1 text)
               (openui-render--insert (match-string 1 text) 'openui-code))
              ((match-string 2 text)
               (openui-render--link (match-string 2 text) (match-string 3 text)))
              ((or (match-string 4 text) (match-string 5 text))
               (openui-render--insert (or (match-string 4 text) (match-string 5 text)) 'bold))
              ((or (match-string 6 text) (match-string 7 text))
               (openui-render--insert (or (match-string 6 text) (match-string 7 text)) 'italic))
              ((match-string 8 text)
               (openui-render--insert (match-string 8 text) '(:strike-through t)))
              ((match-string 9 text)
               (let ((url (match-string 9 text))) (openui-render--link url url)))
              ((match-string 11 text)
               (openui-render--link (format "[Image: %s]" (or (match-string 10 text) ""))
                                    (match-string 11 text)))
              (t (insert (match-string 12 text))))
        (setq cursor end)))
    (insert (substring text cursor))))

(defun openui-markdown-insert (markdown)
  "Insert MARKDOWN as native text and controls."
  (let (fence)
    (dolist (line (split-string markdown "\n"))
      (cond
       ((string-match (rx string-start (* space) (group (or "```" "~~~")) (* nonl)) line)
        (let ((marker (match-string 1 line)))
          (cond ((equal fence marker) (setq fence nil))
                ((null fence) (setq fence marker))
                (t (openui-render-line line 'openui-code)))))
       (fence (openui-render--insert line 'openui-code) (insert "\n"))
       ((string-match (rx string-start (repeat 1 6 "#") (+ space) (group (* nonl))) line)
        (let ((start (point)))
          (openui-markdown--inline (match-string 1 line))
          (add-face-text-property start (point) 'openui-heading t)
          (insert "\n")))
       ((string-match (rx string-start (* blank) ">" (? blank) (group (* nonl))) line)
        (openui-render--insert (openui-render--glyph "│ " "> ") 'openui-border)
        (openui-markdown--inline (match-string 1 line))
        (insert "\n"))
       ((string-match-p (rx string-start (* blank)
                            (or (>= 3 (seq "-" (* blank))) (>= 3 (seq "*" (* blank)))
                                (>= 3 (seq "_" (* blank))))
                            string-end) line)
        (openui-render-line (make-string 18 (string-to-char (openui-render--glyph "─" "-")))
                            'openui-border))
       ((string-match (rx string-start (group (* blank) (+ digit) (in ".)") (+ blank))
                          (group (* nonl))) line)
        (insert (match-string 1 line))
        (openui-markdown--inline (match-string 2 line))
        (insert "\n"))
       ((string-match (rx string-start (group (* blank)) (in "-+*") (+ blank) (group (* nonl))) line)
        (insert (match-string 1 line) (openui-render--glyph "• " "- "))
        (openui-markdown--inline (match-string 2 line))
        (insert "\n"))
       (t (openui-markdown--inline line) (insert "\n"))))))

(provide 'openui-markdown)
;;; openui-markdown.el ends here
