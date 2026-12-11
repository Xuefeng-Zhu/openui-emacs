;;; openui-markdown.el --- Display common Markdown in OpenUI buffers -*- lexical-binding: t; -*-

;;; Commentary:
;; Display Markdown with native faces, list labels, and link buttons.

;;; Code:

(require 'openui-render-core)

(defconst openui-markdown--inline
  (rx (or (seq "`" (group (+ (not (any "`\n")))) "`")
          (seq "[" (group (+ (not (any "]\n")))) "]("
               (group (+ (not (any ")\n")))) ")")
          (seq "**" (group (+ (not (any "*\n")))) "**")
          (seq "__" (group (+ (not (any "_\n")))) "__")
          (seq "*" (group (+ (not (any "*\n")))) "*")
          (seq "_" (group (+ (not (any "_\n")))) "_")))
  "Inline code, link, strong, and emphasis markup.")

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
              (t (openui-render--insert (or (match-string 6 text) (match-string 7 text)) 'italic)))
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
       ((string-match (rx string-start (group (* blank)) (any "-+*") (+ blank) (group (* nonl))) line)
        (insert (match-string 1 line) (openui-render--glyph "• " "- "))
        (openui-markdown--inline (match-string 2 line))
        (insert "\n"))
       (t (openui-markdown--inline line) (insert "\n"))))))

(provide 'openui-markdown)
;;; openui-markdown.el ends here
