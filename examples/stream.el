;;; stream.el --- Exercise an OpenUI stream in batch Emacs -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Run with make example.  See the page fill in, write a bound input,
;; and activate the button through the same runtime used by renderers.

;;; Code:

(require 'openui)

(let* ((library (openui-library-default))
       (parser (openui-parser-create library))
       (runtime (openui-runtime-create
                 library :on-event (lambda (event) (princ (concat (json-serialize event) "\n"))))))
  (unwind-protect
      (progn
        (dolist (chunk '("root = Stack([title, topic, send])\ntitle = TextContent(\"Open"
                         "UI in Emacs\")\n$topic = \"\"\ntopic = Input(\"topic\", \"Topic\", "
                         "\"text\", {required: true}, $topic)\n"
                         "send = Button(\"Continue\", @ToAssistant(\"Show examples\"))"))
          (let ((frame (openui-runtime-load runtime (openui-parser-push parser chunk))))
            (princ (concat (json-serialize (gethash "root" (openui-frame-summary frame))) "\n"))))
        (openui-runtime-load runtime (openui-parser-finish parser))
        (openui-runtime-write runtime "topic" "Charts")
        (openui-runtime-click runtime "send"))
    (openui-runtime-close runtime)))

;;; stream.el ends here
