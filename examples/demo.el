;;; demo.el --- Replay an OpenUI response in a native view -*- lexical-binding: t; -*-

;;; Commentary:
;; Run M-x openui-demo to see a bundled response arrive in chunks.

;;; Code:

(require 'openui)

(defconst openui-demo--chunks
  '("root = Card([header, intro, chart, form, more])\nheader = CardHeader(\"Trail planning\", "
    "\"Weekend field notes\")\nintro = MarkDownRenderer(\"Pick a **trail** below.\\n"
    "- Ridge loop\\n- River walk\")\n"
    "chart = BarChart([\"Ridge\", \"River\"], [Series(\"Distance (km)\", [8, 5])])\n"
    "$name = \"\"\nform = Form(\"trail\", Buttons([send]), [FormControl(\"Your name\", "
    "Input(\"name\", \"Name\", \"text\", {required:true}, $name))])\n"
    "send = Button(\"Request a trail plan\", @ToAssistant(\"Plan a trail day\", {name: $name}))\n"
    "more = Accordion([AccordionItem(\"notes\", \"Field notes\", "
    "[TextContent(\"Bring water and check daylight before setting out.\")])])\n")
  "Chunks of the bundled offline response, in order.")

;;;###autoload
(defun openui-demo ()
  "Replay a bundled OpenUI response into an interactive view.
In batch mode, print the finished view."
  (interactive)
  (let* ((library (openui-library-default))
         (runtime (openui-runtime-create library))
         (parser (openui-parser-create library))
         (buffer (openui-view-mount runtime (generate-new-buffer "*OpenUI Demo*") "Offline replay"))
         (remaining openui-demo--chunks)
         timer)
    (with-current-buffer buffer
      (add-hook 'kill-buffer-hook
                (lambda ()
                  (when timer (cancel-timer timer))
                  (openui-runtime-close runtime))
                nil t)
      (add-hook 'openui-to-assistant-functions
                (lambda (event) (message "Offline replay: %s" (gethash "humanFriendlyMessage" event)))
                nil t))
    (if noninteractive
        (unwind-protect
            (with-current-buffer buffer
              (dolist (chunk remaining)
                (openui-runtime-load runtime (openui-parser-push parser chunk)))
              (openui-runtime-load runtime (openui-parser-finish parser))
              (princ (concat (openui-view--header) "\n\n" (buffer-string))))
          (kill-buffer buffer))
      (pop-to-buffer buffer)
      (setq timer
            (run-at-time
             0 0.32
             (lambda ()
               (if remaining
                   (openui-runtime-load runtime (openui-parser-push parser (pop remaining)))
                 (cancel-timer timer)
                 (setq timer nil)
                 (openui-runtime-load runtime (openui-parser-finish parser)))))))))

(provide 'openui-demo)
;;; demo.el ends here
