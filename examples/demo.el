;;; demo.el --- Replay an OpenUI response in a native view -*- lexical-binding: t; -*-

;;; Commentary:
;; Run M-x openui-demo to see a bundled response arrive in chunks.

;;; Code:

(require 'openui)

(defconst openui-demo--chunks
  '("root = Card([header, intro, chart, form, receipt, more])\nheader = CardHeader(\"Trail planning\", "
    "\"Weekend field notes\")\nintro = MarkDownRenderer(\"Pick a **trail** below.\\n"
    "- Ridge loop\\n- River walk\")\n"
    "chart = BarChart([\"Ridge\", \"River\"], [Series(\"Distance (km)\", [8, 5])])\n"
    "$name = \"\"\nform = Form(\"trail\", Buttons([send]), [FormControl(\"Your name\", "
    "Input(\"name\", \"Name\", \"text\", {required:true}, $name))])\n"
    "save = Mutation(\"save_request\", {name: $name})\n"
    "latest = Query(\"latest_request\", {}, {name: \"none\"})\n"
    "receipt = TextContent(\"Last request: \" + latest.name)\n"
    "send = Button(\"Request a trail plan\", Action([@Run(save), @Run(latest), "
    "@ToAssistant(\"Plan a trail day\", {name: $name})]))\n"
    "more = Accordion([AccordionItem(\"notes\", \"Field notes\", "
    "[TextContent(\"Bring water and check daylight before setting out.\")])])\n")
  "Chunks of the bundled offline response, in order.")

(defun openui-demo--runtime ()
  "Create a runtime with a private, in-memory trail request."
  (let ((name "none"))
    (openui-runtime-create
     nil :tools (openui-object
                 "save_request" (lambda (args)
                                  (setq name (gethash "name" args))
                                  args)
                 "latest_request" (lambda (_args) (openui-object "name" name))))))

;;;###autoload
(defun openui-demo ()
  "Replay a bundled OpenUI response into an interactive view.
In batch mode, print the finished view."
  (interactive)
  (let* ((runtime (openui-demo--runtime))
         (parser (openui-parser-create (openui-runtime-library runtime)))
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
                (lambda (event)
                  (message "Offline replay: %s for %s"
                           (gethash "humanFriendlyMessage" event)
                           (gethash "name" (gethash "context" (gethash "params" event)))))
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
