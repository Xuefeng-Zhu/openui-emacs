;;; openui-chat-test.el --- Native chat workflow tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Drive conversations with synthetic completions and real native controls.

;;; Code:

(require 'ert)
(require 'openui-chat)
(require 'openui-test-helpers
         (expand-file-name "openui-test-helpers"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun openui-chat-test--delta (request text)
  "Deliver TEXT to REQUEST as an SSE completion event."
  (funcall (openui-llm--request-decoder request)
           (concat "data: "
                   (openui-prompt--json (openui-object "choices" (vector (openui-object
                                                                         "delta" (openui-object "content" text)))))
                   "\n\n")))

(defun openui-chat-test--click (label)
  "Activate the text button with LABEL in the current chat buffer."
  (save-excursion
    (goto-char (point-min))
    (should (search-forward label nil t))
    (goto-char (match-beginning 0))
    (should (button-at (point)))
    (openui-view-activate)))

(ert-deftest openui-chat-streams-forms-follow-ups-and-history ()
  (let ((buffer (openui-chat-create))
        requests messages)
    (unwind-protect
        (with-current-buffer buffer
          (setq openui-chat--stream-function
                (lambda (history chunk done)
                  (push history messages)
                  (car (push (openui-llm--new-completion chunk done) requests))))
          (insert "Make a form")
          (openui-chat-send)
          (let* ((turn openui-chat--active)
                 (runtime (openui-chat--turn-runtime turn))
                 (request (car requests))
                 (source (concat "root = Stack([title, form, suggestions])\n"
                                 "title = TextContent(\"Topic picker\")\n"
                                 "form = Form(\"form\", Buttons([send]), [field])\n"
                                 "field = FormControl(\"Topic\", Input(\"topic\", null, null, null, $topic))\n"
                                 "send = Button(\"Submit topic\", @ToAssistant(\"Use topic\", {mode: \"detail\"}))\n"
                                 "suggestions = FollowUpBlock([FollowUpItem(\"Suggest a topic\")])\n")))
            (openui-chat-test--delta request "root = Stack([title, form, suggestions])\ntitle = TextContent(\"Topic picker\")\n")
            (should (string-search "Topic picker" (buffer-string)))
            (should (equal openui-chat--status "Streaming…"))
            (insert "draft")
            (openui-chat-test--delta request (substring source (string-search "form =" source)))
            (funcall (openui-llm--request-decoder request) "data: [DONE]\n\n")
            (should (equal openui-chat--status "Done"))
            (should (equal (buffer-substring-no-properties openui-chat--draft (point)) "draft"))
            (openui-view-edit-field (widget-field-start (car widget-field-list)) "Emacs")
            (should (equal (gethash "$topic" (openui-runtime-state runtime)) "Emacs"))
            (openui-chat-test--click "Submit topic")
            (openui-test--wait (lambda () (= (length requests) 2)))
            (let* ((history (car messages))
                   (message (gethash "content" (car (last history))))
                   (context (openui-json-parse (substring message (length "Use topic\ncontext and form values = ")))))
              (should (equal (gethash "content" (nth 2 history)) source))
              (should (equal (openui--get (openui--get (openui--get (aref context 1) "form") "topic")
                                          "value")
                             "Emacs"))
              (should (equal (gethash "mode" (aref context 2)) "detail")))
            (openui-chat-test--delta (car requests) "root = TextContent(\"Second reply\")")
            (funcall (openui-llm--request-decoder (car requests)) "data: [DONE]\n\n")
            (should (string-search "Second reply" (buffer-string)))
            (openui-chat-test--click "Suggest a topic")
            (openui-test--wait (lambda () (= (length requests) 3)))
            (should (string-prefix-p "Suggest a topic" (openui-chat--turn-message openui-chat--active)))))
      (kill-buffer buffer))))

(ert-deftest openui-chat-tools-retry-and-cancel ()
  (let* ((calls nil)
         (buffer (openui-chat-create
                  :tools (lambda (name args resolve _reject)
                           (push (cons name args) calls)
                           (funcall resolve (openui-object "label" "Tool output"))
                           nil)
                  :tool-specs '("read" "save")))
         requests histories)
    (unwind-protect
        (with-current-buffer buffer
          (setq openui-chat--stream-function
                (lambda (messages chunk done)
                  (push messages histories)
                  (car (push (openui-llm--new-completion chunk done) requests))))
          (insert "Use my tools")
          (openui-chat-send)
          (funcall (openui-llm--request-decoder (car requests)) "data: {\"error\":{\"message\":\"Try again\"}}\n\n")
          (should (equal openui-chat--status "Error"))
          (should (string-search "Try again" (buffer-string)))
          (openui-chat-test--click "Retry")
          (should (= 1 (length openui-chat--turns)))
          (should (openui-json-equal (car histories) (cadr histories)))
          (should (string-search "## Available Tools" (gethash "content" (caar histories))))
          (openui-chat-test--delta
           (car requests)
           (concat "root = Stack([TextContent(q.label), Button(\"Write\", @Run(m))])\n"
                   "q = Query(\"read\", {}, {label: \"Pending\"})\n"
                   "m = Mutation(\"save\", {value: 42})\n"))
          (should-not calls)
          (funcall (openui-llm--request-decoder (car requests)) "data: [DONE]\n\n")
          (should (string-search "Tool output" (buffer-string)))
          (should (equal (mapcar #'car calls) '("read")))
          (openui-chat-test--click "Write")
          (should (equal (mapcar #'car calls) '("save" "read")))
          (should (= 42 (gethash "value" (cdar calls))))
          (goto-char (point-max))
          (insert "Cancel this")
          (openui-chat-send)
          (call-interactively (key-binding (kbd "C-g")))
          (should (string-search "Completion cancelled" (buffer-string)))
          (should-not openui-chat--active))
      (kill-buffer buffer))))

(ert-deftest openui-chat-patches-pause-tools-until-completion ()
  (dolist (outcome '(success failure cancel))
    (let* (request tick calls
           (tools (openui-object "read" (lambda (_) (push 'read calls) "cached")
                                 "write" (lambda (_) (push 'write calls) t)))
           (buffer (openui-chat-create :edit-mode t :tools tools)))
      (unwind-protect
          (with-current-buffer buffer
            (setq openui-chat--stream-function
                  (lambda (_history chunk done)
                    (setq request (openui-llm--new-completion chunk done))))
            (openui-chat--ask "Build" "Build")
            (let ((runtime (openui-chat--turn-runtime openui-chat--active)))
              (setf (openui-runtime-schedule runtime)
                    (lambda (_seconds callback) (setq tick callback) #'ignore))
              (openui-chat-test--delta
               request (concat "root = Stack([title,save,refresh])\ntitle = TextContent(\"Before\")\n"
                               "save = Button(\"Save\", @Run(m))\nrefresh = Button(\"Refresh\", @Run(q))\n"
                               "q = Query(\"read\", {filter:filter}, {}, 1)\nfilter = \"all\"\n"
                               "m = Mutation(\"write\", {})"))
              (funcall (openui-llm--request-decoder request) "data: [DONE]\n\n")
              (should (equal calls '(read)))
              (openui-chat--ask "Rename" "Rename")
              (openui-chat-test--delta request "title = TextContent(\"After")
              (should (string-search "Before" (buffer-string)))
              (funcall tick)
              (should-not (openui-runtime-click runtime "save"))
              (should-not (openui-runtime-click runtime "refresh"))
              (should (equal calls '(read)))
              (pcase outcome
                ('success (openui-chat-test--delta request "\")")
                          (funcall (openui-llm--request-decoder request) "data: [DONE]\n\n"))
                ('failure (openui-chat--finish openui-chat--active "Disconnected"))
                ('cancel (openui-chat-cancel)))
              (should (string-search (if (eq outcome 'success) "After" "Before") (buffer-string)))
              (should (equal calls '(read read)))
              (should (openui-runtime-click runtime "save"))
              (should (equal calls '(write read read)))))
        (kill-buffer buffer)))))

(ert-deftest openui-chat-patches-keep-native-widgets-and-form-state ()
  (let ((buffer (openui-chat-create :edit-mode t))
        request messages)
    (unwind-protect
        (with-current-buffer buffer
          (setq openui-chat--stream-function
                (lambda (history chunk done)
                  (setq messages history request (openui-llm--new-completion chunk done))))
          (openui-chat--ask "Build a form" "Build a form")
          (let* ((original openui-chat--active)
                 (view (openui-chat--turn-view original))
                 (runtime (openui-chat--turn-runtime original))
                 (source (concat "root = Stack([title, form, old])\n"
                                 "title = TextContent(\"Before\")\n"
                                 "form = Form(\"profile\", Buttons([Button(\"Save\")]), [field])\n"
                                 "field = FormControl(\"Note\", Input(\"note\"))\n"
                                 "old = TextContent(\"Remove me\")\n"))
                 (patch (concat "root = Stack([title, form])\n"
                                "title = TextContent(\"After\")\nold = null\n"))
                 widget identity region)
            (openui-chat-test--delta request source)
            (funcall (openui-llm--request-decoder request) "data: [DONE]\n\n")
            (setq widget (car widget-field-list)
                  identity (openui-element-identity (car (openui-runtime-find runtime "field")))
                  region (gethash identity (openui-view--section-regions view)))
            (should (overlayp region))
            (openui-view-edit-field (widget-field-start widget) "My note")
            (openui-chat--ask "Change the title" "Change the title")
            (should (eq (openui-chat--turn-target openui-chat--active) original))
            (should (string-search "## Edit Mode" (gethash "content" (car messages))))
            (should (string-search (concat "Current OpenUI program:\n" source)
                                   (gethash "content" (car (last messages)))))
            (openui-chat-test--delta request patch)
            (should (string-search "Before" (buffer-string)))
            (should-not (string-search "After" (buffer-string)))
            (funcall (openui-llm--request-decoder request) "data: [DONE]\n\n")
            (should (string-search "After" (buffer-string)))
            (should-not (string-search "Remove me" (buffer-string)))
            (should (eq widget (car widget-field-list)))
            (should (eq region (gethash identity (openui-view--section-regions view))))
            (should (string-search "My note" (buffer-string)))
            (should (equal (gethash "value" (gethash "note" (gethash "profile" (openui-runtime-forms runtime))))
                           "My note"))
            (should (string-search "View updated reply" (buffer-string)))
            (goto-char (point-max))
            (openui-chat-copy-source)
            (should (equal (current-kill 0) patch))
            (goto-char (openui-chat--turn-heading original))
            (should (equal (openui-chat--source-at-point) source))
            (openui-chat--ask "Try another change" "Try another change")
            (should (string-search "After" (gethash "content" (car (last messages)))))
            (openui-chat-test--delta request "title = TextContent(\"Unfinished edit\")")
            (openui-chat-cancel)
            (should (string-search "After" (buffer-string)))
            (should-not (string-search "Unfinished edit" (buffer-string)))))
      (kill-buffer buffer))))

(ert-deftest openui-chat-shows-parser-diagnostics-and-raw-source ()
  (let ((buffer (openui-chat-create))
        request
        (source "root = Stack([MysteryBox()])\n"))
    (unwind-protect
        (with-current-buffer buffer
          (setq openui-chat--stream-function
                (lambda (_messages chunk done)
                  (setq request (openui-llm--new-completion chunk done))))
          (openui-chat--ask "Generate UI" "Generate UI")
          (openui-chat-test--delta request source)
          (funcall (openui-llm--request-decoder request) "data: [DONE]\n\n")
          (should (string-search "Diagnostics" (buffer-string)))
          (should (string-search "unknown-component" (buffer-string)))
          (save-window-excursion
            (openui-chat-view-source)
            (unwind-protect
                (progn (should (derived-mode-p 'special-mode))
                       (should (equal (buffer-string) source)))
              (kill-buffer (current-buffer)))))
      (kill-buffer buffer))))

(provide 'openui-chat-test)
;;; openui-chat-test.el ends here
