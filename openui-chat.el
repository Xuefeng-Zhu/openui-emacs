;;; openui-chat.el --- Interactive OpenUI conversation buffers -*- lexical-binding: t; -*-

;;; Commentary:
;; Stream assistant replies into native OpenUI views alongside the transcript
;; and route UI actions back into the conversation.

;;; Code:

(require 'openui-llm)
(require 'openui-prompt)
(require 'openui-render)

(defvar openui-chat-tools nil
  "Tool implementations for new OpenUI chats.
Use a hash table from name to synchronous function, or a callback-based
provider as accepted by `openui-runtime-create'.")

(defvar openui-chat-tool-specs nil
  "Tool names or descriptors passed to the system prompt for new chats.
See `openui-prompt-generate' for the descriptor shape.")

(cl-defstruct openui-chat--turn
  "One user message and its assistant reply in the transcript."
  message parser source runtime view footer footer-end error complete request)

(defvar-local openui-chat--library nil)
(defvar-local openui-chat--tools nil)
(defvar-local openui-chat--tool-specs nil)
(defvar-local openui-chat--functions nil)
(defvar-local openui-chat--turns nil)
(defvar-local openui-chat--active nil)
(defvar-local openui-chat--status nil)
(defvar-local openui-chat--composer nil)
(defvar-local openui-chat--draft nil)
(defvar-local openui-chat--label "OpenUI Chat")
(defvar-local openui-chat--stream-function #'openui-llm-stream)

(defun openui-chat--header ()
  "Show the chat label and current request status."
  (concat openui-chat--label
          (when openui-chat--status (concat "   " openui-chat--status))))

(defun openui-chat--insert (text &optional face)
  "Insert immutable transcript TEXT with optional FACE."
  (insert (propertize text 'read-only t 'rear-nonsticky t 'face face)))

(defun openui-chat--write-status (turn)
  "Update the error and Retry control for TURN."
  (let ((inhibit-read-only t) (inhibit-modification-hooks t))
    (save-excursion
      (goto-char (openui-chat--turn-footer turn))
      (delete-region (point) (openui-chat--turn-footer-end turn))
      (when-let ((error-text (openui-chat--turn-error turn)))
        (openui-chat--insert (concat error-text "\n") 'openui-error)
        (when (eq turn (car openui-chat--turns))
          (openui-render-button "Retry" #'openui-chat-retry)
          (add-text-properties (line-beginning-position) (point)
                               '(read-only t rear-nonsticky t))
          (openui-chat--insert "\n")))
      (set-marker (openui-chat--turn-footer-end turn) (point)))))

(defun openui-chat--append (display message)
  "Insert DISPLAY and an empty assistant reply for user MESSAGE."
  (let* ((tools openui-chat--tools)
         (runtime (openui-runtime-create openui-chat--library
                                         :functions openui-chat--functions
                                         :provider (when (functionp tools) tools)
                                         :tools (when (hash-table-p tools) tools)
                                         :on-event (apply-partially #'openui-chat--event (current-buffer))))
         (turn (make-openui-chat--turn :message message :runtime runtime))
         (inhibit-read-only t) (inhibit-modification-hooks t))
    (save-excursion
      (goto-char openui-chat--composer)
      (openui-chat--insert "You\n" 'openui-heading)
      (openui-chat--insert (concat display "\n\n"))
      (openui-chat--insert "Assistant\n" 'openui-heading)
      (setf (openui-chat--turn-view turn) (openui-view--embed runtime (point)))
      (openui-chat--insert "\n")
      (setf (openui-chat--turn-footer turn) (point-marker)
            (openui-chat--turn-footer-end turn) (point-marker))
      (openui-chat--insert "\n"))
    (let ((previous (car openui-chat--turns)))
      (push turn openui-chat--turns)
      (when (and previous (openui-chat--turn-error previous))
        (openui-chat--write-status previous)))
    turn))

(defun openui-chat--messages (turn)
  "Build the request messages for TURN from the chat history."
  (let* ((specs (or openui-chat--tool-specs
                    (and (hash-table-p openui-chat--tools)
                         (sort (hash-table-keys openui-chat--tools) #'string<))))
         (system (openui-prompt-generate openui-chat--library :tools (and openui-chat--tools specs)
                                          :tool-calls openui-chat--tools))
         (history (list (openui-object "role" "system" "content" system)))
         (message (openui-chat--turn-message turn))
         errors)
    (dolist (previous (reverse openui-chat--turns))
      (when (openui-chat--turn-complete previous)
        (push (openui-object "role" "user" "content" (openui-chat--turn-message previous)) history)
        (push (openui-object "role" "assistant" "content" (openui-chat--turn-source previous)) history)
        (setq errors (openui-frame-errors (openui-runtime-frame (openui-chat--turn-runtime previous))))))
    (when errors
      (setq message (concat message "\n\nOpenUI diagnostics from the previous reply = "
                            (openui-prompt--json (vconcat errors)))))
    (nreverse (cons (openui-object "role" "user" "content" message) history))))

(defun openui-chat--chunk (turn delta)
  "Feed DELTA into the active TURN and repaint its native view."
  (let ((parser (openui-chat--turn-parser turn)))
    (openui-runtime-load (openui-chat--turn-runtime turn) (openui-parser-push parser delta))))

(defun openui-chat--finish (turn failure)
  "Finish active TURN with FAILURE, or finalize a successful reply."
  (let* ((parser (openui-chat--turn-parser turn))
         (runtime (openui-chat--turn-runtime turn))
         (text (decode-coding-string (openui-parser-bytes parser) 'utf-8-unix)))
    (setq openui-chat--active nil)
    (setf (openui-chat--turn-source turn) (openui--marker-content text t))
    (unless failure
      (condition-case err
          (openui-runtime-load runtime (openui-parser-finish parser))
        (error (setq failure (error-message-string err)))))
    (setf (openui-chat--turn-error turn) failure
          (openui-chat--turn-complete turn) (not failure)
          (openui-chat--turn-request turn) nil)
    (setq openui-chat--status (if failure "Error" "Done"))
    (openui-chat--write-status turn)
    (force-mode-line-update)))

(defun openui-chat--deliver (buffer turn callback data)
  "In BUFFER, apply CALLBACK with DATA while TURN is active."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq turn openui-chat--active)
        (funcall callback turn data)))))

(defun openui-chat--begin (turn)
  "Send TURN and initialize its live response."
  (let ((buffer (current-buffer))
        (parser (openui-parser-create openui-chat--library)))
    (setf (openui-chat--turn-error turn) nil
          (openui-chat--turn-parser turn) parser)
    (setq openui-chat--active turn openui-chat--status "Streaming…")
    (openui-chat--write-status turn)
    (force-mode-line-update)
    (condition-case err
        (progn
          (openui-runtime-load (openui-chat--turn-runtime turn) (openui-parser-push parser ""))
          (let ((request
                 (funcall openui-chat--stream-function (openui-chat--messages turn)
                          (apply-partially #'openui-chat--deliver buffer turn #'openui-chat--chunk)
                          (apply-partially #'openui-chat--deliver buffer turn #'openui-chat--finish))))
            (when (eq openui-chat--active turn)
              (setf (openui-chat--turn-request turn) request))))
      (error (openui-chat--deliver buffer turn #'openui-chat--finish (error-message-string err)))
      (quit (openui-chat--deliver buffer turn #'openui-chat--finish "Completion cancelled")))))

(defun openui-chat--ask (display message)
  "Display user input DISPLAY and send MESSAGE in a new turn."
  (when openui-chat--active (user-error "A reply is already streaming"))
  (when (string-blank-p display) (user-error "Enter a prompt"))
  (openui-chat--begin (openui-chat--append display message)))

(defun openui-chat--continue (buffer event)
  "Continue the chat in BUFFER using the assistant action EVENT."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (derived-mode-p 'openui-chat-mode)
        (if openui-chat--active
            (message "A reply is already streaming")
          (let* ((label (gethash "humanFriendlyMessage" event))
                 (context (openui--get (gethash "params" event) "context"))
                 (values (vconcat (list (concat "User clicked: " label) (gethash "formState" event))
                                  (when context (list context)))))
            (openui-chat--ask label (concat label "\ncontext and form values = "
                                           (openui-prompt--json values)))))))))

(defun openui-chat--event (buffer event)
  "Handle runtime EVENT for a rendered reply in BUFFER."
  (pcase (gethash "type" event)
    ("open_url" (openui-render--browse (openui--get (gethash "params" event) "url")))
    ("continue_conversation"
     ;; Let the action plan finish before starting another turn.
     (run-at-time 0 nil #'openui-chat--continue buffer event))))

(defun openui-chat-send ()
  "Send the current prompt and clear the composer."
  (interactive)
  (when openui-chat--active (user-error "A reply is already streaming"))
  (let ((prompt (string-trim (buffer-substring-no-properties openui-chat--draft (point-max)))))
    (when (string-empty-p prompt) (user-error "Enter a prompt"))
    (delete-region openui-chat--draft (point-max))
    (openui-chat--ask prompt prompt)
    (goto-char (point-max))))

(defun openui-chat-retry ()
  "Retry the latest failed assistant reply in place."
  (interactive)
  (let ((turn (car openui-chat--turns)))
    (unless (and turn (openui-chat--turn-error turn) (not openui-chat--active))
      (user-error "There is no failed reply to retry"))
    (openui-chat--begin turn)))

(defun openui-chat-cancel ()
  "Cancel the current chat completion, or quit if the chat is idle."
  (interactive)
  (if-let ((turn openui-chat--active))
      (if-let ((request (openui-chat--turn-request turn)))
          (openui-llm-cancel request)
        (openui-chat--finish turn "Completion cancelled"))
    (keyboard-quit)))

(defun openui-chat--return ()
  "Activate a control or send text from the composer."
  (interactive)
  (if (>= (point) openui-chat--draft)
      (openui-chat-send)
    (openui-view-activate)))

(defun openui-chat--close ()
  "Release the conversation's runtimes and pending completion."
  (let ((turn openui-chat--active))
    (setq openui-chat--active nil)
    (when-let ((request (and turn (openui-chat--turn-request turn))))
      (openui-llm-cancel request)))
  (dolist (turn openui-chat--turns)
    (setf (openui-view--section-buffer (openui-chat--turn-view turn)) nil)
    (openui-runtime-close (openui-chat--turn-runtime turn))))

(defvar-keymap openui-chat-mode-map
  :doc "Keymap for the native OpenUI conversation."
  "C-c C-c" #'openui-chat-send
  "C-c C-r" #'openui-chat-retry
  "C-g" #'openui-chat-cancel
  "RET" #'openui-chat--return
  "<return>" #'openui-chat--return
  "C-j" #'newline
  "d" #'self-insert-command
  "g" #'self-insert-command)

(define-derived-mode openui-chat-mode openui-view-mode "OpenUI Chat"
  "Major mode for composing prompts and interacting with OpenUI replies."
  (setq-local header-line-format '(:eval (openui-chat--header)))
  (let ((start (point)))
    (openui-chat--insert "Prompt\n" 'openui-heading)
    (setq-local openui-chat--composer (copy-marker start t)))
  (setq-local openui-chat--draft (point-marker))
  (add-hook 'change-major-mode-hook #'openui-chat--close nil t)
  (add-hook 'kill-buffer-hook #'openui-chat--close nil t))

;;;###autoload
(cl-defun openui-chat-create (&key library (tools openui-chat-tools)
                                  (tool-specs openui-chat-tool-specs) functions)
  "Create a chat buffer for LIBRARY with optional host integrations.
TOOLS and TOOL-SPECS default to the corresponding chat variables.
FUNCTIONS maps custom library function names to their implementations."
  (let ((buffer (generate-new-buffer "*OpenUI Chat*")))
    (with-current-buffer buffer
      (openui-chat-mode)
      (setq openui-chat--library (or library (openui-library-default))
            openui-chat--tools tools openui-chat--tool-specs tool-specs
            openui-chat--functions functions))
    buffer))

;;;###autoload
(defun openui-chat ()
  "Open a new conversation with the configured OpenUI model."
  (interactive)
  (pop-to-buffer (openui-chat-create)))

(provide 'openui-chat)
;;; openui-chat.el ends here
