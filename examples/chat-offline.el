;;; chat-offline.el --- Replay an SSE recording in OpenUI Chat -*- lexical-binding: t; -*-

;;; Commentary:
;; Run M-x openui-chat-offline to see the recording in a native chat buffer.
;; In batch Emacs, call the same command to print the finished transcript.

;;; Code:

(require 'openui-chat)

(defun openui-chat-offline--stream (_messages on-chunk on-done)
  "Deliver the bundled SSE recording to ON-CHUNK and ON-DONE."
  (let* ((file (expand-file-name "examples/chat-offline.sse" openui--package-directory))
         (bytes (openui-read-file file t))
         (request (openui-llm--new-completion on-chunk on-done))
         (offset 0)
         timer)
    (openui-llm--http-response request 200 "text/event-stream")
    (setf (openui-llm--request-cleanup request) (lambda () (when timer (cancel-timer timer))))
    (cl-labels ((pump ()
                  (let ((end (min (+ offset 45) (length bytes))))
                    (openui-llm--body request (substring bytes offset end))
                    (setq offset end))
                  (unless (openui-llm--request-closed request)
                    (if (= offset (length bytes))
                        (openui-llm--end request)
                      (setq timer (run-at-time 0.05 nil #'pump))))))
      (setq timer (run-at-time 0 nil #'pump)))
    request))

;;;###autoload
(defun openui-chat-offline ()
  "Replay a recorded completion in a new Offline replay chat."
  (interactive)
  (let ((buffer (openui-chat-create :tools nil :edit-mode nil)))
    (with-current-buffer buffer
      (setq openui-chat--label "Offline replay"
            openui-chat--stream-function #'openui-chat-offline--stream)
      (rename-buffer "*OpenUI Offline replay*" t)
      (openui-chat--ask "Show café orders by day." "Show café orders by day."))
    (if noninteractive
        (unwind-protect
            (with-current-buffer buffer
              (let ((deadline (+ (float-time) 10)))
                (while (and openui-chat--active (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (unless (equal openui-chat--status "Done")
                (error "Offline replay did not finish successfully"))
              (princ (concat (openui-chat--header) "\n\n" (buffer-string))))
          (kill-buffer buffer))
      (pop-to-buffer buffer))))

(provide 'openui-chat-offline)
;;; chat-offline.el ends here
