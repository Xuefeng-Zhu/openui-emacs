;;; openui-llm-test.el --- Offline tests for completion streaming -*- lexical-binding: t; -*-

;;; Commentary:
;; Test bytewise decoding and both HTTP transports against a loopback server.

;;; Code:

(require 'ert)
(require 'openui-llm)

(ert-deftest openui-llm-sse-decoder-bytewise ()
  (let* ((source (encode-coding-string
                  "\ufeff:data ignored\r\nevent: message\ndata: hé🚀\rdata: second\r\n\r\nid: 7\ndata\n\ndata: [DONE]"
                  'utf-8-unix))
         events
         (feed (openui-llm-sse-decoder (lambda (data) (push data events)))))
    (dotimes (index (length source))
      (funcall feed (substring source index (1+ index))))
    (funcall feed nil)
    (should (equal (nreverse events) '("hé🚀\nsecond" "" "[DONE]")))))

(defun openui-llm-test--wait (predicate)
  "Process events until PREDICATE succeeds or fail the test."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

(defun openui-llm-test--serve (respond exercise)
  "Capture a POST, call RESPOND, and run EXERCISE with the local URL.
RESPOND receives the client and request body."
  (let (clients
        (process-environment (copy-sequence process-environment))
        (url-proxy-services '(("no_proxy" . ".*")))
        (server (make-network-process :name "openui-sse-test" :server t
                                      :host "127.0.0.1" :service t :family 'ipv4
                                      :coding 'binary :noquery t)))
    (dolist (key '("NO_PROXY" "no_proxy"))
      (setenv key "127.0.0.1"))
    (unwind-protect
        (progn
          (set-process-filter
           server
           (lambda (client bytes)
             (cl-pushnew client clients)
             (let ((request (concat (process-get client 'request) bytes))
                   (case-fold-search t))
               (process-put client 'request request)
               (when (and (not (process-get client 'responded))
                          (string-match "\\`POST /v1/chat/completions HTTP/1\\.[01]\r\n" request)
                          (string-match "\r\nContent-Length: \\([0-9]+\\)" request))
                 (let ((size (string-to-number (match-string 1 request))))
                   (when (and (string-match "\r\n\r\n" request)
                              (>= (- (length request) (match-end 0)) size))
                     (let ((body (substring request (match-end 0))))
                       (process-put client 'responded t)
                       (funcall respond client body))))))))
          (funcall exercise (format "http://127.0.0.1:%d/v1" (process-contact server :service))))
      (mapc #'delete-process clients)
      (delete-process server))))

(defun openui-llm-test--chunk (client data)
  "Write a chunk with DATA to the HTTP CLIENT."
  (let ((bytes (encode-coding-string data 'utf-8-unix)))
    (process-send-string client (concat (format "%x\r\n" (length bytes)) bytes "\r\n"))))

(defun openui-llm-test--stream (transport)
  "Exercise TRANSPORT through a chunked loopback SSE response."
  (let ((openui-llm-transport transport) (openui-llm-api-key (lambda () "test-secret"))
        (openui-llm-timeout 4) (openui-llm-model "test-model")
        client request chunks completed)
    (openui-llm-test--serve
     (lambda (connection body)
       (setq client connection request (openui-json-parse (decode-coding-string body 'utf-8-unix)))
       (process-send-string client (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                           "Transfer-Encoding: chunked\r\n\r\n"))
       (openui-llm-test--chunk client "data: {\"choices\":[{\"delta\":{\"content\":\"hé🚀\"}}]}\r\n\r\n"))
     (lambda (endpoint)
       (let* ((openui-llm-base-url endpoint)
              (handle (openui-llm-stream
                      (list (openui-object "role" "user" "content" "hé🚀 \" \\"))
                      (lambda (delta) (push delta chunks))
                      (lambda (error) (push error completed)))))
         (unwind-protect
             (progn
               (openui-llm-test--wait (lambda () (or chunks completed)))
               (should (equal chunks '("hé🚀")))
               (should-not completed)
               (should (equal (gethash "model" request) "test-model"))
               (should (eq (gethash "stream" request) t))
               (should (equal (gethash "content" (aref (gethash "messages" request) 0)) "hé🚀 \" \\"))
               (should (string-match-p "Authorization: Bearer test-secret" (process-get client 'request)))
               (openui-llm-test--chunk client "data: {\"choices\":[{\"delta\":{\"content\":\" world\"}}]}\n\n")
               (openui-llm-test--chunk client "data: [DONE]\n\n")
               (openui-llm-test--wait (lambda () completed))
               (should (equal completed '(nil)))
               (should (equal chunks '(" world" "hé🚀"))))
           (openui-llm-cancel handle)))))))

(ert-deftest openui-llm-curl-streams-loopback ()
  (skip-unless (executable-find "curl"))
  (openui-llm-test--stream 'curl))

(ert-deftest openui-llm-url-streams-loopback ()
  (openui-llm-test--stream 'url))

(ert-deftest openui-llm-http-errors-and-cancellation ()
  (let ((openui-llm-transport 'url) (openui-llm-api-key nil)
        (openui-llm-timeout 4) completed client)
    (openui-llm-test--serve
     (lambda (connection _body)
       (setq client connection)
       (unless completed
         (process-send-string connection
                              (concat "HTTP/1.1 429 Too Many Requests\r\nContent-Type: application/json\r\n"
                                      "Connection: close\r\n\r\n{\"error\":{\"message\":\"Try later\"}}"))
         (process-send-eof connection)))
     (lambda (endpoint)
       (let ((openui-llm-base-url endpoint))
         (openui-llm-stream nil (lambda (_) (ert-fail "Unexpected delta"))
                          (lambda (error) (push error completed)))
       (openui-llm-test--wait (lambda () completed))
       (should (equal completed '("HTTP 429: Try later")))
       (setq client nil)
       (let ((request (openui-llm-stream nil #'ignore (lambda (error) (push error completed)))))
         (openui-llm-test--wait (lambda () client))
         (openui-llm-cancel request)
         (openui-llm-cancel request)
         (should (equal completed '("Completion cancelled" "HTTP 429: Try later")))
         (should-not openui-llm--requests)))))))

(provide 'openui-llm-test)
;;; openui-llm-test.el ends here
