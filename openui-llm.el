;;; openui-llm.el --- Asynchronous OpenAI-compatible completions -*- lexical-binding: t; -*-

;;; Commentary:
;; Send chat messages to an OpenAI-compatible endpoint and decode its SSE
;; response.  Curl is preferred when available, with url.el as a fallback.

;;; Code:

(require 'auth-source)
(require 'url)
(require 'url-http)
(require 'openui-library)

(defvar url-http-end-of-headers)
(defvar url-http-response-status)
(defvar url-http-content-type)
(defvar url-http-transfer-encoding)
(defvar url-http-chunked-length)
(defvar url-http-chunked-start)

(defcustom openui-llm-base-url "https://api.tokenfactory.nebius.com/v1"
  "Base URL for OpenAI-compatible chat completions."
  :type 'string
  :group 'openui)

(defcustom openui-llm-model "Qwen/Qwen3-30B-A3B-Instruct-2507"
  "Provider model identifier sent with chat completions."
  :type 'string
  :group 'openui)

(defcustom openui-llm-api-key #'openui-llm-auth-source-key
  "API key, or a function of no arguments returning a key or nil.
The default function looks up the host of `openui-llm-base-url' in
Auth Source.  Nil permits unauthenticated requests."
  :type '(choice (const :tag "Auth Source lookup" openui-llm-auth-source-key)
                 (function :tag "Key function") (string :tag "API key")
                 (const :tag "Unauthenticated" nil))
  :group 'openui)

(defcustom openui-llm-transport 'auto
  "HTTP transport for OpenUI completions."
  :type '(choice (const :tag "Prefer curl" auto) (const curl) (const url))
  :group 'openui)

(defcustom openui-llm-timeout 90
  "Maximum completion request time in seconds."
  :type 'number
  :group 'openui)

(cl-defstruct (openui-llm--request (:constructor openui-llm--make-request))
  "One completion and its transport lifecycle."
  decoder on-chunk on-done cleanup closed received stopped
  status sse headers error-body)

(defvar openui-llm--requests nil
  "Active completions, most recent first.")

(defun openui-llm-auth-source-key ()
  "Find the API secret for the configured completion host."
  (when-let* ((host (url-host (url-generic-parse-url openui-llm-base-url)))
              (entry (car (auth-source-search :host host :require '(:secret) :max 1)))
              (secret (plist-get entry :secret)))
    (if (functionp secret) (funcall secret) secret)))

(defun openui-llm-sse-decoder (emit)
  "Return a decoder feeding complete SSE data payloads to EMIT.
Call the decoder with unibyte UTF-8 chunks or decoded text.  Call it
with nil at EOF to flush the final event."
  (let ((tail "") data (first-line t))
    (cl-labels ((line (bytes)
                  (let ((line (decode-coding-string bytes 'utf-8-unix)))
                    (when first-line
                      (setq first-line nil)
                      (when (string-prefix-p "\ufeff" line) (setq line (substring line 1))))
                    (cond
                     ((string-empty-p line)
                      (when data
                        (funcall emit (string-join (nreverse data) "\n"))
                        (setq data nil)))
                     ((equal line "data") (push "" data))
                     ((string-prefix-p "data:" line)
                      (push (substring line (if (string-prefix-p "data: " line) 6 5))
                            data))))))
      (lambda (chunk)
        (let ((bytes (concat tail (if (multibyte-string-p chunk)
                                      (encode-coding-string chunk 'utf-8-unix)
                                    chunk)))
              (start 0))
          (while (and (string-match "[\r\n]" bytes start)
                      (let ((end (match-beginning 0)))
                        (unless (and chunk (= end (1- (length bytes))) (= (aref bytes end) ?\r))
                          (let ((line-start start))
                            (setq start (+ end (if (and (= (aref bytes end) ?\r)
                                                     (< (1+ end) (length bytes))
                                                     (= (aref bytes (1+ end)) ?\n))
                                                2 1)))
                            (line (substring bytes line-start end)))
                          t))))
          (setq tail (substring bytes start))
          (unless chunk
            (unless (string-empty-p tail) (line tail))
            (setq tail "")
            (line "")))))))

(defun openui-llm--finish (request failure)
  "End REQUEST once and pass FAILURE, if any, to its callback."
  (unless (openui-llm--request-closed request)
    (setf (openui-llm--request-closed request) t)
    (setq openui-llm--requests (delq request openui-llm--requests))
    (when-let* ((cleanup (openui-llm--request-cleanup request)))
      (funcall cleanup))
    (funcall (openui-llm--request-on-done request) failure)))

(defun openui-llm--provider-error (event)
  "Return the provider error text from JSON EVENT."
  (when-let* ((failure (openui--get event "error")))
    (unless (eq failure :null)
      (let ((message (if (hash-table-p failure) (gethash "message" failure) failure)))
        (if (stringp message) message "Provider returned a completion error")))))

(defun openui-llm--complete (request)
  "Report normal completion for REQUEST if it produced text."
  (openui-llm--finish request (unless (openui-llm--request-received request)
                               "Completion returned no text")))

(defun openui-llm--event (request data)
  "Publish the content or error in SSE DATA for REQUEST."
  (unless (openui-llm--request-closed request)
    (if (equal (string-trim data) "[DONE]")
        (openui-llm--complete request)
      (let* ((event (ignore-errors (openui-json-parse data)))
             (error-text (openui-llm--provider-error event)))
        (cond
         ((not (hash-table-p event))
          (openui-llm--finish request "Invalid JSON event in completion stream"))
         (error-text (openui-llm--finish request error-text))
         (t
          (let ((choices (gethash "choices" event)))
            (when (vectorp choices)
              (seq-doseq (choice choices)
                (when (and (not (openui-llm--request-closed request))
                           (equal (openui--get choice "index" 0) 0))
                  (let ((delta (openui--get (openui--get choice "delta") "content"))
                        (reason (openui--get choice "finish_reason")))
                    (when (and (stringp delta) (not (string-empty-p delta)))
                      (setf (openui-llm--request-received request) t)
                      (funcall (openui-llm--request-on-chunk request) delta))
                    (when (stringp reason)
                      (if (equal reason "stop")
                          (setf (openui-llm--request-stopped request) t)
                        (openui-llm--finish request (concat "Completion ended with " reason)))))))))))))))

(defun openui-llm--new-completion (on-chunk on-done)
  "Create a completion with ON-CHUNK and ON-DONE callbacks."
  (let ((request (openui-llm--make-request :on-chunk on-chunk :on-done on-done)))
    (setf (openui-llm--request-decoder request)
          (openui-llm-sse-decoder (apply-partially #'openui-llm--event request)))
    request))

(defun openui-llm--http-response (request status media)
  "Set HTTP STATUS and content type MEDIA for REQUEST."
  (setf (openui-llm--request-status request) status
        (openui-llm--request-sse request)
        (and (<= 200 status 299)
             (or (not media) (string-prefix-p "text/event-stream" (downcase media))))))

(defun openui-llm--body (request bytes)
  "Consume response BYTES for REQUEST."
  (unless (openui-llm--request-closed request)
    (if (openui-llm--request-sse request)
        (funcall (openui-llm--request-decoder request) bytes)
      (let* ((body (openui-llm--request-error-body request))
             (remaining (- 65536 (length body))))
        (when (> remaining 0)
          (setf (openui-llm--request-error-body request)
                (concat body (substring bytes 0 (min remaining (length bytes))))))))))

(defun openui-llm--end (request &optional transport-error)
  "Finalize REQUEST after EOF or TRANSPORT-ERROR."
  (unless (openui-llm--request-closed request)
    (let ((status (openui-llm--request-status request)))
      (cond
       ((and status (not (openui-llm--request-sse request)))
        (let* ((body (string-trim (decode-coding-string (or (openui-llm--request-error-body request) "")
                                                       'utf-8-unix)))
               (message (or (openui-llm--provider-error (ignore-errors (openui-json-parse body)))
                            (unless (string-empty-p body) (truncate-string-to-width body 500)))))
          (openui-llm--finish request
                             (format "HTTP %d%s" status (if message (concat ": " message) "")))))
       (transport-error (openui-llm--finish request transport-error))
       (t
        (funcall (openui-llm--request-decoder request) nil)
        (cond
         ((openui-llm--request-stopped request) (openui-llm--complete request))
         (t (openui-llm--finish request "Completion stream ended before the provider finished"))))))))

(defun openui-llm--curl-filter (request bytes)
  "Read HTTP response headers and body in BYTES for REQUEST."
  (unless (openui-llm--request-closed request)
    (let ((case-fold-search t))
      (unless (openui-llm--request-status request)
        (setq bytes (concat (openui-llm--request-headers request) bytes))
        (while (and (not (openui-llm--request-status request))
                    (string-match "\r?\n\r?\n" bytes))
          (let ((head (substring bytes 0 (match-beginning 0))))
            (setq bytes (substring bytes (match-end 0)))
            (if (not (string-match "\\`HTTP/[^ ]+ +\\([0-9][0-9][0-9]\\)" head))
                (openui-llm--finish request "Invalid completion HTTP response")
              (let ((status (string-to-number (match-string 1 head))))
                (when (>= status 200)
                  (openui-llm--http-response
                   request status
                   (when (string-match "^Content-Type:[ \t]*\\([^\r\n]+\\)" head)
                     (match-string 1 head))))))))
        (unless (openui-llm--request-status request)
          (if (> (length bytes) 65536)
              (openui-llm--finish request "Completion HTTP headers are too large")
            (setf (openui-llm--request-headers request) bytes))))
      (when (openui-llm--request-status request)
        (setf (openui-llm--request-headers request) nil)
        (openui-llm--body request bytes)))))

(defun openui-llm--curl-quote (text)
  "Quote TEXT for a curl config file value."
  (concat "\"" (replace-regexp-in-string (rx (in "\\\"")) "\\\\\\&" text) "\""))

(defun openui-llm--curl (request endpoint payload headers)
  "Start curl for REQUEST to ENDPOINT, with PAYLOAD and HEADERS."
  (let ((stderr (generate-new-buffer " *OpenUI curl stderr*")) process)
    (setf (openui-llm--request-cleanup request)
          (lambda ()
            (when (process-live-p process) (delete-process process))
            (kill-buffer stderr)))
    (setq process
          (make-process
           :name "openui-llm" :command (list "curl" "--disable" "--no-buffer" "--silent" "--show-error"
                                             "--include" "--suppress-connect-headers" "--proto" "=http,https"
                                             "--max-time" (number-to-string openui-llm-timeout)
                                             "--config" "-" "--url" endpoint)
           :connection-type 'pipe :coding 'binary :noquery t :stderr stderr
           :filter (lambda (_process bytes) (openui-llm--curl-filter request bytes))
           :sentinel
           (lambda (process _event)
             (when (and (not (process-live-p process)) (not (openui-llm--request-closed request)))
               (openui-llm--end
                request (unless (zerop (process-exit-status process))
                          (let ((detail (with-current-buffer stderr
                                          (string-trim (buffer-string)))))
                            (format "curl exited with status %d%s" (process-exit-status process)
                                    (if (string-empty-p detail) "" (concat ": " detail))))))))))
    (process-send-string
     process
     (encode-coding-string
      (concat (mapconcat (lambda (header)
                           (concat "header = " (openui-llm--curl-quote
                                                (concat (car header) ": " (cdr header)))))
                         headers "\n")
              "\ndata-binary = " (openui-llm--curl-quote payload) "\n")
      'utf-8-unix))
    (process-send-eof process)))

(defun openui-llm--url (request endpoint payload headers)
  "Start url.el for REQUEST to ENDPOINT, with PAYLOAD and HEADERS."
  (let ((url-request-method "POST")
        (url-request-data (encode-coding-string payload 'utf-8-unix))
        (url-request-extra-headers (cons '("Connection" . "close") headers))
        (url-max-redirections 0)
        (offset nil) (started (float-time)) buffer timer)
    (cl-labels ((drain (final)
                  (when (and url-http-end-of-headers (not (openui-llm--request-closed request)))
                    (unless offset
                      (setq offset (1+ url-http-end-of-headers))
                      (openui-llm--http-response request (or url-http-response-status 500)
                                                url-http-content-type))
                    ;; url.el deletes chunk framing as it parses it.  Leave any
                    ;; trailing CRLF or incomplete chunk size for its filter.
                    (let ((end (cond
                                ((or final (not (equal url-http-transfer-encoding "chunked")))
                                 (point-max))
                                (url-http-chunked-start
                                 (min (point-max) (+ url-http-chunked-start url-http-chunked-length)))
                                (t offset))))
                      (when (> end offset)
                        (let ((bytes (buffer-substring-no-properties offset end)))
                          (setq offset end)
                          (openui-llm--body request bytes)))))))
      (setf (openui-llm--request-cleanup request)
            (lambda ()
              (when timer (cancel-timer timer))
              (when (buffer-live-p buffer)
                (when-let* ((process (get-buffer-process buffer)))
                  (delete-process process))
                (kill-buffer buffer))))
      (setq buffer
            (url-retrieve endpoint
                          (lambda (status)
                            (unless (openui-llm--request-closed request)
                              (drain t)
                              (openui-llm--end request
                                               (when-let* ((failure (plist-get status :error)))
                                                 (error-message-string failure)))))
                          nil t t))
      (unless (openui-llm--request-closed request)
        (unless (buffer-live-p buffer) (error "URL transport could not start the completion"))
        (with-current-buffer buffer (setq-local url-max-redirections 0))
        (setq timer
              (run-at-time 0.02 0.02
                           (lambda ()
                             (cond
                              ((> (- (float-time) started) openui-llm-timeout)
                               (openui-llm--finish request "Completion request timed out"))
                              ((buffer-live-p buffer)
                               (with-current-buffer buffer (drain nil)))
                              (t (openui-llm--finish request "Completion connection closed"))))))))))

;;;###autoload
(defun openui-llm-stream (messages on-chunk on-done)
  "Stream MESSAGES to the configured chat completions endpoint.
MESSAGES is a sequence of JSON objects containing role and content.
Call ON-CHUNK with each text delta, then ON-DONE once with nil on
success or an error string.  Return a request for `openui-llm-cancel'."
  (let ((request (openui-llm--new-completion on-chunk on-done)))
    (push request openui-llm--requests)
    (condition-case err
        (let* ((base (url-generic-parse-url openui-llm-base-url))
               (endpoint (concat (string-trim-right openui-llm-base-url "/+") "/chat/completions"))
               (key (if (functionp openui-llm-api-key) (funcall openui-llm-api-key) openui-llm-api-key))
               (payload (json-serialize (openui-object "model" openui-llm-model "stream" t
                                                      "messages" (vconcat messages))))
               (headers '(("Accept" . "text/event-stream") ("Content-Type" . "application/json"))))
          (unless (and (member (url-type base) '("http" "https"))
                       (url-host base) (not (url-user base))
                       (not (string-match-p (rx (in "?#")) openui-llm-base-url)))
            (error "Set an HTTP or HTTPS base URL for OpenUI completions"))
          (when key
            (unless (and (stringp key) (not (string-match-p (rx cntrl) key)))
              (error "Invalid OpenUI API key"))
            (unless (string-empty-p key)
              (push (cons "Authorization" (concat "Bearer " key)) headers)))
          (if (or (eq openui-llm-transport 'curl)
                  (and (eq openui-llm-transport 'auto) (executable-find "curl")))
              (openui-llm--curl request endpoint payload headers)
            (openui-llm--url request endpoint payload headers)))
      (error (openui-llm--finish request (error-message-string err)))
      (quit (openui-llm-cancel request) (signal (car err) (cdr err))))
    request))

;;;###autoload
(defun openui-llm-cancel (&optional request)
  "Cancel REQUEST, defaulting to the most recent active completion."
  (interactive)
  (when-let* ((request (or request (car openui-llm--requests))))
    (openui-llm--finish request "Completion cancelled")))

(provide 'openui-llm)
;;; openui-llm.el ends here
