(in-package #:llm-protocol-anthropic)

;;; 0.7.0 — typed errors (#7), like llm-protocol-openai 0.8.0.
;;;
;;; HTTP errors. %DECODE signals (MAKE-LLM-HTTP-ERROR status :body :message
;;;   <error.message, else "HTTP <status>"> :retry-after <Retry-After>
;;;   :provider "anthropic" :url <base URL> :model <the request's model>), so
;;;   429 → LLM-RATE-LIMITED, 529 / overloaded_error → LLM-OVERLOADED, 401 /
;;;   403 → LLM-AUTH-ERROR, 404 → LLM-NOT-FOUND, 400 / 413 + overflow text →
;;;   LLM-CONTEXT-OVERFLOW. Restarts RETRY and USE-VALUE (a decoded object in
;;;   place of the body). The API key (8 characters or more) is scrubbed from
;;;   the message and body.
;;;
;;; Retry-After. The raw header (seconds or an HTTP date); a custom
;;;   :REQUEST-FN may return seconds. MAKE-LLM-HTTP-ERROR parses it.
;;;
;;; Stream `error` event (a failure after the stream started): overloaded_error
;;;   → LLM-OVERLOADED (529); rate_limit_error → LLM-RATE-LIMITED (429);
;;;   invalid_request_error with overflow text → LLM-CONTEXT-OVERFLOW (400);
;;;   anything else status 500, retryable.
;;;
;;; Transport. Inside %REQUEST and while a stream is read, http-protocol
;;;   transport failures become llm-protocol/http's dual-typed
;;;   LLM-TRANSPORT-ERRORs (provider "anthropic", the base URL, key scrubbed).
;;;   The caller's ON-PART runs outside that scope (%EMIT-PART).

(defun %scrub-api-key (backend text)
  "TEXT with BACKEND's exact API key replaced by \"[redacted]\". A key shorter
than 8 characters is left alone; anything that is not a string is returned as
given."
  (let ((key (and backend (anthropic-api-key backend))))
    (if (and (stringp text) (stringp key) (>= (length key) 8) (search key text))
        (with-output-to-string (out)
          (loop for start = 0 then (+ hit (length key))
                for hit = (search key text :start2 start)
                do (write-string text out :start start :end hit)
                while hit
                do (write-string "[redacted]" out)))
        text)))

(defun %anthropic-http-error (backend status &key body message retry-after model)
  "The LLM-HTTP-ERROR (made, not signalled) for an error answer."
  (make-llm-http-error status
                       :body (%scrub-api-key backend body)
                       :message (%scrub-api-key
                                 backend
                                 (if (stringp message) message (format nil "HTTP ~a" status)))
                       :retry-after retry-after
                       :provider "anthropic"
                       :url (and backend (anthropic-base-url backend))
                       :model model))

(defun %decode (status body &key retry-after backend model)
  "BODY decoded when STATUS is 2xx; else the typed error (this file's header)
with RETRY and USE-VALUE restarts."
  (let ((obj (ignore-errors (stack-json:decode body))))
    (if (<= 200 status 299)
        (or obj (error 'llm-error :message "empty JSON body"))
        (let ((condition (%anthropic-http-error
                          backend status
                          :body body
                          :message (%error-message obj (format nil "HTTP ~a" status))
                          :retry-after retry-after
                          :model model)))
          ;; The literal ERROR form associates the restarts with CONDITION.
          (restart-case (error condition)
            (retry ()
              :report "Retry the HTTP request"
              (llm-protocol::%invoke-retry))
            (use-value (value)
              :report "Use a supplied decoded object"
              value))))))

(defparameter +%stream-error-statuses+
  '(("overloaded_error" . 529) ("rate_limit_error" . 429))
  "Stream error event type → the HTTP status it stands for.")

(defun %stream-error-condition (backend obj model)
  "The condition for an SSE `error` event OBJ (this file's header)."
  (let* ((err (and (hash-table-p obj) (gethash "error" obj)))
         (etype (and (hash-table-p err) (gethash "type" err)))
         (message (%error-message obj "stream error"))
         (status (cond ((cdr (assoc etype +%stream-error-statuses+ :test #'equal)))
                       ((and (equal etype "invalid_request_error")
                             (context-overflow-text-p message))
                        400)
                       (t 500))))
    (%anthropic-http-error backend status :message message :model model)))

(defun %anthropic-redactor (backend)
  (lambda (text) (%scrub-api-key backend text)))

(defun %call-with-anthropic-transport-errors (backend thunk)
  "THUNK's values, with its transport failures typed (llm-protocol/http)."
  (call-with-transport-errors thunk
                              :provider "anthropic"
                              :url (anthropic-base-url backend)
                              :redact (%anthropic-redactor backend)))
