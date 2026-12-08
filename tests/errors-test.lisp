(in-package #:llm-protocol-anthropic/tests)

;;; 0.7.0 (#7): typed errors, Retry-After, transport, stream error events
;;; (src/errors.lisp). Every request goes through a :REQUEST-FN; no network.

(defun %a-err-fn (status type message &key retry-after)
  (lambda (method url &key &allow-other-keys)
    (declare (ignore method url))
    (values status
            (stack-json:encode
             (%ht "type" "error" "error" (%ht "type" type "message" message)))
            retry-after)))

(defun %a-backend (fn)
  (llm-protocol-anthropic:make-anthropic-backend
   :request-fn fn :base-url "https://api.example.test/v1" :api-key "sk-ant-secret-123"))

(defun %a-gen (fn &key (model "claude-x"))
  (llm-protocol:generate (%a-backend fn) "hi" :model model))

(defun %a-stream (fn)
  (llm-protocol:stream-generate (%a-backend fn) "hi" :on-part (lambda (p) (declare (ignore p)))))

(defun %a-caught (thunk)
  (handler-case (progn (funcall thunk) nil)
    (llm-protocol:llm-error (c) c)))

(defparameter +anthropic-error-rows+
  '((429 "rate_limit_error" "Number of request tokens has exceeded your rate limit" llm-protocol:llm-rate-limited)
    (529 "overloaded_error" "Overloaded" llm-protocol:llm-overloaded)
    (503 "api_error" "unavailable" llm-protocol:llm-overloaded)
    (401 "authentication_error" "invalid x-api-key" llm-protocol:llm-auth-error)
    (403 "permission_error" "no access" llm-protocol:llm-auth-error)
    (404 "not_found_error" "model: claude-nope" llm-protocol:llm-not-found)
    (400 "invalid_request_error" "prompt is too long: 250000 tokens > 200000 maximum" llm-protocol:llm-context-overflow)
    (413 "request_too_large" "Request exceeds the maximum allowed number of bytes" llm-protocol:llm-http-error)
    (400 "invalid_request_error" "messages: roles must alternate" llm-protocol:llm-http-error)
    (500 "api_error" "Internal server error" llm-protocol:llm-http-error))
  "(status type message expected-class); exact class.")

(deftest anthropic-error-classes
  (dolist (row +anthropic-error-rows+)
    (destructuring-bind (status type message class) row
      (let ((c (%a-caught (lambda () (%a-gen (%a-err-fn status type message))))))
        (ok (and c (eq class (type-of c)))
            (format nil "~a ~a → ~a (got ~a)" status type class (and c (type-of c))))))))

(deftest anthropic-error-names-provider-url-model-never-the-key
  (let ((c (%a-caught (lambda ()
                        (%a-gen (%a-err-fn 401 "authentication_error"
                                           "invalid x-api-key sk-ant-secret-123")
                                :model "claude-y")))))
    (ok (typep c 'llm-protocol:llm-auth-error))
    (ok (equal "anthropic" (llm-protocol:llm-error-provider c)))
    (ok (equal "https://api.example.test/v1" (llm-protocol:llm-error-url c)))
    (ok (equal "claude-y" (llm-protocol:llm-error-model c)))
    (ng (search "sk-ant-secret-123" (princ-to-string c)))
    (ng (search "sk-ant-secret-123" (or (llm-protocol:llm-http-error-body c) "")))))

(deftest anthropic-retry-after
  (let ((c (%a-caught (lambda () (%a-gen (%a-err-fn 429 "rate_limit_error" "slow" :retry-after "12"))))))
    (ok (eql 12 (llm-protocol:llm-http-error-retry-after c))))
  (let ((c (%a-caught (lambda () (%a-gen (%a-err-fn 429 "rate_limit_error" "slow" :retry-after 3))))))
    (ok (eql 3 (llm-protocol:llm-http-error-retry-after c))))
  (let ((c (%a-caught (lambda () (%a-gen (%a-err-fn 429 "rate_limit_error" "slow"))))))
    (ok (null (llm-protocol:llm-http-error-retry-after c)))))

(deftest anthropic-errors-keep-restarts
  (let ((restarts nil))
    (ok (equal "supplied"
               (handler-bind ((llm-protocol:llm-rate-limited
                                (lambda (c)
                                  (setf restarts
                                        (list (and (find-restart 'llm-protocol:retry c) t)
                                              (and (find-restart 'use-value c) t)))
                                  (use-value (%ht "content" (vector (%ht "type" "text" "text" "supplied"))
                                                  "stop_reason" "end_turn")
                                             c))))
                 (llm-protocol:llm-response-text
                  (%a-gen (%a-err-fn 429 "rate_limit_error" "rl"))))))
    (ok (equal '(t t) restarts))))

(defun %a-raise-fn (type &rest initargs)
  (lambda (method url &key &allow-other-keys)
    (declare (ignore method url))
    (apply #'error type initargs)))

(deftest anthropic-transport-errors
  (dolist (row '((http-protocol:http-connection-error "Connection refused" :connect)
                 (http-protocol:http-connection-error "connection reset by peer" :reset)
                 (http-protocol:http-timeout-error "timed out" :timeout)
                 (http-protocol:http-tls-error "certificate verify failed" :tls)
                 (http-protocol:http-protocol-error "incomplete HTTP response" :reset)))
    (destructuring-bind (type message kind) row
      (let ((c (%a-caught (lambda () (%a-gen (%a-raise-fn type :message message))))))
        (ok (typep c 'llm-protocol:llm-transport-error) (format nil "~a → transport" type))
        (ok (typep c type) (format nil "still a ~a" type))
        (when (typep c 'llm-protocol:llm-transport-error)
          (ok (eq kind (llm-protocol:llm-transport-error-kind c)))
          (ok (equal "anthropic" (llm-protocol:llm-transport-error-provider c)))
          (ok (search "https://api.example.test/v1" (princ-to-string c)))
          (ok (eq :transient (llm-protocol:llm-retry-class c))))))))

(defclass %failing-stream (trivial-gray-streams:fundamental-character-input-stream) ()
  (:documentation "A stream body whose connection resets on the first read."))

(defmethod trivial-gray-streams:stream-read-char ((s %failing-stream))
  (error 'http-protocol:http-connection-error :message "connection reset by peer"))

(defmethod trivial-gray-streams:stream-read-line ((s %failing-stream))
  (error 'http-protocol:http-connection-error :message "connection reset by peer"))

(deftest anthropic-transport-errors-in-stream
  (ok (typep (%a-caught (lambda ()
                          (%a-stream (%a-raise-fn 'http-protocol:http-timeout-error
                                                  :message "idle"))))
             'llm-protocol:llm-transport-timeout-error))
  (testing "a stream body cut mid-read"
    (let ((c (%a-caught
              (lambda ()
                (%a-stream
                 (lambda (method url &key &allow-other-keys)
                   (declare (ignore method url))
                   (values 200 (make-instance '%failing-stream))))))))
      (ok (typep c 'llm-protocol:llm-transport-error))))
  (testing "the caller's on-part errors stay the caller's"
    (ok (signals
         (llm-protocol:stream-generate
          (%a-backend (lambda (method url &key &allow-other-keys)
                        (declare (ignore method url))
                        (values 200 (%messages-sse "hi"))))
          "hi"
          :on-part (lambda (p) (declare (ignore p))
                     (error 'http-protocol:http-timeout-error :message "mine")))
         'http-protocol:http-timeout-error))
    (ok (not (typep (handler-case
                        (llm-protocol:stream-generate
                         (%a-backend (lambda (method url &key &allow-other-keys)
                                       (declare (ignore method url))
                                       (values 200 (%messages-sse "hi"))))
                         "hi"
                         :on-part (lambda (p) (declare (ignore p))
                                    (error 'http-protocol:http-timeout-error :message "mine")))
                      (error (c) c))
                    'llm-protocol:llm-error)))))

(defun %stream-error-fn (err)
  (lambda (method url &key &allow-other-keys)
    (declare (ignore method url))
    (values 200
            (concatenate 'string
                         (%sse-block (stack-json:encode
                                      (%ht "type" "message_start"
                                           "message" (%ht "id" "m" "model" "claude-x")))
                                     "message_start")
                         (%sse-block (stack-json:encode (%ht "type" "error" "error" err))
                                     "error")))))

(deftest anthropic-stream-error-events
  (let ((c (%a-caught (lambda () (%a-stream (%stream-error-fn
                                             (%ht "type" "overloaded_error" "message" "Overloaded")))))))
    (ok (typep c 'llm-protocol:llm-overloaded))
    (ok (eql 529 (llm-protocol:llm-http-error-status c)))
    (ok (equal "anthropic" (llm-protocol:llm-error-provider c))))
  (let ((c (%a-caught (lambda () (%a-stream (%stream-error-fn
                                             (%ht "type" "invalid_request_error"
                                                  "message" "prompt is too long: 9 tokens > 8 maximum")))))))
    (ok (typep c 'llm-protocol:llm-context-overflow)))
  (let ((c (%a-caught (lambda () (%a-stream (%stream-error-fn
                                             (%ht "type" "api_error" "message" "boom")))))))
    (ok (eq 'llm-protocol:llm-http-error (type-of c)))
    (ok (eql 500 (llm-protocol:llm-http-error-status c)))
    (ok (llm-protocol:llm-http-error-retryable-p c))))
