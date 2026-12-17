(in-package #:llm-protocol-anthropic/tests)

;;; 0.9.0: 2026-12-17 review fixes (#23 cut stream, #24 env key and base URL,
;;; #25 unsigned thinking, #26 :length kept over :tool-use).

(defun %sse-of (&rest objs)
  (apply #'concatenate 'string
         (mapcar (lambda (o) (%sse-block (stack-json:encode o) (gethash "type" o)))
                 objs)))

(defun %ev-start ()
  (%ht "type" "message_start"
       "message" (%ht "id" "msg_cut" "model" "m" "content" (vector)
                      "usage" (%ht "input_tokens" 3 "output_tokens" 0))))

(defun %ev-text (text)
  (list (%ht "type" "content_block_start" "index" 0
             "content_block" (%ht "type" "text" "text" ""))
        (%ht "type" "content_block_delta" "index" 0
             "delta" (%ht "type" "text_delta" "text" text))))

(defun %ev-partial-tool ()
  (list (%ht "type" "content_block_start" "index" 0
             "content_block" (%ht "type" "tool_use" "id" "tu_1" "name" "write_file"
                                  "input" (%ht)))
        (%ht "type" "content_block_delta" "index" 0
             "delta" (%ht "type" "input_json_delta"
                          "partial_json" "{\"path\": \"/tmp/x\", \"con"))))

(defun %ev-stop (reason)
  (list (%ht "type" "message_delta" "delta" (%ht "stop_reason" reason)
             "usage" (%ht "output_tokens" 9))
        (%ht "type" "message_stop")))

(defun %stream-sse (sse)
  "→ (values response-or-condition parts-seen-by-on-part)."
  (let ((seen '()))
    (values
     (handler-case
         (llm-protocol:stream-generate
          (llm-protocol-anthropic:make-anthropic-backend
           :api-key "k"
           :request-fn (lambda (method url &key &allow-other-keys)
                         (declare (ignore method url))
                         (values 200 sse)))
          "hi"
          :on-part (lambda (p) (push p seen)))
       (llm-protocol:llm-incomplete-response (c) c))
     (nreverse seen))))

(deftest anthropic-cut-stream-signals-incomplete
  (testing "cut after a text delta"
    (multiple-value-bind (c seen)
        (%stream-sse (apply #'%sse-of (%ev-start) (%ev-text "The answer is partly")))
      (ok (typep c 'llm-protocol:llm-incomplete-response) (format nil "~a" c))
      (ok (= 1 (length seen)))
      (let ((partial (and (typep c 'llm-protocol:llm-incomplete-response)
                          (llm-protocol:llm-incomplete-response-partial c))))
        (ok (eq :incomplete (and partial (llm-protocol:llm-response-finish-reason partial))))
        (ok (equal "The answer is partly"
                   (and partial (llm-protocol:llm-response-text partial)))))))
  (testing "cut inside tool-call arguments: ON-PART sees no call"
    (multiple-value-bind (c seen)
        (%stream-sse (apply #'%sse-of (%ev-start) (%ev-partial-tool)))
      (ok (typep c 'llm-protocol:llm-incomplete-response) (format nil "~a" c))
      (ok (notany #'llm-protocol:llm-tool-call-part-p seen))))
  (testing "USE-PARTIAL-RESPONSE returns the partial"
    (let ((r (handler-bind ((llm-protocol:llm-incomplete-response
                              (lambda (c)
                                (llm-protocol:invoke-use-partial-response c))))
               (llm-protocol:stream-generate
                (llm-protocol-anthropic:make-anthropic-backend
                 :api-key "k"
                 :request-fn (lambda (method url &key &allow-other-keys)
                               (declare (ignore method url))
                               (values 200 (apply #'%sse-of (%ev-start)
                                                  (%ev-text "half")))))
                "hi"))))
      (ok (eq :incomplete (llm-protocol:llm-response-finish-reason r)))
      (ok (equal "half" (llm-protocol:llm-response-text r)))))
  (testing "a stop reason without message_stop is a finished answer"
    (let ((r (%stream-sse (apply #'%sse-of (%ev-start)
                                 (append (%ev-text "done")
                                         (list (first (%ev-stop "end_turn"))))))))
      (ok (typep r 'llm-protocol:llm-response))
      (ok (eq :stop (llm-protocol:llm-response-finish-reason r))))))

(deftest anthropic-stream-max-tokens-inside-a-tool-call
  (multiple-value-bind (r seen)
      (%stream-sse (apply #'%sse-of (%ev-start)
                          (append (%ev-partial-tool) (%ev-stop "max_tokens"))))
    (ok (typep r 'llm-protocol:llm-response) (format nil "~a" r))
    (ok (eq :length (llm-protocol:llm-response-finish-reason r)))
    (ok (notany #'llm-protocol:llm-tool-call-part-p seen)
        "the cut call is not emitted to ON-PART"))
  (testing "a complete call with tool_use is still :tool-use and emitted"
    (multiple-value-bind (r seen)
        (%stream-sse (apply #'%sse-of (%ev-start)
                            (append (list (%ht "type" "content_block_start" "index" 0
                                               "content_block"
                                               (%ht "type" "tool_use" "id" "tu_1"
                                                    "name" "sum" "input" (%ht)))
                                          (%ht "type" "content_block_delta" "index" 0
                                               "delta" (%ht "type" "input_json_delta"
                                                            "partial_json" "{\"a\":1}")))
                                    (%ev-stop "tool_use"))))
      (ok (eq :tool-use (llm-protocol:llm-response-finish-reason r)))
      (ok (= 1 (count-if #'llm-protocol:llm-tool-call-part-p seen))))))

(deftest anthropic-unsigned-thinking-is-not-sent
  (let ((turns (list (llm-protocol:user-turn "go")
                     (llm-protocol:assistant-turn
                      "x" :thinking "private reasoning from another provider")
                     (llm-protocol:user-turn "more"))))
    (flet ((assistant-blocks (backend)
             (let* ((seen (%capture-body backend turns))
                    (content (gethash "content" (elt (gethash "messages" seen) 1))))
               (if (stringp content)
                   (list (%ht "type" "text" "text" content))
                   (coerce content 'list)))))
      (testing "official dialect: dropped"
        (let ((blocks (assistant-blocks
                       (llm-protocol-anthropic:make-anthropic-backend :api-key "k"))))
          (ok (notany (lambda (b) (equal "thinking" (gethash "type" b))) blocks))
          (ok (some (lambda (b) (equal "x" (gethash "text" b))) blocks))))
      (testing "compat dialect: kept"
        (let ((blocks (assistant-blocks
                       (llm-protocol-anthropic:make-vllm-anthropic-backend
                        :api-key "k"))))
          (ok (some (lambda (b) (equal "thinking" (gethash "type" b))) blocks)))))))

;;; #24: which key goes where

(defun %sent-auth (backend)
  "The x-api-key and authorization headers BACKEND sends, revealed."
  (let ((got nil))
    (setf (llm-protocol-anthropic::anthropic-request-fn backend)
          (lambda (method url &key headers content &allow-other-keys)
            (setf got (list :url url
                            :x-api-key (http-protocol:reveal
                                        (cdr (assoc "x-api-key" headers
                                                    :test #'string-equal)))
                            :authorization (http-protocol:reveal
                                            (cdr (assoc "authorization" headers
                                                        :test #'string-equal)))))
            (%fake-anthropic method url :content content)))
    (llm-protocol:generate backend "hi")
    got))

(deftest anthropic-env-key-stays-on-the-provider-host
  (%with-env (("ANTHROPIC_API_KEY" +env-key+) ("ANTHROPIC_AUTH_TOKEN" "")
              ("ANTHROPIC_BASE_URL" ""))
    (testing "vLLM / llama-server constructors send no key"
      (dolist (b (list (llm-protocol-anthropic:make-vllm-anthropic-backend
                        :base-url "http://gpu-box.example:8000/v1")
                       (llm-protocol-anthropic:make-vllm-anthropic-backend)
                       (llm-protocol-anthropic:make-llama-server-anthropic-backend)))
        (let ((got (%sent-auth b)))
          (ok (null (getf got :x-api-key)) (getf got :url))
          (ok (null (getf got :authorization))))))
    (testing "another host or plain http: no env key"
      (dolist (url '("http://gpu-box.example:8000/v1" "https://proxy.example/v1"
                     "http://api.anthropic.com/v1"))
        (ok (null (getf (%sent-auth (llm-protocol-anthropic:make-anthropic-backend
                                     :base-url url))
                        :x-api-key))
            url)))
    (testing "ANTHROPIC_BASE_URL elsewhere: no env key"
      (%with-env (("ANTHROPIC_BASE_URL" "https://gateway.example/v1"))
        (ok (null (getf (%sent-auth (llm-protocol-anthropic:make-anthropic-backend))
                        :x-api-key)))))
    (testing "the provider host and loopback get the env key"
      (dolist (url (list nil "https://api.anthropic.com/v1" "http://127.0.0.1:4000/v1"
                         "http://localhost:4000" "http://[::1]:4000/v1"))
        (ok (equal +env-key+
                   (getf (%sent-auth (if url
                                         (llm-protocol-anthropic:make-anthropic-backend
                                          :base-url url)
                                         (llm-protocol-anthropic:make-anthropic-backend)))
                         :x-api-key))
            (or url "default"))))
    (testing ":api-key :env sends the env key to any host"
      (ok (equal +env-key+
                 (getf (%sent-auth (llm-protocol-anthropic:make-vllm-anthropic-backend
                                    :base-url "http://gpu-box.example:8000/v1"
                                    :api-key :env))
                       :x-api-key))))
    (testing "an explicit key goes to any host"
      (dolist (b (list (llm-protocol-anthropic:make-vllm-anthropic-backend
                        :base-url "http://gpu-box.example:8000/v1" :api-key +key+)
                       (llm-protocol-anthropic:make-anthropic-backend
                        :base-url "http://gpu-box.example:8000/v1" :api-key +key+)))
        (let ((got (%sent-auth b)))
          (ok (equal +key+ (getf got :x-api-key)))
          (ok (equal (concatenate 'string "Bearer " +key+)
                     (getf got :authorization))))))))

(deftest anthropic-requests-follow-no-redirect
  (let ((hits 0))
    (call-with-slow-origin
     (lambda (s)
       (incf hits)
       (%slow-write s (%crlf "HTTP/1.1 200 OK" "Content-Type: application/json"
                             "Content-Length: 2" "Connection: close" "" "{}")))
     (lambda (target)
       (call-with-slow-origin
        (lambda (s)
          (%slow-write s (%crlf "HTTP/1.1 307 Temporary Redirect"
                                (format nil "Location: ~a/messages" target)
                                "Content-Length: 0" "Connection: close" "")))
        (lambda (base)
          (%with-async-http
            (ok (signals (llm-protocol:generate
                          (llm-protocol-anthropic:make-anthropic-backend
                           :base-url base :api-key +key+ :default-model "m")
                          "hi")
                         'llm-protocol:llm-error))
            (ok (zerop hits) "the redirect target got no request"))))))))
