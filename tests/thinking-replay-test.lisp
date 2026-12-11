(in-package #:llm-protocol-anthropic/tests)

;;; 0.8.0: refusal and pause_turn finish reasons, stop_details and
;;; input_transformations on the response (#19), redacted_thinking sent back
;;; as itself, the thinking-binding-controls beta and block_binding on the wire.

(defun %canned (obj)
  "A request-fn that records the body and headers it got and answers OBJ."
  (let ((seen (list nil nil)))
    (values (lambda (method url &key headers content &allow-other-keys)
              (declare (ignore method url))
              (setf (first seen) (stack-json:decode content)
                    (second seen) headers)
              (values 200 (stack-json:encode obj)))
            seen)))

(defun %generate-with (obj &rest backend-args)
  (multiple-value-bind (fn seen) (%canned obj)
    (values (llm-protocol:generate
             (apply #'llm-protocol-anthropic:make-anthropic-backend
                    :api-key "sk-test" :request-fn fn backend-args)
             (list (llm-protocol:user-turn "hi")))
            seen)))

(deftest anthropic-refusal-is-its-own-finish-reason
  (let ((r (%generate-with (%ht "id" "msg_r" "model" "m" "stop_reason" "refusal"
                                "content" (vector)
                                "stop_details" (%ht "type" "refusal"
                                                    "category" "reasoning_extraction"
                                                    "explanation" :null)
                                "usage" (%ht "input_tokens" 1 "output_tokens" 0)))))
    (ok (eq :refusal (llm-protocol:llm-response-finish-reason r)))
    (ok (llm-protocol-anthropic:anthropic-response-p r))
    (let ((sd (llm-protocol-anthropic:anthropic-response-stop-details r)))
      (ok (equal "refusal" (getf sd :type)))
      (ok (equal "reasoning_extraction" (getf sd :category)))
      (ok (null (getf sd :explanation))))))

(deftest anthropic-pause-turn-finish-reason
  (let ((r (%generate-with (%ht "id" "msg_p" "model" "m" "stop_reason" "pause_turn"
                                "content" (vector (%ht "type" "text" "text" "…"))))))
    (ok (eq :pause-turn (llm-protocol:llm-response-finish-reason r)))
    (ok (null (llm-protocol-anthropic:anthropic-response-stop-details r)))))

(deftest anthropic-input-transformations-on-the-response
  (let ((r (%generate-with
            (%ht "id" "msg_t" "model" "m" "stop_reason" "end_turn"
                 "content" (vector (%ht "type" "text" "text" "ok"))
                 "input_transformations"
                 (vector (%ht "type" "thinking_dropped" "path" "messages.1.content.0"
                              "reason" "prefix_binding_mismatch"))))))
    (let ((it (llm-protocol-anthropic:anthropic-response-input-transformations r)))
      (ok (= 1 (length it)))
      (ok (equal "thinking_dropped" (getf (first it) :type)))
      (ok (equal "messages.1.content.0" (getf (first it) :path)))
      (ok (equal "prefix_binding_mismatch" (getf (first it) :reason)))))
  (testing "an empty array is NIL"
    (ok (null (llm-protocol-anthropic:anthropic-response-input-transformations
               (%generate-with (%ht "id" "x" "model" "m" "stop_reason" "end_turn"
                                    "content" (vector (%ht "type" "text" "text" "ok"))
                                    "input_transformations" (vector))))))))

(deftest anthropic-thinking-blocks-go-back-unchanged
  (let* ((r (%generate-with
             (%ht "id" "msg_th" "model" "m" "stop_reason" "end_turn"
                  "content" (vector (%ht "type" "thinking" "thinking" "sum" "signature" "SIG")
                                    (%ht "type" "redacted_thinking" "data" "ENC")
                                    (%ht "type" "text" "text" "(+ 1 2)")))))
         (thinking (remove-if-not #'llm-protocol:llm-thinking-part-p
                                  (llm-protocol:llm-response-parts r)))
         ;; stored and read back, as a harness would
         (states (mapcar #'llm-protocol:part-state thinking))
         (back (mapcar #'llm-protocol:part-from-state states)))
    (ok (= 2 (length thinking)))
    (multiple-value-bind (fn seen)
        (%canned (%ht "id" "n" "model" "m" "stop_reason" "end_turn"
                      "content" (vector (%ht "type" "text" "text" "ok"))))
      (llm-protocol:generate
       (llm-protocol-anthropic:make-anthropic-backend :api-key "k" :request-fn fn)
       (list (llm-protocol:user-turn "hi")
             (llm-protocol:make-llm-turn
              :role :assistant
              :parts (append back (list (llm-protocol:make-llm-text-part :text "(+ 1 2)"))))
             (llm-protocol:user-turn "=> 3")))
      (let* ((msgs (gethash "messages" (first seen)))
             (content (gethash "content" (elt msgs 1))))
        (ok (= 3 (length content)))
        (ok (equal "thinking" (gethash "type" (elt content 0))))
        (ok (equal "sum" (gethash "thinking" (elt content 0))))
        (ok (equal "SIG" (gethash "signature" (elt content 0))))
        (ok (equal "redacted_thinking" (gethash "type" (elt content 1))))
        (ok (equal "ENC" (gethash "data" (elt content 1))))
        (ok (null (nth-value 1 (gethash "signature" (elt content 1)))))
        (ok (equal "text" (gethash "type" (elt content 2))))))))

(deftest anthropic-block-binding-and-beta-on-the-wire
  (multiple-value-bind (fn seen)
      (%canned (%ht "id" "n" "model" "m" "stop_reason" "end_turn"
                    "content" (vector (%ht "type" "text" "text" "ok"))))
    (llm-protocol:generate
     (llm-protocol-anthropic:make-anthropic-backend
      :api-key "k" :request-fn fn :betas '("thinking-binding-controls-2026-08-01"))
     (list (llm-protocol:user-turn "hi"))
     :settings (llm-protocol:make-llm-settings
                :max-tokens 64
                :extra (list :thinking
                             (%ht "type" "adaptive" "display" "summarized"
                                  "block_binding"
                                  (%ht "prefix_mismatch_behavior" "drop_block")))))
    (let ((thinking (gethash "thinking" (first seen))))
      (ok (equal "adaptive" (gethash "type" thinking)))
      (ok (equal "drop_block" (gethash "prefix_mismatch_behavior"
                                       (gethash "block_binding" thinking)))))
    (ok (search "thinking-binding-controls-2026-08-01"
                (cdr (assoc "anthropic-beta" (second seen) :test #'string-equal))))))

(defun %sse-refusal ()
  (with-output-to-string (s)
    (write-string (%sse-block (stack-json:encode
                               (%ht "type" "message_start"
                                    "message" (%ht "id" "msg_s" "model" "m"
                                                   "content" (vector)
                                                   "input_transformations"
                                                   (vector (%ht "type" "thinking_dropped"
                                                                "path" "messages.3.content.0"
                                                                "reason" "prefix_binding_mismatch"))
                                                   "usage" (%ht "input_tokens" 5
                                                                "output_tokens" 0))))
                              "message_start")
                  s)
    (write-string (%sse-block (stack-json:encode
                               (%ht "type" "message_delta"
                                    "delta" (%ht "stop_reason" "refusal"
                                                 "stop_details" (%ht "type" "refusal"
                                                                     "category" "cyber"))
                                    "usage" (%ht "output_tokens" 0)))
                              "message_delta")
                  s)
    (write-string (%sse-block (stack-json:encode (%ht "type" "message_stop"))
                              "message_stop")
                  s)))

(deftest anthropic-stream-refusal-and-transformations
  (let ((r (llm-protocol:stream-generate
            (llm-protocol-anthropic:make-anthropic-backend
             :api-key "k"
             :request-fn (lambda (method url &key &allow-other-keys)
                           (declare (ignore method url))
                           (values 200 (%sse-refusal))))
            (list (llm-protocol:user-turn "hi"))
            :on-part (lambda (p) (declare (ignore p))))))
    (ok (eq :refusal (llm-protocol:llm-response-finish-reason r)))
    (ok (equal "cyber" (getf (llm-protocol-anthropic:anthropic-response-stop-details r)
                             :category)))
    (ok (equal "messages.3.content.0"
               (getf (first (llm-protocol-anthropic:anthropic-response-input-transformations r))
                     :path)))))
