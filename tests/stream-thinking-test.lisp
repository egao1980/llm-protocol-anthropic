(in-package #:llm-protocol-anthropic/tests)

;;; 0.8.1 (#21): the stream path keeps one part per thinking block, in block
;;; order, each with its own signature; redacted_thinking is kept as :redacted.

(defun %sse-event (obj)
  (%sse-block (stack-json:encode obj) (gethash "type" obj)))

(defun %sse-interleaved-thinking ()
  "thinking 0, tool_use 1, redacted_thinking 2, thinking 3, text 4."
  (with-output-to-string (s)
    (dolist (obj
             (list
              (%ht "type" "message_start"
                   "message" (%ht "id" "msg_it" "model" "m" "content" (vector)
                                  "usage" (%ht "input_tokens" 3 "output_tokens" 0)))
              (%ht "type" "content_block_start" "index" 0
                   "content_block" (%ht "type" "thinking" "thinking" "" "signature" ""))
              (%ht "type" "content_block_delta" "index" 0
                   "delta" (%ht "type" "thinking_delta" "thinking" "fir"))
              (%ht "type" "content_block_delta" "index" 0
                   "delta" (%ht "type" "thinking_delta" "thinking" "st"))
              (%ht "type" "content_block_delta" "index" 0
                   "delta" (%ht "type" "signature_delta" "signature" "S0"))
              (%ht "type" "content_block_stop" "index" 0)
              (%ht "type" "content_block_start" "index" 1
                   "content_block" (%ht "type" "tool_use" "id" "tu_1" "name" "sum"
                                        "input" (%ht)))
              (%ht "type" "content_block_delta" "index" 1
                   "delta" (%ht "type" "input_json_delta" "partial_json" "{\"a\":1}"))
              (%ht "type" "content_block_stop" "index" 1)
              (%ht "type" "content_block_start" "index" 2
                   "content_block" (%ht "type" "redacted_thinking" "data" "ENC"))
              (%ht "type" "content_block_stop" "index" 2)
              (%ht "type" "content_block_start" "index" 3
                   "content_block" (%ht "type" "thinking" "thinking" "" "signature" ""))
              (%ht "type" "content_block_delta" "index" 3
                   "delta" (%ht "type" "thinking_delta" "thinking" "second"))
              (%ht "type" "content_block_delta" "index" 3
                   "delta" (%ht "type" "signature_delta" "signature" "S3"))
              (%ht "type" "content_block_stop" "index" 3)
              (%ht "type" "content_block_start" "index" 4
                   "content_block" (%ht "type" "text" "text" ""))
              (%ht "type" "content_block_delta" "index" 4
                   "delta" (%ht "type" "text_delta" "text" "done"))
              (%ht "type" "content_block_stop" "index" 4)
              (%ht "type" "message_delta" "delta" (%ht "stop_reason" "end_turn")
                   "usage" (%ht "output_tokens" 9))
              (%ht "type" "message_stop")))
      (write-string (%sse-event obj) s))))

(defun %stream-interleaved (&optional on-part)
  (llm-protocol:stream-generate
   (llm-protocol-anthropic:make-anthropic-backend
    :api-key "k"
    :request-fn (lambda (method url &key &allow-other-keys)
                  (declare (ignore method url))
                  (values 200 (%sse-interleaved-thinking))))
   (list (llm-protocol:user-turn "hi"))
   :on-part (or on-part (lambda (p) (declare (ignore p))))))

(defun %part-kind (part)
  (cond ((llm-protocol:llm-thinking-part-p part)
         (if (eq :redacted (llm-protocol:llm-thinking-part-signature part))
             :redacted
             :thinking))
        ((llm-protocol:llm-tool-call-part-p part) :tool)
        ((llm-protocol:llm-text-part-p part) :text)
        (t :other)))

(deftest anthropic-stream-one-part-per-thinking-block
  (let* ((r (%stream-interleaved))
         (parts (llm-protocol:llm-response-parts r))
         (thinking (remove-if-not #'llm-protocol:llm-thinking-part-p parts)))
    (testing "block order is kept"
      (ok (equal '(:thinking :tool :redacted :thinking :text)
                 (mapcar #'%part-kind parts))))
    (testing "each thinking block has its own text and signature"
      (ok (= 3 (length thinking)))
      (ok (equal "first" (llm-protocol:llm-thinking-part-text (first thinking))))
      (ok (equal "S0" (llm-protocol:llm-thinking-part-signature (first thinking))))
      (ok (equal "second" (llm-protocol:llm-thinking-part-text (third thinking))))
      (ok (equal "S3" (llm-protocol:llm-thinking-part-signature (third thinking)))))
    (testing "redacted_thinking is kept as :redacted with its data"
      (ok (equal "ENC" (llm-protocol:llm-thinking-part-text (second thinking))))
      (ok (eq :redacted (llm-protocol:llm-thinking-part-signature (second thinking)))))
    (ok (equal "done" (llm-protocol:llm-response-text r)))
    (ok (eq :tool-use (llm-protocol:llm-response-finish-reason r)))))

(deftest anthropic-stream-thinking-deltas-still-reach-on-part
  (let ((seen nil))
    (%stream-interleaved (lambda (p) (push p seen)))
    (ok (equal '("fir" "st" "second")
               (mapcar #'llm-protocol:llm-thinking-part-text
                       (reverse (remove-if-not #'llm-protocol:llm-thinking-part-p
                                               seen)))))))

(deftest anthropic-stream-thinking-replays-as-sent
  (let ((parts (llm-protocol:llm-response-parts (%stream-interleaved))))
    (multiple-value-bind (fn seen)
        (%canned (%ht "id" "n" "model" "m" "stop_reason" "end_turn"
                      "content" (vector (%ht "type" "text" "text" "ok"))))
      (llm-protocol:generate
       (llm-protocol-anthropic:make-anthropic-backend :api-key "k" :request-fn fn)
       (list (llm-protocol:user-turn "hi")
             (llm-protocol:make-llm-turn :role :assistant :parts parts)
             (llm-protocol:make-llm-turn
              :role :user
              :parts (list (llm-protocol:make-llm-tool-result-part :id "tu_1" :name "sum" :content "1")))))
      (let ((content (gethash "content" (elt (gethash "messages" (first seen)) 1))))
        (ok (equal '("thinking" "tool_use" "redacted_thinking" "thinking" "text")
                   (map 'list (lambda (b) (gethash "type" b)) content)))
        (ok (equal "S0" (gethash "signature" (elt content 0))))
        (ok (equal "ENC" (gethash "data" (elt content 2))))
        (ok (equal "S3" (gethash "signature" (elt content 3))))))))
