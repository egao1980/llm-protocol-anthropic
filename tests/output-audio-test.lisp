(in-package #:llm-protocol-anthropic/tests)

;;; 0.7.0: structured outputs (#10) and audio parts (#11).

(defparameter +person-schema+
  (let ((h (%ht "type" "object"
                "properties" (%ht "name" (%ht "type" "string"))
                "required" (vector "name"))))
    (setf (gethash "additionalProperties" h) nil)
    h))

(defun %capture-fn (bodies reply-text)
  "A request function that records each decoded request body in (CAR BODIES)
and answers REPLY-TEXT."
  (lambda (method url &key content &allow-other-keys)
    (declare (ignore method url))
    (push (stack-json:decode content) (car bodies))
    (values 200
            (stack-json:encode
             (%ht "id" "msg_1" "model" "claude-x" "stop_reason" "end_turn"
                  "content" (vector (%ht "type" "text" "text" reply-text)))))))

(deftest anthropic-output-config-format
  (let* ((bodies (list nil))
         (b (llm-protocol-anthropic:make-anthropic-backend
             :request-fn (%capture-fn bodies "{\"name\":\"Ada\"}")))
         (r (llm-protocol:generate b "who?" :output +person-schema+)))
    (ok (= 1 (length (car bodies))) "one request: no repair round-trip")
    (let* ((config (gethash "output_config" (first (car bodies))))
           (format (and config (gethash "format" config))))
      (ok (equal "json_schema" (and format (gethash "type" format))))
      (ok (equal "object" (and format (gethash "type" (gethash "schema" format))))))
    (ok (hash-table-p (llm-protocol:llm-response-output r)))
    (ok (equal "Ada" (gethash "name" (llm-protocol:llm-response-output r))))))

(deftest anthropic-output-config-keeps-extra
  (let* ((bodies (list nil))
         (b (llm-protocol-anthropic:make-anthropic-backend
             :request-fn (%capture-fn bodies "{\"name\":\"Ada\"}")))
         (extra (%ht "output_config" (%ht "effort" "low"))))
    (llm-protocol:generate b "who?" :output +person-schema+
                                    :settings (llm-protocol:make-llm-settings :extra extra))
    (let ((config (gethash "output_config" (first (car bodies)))))
      (ok (equal "low" (gethash "effort" config)))
      (ok (hash-table-p (gethash "format" config))))
    (ng (gethash "format" (gethash "output_config" extra)) "the caller's table is not changed")))

(deftest anthropic-output-config-compat-and-none
  (let* ((bodies (list nil))
         (b (llm-protocol-anthropic:make-vllm-anthropic-backend
             :request-fn (%capture-fn bodies "{\"name\":\"Ada\"}"))))
    (llm-protocol:generate b "who?" :output +person-schema+)
    (ng (nth-value 1 (gethash "output_config" (first (car bodies))))))
  (let* ((bodies (list nil))
         (b (llm-protocol-anthropic:make-anthropic-backend
             :request-fn (%capture-fn bodies "plain"))))
    (llm-protocol:generate b "hi")
    (ng (nth-value 1 (gethash "output_config" (first (car bodies)))))))

(defun %audio-turn ()
  (llm-protocol:user-turn
   "listen"
   (llm-protocol:make-llm-audio-part :media-type "audio/wav" :data "UklGRg==")))

(deftest anthropic-audio-part-unsupported
  (let ((b (llm-protocol-anthropic:make-anthropic-backend
            :request-fn (%capture-fn (list nil) "ok"))))
    (ok (signals (llm-protocol:generate b (list (%audio-turn)))
                 'llm-protocol:llm-unsupported))
    (ng (typep (handler-case (llm-protocol:generate b (list (%audio-turn)))
                 (error (c) c))
               'type-error)))
  (testing "USE-VALUE NIL drops the part"
    (let* ((bodies (list nil))
           (b (llm-protocol-anthropic:make-anthropic-backend
               :request-fn (%capture-fn bodies "ok") :prompt-cache nil))
           (r (handler-bind ((llm-protocol:llm-unsupported
                               (lambda (c) (use-value nil c))))
                (llm-protocol:generate b (list (%audio-turn))))))
      (ok (equal "ok" (llm-protocol:llm-response-text r)))
      (let ((content (gethash "content" (aref (gethash "messages" (first (car bodies))) 0))))
        (ok (equal "listen" content) "only the text is sent")))))
