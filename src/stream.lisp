(in-package #:llm-protocol-anthropic)

(defun %coerce-body-string (body)
  (cond
    ((stringp body) body)
    ((and (vectorp body) (not (stringp body)))
     (babel:octets-to-string body :encoding :utf-8))
    ((streamp body)
     (if (subtypep (stream-element-type body) 'character)
         (with-output-to-string (out)
           (loop for c = (read-char body nil nil)
                 while c
                 do (write-char c out)))
         (babel:octets-to-string
          (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                                 :adjustable t :fill-pointer 0)))
            (loop for b = (read-byte body nil nil)
                  while b
                  do (vector-push-extend b out))
            out)
          :encoding :utf-8)))
    (t "")))

(defun %as-sse-source (body)
  (cond
    ((streamp body) body)
    ((stringp body) (make-string-input-stream body))
    ((and (vectorp body) (not (stringp body)))
     (make-string-input-stream (babel:octets-to-string body :encoding :utf-8)))
    (t (make-string-input-stream ""))))

(defun %map-sse (body function)
  (let ((src (%as-sse-source body)))
    (unwind-protect
         (sse-protocol:map-sse-events function src)
      (unless (eq src body)
        (ignore-errors (close src)))
      (when (streamp body)
        (ignore-errors (close body))))))

(defun %sse-json (event)
  (let ((data (and event (sse-protocol:sse-event-data event))))
    (when (stringp data)
      (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) data)))
        (when (and (plusp (length trimmed))
                   (not (string-equal trimmed "[DONE]")))
          (ignore-errors (stack-json:decode trimmed)))))))

(defun %sse-event-type (event obj)
  (or (and event (sse-protocol:sse-event-type event))
      (and (hash-table-p obj) (gethash "type" obj))))

(defun %emit-part (on-part part)
  "Call the caller's ON-PART with PART. What ON-PART signals stays the
caller's: it is never translated into a transport error."
  (when (and on-part part)
    (without-transport-errors
      (funcall on-part part))))

(defun %stream-body (backend path object &key model)
  (multiple-value-bind (status body retry-after)
      (%request backend :post path object
                :want-stream t
                :accept "text/event-stream")
    (unless (<= 200 status 299)
      (%decode status (%coerce-body-string body)
               :retry-after retry-after :backend backend :model model))
    body))

(defun %ensure-tool (table index)
  (or (gethash index table)
      (setf (gethash index table)
            (list :id nil :name nil :arguments "" :server-p nil :extras nil))))

(defun %maybe-seed-tool-input (acc input)
  (cond
    ((or (null input) (eq input :null)) acc)
    ((stringp input)
     (when (plusp (length input))
       (setf (getf acc :arguments) input))
     acc)
    ((and (hash-table-p input) (zerop (hash-table-count input)))
     acc)
    (t
     (setf (getf acc :arguments) (stack-json:encode input))
     acc)))

(defun %tool-from-acc (acc)
  (make-instance 'anthropic-tool-call-part
                 :id (getf acc :id)
                 :name (or (getf acc :name) "")
                 :arguments (or (getf acc :arguments) "")
                 :server-p (getf acc :server-p)
                 :extras (getf acc :extras)))

(defun %client-tool-call-p (part)
  (and (llm-tool-call-part-p part)
       (not (and (anthropic-tool-call-part-p part)
                 (anthropic-tool-call-server-p part)))))

(defun %ensure-think (table index)
  "The accumulator of the thinking block at INDEX: its text, its signature,
and for redacted_thinking the encrypted data."
  (or (gethash index table)
      (setf (gethash index table)
            (list :out (make-string-output-stream) :signature nil
                  :redacted nil))))

(defun %think-from-acc (acc)
  "One LLM-THINKING-PART per block, as %PARSE-BLOCK makes it; NIL when the
block carried nothing."
  (let ((data (getf acc :redacted)))
    (if data
        (make-llm-thinking-part :text data :signature :redacted)
        (let ((tx (get-output-stream-string (getf acc :out)))
              (sig (getf acc :signature)))
          (when (or (plusp (length tx)) sig)
            (make-llm-thinking-part :text tx :signature sig))))))

(defun %consume-messages-sse (body on-part requested-model &optional backend)
  (let ((text (make-string-output-stream))
        (thinks (make-hash-table :test 'eql))
        (text-index nil)
        (tools (make-hash-table :test 'eql))
        (blocks (make-hash-table :test 'eql))
        (finish nil)
        (terminal nil)
        (usage nil)
        (seen-model nil)
        (id nil)
        (stop-details nil)
        (transformations nil))
    (%map-sse
     body
     (lambda (event)
       (let ((obj (%sse-json event)))
         (when (hash-table-p obj)
           (let ((type (%sse-event-type event obj)))
             (cond
               ((string-equal type "message_start")
                (let ((msg (gethash "message" obj)))
                  (when (hash-table-p msg)
                    (setf id (gethash "id" msg)
                          seen-model (or (gethash "model" msg) seen-model)
                          usage (or (%usage (gethash "usage" msg)) usage)
                          transformations (or (%input-transformations msg)
                                              transformations)))))
               ((string-equal type "content_block_start")
                (let* ((idx (or (gethash "index" obj) 0))
                       (block (gethash "content_block" obj)))
                  (when (hash-table-p block)
                    (let ((btype (gethash "type" block)))
                      (cond
                        ((string-equal btype "thinking")
                         (let ((acc (%ensure-think thinks idx))
                               (tx (%str (gethash "thinking" block)))
                               (sig (gethash "signature" block)))
                           (write-string tx (getf acc :out))
                           (when (and (stringp sig) (plusp (length sig)))
                             (setf (getf acc :signature) sig))))
                        ((string-equal btype "redacted_thinking")
                         (let ((acc (%ensure-think thinks idx)))
                           (setf (getf acc :redacted)
                                 (%str (or (gethash "data" block) "")))))
                        ((string-equal btype "text")
                         (unless text-index (setf text-index idx)))
                        ((or (string-equal btype "tool_use")
                             (%server-call-type-p btype))
                         (let ((acc (%ensure-tool tools idx)))
                           (setf (getf acc :id) (gethash "id" block)
                                 (getf acc :name) (gethash "name" block)
                                 (getf acc :server-p) (%server-call-type-p btype)
                                 (getf acc :extras) (%tool-call-extras block))
                           (%maybe-seed-tool-input acc (gethash "input" block))
                           (setf (gethash idx tools) acc)))
                        ((or (%server-result-type-p btype)
                             (string-equal btype "document")
                             (string-equal btype "container_upload")
                             (string-equal btype "compaction"))
                         (setf (gethash idx blocks) block)))))))
               ((string-equal type "content_block_delta")
                (let* ((idx (or (gethash "index" obj) 0))
                       (delta (gethash "delta" obj)))
                  (when (hash-table-p delta)
                    (let ((dtype (gethash "type" delta)))
                      (cond
                        ((string-equal dtype "text_delta")
                         (let ((tx (%str (gethash "text" delta))))
                           (unless text-index (setf text-index idx))
                           (when (plusp (length tx))
                             (write-string tx text)
                             (%emit-part on-part (make-llm-text-part :text tx)))))
                        ((string-equal dtype "thinking_delta")
                         (let ((tx (%str (gethash "thinking" delta))))
                           (when (plusp (length tx))
                             (write-string tx (getf (%ensure-think thinks idx) :out))
                             (%emit-part on-part
                                         (make-llm-thinking-part :text tx)))))
                        ((string-equal dtype "compaction_delta")
                         ;; One delta carries the whole summary.
                         (let ((block (gethash idx blocks)))
                           (when (hash-table-p block)
                             (setf (gethash "content" block)
                                   (gethash "content" delta)))))
                        ((string-equal dtype "signature_delta")
                         (let ((acc (%ensure-think thinks idx)))
                           (setf (getf acc :signature)
                                 (%str (gethash "signature" delta)))))
                        ((string-equal dtype "input_json_delta")
                         (let ((acc (%ensure-tool tools idx))
                               (partial (%str (gethash "partial_json" delta))))
                           (setf (getf acc :arguments)
                                 (concatenate 'string (getf acc :arguments)
                                              partial))
                           (setf (gethash idx tools) acc))))))))
               ((string-equal type "message_delta")
                (let ((delta (gethash "delta" obj)))
                  (when (hash-table-p delta)
                    (when (gethash "stop_reason" delta)
                      ;; #23: a stop reason ends the answer, as message_stop does
                      (setf finish (%finish-reason (gethash "stop_reason" delta))
                            terminal t))
                    (let ((sd (%json-plist (gethash "stop_details" delta))))
                      (when sd (setf stop-details sd))))
                  (let ((it (%input-transformations obj)))
                    (when it (setf transformations it)))
                  (when (gethash "usage" obj)
                    (setf usage (%merge-usage usage (%usage (gethash "usage" obj)))))))
               ((string-equal type "message_stop")
                (setf terminal t))
               ((string-equal type "error")
                ;; A failure after the stream started (src/errors.lisp).
                (error (%stream-error-condition
                        backend obj (or seen-model requested-model))))))))))
    (let* ((text-s (get-output-stream-string text))
           (keys (sort (delete-duplicates
                        (nconc (loop for k being the hash-keys of tools collect k)
                               (loop for k being the hash-keys of blocks collect k)
                               (loop for k being the hash-keys of thinks collect k)
                               (and (plusp (length text-s)) (list (or text-index 0)))))
                       #'<))
           (extra nil)
           (parts nil))
      ;; One part per content block, in block order; text deltas stay one part
      ;; at the index of the first text block.
      (dolist (k keys)
        (let ((think (gethash k thinks)))
          (when think
            (let ((part (%think-from-acc think)))
              (when part (push part parts)))))
        (when (and (plusp (length text-s)) (eql k (or text-index 0)))
          (push (make-llm-text-part :text text-s) parts))
        (let ((part (cond ((gethash k tools) (%tool-from-acc (gethash k tools)))
                          ((gethash k blocks)
                           (make-anthropic-block-part (gethash k blocks))))))
          (when part
            (push part extra)
            (push part parts))))
      (setf extra (nreverse extra)
            parts (nreverse parts))
      (let ((final (cond ((not terminal) :incomplete)
                         ;; #26: a call cut by max_tokens is not a tool call to run
                         ((and (some #'%client-tool-call-p extra)
                               (member finish '(nil :stop :tool-use)))
                          :tool-use)
                         (t (or finish :stop)))))
        (dolist (part extra)
          ;; #23, #26: a call from a cut or stopped answer is kept in the
          ;; response but not handed to ON-PART as one to run
          (unless (and (llm-tool-call-part-p part)
                       (member final '(:incomplete :length :content-filter :refusal)))
            (%emit-part on-part part)))
        (let ((response (make-instance 'anthropic-response
                                       :id id
                                       :parts parts
                                       :model (or seen-model requested-model)
                                       :finish-reason final
                                       :usage usage
                                       :stop-details stop-details
                                       :input-transformations transformations)))
          (if terminal
              response
              (signal-incomplete-response
               response
               :message (format nil "stream closed before message_stop (~d part~:p received)"
                                (length parts)))))))))

(defmethod stream-generate ((backend anthropic-backend) turns &key model settings
                            tools tool-choice on-part output)
  (declare (ignore output))
  (multiple-value-bind (model body)
      (%messages-body backend turns :model model :settings settings
                      :tools tools :tool-choice tool-choice :stream t)
    (%call-with-anthropic-transport-errors
     backend
     (lambda ()
       (%consume-messages-sse (let ((*request-betas* (%body-betas body)))
                                (%stream-body backend "/messages" body :model model))
                              on-part model backend)))))
