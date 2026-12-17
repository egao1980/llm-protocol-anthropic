(in-package #:llm-protocol-anthropic)

;;; Anthropic Messages API. Same class for api.anthropic.com, vLLM, llama-server.
;;; Native GGUF stays llm-backend-llama-cpp (CFFI) — not this wire.

(defparameter +default-anthropic-base-url+ "https://api.anthropic.com/v1")
(defparameter +default-vllm-base-url+ "http://127.0.0.1:8000/v1")
(defparameter +default-llama-server-base-url+ "http://127.0.0.1:8080/v1")
(defparameter +default-anthropic-version+ "2023-06-01")

(defparameter +default-anthropic-model+ "claude-opus-5-5"
  "Model id used when neither :DEFAULT-MODEL nor ANTHROPIC_MODEL names one.
An alias without a date: Anthropic's current default model (Claude Opus 5.5).
Retired ids answer HTTP 404, so this follows the Models API (GET /v1/models):
the live test in tests/backend-test.lisp checks it is still served.")

(defun %env (name)
  (let ((v (uiop:getenv name)))
    (and v (plusp (length v)) v)))

(defparameter +default-anthropic-request-timeout+ 600
  "Seconds a non-streaming request may take in all (the model generates the
whole answer before the first byte).")

(defparameter +default-anthropic-stream-idle-timeout+ 300
  "Seconds a streaming response may stay silent. A stream that keeps
producing tokens is never cut off, however long it runs.")

(defparameter +default-anthropic-connect-timeout+ 30
  "Seconds to establish TCP / TLS.")

(defun %timeout-seconds-value (value what)
  "VALUE as seconds: a positive real, or NIL for no limit (0 too)."
  (cond ((null value) nil)
        ((and (realp value) (zerop value)) nil)
        ((and (realp value) (plusp value)) value)
        (t (error 'llm-error
                  :message (format nil "~a must be seconds (a positive number) or NIL, got ~s"
                                   what value)))))

(defun %env-seconds (name)
  "→ (values seconds found-p) from env NAME: a number of seconds, or
0 / none / off for no limit. Unset or empty → (values nil nil)."
  (let ((v (%env name)))
    (cond
      ((null v) (values nil nil))
      ((member (string-trim " " v) '("none" "off" "nil") :test #'string-equal)
       (values nil t))
      (t
       (let ((n (ignore-errors
                 (with-standard-io-syntax
                   (let ((*read-eval* nil))
                     (read-from-string v))))))
         (unless (and (realp n) (not (minusp n)))
           (error 'llm-error
                  :message (format nil "~a must be seconds (a number, or none), got ~s"
                                   name v)))
         (values (%timeout-seconds-value n name) t))))))

(defun %resolve-seconds (value supplied-p env default what)
  "An initarg (NIL = no limit) wins; else env ENV; else DEFAULT."
  (if supplied-p
      (%timeout-seconds-value value what)
      (multiple-value-bind (v found) (%env-seconds env)
        (if found v default))))

(defvar *anthropic-dialect* :official
  "Bound while wiring a request. :official = Anthropic-native tool types.
   :compat = flatten to name + input_schema (vLLM / llama-server).")

(defclass anthropic-backend (llm-backend)
  ((base-url :initarg :base-url :accessor anthropic-base-url
             :initform +default-anthropic-base-url+)
   (api-key :initarg :api-key :initform nil
            :documentation "NIL or an HTTP-PROTOCOL:SECRET (prints redacted).
ANTHROPIC-API-KEY reads the plain string.")
   (default-model :initarg :default-model :accessor anthropic-default-model
                  :initform +default-anthropic-model+)
   (version :initarg :version :accessor anthropic-version
            :initform +default-anthropic-version+)
   (betas :initarg :betas :accessor anthropic-betas :initform nil)
   (dialect :initarg :dialect :accessor anthropic-dialect :initform :official)
   (request-fn :initarg :request-fn :accessor anthropic-request-fn :initform nil
               :documentation "(method url &key headers content want-stream) ->
(values status body [retry-after-seconds]).")
   (server-compaction :initarg :server-compaction
                      :accessor anthropic-server-compaction :initform nil
                      :documentation "API-side compaction (beta compact-2026-01-12):
NIL, T (API default trigger), an integer trigger in input tokens (>= 50000),
or a plist (:trigger n :instructions s :pause-after-compaction b).
Per call: settings extra :server-compaction.")
   (request-timeout :initarg :request-timeout :accessor anthropic-request-timeout
                    :initform +default-anthropic-request-timeout+
                    :documentation "Seconds a non-streaming request may take in all,
or NIL for no cap. Env ANTHROPIC_TIMEOUT.")
   (stream-idle-timeout :initarg :stream-idle-timeout
                        :accessor anthropic-stream-idle-timeout
                        :initform +default-anthropic-stream-idle-timeout+
                        :documentation "Seconds a streaming response may stay silent, or
NIL for no limit. Streams have no total cap: one that keeps producing tokens
runs to the end. Env ANTHROPIC_STREAM_IDLE_TIMEOUT.")
   (connect-timeout :initarg :connect-timeout :accessor anthropic-connect-timeout
                    :initform +default-anthropic-connect-timeout+
                    :documentation "Seconds to connect (TCP + TLS), or NIL.
Env ANTHROPIC_CONNECT_TIMEOUT.")
   (prompt-cache :initarg :prompt-cache :accessor anthropic-prompt-cache
                 :initform :auto
                 :documentation "Mark prompt-cache breakpoints: T, NIL, or :AUTO
(only for the :official dialect). Per call: settings extra :prompt-cache.")
   (model-windows :initform nil
                  :documentation "NIL, or an EQUAL table model id → context window
(or NIL): ANTHROPIC-MODEL-CONTEXT-WINDOW's cache (context-window.lisp).")))

(defun %resolve-api-key (value supplied-p &rest env-names)
  "API key from a constructor argument (llm-protocol#10).
   Not supplied, or :ENV → the first non-empty ENV-NAMES variable.
   NIL or :NONE → no key: the environment is not read.
   A string or HTTP-PROTOCOL:SECRET → that key (an empty string is no key)."
  (cond ((or (not supplied-p) (eq value :env))
         (some #'%env env-names))
        ((or (null value) (eq value :none)) nil)
        ((http-protocol:secret-p value) value)
        ((stringp value) (and (plusp (length value)) value))
        (t (error 'llm-error
                  :message (format nil "api-key must be a string, NIL, :none or :env, got a ~(~A~)"
                                   (type-of value))))))

(defparameter +anthropic-api-host+ "api.anthropic.com"
  "The one remote host a key read from the environment is sent to (#24).")

(defun %loopback-host-p (host)
  "T when HOST (a URL host, IPv6 in brackets or not) is localhost or a
loopback address."
  (let ((h (string-trim "[]" host)))
    (or (string-equal h "localhost")
        (let ((ip (ignore-errors (ip-protocol:parse-ip h))))
          (and ip (ip-protocol:ip-loopback-p ip))))))

(defun %env-key-allowed-p (base-url)
  "#24: T when a key read from the environment may go to BASE-URL: https on
+ANTHROPIC-API-HOST+, or any scheme on a loopback host. Elsewhere the
caller passes :API-KEY (a key, or :ENV for the environment key)."
  (let* ((uri (ignore-errors (quri:uri base-url)))
         (host (and uri (quri:uri-host uri)))
         (scheme (and uri (quri:uri-scheme uri))))
    (and (stringp host)
         (or (and (equalp scheme "https") (string-equal host +anthropic-api-host+))
             (%loopback-host-p host)))))

(defun %key-secret (value)
  "VALUE (string, SECRET or NIL) as a SECRET, or NIL."
  (let ((v (http-protocol:reveal value)))
    (and (stringp v) (plusp (length v)) (http-protocol:make-secret value))))

(defmethod initialize-instance :after ((b anthropic-backend) &key)
  (setf (slot-value b 'api-key) (%key-secret (slot-value b 'api-key))))

(defgeneric anthropic-api-key (backend)
  (:documentation "The plain API key string, or NIL.")
  (:method ((b anthropic-backend))
    (http-protocol:reveal (slot-value b 'api-key))))

(defgeneric (setf anthropic-api-key) (value backend)
  (:documentation "Set the key: a string, an HTTP-PROTOCOL:SECRET, or NIL.")
  (:method (value (b anthropic-backend))
    (setf (slot-value b 'api-key) (%key-secret value))
    value))

(defun make-anthropic-backend (&key base-url (api-key nil api-key-p) default-model version
                                 betas dialect request-fn (prompt-cache :auto)
                                 server-compaction
                                 (request-timeout nil request-timeout-p)
                                 (stream-idle-timeout nil stream-idle-timeout-p)
                                 (connect-timeout nil connect-timeout-p))
  "Timeouts are seconds, NIL for no limit. Left out, each reads its env var,
then the default: :REQUEST-TIMEOUT (ANTHROPIC_TIMEOUT, 600) caps a
non-streaming request; :STREAM-IDLE-TIMEOUT (ANTHROPIC_STREAM_IDLE_TIMEOUT,
300) fails a stream silent that long, with no total cap; :CONNECT-TIMEOUT
(ANTHROPIC_CONNECT_TIMEOUT, 30). A custom :REQUEST-FN owns its own timeouts.
:API-KEY left out reads ANTHROPIC_API_KEY / ANTHROPIC_AUTH_TOKEN only when the
base URL is https://api.anthropic.com or a loopback host (#24); elsewhere pass
the key, or :ENV to send the environment key there on purpose."
  (let ((base-url (or base-url (%env "ANTHROPIC_BASE_URL")
                      +default-anthropic-base-url+)))
    (make-instance 'anthropic-backend
                   :request-timeout (%resolve-seconds
                                     request-timeout request-timeout-p "ANTHROPIC_TIMEOUT"
                                     +default-anthropic-request-timeout+ :request-timeout)
                   :stream-idle-timeout (%resolve-seconds
                                         stream-idle-timeout stream-idle-timeout-p
                                         "ANTHROPIC_STREAM_IDLE_TIMEOUT"
                                         +default-anthropic-stream-idle-timeout+
                                         :stream-idle-timeout)
                   :connect-timeout (%resolve-seconds
                                     connect-timeout connect-timeout-p
                                     "ANTHROPIC_CONNECT_TIMEOUT"
                                     +default-anthropic-connect-timeout+ :connect-timeout)
                   :server-compaction server-compaction
                   :prompt-cache prompt-cache
                   :base-url base-url
                   :api-key (and (or api-key-p (%env-key-allowed-p base-url))
                                 (%resolve-api-key api-key api-key-p
                                                   "ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN"))
                   :default-model (or default-model (%env "ANTHROPIC_MODEL")
                                      +default-anthropic-model+)
                   :version (or version (%env "ANTHROPIC_VERSION")
                                +default-anthropic-version+)
                   :betas (or betas
                              (let ((v (%env "ANTHROPIC_BETA")))
                                (and v (uiop:split-string v :separator ","))))
                   :dialect (or dialect :official)
                   :request-fn request-fn)))

(defun make-vllm-anthropic-backend (&rest args &key base-url dialect
                                                 (api-key :none)
                                    &allow-other-keys)
  "A vLLM server: :COMPAT dialect, no key unless :API-KEY is given (#24)."
  (let ((args (copy-list args)))
    (remf args :base-url)
    (remf args :dialect)
    (remf args :api-key)
    (apply #'make-anthropic-backend
           :base-url (or base-url (%env "ANTHROPIC_BASE_URL")
                         +default-vllm-base-url+)
           :dialect (or dialect :compat)
           :api-key api-key
           args)))

(defun make-llama-server-anthropic-backend (&rest args &key base-url dialect
                                                         (api-key :none)
                                            &allow-other-keys)
  "A llama-server: :COMPAT dialect, no key unless :API-KEY is given (#24)."
  (let ((args (copy-list args)))
    (remf args :base-url)
    (remf args :dialect)
    (remf args :api-key)
    (apply #'make-anthropic-backend
           :base-url (or base-url (%env "ANTHROPIC_BASE_URL")
                         +default-llama-server-base-url+)
           :dialect (or dialect :compat)
           :api-key api-key
           args)))

(defun use-anthropic-backend (&rest args &key &allow-other-keys)
  (setf *llm-backend* (apply #'make-anthropic-backend args)))

(defmethod backend-model ((backend anthropic-backend))
  (anthropic-default-model backend))

(defmethod backend-supports-p ((backend anthropic-backend) (feature (eql :tools)))
  t)

(defmethod backend-supports-p ((backend anthropic-backend) (feature (eql :stream)))
  t)

(defmethod backend-supports-p ((backend anthropic-backend) (feature (eql :vision)))
  t)

(defmethod backend-supports-p ((backend anthropic-backend)
                               (feature (eql :thinking)))
  t)

(defmethod backend-supports-p ((backend anthropic-backend)
                               (feature (eql :structured-output)))
  (not (eq (anthropic-dialect backend) :compat)))

(defmethod backend-supports-p ((backend anthropic-backend)
                               (feature (eql :native-tools)))
  (not (eq (anthropic-dialect backend) :compat)))

(defun %ht (&rest kvs)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on kvs by #'cddr
          unless (or (null k) (eq v :omit) (null v))
            do (setf (gethash k h) v))
    h))

(defun %join (base path)
  (format nil "~a~a" (string-right-trim "/" (or base "")) path))

(defvar *request-betas* nil
  "Beta names the request body needs (bound around one request by GENERATE /
STREAM-GENERATE from %BODY-BETAS), merged into anthropic-beta.")

(defun %headers (backend &key (accept "application/json"))
  (let ((h `(("content-type" . "application/json")
             ("accept" . ,accept)
             ("anthropic-version" . ,(or (anthropic-version backend)
                                         +default-anthropic-version+)))))
    (let ((key (slot-value backend 'api-key)))
      (when key
        ;; SECRETs: backtraces and conditions print them redacted (#54)
        (push (cons "x-api-key" key) h)
        (push (cons "authorization"
                    (http-protocol:make-secret
                     (concatenate 'string "Bearer " (http-protocol:reveal key))))
              h)))
    (let ((betas (remove-duplicates
                  (append (if (stringp (anthropic-betas backend))
                              (list (anthropic-betas backend))
                              (llm-protocol::%as-list (anthropic-betas backend)))
                          *request-betas*)
                  :test #'equal :from-end t)))
      (when betas
        (push (cons "anthropic-beta"
                    (if (stringp betas)
                        betas
                        (format nil "~{~a~^,~}" (llm-protocol::%as-list betas))))
              h)))
    h))

(defun %body-string (response)
  (let ((b (http-protocol:response-body response)))
    (cond
      ((stringp b) b)
      ((and (vectorp b) (not (stringp b)))
       (babel:octets-to-string b :encoding :utf-8))
      (t ""))))

(defun %request-timeout-spec (backend want-stream)
  "http-protocol timeout plist for one request.
   Streaming: :CONNECT + :READ (idle), no :TOTAL, so a stream that keeps
   producing tokens is never cut off. Non-streaming: :CONNECT + :TOTAL
   (the server is silent until the whole answer is ready)."
  (let ((connect (anthropic-connect-timeout backend)))
    (if want-stream
        (list :connect connect :read (anthropic-stream-idle-timeout backend))
        (list :connect connect :total (anthropic-request-timeout backend)))))

(defun %http-request (method url &key headers content want-stream
                                   (timeout (list :connect +default-anthropic-connect-timeout+
                                                  :total +default-anthropic-request-timeout+)))
  (unless http-protocol:*http-backend*
    (error 'llm-error
           :message "*http-backend* is nil — bind an http-protocol backend"))
  (let ((res (apply #'http:request method url
                    :headers headers
                    :timeout timeout
                    :want-stream (and want-stream t)
                    ;; #24: no redirect: the key never follows one to another host
                    :max-redirects 0
                    (and content (list :content content)))))
    (values (http-protocol:response-status res)
            (if want-stream
                (http-protocol:response-body res)
                (%body-string res))
            ;; the raw header: MAKE-LLM-HTTP-ERROR reads seconds or an HTTP date
            (http-protocol:response-header res "retry-after"))))

(defun %request (backend method path &optional object &key want-stream accept)
  "→ (values status body retry-after). Transport failures are typed
(%CALL-WITH-ANTHROPIC-TRANSPORT-ERRORS, src/errors.lisp); statuses are values."
  (let* ((custom (anthropic-request-fn backend))
         (url (%join (anthropic-base-url backend) path))
         (content (and object (stack-json:encode object)))
         (headers (%headers backend
                            :accept (or accept
                                        (if want-stream
                                            "text/event-stream"
                                            "application/json")))))
    (%call-with-anthropic-transport-errors
     backend
     (lambda ()
       (multiple-value-bind (status body retry-after)
           (if custom
               ;; a custom transport keeps its call shape and owns its timeouts
               (funcall custom method url :headers headers :content content
                                          :want-stream want-stream)
               (%http-request method url :headers headers :content content
                                         :want-stream want-stream
                                         :timeout (%request-timeout-spec
                                                   backend want-stream)))
         (values status body retry-after))))))

(defun %error-message (obj fallback)
  (cond
    ((and (hash-table-p obj) (hash-table-p (gethash "error" obj)))
     (or (gethash "message" (gethash "error" obj)) fallback))
    ((and (hash-table-p obj) (gethash "error" obj))
     (let ((err (gethash "error" obj)))
       (if (stringp err) err (princ-to-string err))))
    (t fallback)))

(defun %str (x)
  (cond
    ((or (null x) (eq x :null)) "")
    ((stringp x) x)
    (t (princ-to-string x))))

(defun %usb8-p (x)
  (and (vectorp x)
       (not (stringp x))
       (or (zerop (length x))
           (integerp (aref x 0)))))

(defun %base64 (octets)
  "RFC 4648 base64 (padded) of OCTETS via encoding-protocol."
  (encoding-protocol:encode (coerce octets '(vector (unsigned-byte 8))) :encoding :base64))

(defun %image-data-base64 (part)
  (let ((data (llm-image-part-data part)))
    (cond
      ((null data) "")
      ((stringp data) data)
      ((%usb8-p data) (%base64 data))
      (t (princ-to-string data)))))

(defun encode-image-part (part)
  "Encode LLM-IMAGE-PART as an Anthropic image content block.
   URL → {type:image, source:{type:url, url}}
   data → {type:image, source:{type:base64, media_type, data}}"
  (check-type part llm-image-part)
  (%ht "type" "image"
       "source" (if (llm-image-part-url part)
                    (%ht "type" "url" "url" (llm-image-part-url part))
                    (%ht "type" "base64"
                         "media_type" (or (llm-image-part-media-type part)
                                          "image/png")
                         "data" (%image-data-base64 part)))))

(defun %json-args (arguments)
  (cond
    ((null arguments) (%ht))
    ((hash-table-p arguments) arguments)
    ((stringp arguments)
     (or (ignore-errors (stack-json:decode arguments)) (%ht)))
    (t arguments)))

(defun %wire-tool-call (part)
  (let ((h (%ht "type" (if (and (not (eq *anthropic-dialect* :compat))
                                (anthropic-tool-call-part-p part)
                                (anthropic-tool-call-server-p part))
                           "server_tool_use"
                           "tool_use")
                "id" (or (llm-tool-call-part-id part) "toolu_0")
                "name" (llm-tool-call-part-name part)
                "input" (%json-args (llm-tool-call-part-arguments part)))))
    (when (anthropic-tool-call-part-p part)
      (%put-options h (anthropic-tool-call-extras part)))
    h))

(defun %wire-part (part)
  (etypecase part
    (anthropic-block-part
     (let ((b (anthropic-block-part-block part)))
       (if (hash-table-p b) b nil)))
    (anthropic-text-part
     (let ((h (%ht "type" "text" "text" (or (llm-text-part-text part) ""))))
       (when (anthropic-text-citations part)
         (setf (gethash "citations" h) (anthropic-text-citations part)))
       h))
    (llm-text-part
     (%ht "type" "text" "text" (or (llm-text-part-text part) "")))
    (llm-image-part
     (encode-image-part part))
    (llm-audio-part
     (%unsupported-audio-part part))
    (llm-thinking-part
     (if (eq (llm-thinking-part-signature part) :redacted)
         ;; %parse-block keeps redacted_thinking's data as the text
         (%ht "type" "redacted_thinking"
              "data" (or (llm-thinking-part-text part) ""))
         (let ((sig (llm-thinking-part-signature part)))
           ;; #25: the Messages API refuses an unsigned thinking block (another
           ;; provider's reasoning, a store that lost it): left out on :official
           (unless (and (not (and (stringp sig) (plusp (length sig))))
                        (not (eq *anthropic-dialect* :compat)))
             (let ((h (%ht "type" "thinking"
                           "thinking" (or (llm-thinking-part-text part) ""))))
               (when sig
                 (setf (gethash "signature" h) sig))
               h)))))
    (llm-tool-call-part
     (%wire-tool-call part))
    (llm-tool-result-part
     (%ht "type" "tool_result"
          "tool_use_id" (llm-tool-result-part-id part)
          "content" (or (llm-tool-result-part-content part) "")
          "is_error" (if (llm-tool-result-part-error-p part) t :omit)))
    (llm-part nil)))

(defun %unsupported-audio-part (part)
  "The Messages API has no audio input block: signal LLM-UNSUPPORTED (#11).
USE-VALUE sends a block of the caller's in its place; NIL drops the part."
  (restart-case
      (error 'llm-unsupported
             :message (format nil "the Anthropic Messages API takes no audio input~@[ (~a)~]"
                              (llm-audio-part-media-type part)))
    (use-value (block)
      :report "Send another content block in place of the audio part (NIL drops it)"
      block)))

(defun %content-blocks (parts)
  (let ((blocks (remove nil (mapcar #'%wire-part parts))))
    (cond
      ((null blocks) (vector))
      ((and (null (rest blocks))
            (equal (gethash "type" (first blocks)) "text"))
       (gethash "text" (first blocks)))
      (t (map 'vector #'identity blocks)))))

(defun %wire-messages (turns)
  "→ (values system messages-vector). Tool turns become user tool_result blocks."
  (let ((system nil)
        (msgs '())
        (pending-tools '()))
    (labels ((flush-tools ()
               (when pending-tools
                 (push (%ht "role" "user"
                            "content" (map 'vector #'identity
                                           (nreverse pending-tools)))
                       msgs)
                 (setf pending-tools nil)))
             (push-msg (role content)
               (flush-tools)
               (push (%ht "role" role "content" content) msgs)))
      (dolist (turn (coerce-turns turns))
        (ecase (llm-turn-role turn)
          (:system
           (let ((tx (turn-text turn)))
             (when (plusp (length tx))
               (setf system (if system (format nil "~a~%~a" system tx) tx)))))
          (:user
           (push-msg "user" (%content-blocks (llm-turn-parts turn))))
          (:assistant
           (push-msg "assistant" (%content-blocks (llm-turn-parts turn))))
          (:tool
           (dolist (p (llm-turn-parts turn))
             (let ((b (%wire-part p)))
               (when b (push b pending-tools)))))))
      (flush-tools)
      (values system (map 'vector #'identity (nreverse msgs))))))

(defun %wire-tool (tool)
  (cond
    ((anthropic-tool-p tool)
     (if (eq *anthropic-dialect* :compat)
         (%wire-compat-tool tool)
         (%wire-native-tool tool)))
    ((keywordp tool)
     (%wire-tool (make-anthropic-tool tool)))
    ((stringp tool)
     (%wire-tool (make-anthropic-tool tool)))
    ((llm-tool-p tool)
     (%ht "name" (llm-tool-name tool)
          "description" (or (llm-tool-description tool) "")
          "input_schema" (or (llm-tool-parameters tool)
                             (%ht "type" "object" "properties" (%ht)))))
    ((hash-table-p tool) tool)
    ((and (consp tool) (keywordp (car tool)) (or (getf tool :type) (getf tool :kind)))
     (%wire-tool (apply #'make-anthropic-tool
                        (or (getf tool :kind) :web-search)
                        tool)))
    ((and (consp tool) (keywordp (car tool)))
     (%wire-tool (make-llm-tool :name (getf tool :name)
                                :description (getf tool :description)
                                :parameters (getf tool :parameters))))
    (t (error 'llm-error :message (format nil "not a tool: ~s" tool)))))

(defun %wire-tool-choice (choice)
  (etypecase choice
    (null nil)
    ((eql :auto) (%ht "type" "auto"))
    ((eql :none) (%ht "type" "none"))
    ((eql :required) (%ht "type" "any"))
    (string (%ht "type" "tool" "name" choice))
    (hash-table choice)))

(defun %apply-settings-extra (body settings)
  (let ((extra (and settings (llm-settings-extra settings))))
    (when extra
      (flet ((put (k v)
               (let ((key (if (stringp k)
                              k
                              (substitute #\_ #\- (string-downcase (symbol-name k))))))
                 ;; :prompt-cache is ours (breakpoints), not a wire field.
                 (unless (or (nth-value 1 (gethash key body))
                             (member key '("prompt_cache" "server_compaction")
                                     :test #'equal))
                   (setf (gethash key body)
                         (if (keywordp v)
                             (string-downcase (symbol-name v))
                             v))))))
        (cond
          ((hash-table-p extra)
           (maphash #'put extra))
          ((and (consp extra) (or (keywordp (car extra)) (stringp (car extra))))
           (loop for (k v) on extra by #'cddr
                 do (put k v))))))
    body))

;;; --- prompt cache ----------------------------------------------------------
;;; Breakpoints on the last tool, the system prompt and the last two messages
;;; (4 = the API maximum). The prefix up to each one is cached, so a long agent
;;; run re-reads tools + system + history from cache instead of paying again.

(defun %settings-extra-get (settings key)
  "→ (values value found-p) for KEY in SETTINGS extra (plist or hash table)."
  (let ((extra (and settings (llm-settings-extra settings))))
    (cond
      ((hash-table-p extra)
       (multiple-value-bind (v found)
           (gethash (substitute #\_ #\- (string-downcase (symbol-name key))) extra)
         (if found (values v t) (gethash key extra))))
      ((consp extra)
       (loop for (k v) on extra by #'cddr
             when (and (symbolp k) (string= (symbol-name k) (symbol-name key)))
               return (values v t))))))

(defun %prompt-cache-p (backend settings)
  (multiple-value-bind (v found) (%settings-extra-get settings :prompt-cache)
    (let ((mode (if found v (anthropic-prompt-cache backend))))
      (if (eq mode :auto)
          (eq (or (anthropic-dialect backend) :official) :official)
          (and mode t)))))

(defun %ephemeral ()
  (%ht "type" "ephemeral"))

(defun %copy-ht (h)
  (let ((new (make-hash-table :test (hash-table-test h))))
    (maphash (lambda (k v) (setf (gethash k new) v)) h)
    new))

(defun %cacheable-block-p (b)
  (and (hash-table-p b)
       (not (member (gethash "type" b) '("thinking" "redacted_thinking")
                    :test #'equal))))

(defun %cache-content (content)
  "CONTENT (string or block vector) with cache_control on its last cacheable
block, or NIL when there is none. Never mutates the caller's blocks."
  (cond
    ((and (stringp content) (plusp (length content)))
     (vector (%ht "type" "text" "text" content "cache_control" (%ephemeral))))
    ((and (vectorp content) (not (stringp content)))
     (let ((i (position-if #'%cacheable-block-p content :from-end t)))
       (when i
         (let ((copy (copy-seq content))
               (b (%copy-ht (aref content i))))
           (setf (gethash "cache_control" b) (%ephemeral)
                 (aref copy i) b)
           copy))))))

(defun %mark-cache-breakpoints (body)
  "Put cache_control on the last tool, the system prompt and the last two
messages of BODY. Copies what it changes."
  (let ((tools (gethash "tools" body))
        (system (gethash "system" body))
        (messages (gethash "messages" body)))
    (when (and (vectorp tools) (plusp (length tools))
               (hash-table-p (aref tools (1- (length tools)))))
      (let ((copy (copy-seq tools))
            (last (%copy-ht (aref tools (1- (length tools))))))
        (setf (gethash "cache_control" last) (%ephemeral)
              (aref copy (1- (length copy))) last
              (gethash "tools" body) copy)))
    (when (stringp system)
      (let ((c (%cache-content system)))
        (when c (setf (gethash "system" body) c))))
    (when (vectorp messages)
      (let ((copy (copy-seq messages))
            (marked 0))
        (loop for i from (1- (length copy)) downto 0
              while (< marked 2)
              do (let* ((m (aref copy i))
                        (c (and (hash-table-p m)
                                (%cache-content (gethash "content" m)))))
                   (when c
                     (let ((nm (%copy-ht m)))
                       (setf (gethash "content" nm) c
                             (aref copy i) nm)
                       (incf marked)))))
        (setf (gethash "messages" body) copy)))
    body))

;;; --- API-side compaction ---------------------------------------------------

(defparameter +compaction-beta+ "compact-2026-09-04"
  "Beta of on-demand compaction (SERVER-COMPACT, compaction.lisp): on the
summarize request and on every request that carries its signed block.")

;;; The API summarizes earlier turns into a `compaction` block once the prompt
;;; crosses the trigger. The block comes back as an ANTHROPIC-BLOCK-PART and is
;;; sent back verbatim; the API drops everything before it.

(defun %compaction-edit (spec)
  (let ((edit (%ht "type" "compact_20260112")))
    (flet ((trigger (n)
             (check-type n (integer 50000 *))
             (setf (gethash "trigger" edit) (%ht "type" "input_tokens" "value" n))))
      (cond
        ((eq spec t))
        ((integerp spec) (trigger spec))
        ((consp spec)
         (destructuring-bind (&key trigger instructions pause-after-compaction) spec
           (when trigger (trigger trigger))
           (when instructions
             (setf (gethash "instructions" edit) instructions))
           (when pause-after-compaction
             (setf (gethash "pause_after_compaction" edit) t))))
        (t (error 'llm-error
                  :message (format nil "bad :server-compaction ~s" spec)))))
    edit))

(defun %apply-server-compaction (backend settings body)
  "Add a compact_20260112 edit unless the caller set context_management."
  (multiple-value-bind (v found) (%settings-extra-get settings :server-compaction)
    (let ((spec (if found v (anthropic-server-compaction backend))))
      (when (and spec
                 (not (nth-value 1 (gethash "context_management" body)))
                 ;; The API refuses threshold compaction next to a signed
                 ;; (on-demand) block: that conversation compacts on demand.
                 (not (%body-carries-signed-compaction-p body)))
        (setf (gethash "context_management" body)
              (%ht "edits" (vector (%compaction-edit spec)))))))
  body)

(defun %body-betas (body)
  "Beta names BODY's context_management edits need."
  (let ((cm (gethash "context_management" body))
        (betas '()))
    (when (hash-table-p cm)
      (loop for edit across (coerce (or (gethash "edits" cm) #()) 'vector)
            for type = (and (hash-table-p edit) (gethash "type" edit))
            do (cond
                 ((equal type "compact_20260112")
                  (pushnew "compact-2026-01-12" betas :test #'equal))
                 ((and (stringp type)
                       (or (search "clear_tool_uses" type)
                           (search "clear_thinking" type)))
                  (pushnew "context-management-2025-06-27" betas :test #'equal)))))
    (when (or (nth-value 1 (gethash "compaction" body))
              (%body-carries-signed-compaction-p body))
      (pushnew +compaction-beta+ betas :test #'equal))
    (nreverse betas)))

(defmethod compaction-part-p ((part anthropic-block-part))
  (let ((b (anthropic-block-part-block part)))
    (and (hash-table-p b)
         (equal "compaction" (gethash "type" b))
         (stringp (gethash "content" b))
         t)))

(defun %messages-body (backend turns &key model settings tools tool-choice stream)
  (let* ((*anthropic-dialect* (or (anthropic-dialect backend) :official))
         (settings (coerce-settings settings))
         (model (or model (anthropic-default-model backend)))
         (max (or (and settings (llm-settings-max-tokens settings)) 4096)))
    (multiple-value-bind (system messages)
        (%wire-messages turns)
      (let ((body (%ht "model" model
                       "max_tokens" max
                       "system" (or system :omit)
                       "messages" messages
                       "temperature" (and settings (llm-settings-temperature settings))
                       "top_p" (and settings (llm-settings-top-p settings))
                       "stop_sequences" (and settings (llm-settings-stop settings))
                       "tools" (and tools (map 'vector #'%wire-tool
                                               (llm-protocol::%as-list tools)))
                       "tool_choice" (%wire-tool-choice tool-choice)
                       "stream" (if stream t :omit))))
        (%apply-settings-extra body settings)
        (%apply-output-format body settings)
        (%apply-server-compaction backend settings body)
        (when (%prompt-cache-p backend settings)
          (%mark-cache-breakpoints body))
        (values model body)))))

(defun %apply-output-format (body settings)
  "Structured outputs (#10): with an :OUTPUT schema and the :official dialect,
set output_config.format to {type: json_schema, schema: <the JSON Schema>}.
Other output_config keys (from :extra, e.g. effort) are kept; a format given
there is replaced. The :compat dialect sends nothing (the reply is parsed and
repaired by llm-protocol as before)."
  (let ((schema (and settings (llm-settings-output settings))))
    (when (and schema (eq *anthropic-dialect* :official))
      (let* ((old (gethash "output_config" body))
             (config (if (hash-table-p old) (%copy-ht old) (%ht))))
        (setf (gethash "format" config)
              (%ht "type" "json_schema"
                   "schema" (structured-output-json-schema schema))
              (gethash "output_config" body) config))))
  body)

(defun %finish-reason (raw)
  (cond
    ((or (null raw) (eq raw :null)) :stop)
    ((or (string-equal raw "end_turn") (string-equal raw "stop_sequence")) :stop)
    ((string-equal raw "max_tokens") :length)
    ((string-equal raw "tool_use") :tool-use)
    ((string-equal raw "compaction") :compaction)
    ;; #19: a refusal is HTTP 200 with no content; keep it apart from :stop
    ((string-equal raw "refusal") :refusal)
    ((string-equal raw "pause_turn") :pause-turn)
    (t :stop)))

(defclass anthropic-response (llm-response)
  ((stop-details :initarg :stop-details :initform nil
                 :accessor anthropic-response-stop-details
                 :documentation "stop_details as a plist (:type :category :explanation),
or NIL. Set on a refusal.")
   (input-transformations :initarg :input-transformations :initform nil
                          :accessor anthropic-response-input-transformations
                          :documentation "input_transformations as a list of plists
(:type :path :reason), oldest first. Sent with the thinking-binding-controls
beta: a thinking_dropped entry is a replayed thinking block the API dropped."))
  (:documentation "An LLM-RESPONSE with the Messages API fields that have no
protocol slot."))

(defun anthropic-response-p (x)
  (typep x 'anthropic-response))

(defun %json-key (key)
  (intern (substitute #\- #\_ (string-upcase key)) :keyword))

(defun %json-plist (obj)
  "A JSON object's scalar fields as a plist with keyword keys; null → NIL.
Anything but a hash table → NIL."
  (when (hash-table-p obj)
    (let ((keys (sort (loop for k being the hash-keys of obj collect k) #'string<)))
      (loop for k in keys
            for v = (gethash k obj)
            unless (or (hash-table-p v) (and (vectorp v) (not (stringp v))))
              append (list (%json-key k) (if (eq v :null) nil v))))))

(defun %input-transformations (obj)
  (loop for e in (llm-protocol::%as-list (and (hash-table-p obj)
                                              (gethash "input_transformations" obj)))
        when (hash-table-p e)
          collect (%json-plist e)))

(defun %usage (obj)
  (when (hash-table-p obj)
    (flet ((n (key)
             (let ((v (gethash key obj)))
               (and (integerp v) v))))
      (let ((in (or (n "input_tokens") 0))
            (out (or (n "output_tokens") 0))
            (read (n "cache_read_input_tokens"))
            (write (n "cache_creation_input_tokens")))
        (make-llm-usage :input-tokens in :output-tokens out
                        :cache-read-tokens read :cache-write-tokens write
                        ;; Billed total: compaction iterations are not in the
                        ;; top-level counts.
                        :total-tokens (+ in out (or read 0) (or write 0)
                                         (%compaction-iteration-tokens obj)))))))

(defun %compaction-iteration-tokens (usage)
  (let ((its (gethash "iterations" usage)))
    (if (vectorp its)
        (loop for it across its
              when (and (hash-table-p it) (equal "compaction" (gethash "type" it)))
                sum (+ (or (gethash "input_tokens" it) 0)
                       (or (gethash "output_tokens" it) 0)))
        0)))

(defun %merge-usage (start delta)
  "message_start reports the prompt; message_delta the final output count.
Keep START's prompt counts where DELTA leaves them out."
  (cond
    ((null delta) start)
    ((null start) delta)
    (t
     (flet ((pick (reader)
              (let ((d (funcall reader delta)))
                (if (and d (plusp d)) d (funcall reader start)))))
       (let ((in (pick #'llm-usage-input-tokens))
             (out (pick #'llm-usage-output-tokens))
             (read (pick #'llm-usage-cache-read-tokens))
             (write (pick #'llm-usage-cache-write-tokens)))
         (make-llm-usage :input-tokens in :output-tokens out
                         :cache-read-tokens read :cache-write-tokens write
                         :total-tokens (+ (or in 0) (or out 0)
                                          (or read 0) (or write 0))))))))

(defun %tool-call-extras (block)
  (let ((extras nil))
    (maphash (lambda (k v)
               (unless (member k '("type" "id" "name" "input") :test #'string-equal)
                 (setf extras (list* (intern (string-upcase
                                              (substitute #\- #\_ k))
                                             :keyword)
                                     v extras))))
             block)
    extras))

(defun %parse-block (block)
  (when (hash-table-p block)
    (let ((type (gethash "type" block)))
      (cond
        ((string-equal type "text")
         (let ((cites (gethash "citations" block)))
           (if cites
               (make-instance 'anthropic-text-part
                              :text (%str (gethash "text" block))
                              :citations cites)
               (make-llm-text-part :text (%str (gethash "text" block))))))
        ((string-equal type "thinking")
         (make-llm-thinking-part :text (%str (gethash "thinking" block))
                                 :signature (gethash "signature" block)))
        ((string-equal type "redacted_thinking")
         (make-llm-thinking-part :text (%str (or (gethash "data" block) ""))
                                 :signature :redacted))
        ((or (string-equal type "tool_use") (%server-call-type-p type))
         (make-instance 'anthropic-tool-call-part
                        :id (gethash "id" block)
                        :name (gethash "name" block)
                        :arguments (let ((in (gethash "input" block)))
                                     (if (stringp in)
                                         in
                                         (stack-json:encode (or in (%ht)))))
                        :server-p (%server-call-type-p type)
                        :extras (%tool-call-extras block)))
        ((or (%server-result-type-p type)
             (string-equal type "document")
             (string-equal type "container_upload"))
         (make-anthropic-block-part block))
        (t (and type (make-anthropic-block-part block)))))))

(defun %parse-message (obj requested-model)
  (let* ((blocks (llm-protocol::%as-list (and (hash-table-p obj)
                                              (gethash "content" obj))))
         (parts (remove nil (mapcar #'%parse-block blocks))))
    (make-instance 'anthropic-response
                   :id (and (hash-table-p obj) (gethash "id" obj))
                   :parts parts
                   :model (or (and (hash-table-p obj) (gethash "model" obj)) requested-model)
                   :finish-reason (%finish-reason (and (hash-table-p obj)
                                                       (gethash "stop_reason" obj)))
                   :usage (%usage (and (hash-table-p obj) (gethash "usage" obj)))
                   :stop-details (%json-plist (and (hash-table-p obj)
                                                   (gethash "stop_details" obj)))
                   :input-transformations (%input-transformations obj))))

(defmethod generate ((backend anthropic-backend) turns &key model settings
                     tools tool-choice output)
  (declare (ignore output))
  (multiple-value-bind (model body)
      (%messages-body backend turns :model model :settings settings
                      :tools tools :tool-choice tool-choice)
    (multiple-value-bind (status text retry-after)
        (let ((*request-betas* (%body-betas body)))
          (%request backend :post "/messages" body))
      (%parse-message (%decode status text :retry-after retry-after
                                           :backend backend :model model)
                      model))))

(defmethod list-models ((backend anthropic-backend) &key)
  (handler-bind ((llm-http-error
                  (lambda (c)
                    (when (eql (llm-http-error-status c) 404)
                      (use-value nil c)))))
    (let ((obj (multiple-value-bind (status text)
                   (%request backend :get "/models")
                 (%decode status text :backend backend))))
      (or (mapcar (lambda (m)
                    (make-llm-model-info
                     :id (if (hash-table-p m) (gethash "id" m) (%str m))
                     :owned-by "anthropic"
                     :context-window (and (hash-table-p m)
                                          (let ((n (gethash "max_input_tokens" m)))
                                            (and (integerp n) (plusp n) n)))))
                  (llm-protocol::%as-list
                   (or (and (hash-table-p obj) (gethash "data" obj)) obj)))
          (list (make-llm-model-info :id (anthropic-default-model backend)
                                     :owned-by "anthropic"))))))
