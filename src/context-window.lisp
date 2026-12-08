(in-package #:llm-protocol-anthropic)

;;; Context windows (#13). LLM-PROTOCOL:CONTEXT-WINDOW on an ANTHROPIC-BACKEND
;;; is the first of:
;;;
;;;   1. MODEL's own window, when MODEL is an LLM-MODEL-INFO that has one;
;;;   2. *LLM-CATALOG*'s entry for the model on this backend's provider (no
;;;      request);
;;;   3. ANTHROPIC-MODEL-CONTEXT-WINDOW: the Models API's "max_input_tokens"
;;;      for the model (GET <base>/models/{id}), else the family table below,
;;;      else NIL. One request per model id and backend; the answer, NIL
;;;      included, is cached on the backend;
;;;   4. the catalog provider's window.
;;;
;;; NIL means "not known": the caller keeps its own default. A failed lookup
;;; (an LLM-ERROR such as a 401 / 404 / 5xx answer, or an HTTP-PROTOCOL:HTTP-ERROR
;;; from the transport) is not an error here: a window is advisory and must
;;; not break a run. It falls through to the table.

(defparameter +anthropic-context-windows+
  ;; Context windows of the Claude model families, from the "All models" table
  ;; of https://platform.claude.com/docs/en/about-claude/models/overview
  ;; (checked 2026-12-04). Retired models are kept: Bedrock and Google Cloud
  ;; still serve some of them, and ids live on in configs.
  '(("claude-fable-5-2" . 1000000)
    ("claude-mythos-5-2" . 1000000)
    ("claude-fable-5-1" . 1000000)
    ("claude-mythos-5-1" . 1000000)
    ("claude-fable-5" . 1000000)
    ("claude-mythos-5" . 1000000)
    ("claude-opus-5-5" . 1000000)
    ("claude-opus-5" . 1000000)
    ("claude-opus-4-8" . 1000000)
    ("claude-opus-4-7" . 1000000)
    ("claude-opus-4-6" . 1000000)
    ("claude-opus-4-5" . 200000)
    ("claude-opus-4-1" . 200000)
    ("claude-opus-4" . 200000)
    ("claude-sonnet-5-5" . 1000000)
    ("claude-sonnet-5" . 1000000)
    ("claude-sonnet-4-6" . 1000000)
    ("claude-sonnet-4-5" . 200000)
    ("claude-sonnet-4" . 200000)
    ("claude-haiku-5-5" . 1000000)
    ("claude-haiku-4-5" . 200000))
  "Model family id → context window in tokens: the fallback when the Models API
gives no answer. See ANTHROPIC-TABLE-CONTEXT-WINDOW for how an id matches.")

(defun %platform-model-id (id)
  "ID without a platform prefix: \"anthropic.claude-…\" and
\"us.anthropic.claude-…\" (Bedrock) → \"claude-…\"."
  (let ((at (search "anthropic." id)))
    (if at (subseq id (+ at (length "anthropic."))) id)))

(defun %snapshot-suffix-p (suffix)
  "T when SUFFIX is what may follow a family id in a snapshot id: nothing, or
\"-\" / \"@\" and an 8-digit date (claude-sonnet-4-20250514,
claude-opus-4-5@20251101), with anything after the date (Bedrock's -v1:0)."
  (or (zerop (length suffix))
      (and (>= (length suffix) 9)
           (member (char suffix 0) '(#\- #\@))
           (every #'digit-char-p (subseq suffix 1 9))
           (or (= (length suffix) 9) (not (digit-char-p (char suffix 9)))))))

(defun anthropic-table-context-window (model-id)
  "The context window +ANTHROPIC-CONTEXT-WINDOWS+ gives MODEL-ID (a string), or
NIL. MODEL-ID matches a family when it is the family id, or the family id and
a snapshot date, after any Bedrock prefix. A later version of a family
(claude-opus-6) is not in the table: NIL."
  (when (stringp model-id)
    (let ((id (string-downcase (%platform-model-id model-id))))
      (loop for (family . window) in +anthropic-context-windows+
            when (and (<= (length family) (length id))
                      (string= family id :end2 (length family))
                      (%snapshot-suffix-p (subseq id (length family))))
              return window))))

(defun %positive-integer (value)
  (and (integerp value) (plusp value) value))

(defun %fetch-model-window (backend id)
  "The \"max_input_tokens\" of GET <base>/models/{ID}, or NIL when the answer has
none. Signals what %REQUEST and %DECODE signal."
  (let ((obj (multiple-value-bind (status text retry-after)
                 (%request backend :get (concatenate 'string "/models/" (quri:url-encode id)))
               (%decode status text :retry-after retry-after
                                   :backend backend :model id))))
    (and (hash-table-p obj)
         (%positive-integer (gethash "max_input_tokens" obj)))))

(defun %model-windows (backend)
  (or (slot-value backend 'model-windows)
      (setf (slot-value backend 'model-windows)
            (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t))))

(defun anthropic-model-context-window (backend model-id)
  "MODEL-ID's context window on BACKEND: the Models API's max_input_tokens,
else ANTHROPIC-TABLE-CONTEXT-WINDOW, else NIL. Asks the API once per id and
caches the answer on BACKEND. A failed request (an LLM-ERROR or an
HTTP-PROTOCOL:HTTP-ERROR) falls back to the table; it signals nothing."
  (check-type backend anthropic-backend)
  (check-type model-id string)
  (let ((cache (%model-windows backend)))
    (multiple-value-bind (window cached-p) (gethash model-id cache)
      (if cached-p
          window
          (setf (gethash model-id cache)
                (or (handler-case (%fetch-model-window backend model-id)
                      ((or llm-error http-protocol:http-error) () nil))
                    (anthropic-table-context-window model-id)))))))

(defun %catalog-entry-window (backend id)
  "*LLM-CATALOG*'s window for model ID on BACKEND's provider, no request."
  (let ((provider (%catalog-provider backend)))
    (and provider id
         (let ((info (find-if (lambda (m)
                                (and (llm-model-info-p m) (equal id (llm-model-info-id m))))
                              (llm-provider-models provider))))
           (and info (llm-model-info-context-window info))))))

(defun %catalog-provider (backend)
  (and *llm-catalog*
       (find backend (list-providers *llm-catalog*) :key #'llm-provider-backend :test #'eq)))

(defmethod context-window ((backend anthropic-backend) model)
  "MODEL's context window on BACKEND (rules: this file's header). MODEL is an id
string, an LLM-MODEL-INFO, or NIL for the backend's default model."
  (let ((id (cond ((llm-model-info-p model) (llm-model-info-id model))
                  ((null model) (anthropic-default-model backend))
                  ((stringp model) model)
                  ((symbolp model) (string-downcase (symbol-name model))))))
    (or (and (llm-model-info-p model) (llm-model-info-context-window model))
        (%catalog-entry-window backend id)
        (and (stringp id) (plusp (length id)) (anthropic-model-context-window backend id))
        (let ((provider (%catalog-provider backend)))
          (and provider (llm-provider-context-window provider))))))

(defmethod (setf anthropic-base-url) :after (url (backend anthropic-backend))
  "Another base URL is another server: its windows are asked afresh."
  (declare (ignore url))
  (setf (slot-value backend 'model-windows) nil))
