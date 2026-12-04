(in-package #:llm-protocol-anthropic/tests)

;;; llm:context-window on anthropic-backend (#13): Models API, cache, table, NIL.

(defun %models-backend (answer &key (log (list nil)))
  "A backend whose GET /models/{id} returns (funcall ANSWER id) → (values status
body); LOG's car collects the requested URLs."
  (llm-protocol-anthropic:make-anthropic-backend
   :base-url "http://example.invalid/v1"
   :api-key "sk-test"
   :request-fn (lambda (method url &key headers content want-stream)
                 (declare (ignore headers content want-stream))
                 (push url (car log))
                 (let ((at (search "/models/" url)))
                   (if (and (eq method :get) at)
                       (funcall answer (subseq url (+ at (length "/models/"))))
                       (values 500 "{}"))))))

(defun %model-object (id window)
  (stack-json:encode (%ht "type" "model" "id" id "display_name" id
                          "max_input_tokens" window "max_tokens" 128000)))

(deftest context-window-from-models-api
  (let* ((log (list nil))
         (backend (%models-backend (lambda (id) (values 200 (%model-object id 777000))) :log log)))
    ;; A default other than the model asked first, so NIL is a second request.
    (setf (llm-protocol-anthropic:anthropic-default-model backend) "claude-sonnet-5-5")
    (ok (= 777000 (llm-protocol:context-window backend "claude-opus-5-5"))
        "the API's max_input_tokens wins over the table")
    (ok (equal '("http://example.invalid/v1/models/claude-opus-5-5") (car log)))
    (ok (= 777000 (llm-protocol:context-window backend "claude-opus-5-5")))
    (ok (= 1 (length (car log))) "cached per model: one request")
    (ok (= 777000 (llm-protocol:context-window backend nil))
        "NIL is the backend's default model")
    (llm-protocol:context-window backend "claude-haiku-4-5")
    (ok (= 3 (length (car log))) "another model is another request")
    (setf (llm-protocol-anthropic:anthropic-base-url backend) "http://other.invalid/v1")
    (llm-protocol:context-window backend "claude-opus-5-5")
    (ok (= 4 (length (car log))) "a new base URL asks again")))

(deftest context-window-answer-without-limit-uses-table
  (let ((backend (%models-backend
                  (lambda (id) (values 200 (stack-json:encode (%ht "type" "model" "id" id)))))))
    (ok (= 1000000 (llm-protocol:context-window backend "claude-opus-5-5")))))

(deftest context-window-table-fallback
  (dolist (answer (list (lambda (id) (declare (ignore id))
                          (values 404 "{\"type\":\"error\",\"error\":{\"type\":\"not_found_error\",\"message\":\"model\"}}"))
                        (lambda (id) (declare (ignore id))
                          (values 401 "{\"type\":\"error\",\"error\":{\"type\":\"authentication_error\",\"message\":\"bad key\"}}"))
                        (lambda (id) (declare (ignore id)) (values 529 "overloaded"))
                        (lambda (id) (declare (ignore id)) (values 200 "not json"))
                        (lambda (id) (declare (ignore id))
                          (error 'http-protocol:http-timeout-error))))
    (let ((backend (%models-backend answer)))
      (ok (= 1000000 (llm-protocol:context-window backend "claude-opus-5-5")))
      (ok (= 1000000 (llm-protocol:context-window backend "claude-sonnet-5-5")))
      (ok (= 200000 (llm-protocol:context-window backend "claude-sonnet-4-20250514")))
      (ok (= 200000 (llm-protocol:context-window backend "claude-haiku-4-5-20251001"))))))

(deftest context-window-table-matching
  (flet ((w (id) (llm-protocol-anthropic:anthropic-table-context-window id)))
    (ok (= 1000000 (w "claude-opus-5-5")))
    (ok (= 1000000 (w "claude-opus-5")))
    (ok (= 1000000 (w "claude-opus-4-8")))
    (ok (= 200000 (w "claude-opus-4-5")))
    (ok (= 200000 (w "claude-opus-4-5@20251101")) "Vertex snapshot")
    (ok (= 200000 (w "claude-opus-4-20250514")) "dated claude-opus-4")
    (ok (= 1000000 (w "anthropic.claude-opus-5-5")) "Bedrock id")
    (ok (= 1000000 (w "global.anthropic.claude-fable-5-2")))
    (ok (= 1000000 (w "claude-haiku-5-5")))
    (ok (null (w "claude-opus-6")) "a later family is not guessed")
    (ok (null (w "claude-opus-4-9")) "not claude-opus-4 + junk")
    (ok (null (w "claude-sonnet-5-7")))
    (ok (null (w "gpt-5")))
    (ok (null (w nil)))))

(deftest context-window-unknown-model
  (let* ((log (list nil))
         (backend (%models-backend
                   (lambda (id) (declare (ignore id))
                     (values 404 "{\"type\":\"error\",\"error\":{\"type\":\"not_found_error\",\"message\":\"no such model\"}}"))
                   :log log)))
    (ok (null (llm-protocol:context-window backend "my-local-model")))
    (ok (null (llm-protocol:context-window backend "my-local-model")))
    (ok (= 1 (length (car log))) "NIL is cached too")))

(deftest context-window-model-info-and-catalog-first
  (let* ((log (list nil))
         (backend (%models-backend (lambda (id) (values 200 (%model-object id 5))) :log log)))
    (ok (= 1234 (llm-protocol:context-window
                 backend (llm-protocol:make-llm-model-info :id "claude-opus-5-5" :context-window 1234))))
    (let ((llm-protocol:*llm-catalog* (llm-protocol:make-in-memory-provider-catalog)))
      (llm-protocol:register-provider llm-protocol:*llm-catalog* "anthropic" backend
                                      :models (list (llm-protocol:make-llm-model-info
                                                     :id "claude-opus-5-5" :context-window 4321)))
      (ok (= 4321 (llm-protocol:context-window backend "claude-opus-5-5"))))
    (ok (null (car log)) "no request when MODEL or the catalog knows")))

(deftest list-models-reports-windows
  (let ((backend (llm-protocol-anthropic:make-anthropic-backend
                  :base-url "http://example.invalid/v1" :api-key "sk-test"
                  :request-fn (lambda (method url &key &allow-other-keys)
                                (declare (ignore method url))
                                (values 200 (stack-json:encode
                                             (%ht "data" (list (%ht "id" "claude-opus-5-5"
                                                                    "max_input_tokens" 1000000)
                                                               (%ht "id" "claude-x")))))))))
    (let ((models (llm-protocol:list-models backend)))
      (ok (= 1000000 (llm-protocol:llm-model-info-context-window (first models))))
      (ok (null (llm-protocol:llm-model-info-context-window (second models)))))))

;;; Live: only with LLM_ANTHROPIC_LIVE=1 and a key in ANTHROPIC_API_KEY (one
;;; GET /v1/models/claude-opus-5-5, no tokens billed). CI has neither: skipped.

(deftest context-window-live-models-api
  (if (and (equal (uiop:getenv "LLM_ANTHROPIC_LIVE") "1")
           (plusp (length (or (uiop:getenv "ANTHROPIC_API_KEY") ""))))
      (%with-async-http
        (let* ((backend (llm-protocol-anthropic:make-anthropic-backend :base-url nil))
               (api (llm-protocol-anthropic::%fetch-model-window backend "claude-opus-5-5")))
          (format t "~&live GET /v1/models/claude-opus-5-5: max_input_tokens ~S~%" api)
          (ok (integerp api) "the Models API reports max_input_tokens")
          (ok (eql api (llm-protocol:context-window backend "claude-opus-5-5")))))
      (skip "set LLM_ANTHROPIC_LIVE=1 and ANTHROPIC_API_KEY for the live Models API check")))
