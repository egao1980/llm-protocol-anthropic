(in-package #:llm-protocol-anthropic/tests)

;;; #15: the default model. claude-sonnet-4-20250514 was retired on
;;; 2026-06-15, so a backend left on the default got HTTP 404 on every
;;; request. The default is now one documented constant, an alias without a
;;; date, and the live test asks the Models API whether it is still served.

(deftest default-model-is-the-constant
  (let ((env (uiop:getenv "ANTHROPIC_MODEL")))
    (ok (equal (llm-protocol-anthropic:anthropic-default-model
                (llm-protocol-anthropic:make-anthropic-backend :api-key nil))
               (if (plusp (length (or env "")))
                   env
                   llm-protocol-anthropic:+default-anthropic-model+))
        "make-anthropic-backend: ANTHROPIC_MODEL, else the constant"))
  (ok (equal (llm-protocol-anthropic:anthropic-default-model
              (make-instance 'llm-protocol-anthropic:anthropic-backend))
             llm-protocol-anthropic:+default-anthropic-model+)
      "the slot's initform is the constant")
  (ok (equal (llm-protocol-anthropic:anthropic-default-model
              (llm-protocol-anthropic:make-anthropic-backend
               :api-key nil :default-model "claude-haiku-5-5"))
             "claude-haiku-5-5")
      ":default-model wins"))

(deftest default-model-is-a-current-alias
  (let ((id llm-protocol-anthropic:+default-anthropic-model+))
    (ok (assoc id llm-protocol-anthropic::+anthropic-context-windows+ :test #'equal)
        "a family id of the context-window table: no snapshot date")
    (ok (notany (lambda (part) (and (= 8 (length part)) (every #'digit-char-p part)))
                (uiop:split-string id :separator "-@"))
        "no 8-digit date anywhere in the id")
    (ok (string/= id "claude-sonnet-4-20250514") "not the retired id (#15)")))

;;; Live: only with LLM_ANTHROPIC_LIVE=1 and a key in ANTHROPIC_API_KEY (one
;;; GET /v1/models/{default}, no tokens billed). A retired default answers 404,
;;; which fails here before it fails for users.

(deftest default-model-live-models-api
  (if (and (equal (uiop:getenv "LLM_ANTHROPIC_LIVE") "1")
           (plusp (length (or (uiop:getenv "ANTHROPIC_API_KEY") ""))))
      (%with-async-http
        (let* ((id llm-protocol-anthropic:+default-anthropic-model+)
               (backend (llm-protocol-anthropic:make-anthropic-backend :base-url nil))
               (window (handler-case (llm-protocol-anthropic::%fetch-model-window backend id)
                         (error (e)
                           (format t "~&live GET /v1/models/~A: ~A~%" id e)
                           nil))))
          (format t "~&live GET /v1/models/~A: max_input_tokens ~S~%" id window)
          (ok (integerp window) "the Models API serves the default model")))
      (skip "set LLM_ANTHROPIC_LIVE=1 and ANTHROPIC_API_KEY for the live default-model check")))
