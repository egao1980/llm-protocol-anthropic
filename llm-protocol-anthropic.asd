(defsystem "llm-protocol-anthropic"
  :version "0.10.0"
  :description "Anthropic Messages API backend for llm-protocol (official + vLLM / llama-server)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "llm-protocol" "0.14.1") (:version "llm-protocol/http" "0.1.0") (:version "http-protocol" "0.5.3") (:version "redaction-protocol" "0.1.0") (:version "json-protocol" "0.22.0") (:version "encoding-protocol" "0.7.0")
               "sse-protocol" "babel" "quri" (:version "ip-protocol" "0.2.0"))
  :properties
  (:cl-repo
   (:ci (:with ("http-backend-async"
                "event-backend-libuv"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "tools")
               (:file "backend")
               (:file "errors")
               (:file "stream")
               (:file "compaction")
               (:file "context-window"))
  :in-order-to ((test-op (test-op "llm-protocol-anthropic/tests"))))

(defsystem "llm-protocol-anthropic/tests"
  :depends-on ("llm-protocol-anthropic"
               (:version "http-backend-async" "0.2.25") "event-backend-libuv"
               "usocket" "bordeaux-threads" "trivial-gray-streams"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:file "keys-test")
               (:file "timeout-test")
               (:file "context-window-test")
               ;; 0.6.1 (#15)
               (:file "default-model-test")
               ;; 0.7.0 (#7, #10, #11)
               (:file "errors-test")
               (:file "output-audio-test")
               ;; 0.8.0 (#19, thinking replay)
               (:file "thinking-replay-test")
               (:file "stream-thinking-test")
               ;; 0.9.0 (#23-#26, 2026-12-17 review)
               (:file "review-fixes-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
