(defsystem "llm-protocol-openai"
  :version "0.13.0"
  :description "OpenAI chat/completions + Responses + embeddings + files, batches, audio backend for llm-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "llm-protocol" "0.16.0") (:version "llm-protocol/http" "0.1.0") (:version "http-protocol" "0.5.3") (:version "redaction-protocol" "0.1.0") (:version "json-protocol" "0.22.0") (:version "encoding-protocol" "0.7.0")
               "sse-protocol" "babel" "quri" (:version "ip-protocol" "0.2.0"))
  :properties
  (:cl-repo
   (:ci (:with ("capability-protocol"
                "http-backend-async"
                "event-backend-libuv"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "catalog")
               (:file "backend")
               (:file "errors")
               (:file "think-tags")
               (:file "stream")
               (:file "files"))
  :in-order-to ((test-op (test-op "llm-protocol-openai/tests"))))

(defsystem "llm-protocol-openai/tests"
  :depends-on ("llm-protocol-openai" "llm-protocol/capability"
               (:version "http-backend-async" "0.2.25") "event-backend-libuv"
               "usocket" "bordeaux-threads" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:file "keys-test")
               (:file "stream-incomplete-test")
               (:file "timeout-test")
               (:file "errors-test")
               ;; 0.9.0 (#18, #23)
               (:file "think-tags-test")
               (:file "logprobs-test")
               (:file "audio-test")
               ;; 0.10.0 (#26)
               (:file "files-test")
               ;; 0.10.1 (#28)
               (:file "reasoning-replay-test")
               ;; 0.11.0 (#30-#33, 2026-12-17 review)
               (:file "review-fixes-test")
               ;; 0.11.1 (#32)
               (:file "public-api-test")
               (:static-file "fixtures/responses-reasoning.json"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
