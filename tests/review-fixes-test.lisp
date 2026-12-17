(in-package #:llm-protocol-openai/tests)

;;; 0.11.0: 2026-12-17 review fixes (#30 :length kept over :tool-use, #31
;;; several tool results, #32 deltas without index and refusals, #33 env key
;;; and base URL).

(defun %collect-parts ()
  (let ((seen '()))
    (values (lambda (p) (push p seen))
            (lambda () (reverse seen)))))

(defun %cut-call-chunks (finish)
  (list (%chunk :tool-call (%ht "index" 0 "id" "call_1" "type" "function"
                                "function" (%ht "name" "write_file"
                                                "arguments" "{\"path\": \"/tmp/x\", \"con")))
        (%chunk :finish finish)
        (%sse-block "[DONE]")))

(deftest openai-stream-length-inside-a-tool-call
  (dolist (case '(("length" :length) ("content_filter" :content-filter)))
    (destructuring-bind (raw want) case
      (testing (format nil "chat/completions, finish_reason ~a" raw)
        (multiple-value-bind (on-part seen) (%collect-parts)
          (let ((r (%stream-chat (apply #'%replay (%cut-call-chunks raw))
                                 :on-part on-part)))
            (ok (eq want (llm-protocol:llm-response-finish-reason r)))
            (ok (= 1 (length (llm-protocol:llm-response-tool-calls r)))
                "the cut call stays in the response")
            (ok (notany #'llm-protocol:llm-tool-call-part-p (funcall seen))
                "but is not emitted to ON-PART"))))
      (testing (format nil "responses, chat-style chunks, ~a" raw)
        (multiple-value-bind (on-part seen) (%collect-parts)
          (let ((r (%stream-responses (apply #'%replay (%cut-call-chunks raw))
                                      :on-part on-part)))
            (ok (eq want (llm-protocol:llm-response-finish-reason r)))
            (ok (notany #'llm-protocol:llm-tool-call-part-p (funcall seen))))))))
  (testing "responses, response.incomplete with max_output_tokens"
    (multiple-value-bind (on-part seen) (%collect-parts)
      (let ((r (%stream-responses
                (%replay (%responses-event "response.output_item.added"
                                           "output_index" 0
                                           "item" (%ht "type" "function_call"
                                                       "call_id" "call_1" "name" "sum"))
                         (%responses-event "response.function_call_arguments.delta"
                                           "output_index" 0 "delta" "{\"a\"")
                         (%responses-event
                          "response.incomplete"
                          "response" (%ht "id" "resp_1" "model" "local" "status" "incomplete"
                                          "incomplete_details" (%ht "reason" "max_output_tokens")
                                          "output" (vector (%ht "type" "function_call"
                                                                "call_id" "call_1" "name" "sum"
                                                                "arguments" "{\"a\"")))))
                :on-part on-part)))
        (ok (eq :length (llm-protocol:llm-response-finish-reason r)))
        (ok (notany #'llm-protocol:llm-tool-call-part-p (funcall seen))))))
  (testing "a complete call is still :tool-use and emitted"
    (multiple-value-bind (on-part seen) (%collect-parts)
      (let ((r (%stream-chat
                (%replay (%chunk :tool-call (%ht "index" 0 "id" "c" "type" "function"
                                                 "function" (%ht "name" "sum"
                                                                 "arguments" "{}")))
                         (%chunk :finish "tool_calls"))
                :on-part on-part)))
        (ok (eq :tool-use (llm-protocol:llm-response-finish-reason r)))
        (ok (= 1 (count-if #'llm-protocol:llm-tool-call-part-p (funcall seen))))))))

(defun %chat-wire (turns)
  "The chat/completions body GENERATE sends for TURNS."
  (let ((seen nil))
    (llm-protocol:generate
     (llm-protocol-openai:make-openai-compat-backend
      :api-key :none
      :request-fn (lambda (method url &key content &allow-other-keys)
                    (setf seen (stack-json:decode content))
                    (%fake-openai method url :content content)))
     turns :model "local")
    seen))

(defun %call (id name)
  (llm-protocol:make-llm-tool-call-part :id id :name name :arguments "{}"))

(defun %result (id content)
  (llm-protocol:make-llm-tool-result-part :id id :content content))

(deftest openai-tool-turn-sends-every-result
  (let* ((body (%chat-wire
                (list (llm-protocol:user-turn "go")
                      (llm-protocol:make-llm-turn :role :assistant
                                                  :parts (list (%call "c1" "a") (%call "c2" "b")))
                      (llm-protocol:make-llm-turn :role :tool
                                                  :parts (list (%result "c1" "r1")
                                                               (%result "c2" "r2"))))))
         (tools (remove-if-not (lambda (m) (equal "tool" (gethash "role" m)))
                               (coerce (gethash "messages" body) 'list))))
    (ok (= 2 (length tools)))
    (ok (equal '("c1" "c2") (mapcar (lambda (m) (gethash "tool_call_id" m)) tools)))
    (ok (equal '("r1" "r2") (mapcar (lambda (m) (gethash "content" m)) tools))))
  (testing "tool results inside a :user turn become tool messages too"
    (let* ((body (%chat-wire
                  (list (llm-protocol:user-turn "go")
                        (llm-protocol:make-llm-turn :role :assistant
                                                    :parts (list (%call "c1" "a")))
                        (llm-protocol:make-llm-turn
                         :role :user
                         :parts (list (%result "c1" "r1")
                                      (llm-protocol:make-llm-text-part :text "and now?"))))))
           (msgs (coerce (gethash "messages" body) 'list))
           (last2 (last msgs 2)))
      (ok (equal "tool" (gethash "role" (first last2))))
      (ok (equal "c1" (gethash "tool_call_id" (first last2))))
      (ok (equal "user" (gethash "role" (second last2))))
      (ok (equal "and now?" (gethash "content" (second last2)))))))

(deftest openai-tool-deltas-without-index
  (let ((r (%stream-chat
            (%replay (%chunk :tool-call (%ht "id" "call_a" "type" "function"
                                             "function" (%ht "name" "read"
                                                             "arguments" "{\"p\":1}")))
                     (%chunk :tool-call (%ht "id" "call_b" "type" "function"
                                             "function" (%ht "name" "delete"
                                                             "arguments" "{\"p\":2}")))
                     (%chunk :finish "tool_calls")))))
    (ok (equal '(("call_a" "read" "{\"p\":1}") ("call_b" "delete" "{\"p\":2}"))
               (mapcar (lambda (c)
                         (list (llm-protocol:llm-tool-call-part-id c)
                               (llm-protocol:llm-tool-call-part-name c)
                               (llm-protocol:llm-tool-call-part-arguments c)))
                       (llm-protocol:llm-response-tool-calls r)))))
  (testing "a new id at a used index starts a new call"
    (let ((r (%stream-chat
              (%replay (%chunk :tool-call (%ht "index" 0 "id" "call_a" "type" "function"
                                               "function" (%ht "name" "read" "arguments" "{")))
                       (%chunk :tool-call (%ht "index" 0 "function" (%ht "arguments" "}")))
                       (%chunk :tool-call (%ht "index" 0 "id" "call_b" "type" "function"
                                               "function" (%ht "name" "delete" "arguments" "{}")))
                       (%chunk :finish "tool_calls")))))
      (ok (equal '(("call_a" "read" "{}") ("call_b" "delete" "{}"))
                 (mapcar (lambda (c)
                           (list (llm-protocol:llm-tool-call-part-id c)
                                 (llm-protocol:llm-tool-call-part-name c)
                                 (llm-protocol:llm-tool-call-part-arguments c)))
                         (llm-protocol:llm-response-tool-calls r)))))))

(defparameter +refusal+ "I can't help with that.")

(deftest openai-refusal-is-its-own-finish-reason
  (testing "chat/completions"
    (let ((r (llm-protocol-openai::%parse-response
              (%ht "model" "m"
                   "choices" (vector (%ht "finish_reason" "stop"
                                          "message" (%ht "role" "assistant"
                                                         "content" :null
                                                         "refusal" +refusal+))))
              "m")))
      (ok (eq :refusal (llm-protocol:llm-response-finish-reason r)))
      (ok (equal +refusal+ (llm-protocol:llm-response-text r)))))
  (testing "chat/completions stream"
    (let ((r (%stream-chat
              (%replay (%sse-block (stack-json:encode
                                    (%ht "model" "local"
                                         "choices" (vector (%ht "index" 0 "finish_reason" :null
                                                                "delta" (%ht "refusal" "I can't "))))))
                       (%sse-block (stack-json:encode
                                    (%ht "model" "local"
                                         "choices" (vector (%ht "index" 0 "finish_reason" "stop"
                                                                "delta" (%ht "refusal" "help with that."))))))))))
      (ok (eq :refusal (llm-protocol:llm-response-finish-reason r)))
      (ok (equal +refusal+ (llm-protocol:llm-response-text r)))))
  (testing "responses"
    (let ((r (llm-protocol-openai::%parse-responses
              (%ht "id" "r" "model" "m" "status" "completed"
                   "output" (vector (%ht "type" "message" "role" "assistant"
                                         "content" (vector (%ht "type" "refusal"
                                                                "refusal" +refusal+)))))
              "m")))
      (ok (eq :refusal (llm-protocol:llm-response-finish-reason r)))
      (ok (equal +refusal+ (llm-protocol:llm-response-text r)))))
  (testing "responses stream without response.completed"
    (let ((r (%stream-responses
              (%replay (%responses-event "response.refusal.delta" "delta" "I can't ")
                       (%responses-event "response.refusal.delta" "delta" "help with that.")
                       (%sse-block "[DONE]")))))
      (ok (eq :refusal (llm-protocol:llm-response-finish-reason r)))
      (ok (equal +refusal+ (llm-protocol:llm-response-text r))))))

;;; #33: which key goes where

(defun %sent-bearer (&rest args)
  (let ((got nil))
    (llm-protocol:generate
     (apply #'llm-protocol-openai:make-openai-compat-backend
            :request-fn (lambda (method url &key headers content &allow-other-keys)
                          (setf got (http-protocol:reveal
                                     (cdr (assoc "authorization" headers
                                                 :test #'string-equal))))
                          (%fake-openai method url :content content))
            args)
     "hi" :model "local")
    got))

(deftest openai-env-key-stays-on-the-provider-host
  (%with-env (("OPENAI_API_KEY" +env-key+) ("LM_API_TOKEN" "") ("OPENAI_BASE_URL" ""))
    (testing "another host or plain http: no env key"
      (dolist (url '("http://some-proxy.example/v1" "https://proxy.example/v1"
                     "http://api.openai.com/v1" "http://192.168.1.20:1234/v1"))
        (ok (null (%sent-bearer :base-url url)) url)))
    (testing "OPENAI_BASE_URL elsewhere: no env key"
      (%with-env (("OPENAI_BASE_URL" "https://gateway.example/v1"))
        (ok (null (%sent-bearer)))))
    (testing "the provider host and loopback get the env key"
      (dolist (url (list nil "https://api.openai.com/v1" "http://127.0.0.1:1234/v1"
                         "http://localhost:8080/v1" "http://[::1]:1234/v1"))
        (ok (equal (concatenate 'string "Bearer " +env-key+)
                   (if url (%sent-bearer :base-url url) (%sent-bearer)))
            (or url "default"))))
    (testing ":api-key :env sends the env key to any host"
      (ok (equal (concatenate 'string "Bearer " +env-key+)
                 (%sent-bearer :base-url "http://some-proxy.example/v1" :api-key :env))))
    (testing "an explicit key goes to any host"
      (ok (equal (concatenate 'string "Bearer " +key+)
                 (%sent-bearer :base-url "http://some-proxy.example/v1" :api-key +key+))))))

(deftest openai-requests-follow-no-redirect
  (let ((hits 0))
    (call-with-slow-origin
     (lambda (s)
       (incf hits)
       (%slow-write s (%crlf "HTTP/1.1 200 OK" "Content-Type: application/json"
                             "Content-Length: 2" "Connection: close" "" "{}")))
     (lambda (target)
       (call-with-slow-origin
        (lambda (s)
          (%slow-write s (%crlf "HTTP/1.1 307 Temporary Redirect"
                                (format nil "Location: ~a/chat/completions" target)
                                "Content-Length: 0" "Connection: close" "")))
        (lambda (base)
          (%with-async-http
            (ok (signals (llm-protocol:generate
                          (llm-protocol-openai:make-openai-compat-backend
                           :base-url base :api-key +key+)
                          "hi" :model "local")
                         'llm-protocol:llm-error))
            (ok (zerop hits) "the redirect target got no request"))))))))
