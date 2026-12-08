(in-package #:llm-protocol-openai/tests)

;;; 0.9.0 (#18): inline <think>…</think> in message content. Fixtures shaped
;;; like llama.cpp / Unsloth Studio answers with no reasoning parser.

(defun %chat-reply-fn (content &key (finish "stop"))
  (lambda (method url &key &allow-other-keys)
    (declare (ignore method url))
    (values 200
            (stack-json:encode
             (%ht "model" "inkling"
                  "choices" (vector (%ht "message" (%ht "role" "assistant" "content" content)
                                         "finish_reason" finish)))))))

(defun %chat-deltas-fn (deltas &key (finish "stop"))
  "A streamed answer whose content arrives as DELTAS."
  (lambda (method url &key &allow-other-keys)
    (declare (ignore method url))
    (values 200
            (with-output-to-string (s)
              (dolist (d deltas)
                (write-string
                 (%sse-block (stack-json:encode
                              (%ht "model" "inkling"
                                   "choices" (vector (%ht "delta" (%ht "content" d))))))
                 s))
              (write-string
               (%sse-block (stack-json:encode
                            (%ht "model" "inkling"
                                 "choices" (vector (%ht "delta" (%ht) "finish_reason" finish)))))
               s)
              (write-string (%sse-block "[DONE]") s)))))

(defun %think-backend (fn &rest args)
  (apply #'llm-protocol-openai:make-openai-compat-backend :request-fn fn args))

(deftest split-inline-think-rows
  (dolist (row '(("<think>plan</think>Answer" "plan" "Answer" nil)
                 ("  <think>plan</think>

Answer" "plan" "Answer" nil)
                 ("<think>still going" "still going" "" t)
                 ("No tags here" nil "No tags here" nil)
                 ("Answer <think>x</think>" nil "Answer <think>x</think>" nil)
                 ("" nil "" nil)))
    (destructuring-bind (in thinking text open) row
      (multiple-value-bind (th tx un) (llm-protocol-openai:split-inline-think in)
        (ok (equal thinking th) (format nil "~s thinking" in))
        (ok (equal text tx) (format nil "~s text" in))
        (ok (eq open un) (format nil "~s unterminated" in))))))

(deftest inline-think-generate
  (let ((r (llm-protocol:generate
            (%think-backend (%chat-reply-fn "<think>The user asks: hi</think>
Hello!"))
            "hi")))
    (ok (equal "Hello!" (llm-protocol:llm-response-text r)))
    (ok (equal "The user asks: hi" (llm-protocol:llm-response-thinking r)))
    (ok (eq :stop (llm-protocol:llm-response-finish-reason r))))
  (testing "unterminated → all thinking, :incomplete"
    (let ((r (llm-protocol:generate
              (%think-backend (%chat-reply-fn "<think>The user asks" :finish "length"))
              "hi")))
      (ok (equal "" (llm-protocol:llm-response-text r)))
      (ok (equal "The user asks" (llm-protocol:llm-response-thinking r)))
      (ok (eq :incomplete (llm-protocol:llm-response-finish-reason r)))))
  (testing "flag NIL keeps the raw text"
    (let ((r (llm-protocol:generate
              (%think-backend (%chat-reply-fn "<think>x</think>y")
                              :model-catalog '(("m" :inline-think-tags nil)))
              "hi" :model "m")))
      (ok (equal "<think>x</think>y" (llm-protocol:llm-response-text r))))))

(defun %stream-collect (backend)
  "→ (values response emitted-parts)"
  (let ((parts '()))
    (values (llm-protocol:stream-generate backend "hi"
                                          :on-part (lambda (p) (push p parts)))
            (nreverse parts))))

(defun %emitted-text (parts type)
  (apply #'concatenate 'string
         (loop for p in parts
               when (and (typep p type) (typep p 'llm-protocol:llm-text-part))
                 collect (llm-protocol:llm-text-part-text p)
               when (and (typep p type) (typep p 'llm-protocol:llm-thinking-part))
                 collect (llm-protocol:llm-thinking-part-text p))))

(deftest inline-think-stream-split-tags
  ;; tags cut across deltas at every awkward place
  (dolist (deltas '(("<think>The user asks</think>Hello!")
                    ("<th" "ink>The us" "er asks</th" "ink>" "

Hel" "lo!")
                    ("  " "<" "think" ">" "The user asks" "<" "/" "think>" "Hello!")))
    (multiple-value-bind (r parts) (%stream-collect (%think-backend (%chat-deltas-fn deltas)))
      (ok (equal "Hello!" (llm-protocol:llm-response-text r)) (format nil "~s text" deltas))
      (ok (equal "The user asks" (llm-protocol:llm-response-thinking r)) (format nil "~s thinking" deltas))
      (ok (equal "Hello!" (%emitted-text parts 'llm-protocol:llm-text-part)))
      (ok (equal "The user asks" (%emitted-text parts 'llm-protocol:llm-thinking-part)))
      (ok (eq :stop (llm-protocol:llm-response-finish-reason r))))))

(deftest inline-think-stream-edge-cases
  (testing "unterminated at stream end"
    (multiple-value-bind (r parts)
        (%stream-collect (%think-backend (%chat-deltas-fn '("<think>still " "thinking</th"))))
      (declare (ignore parts))
      (ok (equal "" (llm-protocol:llm-response-text r)))
      (ok (equal "still thinking</th" (llm-protocol:llm-response-thinking r)))
      (ok (eq :incomplete (llm-protocol:llm-response-finish-reason r)))))
  (testing "no tag: text passes through, a lone < is not swallowed"
    (multiple-value-bind (r parts) (%stream-collect (%think-backend (%chat-deltas-fn '("<" "b>bold"))))
      (ok (equal "<b>bold" (llm-protocol:llm-response-text r)))
      (ok (equal "<b>bold" (%emitted-text parts 'llm-protocol:llm-text-part)))))
  (testing "short answer that is a tag prefix"
    (let ((r (%stream-collect (%think-backend (%chat-deltas-fn '("<thi"))))))
      (ok (equal "<thi" (llm-protocol:llm-response-text r))))))
