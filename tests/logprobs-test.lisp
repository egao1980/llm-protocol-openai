(in-package #:llm-protocol-openai/tests)

;;; 0.13.0 (#45): token log probabilities on chat/completions.

(defun %logprob-backend (body &optional sent)
  "A backend that answers BODY and keeps the request body in the car of SENT."
  (llm-protocol-openai:make-openai-compat-backend
   :base-url "http://127.0.0.1:1/v1" :api-key nil
   :request-fn (lambda (method url &key content &allow-other-keys)
                 (declare (ignore method url))
                 (when sent
                   (setf (car sent) (if (stringp content)
                                        content
                                        (babel:octets-to-string content :encoding :utf-8))))
                 (values 200 body))))

(defun %logprob-body (logprobs)
  (concatenate 'string
               "{\"model\":\"m\",\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"B\"},"
               "\"finish_reason\":\"length\",\"logprobs\":" logprobs "}]}"))

(deftest logprobs-round-trip
  (let* ((sent (list nil))
         (backend (%logprob-backend
                   (%logprob-body
                    "{\"content\":[{\"token\":\"B\",\"logprob\":-0.5,\"top_logprobs\":[{\"token\":\"A\",\"logprob\":-1.5},{\"token\":\"B\",\"logprob\":-0.5}]}]}")
                   sent))
         (response (llm-protocol:generate backend "q"
                                          :settings '(:max-tokens 1 :top-logprobs 2)))
         (object (stack-json:decode (car sent))))
    (ok (llm-protocol:backend-supports-p backend :logprobs))
    (ok (eq t (gethash "logprobs" object)))
    (ok (= 2 (gethash "top_logprobs" object)))
    (ok (equal '(("B" . -0.5d0) ("A" . -1.5d0))
               (first (llm-protocol:llm-response-logprobs response))))))

(deftest logprobs-chosen-token-outside-the-alternatives
  (let ((response (llm-protocol:generate
                   (%logprob-backend
                    (%logprob-body
                     "{\"content\":[{\"token\":\"C\",\"logprob\":-3,\"top_logprobs\":[{\"token\":\"A\",\"logprob\":-1}]}]}"))
                   "q" :settings '(:top-logprobs 1))))
    (ok (equal '(("A" . -1) ("C" . -3))
               (first (llm-protocol:llm-response-logprobs response))))))

(deftest logprobs-not-asked-or-not-sent
  (let* ((sent (list nil))
         (response (llm-protocol:generate (%logprob-backend (%logprob-body "null") sent) "q")))
    (ok (null (llm-protocol:llm-response-logprobs response)))
    (ng (search "logprobs" (car sent)))))
