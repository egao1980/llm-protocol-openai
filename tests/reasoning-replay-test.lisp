(in-package #:llm-protocol-openai/tests)

;;; #28: Responses reasoning items keep id + encrypted_content and send them back.

(defun %fixture-string (name)
  (uiop:read-file-string
   (asdf:system-relative-pathname "llm-protocol-openai/tests"
                                  (concatenate 'string "tests/fixtures/" name))))

(defparameter +%reasoning-id+ "rs_68af2c5f1a2b8190b3c4d5e6f7a8b9c0")

(defparameter +%reasoning-blob+
  "gAAAAABor8xfZ3J5cHRlZC1yZWFzb25pbmctYmxvYi1mb3ItdGVzdHMtb25seQ==")

(defun %reasoning-backend (&optional (seen (lambda (body) (declare (ignore body)))))
  (llm-protocol-openai:make-openai-compat-backend
   :request-fn (lambda (method url &key headers content &allow-other-keys)
                 (declare (ignore method url headers))
                 (funcall seen (stack-json:decode content))
                 (values 200 (%fixture-string "responses-reasoning.json")))))

(defun %wire-input (body)
  (coerce (gethash "input" body) 'list))

(deftest openai-respond-reasoning-keeps-encrypted-content
  (let* ((r (llm-protocol:respond (%reasoning-backend) "2+2?"))
         (item (find-if #'llm-protocol:llm-reasoning-item-p
                        (llm-protocol:llm-response-items r))))
    (ok item)
    (ok (equal +%reasoning-id+ (llm-protocol:llm-item-id item)))
    (ok (equal +%reasoning-blob+ (llm-protocol:llm-reasoning-item-signature item)))
    (ok (search "2 plus 2 is 4" (llm-protocol:llm-reasoning-item-text item)))
    (ok (equal "4" (llm-protocol:llm-response-text r)))
    (let ((part (find-if #'llm-protocol:llm-thinking-part-p
                         (llm-protocol:llm-response-parts r))))
      (ok (equal +%reasoning-blob+ (llm-protocol:llm-thinking-part-signature part))))))

(deftest openai-respond-reasoning-replays-on-wire
  (let* ((first-turn (llm-protocol:respond (%reasoning-backend) "2+2?"))
         (seen nil))
    (llm-protocol:respond
     (%reasoning-backend (lambda (body) (setf seen body)))
     (append (list (llm-protocol:make-llm-message-item
                    :role :user
                    :parts (list (llm-protocol:make-llm-text-part :text "2+2?"))))
             (llm-protocol:llm-response-items first-turn)
             (list (llm-protocol:make-llm-message-item
                    :role :user
                    :parts (list (llm-protocol:make-llm-text-part :text "times 3?")))))
     :settings '(:extra (:store nil)))
    (let* ((input (%wire-input seen))
           (wire (find "reasoning" input
                       :key (lambda (h) (gethash "type" h)) :test #'equal)))
      (ok (equal '("message" "reasoning" "message" "message")
                 (mapcar (lambda (h) (gethash "type" h)) input)))
      (ok (equal +%reasoning-id+ (gethash "id" wire)))
      (ok (equal +%reasoning-blob+ (gethash "encrypted_content" wire)))
      (let ((summary (coerce (gethash "summary" wire) 'list)))
        (ok (= 1 (length summary)))
        (ok (equal "summary_text" (gethash "type" (first summary))))
        (ok (search "2 plus 2 is 4" (gethash "text" (first summary))))))))

(deftest openai-reasoning-item-without-id-or-blob
  (let ((seen nil))
    (llm-protocol:respond
     (%reasoning-backend (lambda (body) (setf seen body)))
     (list (llm-protocol:make-llm-reasoning-item :text "")
           (llm-protocol:make-llm-message-item
            :role :user
            :parts (list (llm-protocol:make-llm-text-part :text "hi")))))
    (let ((wire (first (%wire-input seen))))
      (ok (equal "reasoning" (gethash "type" wire)))
      (ok (null (nth-value 1 (gethash "id" wire))))
      (ok (null (nth-value 1 (gethash "encrypted_content" wire))))
      ;; empty summary goes out as [], as the API returns it
      (ok (zerop (length (gethash "summary" wire)))))))

(deftest openai-stream-respond-reasoning-keeps-encrypted-content
  (let* ((completed (stack-json:decode (%fixture-string "responses-reasoning.json")))
         (backend
           (llm-protocol-openai:make-openai-compat-backend
            :request-fn
            (lambda (method url &key headers content &allow-other-keys)
              (declare (ignore method url headers content))
              (values 200
                      (concatenate
                       'string
                       (%sse-block
                        (stack-json:encode
                         (%ht "type" "response.reasoning_summary_text.delta"
                              "delta" "2 plus 2 is 4."))
                        "response.reasoning_summary_text.delta")
                       (%sse-block
                        (stack-json:encode
                         (%ht "type" "response.output_text.delta" "delta" "4"))
                        "response.output_text.delta")
                       (%sse-block
                        (stack-json:encode
                         (%ht "type" "response.completed" "response" completed))
                        "response.completed"))))))
         (r (llm-protocol:stream-respond backend "2+2?"))
         (item (find-if #'llm-protocol:llm-reasoning-item-p
                        (llm-protocol:llm-response-items r))))
    (ok (equal +%reasoning-id+ (llm-protocol:llm-item-id item)))
    (ok (equal +%reasoning-blob+ (llm-protocol:llm-reasoning-item-signature item)))))
