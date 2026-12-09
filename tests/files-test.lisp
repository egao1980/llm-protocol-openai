(in-package #:llm-protocol-openai/tests)

;;; 0.10.0 (#26): Files, Batches, Audio. Wire shapes as the openai SDK sends.

(defun %octets (string)
  (babel:string-to-octets string :encoding :latin-1))

(defun %latin1 (octets)
  (if (stringp octets) octets (babel:octets-to-string octets :encoding :latin-1)))

(defun %capture-fn (calls respond)
  "A :REQUEST-FN that pushes (method url headers content) onto (CAR CALLS)
and answers with (RESPOND method url)."
  (lambda (method url &key headers content &allow-other-keys)
    (push (list method url headers content) (car calls))
    (funcall respond method url)))

(defun %json (&rest kvs)
  (stack-json:encode (apply #'%ht kvs)))

(defun %header (call name)
  (let ((v (cdr (assoc name (third call) :test #'string-equal))))
    (if (stringp v) v (and v (princ-to-string v)))))

(defun %multipart-fields (call)
  "Field name → value (string, latin-1) of CALL's multipart body; a file
part's value is (filename content-type body)."
  (let* ((ct (%header call "content-type"))
         (boundary (subseq ct (+ (search "boundary=" ct) 9)))
         (delim (format nil "--~a" boundary))
         (body (%latin1 (fourth call)))
         (fields '()))
    (loop for start = (search delim body) then next
          for next = (and start (search delim body :start2 (1+ start)))
          while next
          do (let* ((part (subseq body (+ start (length delim) 2) (- next 2)))
                    (split (search (format nil "~C~C~C~C" #\Return #\Newline
                                           #\Return #\Newline)
                                   part))
                    (head (subseq part 0 split))
                    (value (subseq part (+ split 4)))
                    (name-at (+ (search "name=\"" head) 6))
                    (name (subseq head name-at (position #\" head :start name-at)))
                    (fn-at (search "filename=\"" head)))
               (push (cons name
                           (if fn-at
                               (list (subseq head (+ fn-at 10)
                                             (position #\" head :start (+ fn-at 10)))
                                     (let ((c (search "Content-Type: " head)))
                                       (and c (subseq head (+ c 14))))
                                     value)
                               value))
                     fields)))
    (nreverse fields)))

(defparameter +file-json+
  '("id" "file-abc" "object" "file" "bytes" 5 "created_at" 1700000000
    "filename" "in.jsonl" "purpose" "batch" "status" "processed"))

(defparameter +batch-json+
  '("id" "batch_1" "object" "batch" "endpoint" "/v1/chat/completions"
    "input_file_id" "file-abc" "completion_window" "24h" "status" "validating"
    "created_at" 1700000001))

;;; --- Files ---------------------------------------------------------------------

(deftest upload-file-multipart
  (let* ((calls (list nil))
         (b (llm-protocol-openai:make-openai-compat-backend
             :api-key "sk-test"
             :request-fn (%capture-fn calls (lambda (m u) (declare (ignore m u))
                                              (values 200 (apply #'%json +file-json+))))))
         (f (llm-protocol-openai:openai-upload-file
             b (%octets "{\"a\":1}") :purpose "batch" :filename "in.jsonl"))
         (call (first (car calls)))
         (fields (%multipart-fields call)))
    (ok (eq :post (first call)))
    (ok (search "/files" (second call)))
    (ok (eql 0 (search "multipart/form-data; boundary=" (%header call "content-type"))))
    (ok (equal '("purpose" "file") (mapcar #'car fields)) "fields before the file")
    (ok (equal "batch" (cdr (assoc "purpose" fields :test #'equal))))
    (ok (equal '("in.jsonl" "application/octet-stream" "{\"a\":1}")
               (cdr (assoc "file" fields :test #'equal))))
    (ok (equal "file-abc" (llm-protocol-openai:openai-file-id f)))
    (ok (eql 5 (llm-protocol-openai:openai-file-bytes f)))
    (ok (equal "processed" (llm-protocol-openai:openai-file-status f)))
    (testing "expires-after → expires_after[anchor] / [seconds]"
      (llm-protocol-openai:openai-upload-file b "x" :expires-after 3600)
      (let ((fields (%multipart-fields (first (car calls)))))
        (ok (equal "created_at" (cdr (assoc "expires_after[anchor]" fields :test #'equal))))
        (ok (equal "3600" (cdr (assoc "expires_after[seconds]" fields :test #'equal))))
        (ok (equal "user_data" (cdr (assoc "purpose" fields :test #'equal))))))))

(deftest upload-file-pathname
  (let* ((path (uiop:with-temporary-file (:pathname p :keep t :type "jsonl"
                                          :element-type '(unsigned-byte 8)
                                          :stream s)
                 (write-sequence (%octets "line") s)
                 p))
         (calls (list nil))
         (b (llm-protocol-openai:make-openai-compat-backend
             :request-fn (%capture-fn calls (lambda (m u) (declare (ignore m u))
                                              (values 200 (apply #'%json +file-json+)))))))
    (unwind-protect
         (progn
           (llm-protocol-openai:openai-upload-file b path :purpose "batch")
           (let ((file (cdr (assoc "file" (%multipart-fields (first (car calls)))
                                   :test #'equal))))
             (ok (equal (file-namestring path) (first file)))
             (ok (equal "line" (third file)))))
      (uiop:delete-file-if-exists path))))

(deftest files-list-retrieve-delete-content
  (let* ((calls (list nil))
         (b (llm-protocol-openai:make-openai-compat-backend
             :base-url "http://fixture/v1"
             :request-fn
             (%capture-fn calls
                          (lambda (m u)
                            (cond
                              ((search "/content" u) (values 200 (%octets "raw-bytes")))
                              ((eq m :delete)
                               (values 200 (%json "id" "file-abc" "object" "file"
                                                  "deleted" t)))
                              ((search "/files/" u) (values 200 (apply #'%json +file-json+)))
                              (t (values 200
                                         (%json "object" "list" "has_more" t
                                                "last_id" "file-abc"
                                                "data" (vector (apply #'%ht +file-json+)))))))))))
    (multiple-value-bind (files more last)
        (llm-protocol-openai:openai-list-files b :purpose "batch" :limit 10 :order :desc)
      (ok (equal "http://fixture/v1/files?purpose=batch&limit=10&order=desc"
                 (second (first (car calls)))))
      (ok (null (%header (first (car calls)) "content-type")) "GET has no body type")
      (ok (= 1 (length files)))
      (ok (equal "in.jsonl" (llm-protocol-openai:openai-file-filename (first files))))
      (ok (eq t more))
      (ok (equal "file-abc" last)))
    (ok (equal "batch" (llm-protocol-openai:openai-file-purpose
                        (llm-protocol-openai:openai-retrieve-file b "file-abc"))))
    (ok (equal "http://fixture/v1/files/file-abc" (second (first (car calls)))))
    (ok (eq t (llm-protocol-openai:openai-delete-file b "file-abc")))
    (ok (eq :delete (first (first (car calls)))))
    (let ((content (llm-protocol-openai:openai-file-content b "file-abc")))
      (ok (typep content '(vector (unsigned-byte 8))))
      (ok (equal "raw-bytes" (%latin1 content))))
    (ok (equal "http://fixture/v1/files/file-abc/content" (second (first (car calls)))))
    (ok (equal "application/binary" (%header (first (car calls)) "accept")))
    (testing "an id that is not one path segment"
      (ok (signals (llm-protocol-openai:openai-retrieve-file b "../models")
                   'llm-protocol:llm-error))
      (ok (signals (llm-protocol-openai:openai-retrieve-file b :x) 'type-error)))))

(deftest files-http-errors-are-typed
  (let ((b (llm-protocol-openai:make-openai-compat-backend
            :request-fn (lambda (m u &key &allow-other-keys)
                          (declare (ignore m u))
                          (values 404 (%json "error" (%ht "message" "No such File object"
                                                          "type" "invalid_request_error")))))))
    (ok (signals (llm-protocol-openai:openai-retrieve-file b "file-x")
                 'llm-protocol:llm-http-error))
    (ok (signals (llm-protocol-openai:openai-file-content b "file-x")
                 'llm-protocol:llm-http-error))
    (testing "USE-VALUE replaces the answer"
      (ok (equal "file-y"
                 (llm-protocol-openai:openai-file-id
                  (handler-bind ((llm-protocol:llm-http-error
                                   (lambda (c)
                                     (declare (ignore c))
                                     (use-value (%ht "id" "file-y")))))
                    (llm-protocol-openai:openai-retrieve-file b "file-x"))))))))

;;; --- Batches -------------------------------------------------------------------

(deftest batches-create-retrieve-cancel-list
  (let* ((calls (list nil))
         (b (llm-protocol-openai:make-openai-compat-backend
             :base-url "http://fixture/v1"
             :request-fn
             (%capture-fn calls
                          (lambda (m u)
                            (declare (ignore m))
                            (if (search "/batches?" u)
                                (values 200 (%json "object" "list" "has_more" nil
                                                   "data" (vector (apply #'%ht +batch-json+))))
                                (values 200 (apply #'%json "request_counts"
                                                   (%ht "total" 2 "completed" 1 "failed" 0)
                                                   +batch-json+))))))))
    (let* ((batch (llm-protocol-openai:openai-create-batch
                   b "file-abc" :metadata '(:job "nightly")))
           (call (first (car calls)))
           (sent (stack-json:decode (fourth call))))
      (ok (equal "http://fixture/v1/batches" (second call)))
      (ok (equal "application/json" (%header call "content-type")))
      (ok (equal "file-abc" (gethash "input_file_id" sent)))
      (ok (equal "/v1/chat/completions" (gethash "endpoint" sent)))
      (ok (equal "24h" (gethash "completion_window" sent)))
      (ok (equal "nightly" (gethash "job" (gethash "metadata" sent))))
      (ok (equal "batch_1" (llm-protocol-openai:openai-batch-id batch)))
      (ok (equal '(:total 2 :completed 1 :failed 0)
                 (llm-protocol-openai:openai-batch-request-counts batch))))
    (llm-protocol-openai:openai-retrieve-batch b "batch_1")
    (ok (equal "http://fixture/v1/batches/batch_1" (second (first (car calls)))))
    (llm-protocol-openai:openai-cancel-batch b "batch_1")
    (ok (equal '(:post "http://fixture/v1/batches/batch_1/cancel")
               (subseq (first (car calls)) 0 2)))
    (ok (null (fourth (first (car calls)))) "cancel sends no body")
    (multiple-value-bind (batches more)
        (llm-protocol-openai:openai-list-batches b :limit 5 :after "batch_0")
      (ok (equal "http://fixture/v1/batches?after=batch_0&limit=5"
                 (second (first (car calls)))))
      (ok (= 1 (length batches)))
      (ok (null more)))))

(deftest batch-jsonl-round-trip
  (let* ((b (llm-protocol-openai:make-openai-compat-backend :default-model "gpt-4o-mini"))
         (line (llm-protocol-openai:openai-chat-batch-request b "req-1" "hello"))
         (jsonl (llm-protocol-openai:openai-encode-jsonl
                 (list line (llm-protocol-openai:openai-batch-request
                             "req-2" (%ht "model" "m" "input" "x")
                             :url "/v1/embeddings")))))
    (ok (= 2 (count #\Newline jsonl)))
    (let ((rows (llm-protocol-openai:openai-decode-jsonl jsonl)))
      (ok (equal "req-1" (gethash "custom_id" (first rows))))
      (ok (equal "POST" (gethash "method" (first rows))))
      (ok (equal "/v1/chat/completions" (gethash "url" (first rows))))
      (ok (equal "gpt-4o-mini" (gethash "model" (gethash "body" (first rows)))))
      (ok (equal "hello" (gethash "content"
                                  (aref (gethash "messages" (gethash "body" (first rows))) 0))))
      (ok (equal "/v1/embeddings" (gethash "url" (second rows)))))
    (testing "a broken line is an LLM-ERROR with its cause"
      (let ((c (handler-case (llm-protocol-openai:openai-decode-jsonl
                              (format nil "{}~%~%{nope~%"))
                 (llm-protocol:llm-error (e) e))))
        (ok (typep c 'llm-protocol:llm-error))
        (ok (search "line 3" (llm-protocol:llm-error-message c)))
        (ok (llm-protocol:llm-error-cause c))))))

(deftest batch-results-parse-chat-bodies
  (let* ((out (llm-protocol-openai:openai-encode-jsonl
               (list (%ht "id" "r1" "custom_id" "req-1" "error" :null
                          "response" (%ht "status_code" 200
                                          "body" (%ht "object" "chat.completion"
                                                      "model" "gpt-4o-mini"
                                                      "choices"
                                                      (vector (%ht "index" 0
                                                                   "finish_reason" "stop"
                                                                   "message" (%ht "role" "assistant"
                                                                                  "content" "hi there"))))))
                     (%ht "id" "r2" "custom_id" "req-2" "response" :null
                          "error" (%ht "code" "batch_expired" "message" "expired")))))
         (rows (llm-protocol-openai:openai-batch-results (%octets out))))
    (ok (equal '("req-1" "req-2") (mapcar (lambda (r) (getf r :custom-id)) rows)))
    (ok (eql 200 (getf (first rows) :status)))
    (ok (equal "hi there" (llm-protocol:llm-response-text (getf (first rows) :result))))
    (ok (null (getf (second rows) :result)))
    (ok (equal "batch_expired" (gethash "code" (getf (second rows) :error))))))

;;; --- Audio ---------------------------------------------------------------------

(deftest transcribe-multipart-and-formats
  (let* ((calls (list nil))
         (b (llm-protocol-openai:make-openai-compat-backend
             :base-url "http://fixture/v1"
             :request-fn
             (%capture-fn calls
                          (lambda (m u)
                            (declare (ignore m u))
                            (values 200 (%json "text" "hello world" "language" "english"
                                               "duration" 1.5
                                               "words" (vector (%ht "word" "hello"
                                                                    "start" 0 "end" 0.5)))))))))
    (let* ((tr (llm-protocol-openai:openai-transcribe
                b (%octets "RIFFdata") :filename "a.wav" :content-type "audio/wav"
                                        :language "en" :temperature 0.2
                                        :response-format :verbose-json
                                        :timestamp-granularities '(:word :segment)))
           (call (first (car calls)))
           (fields (%multipart-fields call)))
      (ok (equal "http://fixture/v1/audio/transcriptions" (second call)))
      (ok (equal '("model" "language" "response_format" "temperature"
                   "timestamp_granularities[]" "timestamp_granularities[]" "file")
                 (mapcar #'car fields)))
      (ok (equal "whisper-1" (cdr (assoc "model" fields :test #'equal))))
      (ok (equal "0.2" (cdr (assoc "temperature" fields :test #'equal))))
      (ok (equal '("word" "segment")
                 (mapcar #'cdr (remove "timestamp_granularities[]" fields
                                       :key #'car :test-not #'equal))))
      (ok (equal '("a.wav" "audio/wav" "RIFFdata") (cdr (assoc "file" fields :test #'equal))))
      (ok (equal "hello world" (llm-protocol-openai:openai-transcription-text tr)))
      (ok (equal "english" (llm-protocol-openai:openai-transcription-language tr)))
      (ok (= 1 (length (llm-protocol-openai:openai-transcription-words tr)))))
    (testing "response_format verbose-json goes out snake_case"
      (ok (equal "verbose_json"
                 (cdr (assoc "response_format" (%multipart-fields (first (car calls)))
                             :test #'equal))))))
  (testing ":text / :srt answers come back as strings"
    (let* ((calls (list nil))
           (b (llm-protocol-openai:make-openai-compat-backend
               :request-fn (%capture-fn calls (lambda (m u) (declare (ignore m u))
                                                (values 200 (format nil "1~%00:00 --> 00:01~%hi~%")))))))
      (let ((srt (llm-protocol-openai:openai-transcribe b (%octets "x") :response-format :srt)))
        (ok (stringp srt))
        (ok (search "hi" srt)))
      (ok (stringp (llm-protocol-openai:openai-translate b (%octets "x") :response-format "text")))
      (ok (search "/audio/translations" (second (first (car calls))))))))

(deftest speech-json-body-binary-answer
  (let* ((calls (list nil))
         (audio (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(255 251 0 1)))
         (b (llm-protocol-openai:make-openai-compat-backend
             :base-url "http://fixture/v1"
             :request-fn (%capture-fn calls (lambda (m u) (declare (ignore m u))
                                              (values 200 audio)))))
         (out (llm-protocol-openai:openai-speech b "Hello" :voice :nova
                                                           :response-format :wav :speed 1.25))
         (call (first (car calls)))
         (sent (stack-json:decode (fourth call))))
    (ok (equalp audio out))
    (ok (equal "http://fixture/v1/audio/speech" (second call)))
    (ok (equal "application/octet-stream" (%header call "accept")))
    (ok (equal "Hello" (gethash "input" sent)))
    (ok (equal "gpt-4o-mini-tts" (gethash "model" sent)))
    (ok (equal "nova" (gethash "voice" sent)))
    (ok (equal "wav" (gethash "response_format" sent)))
    (ok (= 1.25 (gethash "speed" sent)))
    (ok (not (nth-value 1 (gethash "instructions" sent))) "unset keys are left out")))

(deftest support-flags
  (let ((b (llm-protocol-openai:make-openai-compat-backend)))
    (dolist (f '(:files :batches :speech :transcription))
      (ok (llm-protocol:backend-supports-p b f) (string f)))))

;;; --- over real HTTP (http-backend-async × libuv) ------------------------------

(defun %serve-once-capturing (respond fn)
  "Local origin: each request's (method target headers body-octets) is handed
to RESPOND → (values status content-type octets). FN gets the /v1 base URL."
  (let* ((server (usocket:socket-listen "127.0.0.1" 0 :reuseaddress t
                                                      :element-type '(unsigned-byte 8)))
         (port (usocket:get-local-port server))
         (thread
           (bt:make-thread
            (lambda ()
              (loop
                (handler-case
                    (let* ((c (usocket:socket-accept server :element-type '(unsigned-byte 8)))
                           (s (usocket:socket-stream c)))
                      (unwind-protect
                           (let* ((line (%read-crlf-line s))
                                  (headers (loop for h = (%read-crlf-line s)
                                                 while (and h (plusp (length h)))
                                                 collect (let ((i (position #\: h)))
                                                           (cons (string-downcase (subseq h 0 i))
                                                                 (string-trim " " (subseq h (1+ i)))))))
                                  (len (parse-integer (or (cdr (assoc "content-length" headers
                                                                      :test #'equal))
                                                          "0")))
                                  (body (make-array len :element-type '(unsigned-byte 8)))
                                  (parts (uiop:split-string line :separator " ")))
                             (read-sequence body s)
                             (multiple-value-bind (status ct octets)
                                 (funcall respond (first parts) (second parts) headers body)
                               (write-sequence
                                (%octets (format nil "HTTP/1.1 ~a OK~C~CContent-Type: ~a~C~CContent-Length: ~a~C~CConnection: close~C~C~C~C"
                                                 status #\Return #\Newline ct #\Return #\Newline
                                                 (length octets) #\Return #\Newline
                                                 #\Return #\Newline #\Return #\Newline))
                                s)
                               (write-sequence octets s)
                               (force-output s)))
                        (ignore-errors (usocket:socket-close c))))
                  (error () (return)))))
            :name "llm-openai-files-origin")))
    (unwind-protect (funcall fn (format nil "http://127.0.0.1:~D/v1" port))
      (ignore-errors (usocket:socket-close server))
      (when (bt:thread-alive-p thread)
        (ignore-errors (bt:destroy-thread thread))))))

(deftest files-and-speech-over-http
  (let ((seen '()))
    (%serve-once-capturing
     (lambda (method target headers body)
       (push (list method target headers body) seen)
       (if (search "/audio/speech" target)
           (values 200 "audio/mpeg" (coerce #(73 68 51 4 0) '(vector (unsigned-byte 8))))
           (values 200 "application/json" (%octets (apply #'%json +file-json+)))))
     (lambda (base)
       (%with-async-http
         (let ((b (llm-protocol-openai:make-openai-compat-backend :base-url base
                                                                  :api-key "sk-test-key")))
           (let ((f (llm-protocol-openai:openai-upload-file
                     b (%octets "{\"custom_id\":\"1\"}") :purpose "batch"
                                                          :filename "in.jsonl"))
                 (req (first seen)))
             (ok (equal "file-abc" (llm-protocol-openai:openai-file-id f)))
             (ok (equal '("POST" "/v1/files") (subseq req 0 2)))
             (ok (eql 0 (search "multipart/form-data; boundary="
                                (cdr (assoc "content-type" (third req) :test #'equal)))))
             (ok (search "name=\"purpose\"" (%latin1 (fourth req))))
             (ok (search "{\"custom_id\":\"1\"}" (%latin1 (fourth req)))))
           (let ((audio (llm-protocol-openai:openai-speech b "hi")))
             (ok (equalp #(73 68 51 4 0) audio))
             (ok (equal "/v1/audio/speech" (second (first seen)))))))))))
