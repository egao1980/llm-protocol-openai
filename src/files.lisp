(in-package #:llm-protocol-openai)

;;; 0.10.0 (#26) — Files, Batches and Audio endpoints.
;;;
;;; - Wire shapes follow the openai SDK on the same calls: multipart field
;;;   names, query keys, JSON bodies, Accept headers.
;;; - Errors: the typed LLM-HTTP-ERROR / LLM-TRANSPORT-ERROR family of
;;;   %CALL-ENDPOINT, with its RETRY / USE-VALUE restarts.
;;; - Multipart bodies come from http-protocol's MAKE-MULTIPART-BODY and are
;;;   read into octets before the request, so a custom :REQUEST-FN sees them.
;;; - These are OpenAI verbs. Generic ones for every backend: llm-protocol#32.

;;; --- shared helpers ----------------------------------------------------------

(defun %get (obj key)
  "KEY of OBJ when OBJ is a JSON object; :null → NIL."
  (let ((v (and (hash-table-p obj) (gethash key obj))))
    (if (eq v :null) nil v)))

(defun %form-value (value)
  "A multipart field value as the openai SDK writes it."
  (etypecase value
    (string value)
    (integer (princ-to-string value))
    (rational (%form-value (float value 1d0)))
    ;; 0.2 → "0.2", whatever its float format
    (float (let ((*read-default-float-format* (type-of value)))
             (princ-to-string value)))
    ;; :verbose-json → "verbose_json"
    (keyword (%wire-key value))))

(defun %form-fields (&rest kvs)
  "Alist of multipart fields from KVS (name value …). NIL values are left
out. A list value repeats NAME once per element."
  (loop for (k v) on kvs by #'cddr
        nconc (cond
                ((null v) nil)
                ((consp v) (mapcar (lambda (x) (cons k (%form-value x))) v))
                (t (list (cons k (%form-value v)))))))

(defun %read-all-octets (stream)
  (let ((out (make-array 4096 :element-type '(unsigned-byte 8)
                              :adjustable t :fill-pointer 0))
        (buf (make-array 8192 :element-type '(unsigned-byte 8))))
    (loop for n = (read-sequence buf stream)
          while (plusp n)
          do (loop for i below n do (vector-push-extend (aref buf i) out)))
    (coerce out '(simple-array (unsigned-byte 8) (*)))))

(defun %upload-content (content)
  "(values content default-filename): CONTENT as octets, a string or a
binary stream. A pathname is read into octets; its name is the filename."
  (typecase content
    (pathname
     (with-open-file (in content :element-type '(unsigned-byte 8))
       (values (%read-all-octets in) (file-namestring content))))
    ((or string (vector (unsigned-byte 8)) stream) (values content nil))
    (t (error 'type-error :datum content
                          :expected-type '(or pathname string
                                           (vector (unsigned-byte 8)) stream)))))

(defun %multipart (fields file-field content &key filename content-type)
  "(values octets content-type-header) for FIELDS and one file part."
  (multiple-value-bind (content default-name) (%upload-content content)
    (multiple-value-bind (stream header)
        (http-protocol:make-multipart-body
         fields
         (list (cons file-field
                     (list :content content
                           :filename (or filename default-name "upload")
                           :content-type (or content-type
                                             "application/octet-stream")))))
      (unwind-protect (values (%read-all-octets stream) header)
        (close stream)))))

(defun %query-path (path &rest kvs)
  "PATH with KVS (name value …) as its query; NIL values are left out."
  (let ((params (loop for (k v) on kvs by #'cddr
                      when v collect (cons k (%form-value v)))))
    (if params (http-protocol:apply-request-params path params) path)))

(defun %url-segment (id)
  "ID checked as a path segment: a non-empty string without / ? # or space."
  (check-type id string)
  (when (or (zerop (length id)) (find-if (lambda (c) (find c "/?# ")) id))
    (error 'llm-error :message (format nil "invalid object id: ~s" id)))
  id)

(defun %list-page (obj parse)
  "(values items has-more-p last-id) of a list answer, items through PARSE."
  (values (mapcar parse (llm-protocol::%as-list (%get obj "data")))
          (and (%get obj "has_more") t)
          (%get obj "last_id")))

;;; --- Files -------------------------------------------------------------------

(defstruct (openai-file (:constructor %make-openai-file))
  "A file object of the Files API. RAW is the decoded JSON object."
  (id nil) (bytes nil) (created-at nil) (expires-at nil) (filename nil)
  (purpose nil) (status nil) (raw nil))

(defun %parse-file (obj)
  (%make-openai-file :id (%get obj "id") :bytes (%get obj "bytes")
                     :created-at (%get obj "created_at")
                     :expires-at (%get obj "expires_at")
                     :filename (%get obj "filename") :purpose (%get obj "purpose")
                     :status (%get obj "status") :raw obj))

(defun openai-upload-file (backend content &key (purpose "user_data") filename
                                                content-type expires-after)
  "POST /files (multipart: purpose, file) → OPENAI-FILE.
CONTENT: octets, a string, a binary stream or a pathname. PURPOSE: \"batch\",
\"assistants\", \"fine-tune\", \"vision\", \"user_data\", \"evals\".
EXPIRES-AFTER: seconds after creation (anchor created_at)."
  (check-type purpose string)
  (multiple-value-bind (octets header)
      (%multipart (%form-fields "purpose" purpose
                                "expires_after[anchor]" (and expires-after "created_at")
                                "expires_after[seconds]" expires-after)
                  "file" content :filename filename :content-type content-type)
    (%parse-file (%call-endpoint backend :post "/files"
                                 :content octets :content-type header))))

(defun openai-list-files (backend &key purpose limit after order)
  "GET /files → (values files has-more-p last-id). ORDER: :asc or :desc."
  (%list-page (%call-endpoint backend :get
                              (%query-path "/files" "purpose" purpose "limit" limit
                                           "after" after "order" order))
              #'%parse-file))

(defun openai-retrieve-file (backend file-id)
  "GET /files/{id} → OPENAI-FILE."
  (%parse-file (%call-endpoint backend :get
                               (format nil "/files/~a" (%url-segment file-id)))))

(defun openai-delete-file (backend file-id)
  "DELETE /files/{id} → T when the server reports it deleted."
  (let ((obj (%call-endpoint backend :delete
                             (format nil "/files/~a" (%url-segment file-id)))))
    (and (%get obj "deleted") t)))

(defun openai-file-content (backend file-id)
  "GET /files/{id}/content → the file's octets."
  (%call-endpoint-raw backend :get
                      (format nil "/files/~a/content" (%url-segment file-id))
                      :accept "application/binary"))

;;; --- Batches -----------------------------------------------------------------

(defstruct (openai-batch (:constructor %make-openai-batch))
  "A batch object of the Batch API. REQUEST-COUNTS is a plist
(:total :completed :failed). RAW is the decoded JSON object."
  (id nil) (status nil) (endpoint nil) (input-file-id nil) (output-file-id nil)
  (error-file-id nil) (completion-window nil) (created-at nil)
  (completed-at nil) (expires-at nil) (request-counts nil) (errors nil)
  (metadata nil) (raw nil))

(defun %parse-batch (obj)
  (let ((counts (%get obj "request_counts")))
    (%make-openai-batch
     :id (%get obj "id") :status (%get obj "status") :endpoint (%get obj "endpoint")
     :input-file-id (%get obj "input_file_id")
     :output-file-id (%get obj "output_file_id")
     :error-file-id (%get obj "error_file_id")
     :completion-window (%get obj "completion_window")
     :created-at (%get obj "created_at") :completed-at (%get obj "completed_at")
     :expires-at (%get obj "expires_at")
     :request-counts (and counts (list :total (%get counts "total")
                                       :completed (%get counts "completed")
                                       :failed (%get counts "failed")))
     :errors (%get obj "errors") :metadata (%get obj "metadata") :raw obj)))

(defun openai-create-batch (backend input-file-id
                            &key (endpoint "/v1/chat/completions")
                              (completion-window "24h") metadata)
  "POST /batches → OPENAI-BATCH. INPUT-FILE-ID: an uploaded JSONL file
(purpose \"batch\"). METADATA: a plist or hash table of strings."
  (check-type endpoint string)
  (%parse-batch
   (%call-endpoint backend :post "/batches"
                   :object (%ht "input_file_id" (%url-segment input-file-id)
                                "endpoint" endpoint
                                "completion_window" completion-window
                                "metadata" (and metadata (%wire-extra-value metadata))))))

(defun openai-retrieve-batch (backend batch-id)
  "GET /batches/{id} → OPENAI-BATCH."
  (%parse-batch (%call-endpoint backend :get
                                (format nil "/batches/~a" (%url-segment batch-id)))))

(defun openai-cancel-batch (backend batch-id)
  "POST /batches/{id}/cancel → OPENAI-BATCH (status \"cancelling\")."
  (%parse-batch (%call-endpoint backend :post
                                (format nil "/batches/~a/cancel"
                                        (%url-segment batch-id)))))

(defun openai-list-batches (backend &key limit after)
  "GET /batches → (values batches has-more-p last-id)."
  (%list-page (%call-endpoint backend :get
                              (%query-path "/batches" "after" after "limit" limit))
              #'%parse-batch))

;;; JSONL in and out

(defun openai-encode-jsonl (objects)
  "OBJECTS (JSON values) → a JSONL string, one line each, newline-terminated."
  (with-output-to-string (out)
    (dolist (o objects)
      (write-string (stack-json:encode o) out)
      (write-char #\Newline out))))

(defun openai-decode-jsonl (text)
  "TEXT (a string or UTF-8 octets) of JSONL → its decoded values. Blank lines
are skipped; a line that does not parse signals LLM-ERROR with the cause."
  (let ((text (%body-text text)))
    (with-input-from-string (in text)
      (loop for line = (read-line in nil)
            for n from 1
            while line
            for trimmed = (string-trim '(#\Space #\Tab #\Return) line)
            when (plusp (length trimmed))
              collect (handler-case (stack-json:decode trimmed)
                        (error (e)
                          (error 'llm-error
                                 :message (format nil "JSONL line ~d does not parse" n)
                                 :cause e)))))))

(defun openai-batch-request (custom-id body &key (method "POST")
                                              (url "/v1/chat/completions"))
  "One batch input line: {custom_id, method, url, body}."
  (check-type custom-id string)
  (%ht "custom_id" custom-id "method" method "url" url "body" body))

(defun openai-chat-batch-request (backend custom-id turns &key model settings
                                                            tools tool-choice)
  "A /v1/chat/completions batch line whose body is the one GENERATE sends."
  (multiple-value-bind (model body)
      (%chat-completion-body backend turns :model model :settings settings
                             :tools tools :tool-choice tool-choice)
    (declare (ignore model))
    (openai-batch-request custom-id body)))

(defun openai-batch-results (text &key backend)
  "Batch output (or error) JSONL → a list of plists
(:custom-id :status :body :error :result). :RESULT is the parsed LLM-RESULT
when the body is a chat completion, else NIL."
  (mapcar (lambda (row)
            (let* ((response (%get row "response"))
                   (body (%get response "body")))
              (list :custom-id (%get row "custom_id")
                    :status (%get response "status_code")
                    :body body
                    :error (%get row "error")
                    :result (and (equal (%get body "object") "chat.completion")
                                 (%parse-response body (%get body "model") backend)))))
          (openai-decode-jsonl text)))

;;; --- Audio -------------------------------------------------------------------

(defparameter +default-openai-transcription-model+ "whisper-1")
(defparameter +default-openai-speech-model+ "gpt-4o-mini-tts")

(defstruct (openai-transcription (:constructor %make-openai-transcription))
  "A JSON transcription / translation answer. RAW is the decoded object."
  (text "") (language nil) (duration nil) (segments nil) (words nil)
  (usage nil) (raw nil))

(defun %parse-transcription (obj)
  (%make-openai-transcription
   :text (or (%get obj "text") "") :language (%get obj "language")
   :duration (%get obj "duration")
   :segments (llm-protocol::%as-list (%get obj "segments"))
   :words (llm-protocol::%as-list (%get obj "words"))
   :usage (%get obj "usage") :raw obj))

(defun %audio-text-endpoint (backend path audio fields model response-format
                             filename content-type)
  (let ((format (and response-format (%form-value response-format))))
    (multiple-value-bind (octets header)
        (%multipart (apply #'%form-fields "model" model fields)
                    "file" audio :filename filename :content-type content-type)
      (if (member format '(nil "json" "verbose_json" "diarized_json") :test #'equal)
          (%parse-transcription
           (%call-endpoint backend :post path :content octets :content-type header
                                              :model model))
          ;; text / srt / vtt: plain text
          (%body-text
           (%call-endpoint-raw backend :post path :content octets
                                                  :content-type header
                                                  :accept "text/plain" :model model))))))

(defun openai-transcribe (backend audio &key (model +default-openai-transcription-model+)
                                          filename content-type language prompt
                                          response-format temperature
                                          timestamp-granularities include)
  "POST /audio/transcriptions (multipart) → OPENAI-TRANSCRIPTION, or a string
for RESPONSE-FORMAT :text, :srt or :vtt. AUDIO: octets, a binary stream or a
pathname. TIMESTAMP-GRANULARITIES: a list of :word / :segment."
  (%audio-text-endpoint backend "/audio/transcriptions" audio
                        (list "language" language "prompt" prompt
                              "response_format" response-format
                              "temperature" temperature
                              "timestamp_granularities[]" timestamp-granularities
                              "include[]" include)
                        model response-format filename content-type))

(defun openai-translate (backend audio &key (model +default-openai-transcription-model+)
                                         filename content-type prompt
                                         response-format temperature)
  "POST /audio/translations (multipart): AUDIO's speech as English text →
OPENAI-TRANSCRIPTION, or a string for :text, :srt or :vtt."
  (%audio-text-endpoint backend "/audio/translations" audio
                        (list "prompt" prompt "response_format" response-format
                              "temperature" temperature)
                        model response-format filename content-type))

(defun openai-speech (backend input &key (model +default-openai-speech-model+)
                                      (voice "alloy") response-format speed
                                      instructions)
  "POST /audio/speech → the audio octets for INPUT text. RESPONSE-FORMAT:
:mp3 (server default), :opus, :aac, :flac, :wav or :pcm."
  (check-type input string)
  (%call-endpoint-raw backend :post "/audio/speech"
                      :object (%ht "input" input "model" model
                                   "voice" (%form-value voice)
                                   "response_format" (and response-format
                                                          (%form-value response-format))
                                   "speed" speed
                                   "instructions" instructions)
                      :accept "application/octet-stream"
                      :model model))

;;; --- support flags -----------------------------------------------------------

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :files)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :batches)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :speech)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend)
                               (feature (eql :transcription)))
  t)
