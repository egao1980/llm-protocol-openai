(in-package #:llm-protocol-openai)

(defparameter +default-openai-base-url+ "http://127.0.0.1:1234/v1"
  "LM Studio OpenAI-compatible default.")

(defparameter +default-openai-embedding-model+ "text-embedding-3-small")

(defun %env (name)
  (let ((v (uiop:getenv name)))
    (and v (plusp (length v)) v)))

(defparameter +default-openai-request-timeout+ 600
  "Seconds a non-streaming request may take in all (the model generates the
whole answer before the first byte).")

(defparameter +default-openai-stream-idle-timeout+ 300
  "Seconds a streaming response may stay silent. A stream that keeps
producing tokens is never cut off, however long it runs.")

(defparameter +default-openai-connect-timeout+ 30
  "Seconds to establish TCP / TLS.")

(defun %timeout-seconds-value (value what)
  "VALUE as seconds: a positive real, or NIL for no limit (0 too)."
  (cond ((null value) nil)
        ((and (realp value) (zerop value)) nil)
        ((and (realp value) (plusp value)) value)
        (t (error 'llm-error
                  :message (format nil "~a must be seconds (a positive number) or NIL, got ~s"
                                   what value)))))

(defun %env-seconds (name)
  "→ (values seconds found-p) from env NAME: a number of seconds, or
0 / none / off for no limit. Unset or empty → (values nil nil)."
  (let ((v (%env name)))
    (cond
      ((null v) (values nil nil))
      ((member (string-trim " " v) '("none" "off" "nil") :test #'string-equal)
       (values nil t))
      (t
       (let ((n (ignore-errors
                 (with-standard-io-syntax
                   (let ((*read-eval* nil))
                     (read-from-string v))))))
         (unless (and (realp n) (not (minusp n)))
           (error 'llm-error
                  :message (format nil "~a must be seconds (a number, or none), got ~s"
                                   name v)))
         (values (%timeout-seconds-value n name) t))))))

(defun %resolve-seconds (value supplied-p env default what)
  "An initarg (NIL = no limit) wins; else env ENV; else DEFAULT."
  (if supplied-p
      (%timeout-seconds-value value what)
      (multiple-value-bind (v found) (%env-seconds env)
        (if found v default))))

(defclass openai-compat-backend (llm-backend)
  ((base-url :initarg :base-url :accessor openai-base-url
             :initform +default-openai-base-url+)
   (api-key :initarg :api-key :initform nil
            :documentation "NIL or an HTTP-PROTOCOL:SECRET (prints redacted).
OPENAI-API-KEY reads the plain string.")
   (default-model :initarg :default-model :accessor openai-default-model
                  :initform "gpt-4o-mini")
   (embedding-model :initarg :embedding-model :accessor openai-embedding-model
                    :initform +default-openai-embedding-model+)
   (organization :initarg :organization :accessor openai-organization :initform nil)
   (request-fn :initarg :request-fn :accessor openai-request-fn :initform nil)
   (model-catalog :initarg :model-catalog :accessor openai-model-catalog
                  :initform nil)
   (request-timeout :initarg :request-timeout :accessor openai-request-timeout
                    :initform +default-openai-request-timeout+
                    :documentation "Seconds a non-streaming request may take in all,
or NIL for no cap. Env OPENAI_TIMEOUT.")
   (stream-idle-timeout :initarg :stream-idle-timeout
                        :accessor openai-stream-idle-timeout
                        :initform +default-openai-stream-idle-timeout+
                        :documentation "Seconds a streaming response may stay silent, or
NIL for no limit. Streams have no total cap: one that keeps producing tokens
runs to the end. Env OPENAI_STREAM_IDLE_TIMEOUT.")
   (connect-timeout :initarg :connect-timeout :accessor openai-connect-timeout
                    :initform +default-openai-connect-timeout+
                    :documentation "Seconds to connect (TCP + TLS), or NIL.
Env OPENAI_CONNECT_TIMEOUT.")
   (prompt-cache-key :initarg :prompt-cache-key :accessor openai-prompt-cache-key
                     :initform nil
                     :documentation "Default prompt_cache_key (string or NIL): the
routing hint for OpenAI's automatic prefix cache, sent on /chat/completions and
/responses. Per call: settings extra :prompt-cache-key (NIL or :omit drops it).")
   (model-windows :initform :unfetched
                  :documentation "GET /models as an EQUAL table, model id → context
window or NIL (src/errors.lisp). Filled by the first OPENAI-MODEL-CONTEXT-WINDOW
(empty when that fetch failed) and refreshed by each successful LIST-MODELS;
:UNFETCHED before.")))

(defun %resolve-api-key (value supplied-p &rest env-names)
  "API key from a constructor argument (llm-protocol#10).
   Not supplied, or :ENV → the first non-empty ENV-NAMES variable.
   NIL or :NONE → no key: the environment is not read.
   A string or HTTP-PROTOCOL:SECRET → that key (an empty string is no key)."
  (cond ((or (not supplied-p) (eq value :env))
         (some #'%env env-names))
        ((or (null value) (eq value :none)) nil)
        ((http-protocol:secret-p value) value)
        ((stringp value) (and (plusp (length value)) value))
        (t (error 'llm-error
                  :message (format nil "api-key must be a string, NIL, :none or :env, got a ~(~A~)"
                                   (type-of value))))))

(defparameter +openai-api-host+ "api.openai.com"
  "The one remote host a key read from the environment is sent to (#33).")

(defun %loopback-host-p (host)
  "T when HOST (a URL host, IPv6 in brackets or not) is localhost or a
loopback address."
  (let ((h (string-trim "[]" host)))
    (or (string-equal h "localhost")
        (let ((ip (ignore-errors (ip-protocol:parse-ip h))))
          (and ip (ip-protocol:ip-loopback-p ip))))))

(defun %env-key-allowed-p (base-url)
  "#33: T when a key read from the environment may go to BASE-URL: https on
+OPENAI-API-HOST+, or any scheme on a loopback host (LM Studio, llama.cpp,
vLLM on this machine). Elsewhere the caller passes :API-KEY (a key, or :ENV
for the environment key)."
  (let* ((uri (ignore-errors (quri:uri base-url)))
         (host (and uri (quri:uri-host uri)))
         (scheme (and uri (quri:uri-scheme uri))))
    (and (stringp host)
         (or (and (equalp scheme "https") (string-equal host +openai-api-host+))
             (%loopback-host-p host)))))

(defun %key-secret (value)
  "VALUE (string, SECRET or NIL) as a SECRET, or NIL."
  (let ((v (http-protocol:reveal value)))
    (and (stringp v) (plusp (length v)) (http-protocol:make-secret value))))

(defmethod initialize-instance :after ((b openai-compat-backend) &key)
  (setf (slot-value b 'api-key) (%key-secret (slot-value b 'api-key))))

(defgeneric openai-api-key (backend)
  (:documentation "The plain API key string, or NIL.")
  (:method ((b openai-compat-backend))
    (http-protocol:reveal (slot-value b 'api-key))))

(defgeneric (setf openai-api-key) (value backend)
  (:documentation "Set the key: a string, an HTTP-PROTOCOL:SECRET, or NIL.")
  (:method (value (b openai-compat-backend))
    (setf (slot-value b 'api-key) (%key-secret value))
    value))

(defun make-openai-compat-backend (&key base-url (api-key nil api-key-p) default-model
                                     embedding-model organization request-fn
                                     prompt-cache-key
                                     (request-timeout nil request-timeout-p)
                                     (stream-idle-timeout nil stream-idle-timeout-p)
                                     (connect-timeout nil connect-timeout-p)
                                     (model-catalog nil model-catalog-supplied-p))
  "Timeouts are seconds, NIL for no limit. Left out, each reads its env var,
then the default: :REQUEST-TIMEOUT (OPENAI_TIMEOUT, 600) caps a
non-streaming request; :STREAM-IDLE-TIMEOUT (OPENAI_STREAM_IDLE_TIMEOUT, 300)
fails a stream silent that long, with no total cap; :CONNECT-TIMEOUT
(OPENAI_CONNECT_TIMEOUT, 30). A custom :REQUEST-FN owns its own timeouts.
:API-KEY left out reads OPENAI_API_KEY / LM_API_TOKEN only when the base URL
is https://api.openai.com or a loopback host (#33); elsewhere pass the key, or
:ENV to send the environment key there on purpose."
  (check-type prompt-cache-key (or null string))
  (let ((base-url (or base-url (%env "OPENAI_BASE_URL")
                      +default-openai-base-url+)))
    (make-instance 'openai-compat-backend
                   :prompt-cache-key prompt-cache-key
                   :request-timeout (%resolve-seconds
                                     request-timeout request-timeout-p "OPENAI_TIMEOUT"
                                     +default-openai-request-timeout+ :request-timeout)
                   :stream-idle-timeout (%resolve-seconds
                                         stream-idle-timeout stream-idle-timeout-p
                                         "OPENAI_STREAM_IDLE_TIMEOUT"
                                         +default-openai-stream-idle-timeout+
                                         :stream-idle-timeout)
                   :connect-timeout (%resolve-seconds
                                     connect-timeout connect-timeout-p
                                     "OPENAI_CONNECT_TIMEOUT"
                                     +default-openai-connect-timeout+ :connect-timeout)
                   :base-url base-url
                   :api-key (and (or api-key-p (%env-key-allowed-p base-url))
                                 (%resolve-api-key api-key api-key-p "OPENAI_API_KEY" "LM_API_TOKEN"))
                   :default-model (or default-model (%env "OPENAI_MODEL") "gpt-4o-mini")
                   :embedding-model (or embedding-model (%env "OPENAI_EMBEDDING_MODEL")
                                        +default-openai-embedding-model+)
                   :organization (or organization (%env "OPENAI_ORGANIZATION"))
                   :request-fn request-fn
                   :model-catalog (if model-catalog-supplied-p
                                      model-catalog
                                      (copy-default-model-catalog)))))

(defun openai-model-flags (backend model)
  (lookup-model-flags (openai-model-catalog backend) model))

(defun openai-model-flag (backend model flag &optional default)
  (model-catalog-flag (openai-model-catalog backend) model flag default))

(defun use-openai-compat-backend (&rest args &key &allow-other-keys)
  (setf *llm-backend* (apply #'make-openai-compat-backend args)))

(defmethod backend-model ((backend openai-compat-backend))
  (openai-default-model backend))

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :tools)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend)
                               (feature (eql :structured-output)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :vision)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :responses)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :stream)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :embeddings)))
  t)

(defmethod backend-supports-p ((backend openai-compat-backend) (feature (eql :logprobs)))
  t)

(defun %ht (&rest kvs)
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k v) on kvs by #'cddr
          unless (or (null k) (eq v :omit) (null v))
            do (setf (gethash k h) v))
    h))

(defun %wire-key (key)
  (cond
    ((stringp key) key)
    ((or (keywordp key) (symbolp key))
     (substitute #\_ #\- (string-downcase (symbol-name key))))
    (t (princ-to-string key))))

(defun %wire-extra-value (value)
  (cond
    ((eq value :omit) :omit)
    ((keywordp value) (string-downcase (symbol-name value)))
    ((hash-table-p value) value)
    ((and (consp value) (keywordp (car value)))
     (let ((h (make-hash-table :test 'equal)))
       (loop for (k v) on value by #'cddr
             unless (or (null k) (eq v :omit))
               do (setf (gethash (%wire-key k) h) (%wire-extra-value v)))
       h))
    (t value)))

(defparameter +%extra-owned-keys+ '("prompt_cache_key")
  "Extra keys the backend resolves itself (backend default + per-call
override); %apply-settings-extra never copies them raw.")

(defun %apply-settings-extra (body settings)
  "Merge LLM-SETTINGS-EXTRA onto BODY. First-class keys already present win.
   NIL is kept (JSON false). Use :omit to skip a key."
  (let ((extra (and settings (llm-settings-extra settings))))
    (when extra
      (flet ((put (k v)
               (let ((key (%wire-key k))
                     (val (%wire-extra-value v)))
                 (unless (or (eq val :omit) (nth-value 1 (gethash key body))
                             (member key +%extra-owned-keys+ :test #'equal))
                   (setf (gethash key body) val)))))
        (cond
          ((hash-table-p extra)
           (maphash #'put extra))
          ((and (consp extra) (or (keywordp (car extra)) (stringp (car extra))))
           (loop for (k v) on extra by #'cddr
                 do (put k v)))
          (t (error 'llm-error
                    :message (format nil "llm-settings-extra not a plist or hash: ~s"
                                     extra)))))))
  body)

(defun %settings-extra-get (settings key)
  "→ (values value found-p) for KEY (a keyword) in SETTINGS extra.
Matches kebab keywords and snake wire strings alike."
  (let ((extra (and settings (llm-settings-extra settings)))
        (wire (%wire-key key)))
    (flet ((hit-p (k) (equal (%wire-key k) wire)))
      (cond
        ((hash-table-p extra)
         (block found
           (maphash (lambda (k v) (when (hit-p k) (return-from found (values v t))))
                    extra)
           (values nil nil)))
        ((consp extra)
         (loop for (k v) on extra by #'cddr
               when (hit-p k) return (values v t)
               finally (return (values nil nil))))
        (t (values nil nil))))))

(defun %prompt-cache-key (backend settings)
  "prompt_cache_key for this call: settings extra :prompt-cache-key, else the
backend default. NIL or :omit in extra means none."
  (multiple-value-bind (v found) (%settings-extra-get settings :prompt-cache-key)
    (let ((key (if found v (openai-prompt-cache-key backend))))
      (cond
        ((or (null key) (eq key :omit)) nil)
        ((stringp key) key)
        (t (error 'llm-error
                  :message (format nil "prompt-cache-key must be a string, got ~s"
                                   key)))))))

(defun %join (base path)
  (format nil "~a~a" (string-right-trim "/" (or base "")) path))

(defun %headers (backend &key (accept "application/json")
                              (content-type "application/json"))
  "Request headers for BACKEND. A NIL CONTENT-TYPE leaves it out (a GET or
DELETE without a body)."
  (let ((h `(,@(and content-type (list (cons "content-type" content-type)))
             ("accept" . ,accept))))
    (let ((key (slot-value backend 'api-key)))
      (when key
        ;; a SECRET: backtraces and conditions print it redacted (#54)
        (push (cons "authorization"
                    (http-protocol:make-secret
                     (concatenate 'string "Bearer " (http-protocol:reveal key))))
              h)))
    (when (openai-organization backend)
      (push (cons "openai-organization" (openai-organization backend)) h))
    h))

(defun %body-string (response)
  (let ((b (http-protocol:response-body response)))
    (cond
      ((stringp b) b)
      ((and (vectorp b) (not (stringp b)))
       (babel:octets-to-string b :encoding :utf-8))
      (t ""))))

(defun %request-timeout-spec (backend want-stream)
  "http-protocol timeout plist for one request.
   Streaming: :CONNECT + :READ (idle), no :TOTAL, so a stream that keeps
   producing tokens is never cut off. Non-streaming: :CONNECT + :TOTAL
   (the server is silent until the whole answer is ready)."
  (let ((connect (openai-connect-timeout backend)))
    (if want-stream
        (list :connect connect :read (openai-stream-idle-timeout backend))
        (list :connect connect :total (openai-request-timeout backend)))))

(defun %body-octets (body)
  "BODY (a string or octets) as UTF-8 octets; anything else → empty."
  (cond
    ((stringp body) (babel:string-to-octets body :encoding :utf-8))
    ((typep body '(vector (unsigned-byte 8))) body)
    (t (make-array 0 :element-type '(unsigned-byte 8)))))

(defun %http-request (method url &key headers content want-stream binary
                                   (timeout (list :connect +default-openai-connect-timeout+
                                                  :total +default-openai-request-timeout+)))
  (unless http-protocol:*http-backend*
    (error 'llm-error
           :message "*http-backend* is nil — bind an http-protocol backend"))
  (let ((res (apply #'http:request method url
                    :headers headers
                    :timeout timeout
                    :want-stream (and want-stream t)
                    ;; #33: no redirect: the key never follows one to another host
                    :max-redirects 0
                    (and content (list :content content)))))
    (values (http-protocol:response-status res)
            (cond
              (want-stream (http-protocol:response-body res))
              ;; #26: audio and file content stay octets
              (binary (%body-octets (http-protocol:response-body res)))
              (t (%body-string res)))
            ;; H3f: Retry-After as a third value (src/errors.lisp)
            (http-protocol:response-header res "retry-after"))))

(defun %request (backend method path &key object want-stream accept
                                           content content-type binary)
  "One request to BACKEND's base URL + PATH → (values status body retry-after):
the custom :REQUEST-FN's values (two mean no Retry-After), else
%HTTP-REQUEST's. OBJECT goes out as JSON; CONTENT (octets or a string) goes
out as is with CONTENT-TYPE (#26: multipart). With neither, no Content-Type.
BINARY keeps a 2xx body as octets. Transport conditions come out as
LLM-TRANSPORT-ERRORs (%CALL-WITH-OPENAI-TRANSPORT-ERRORS, src/errors.lisp);
statuses are values."
  (let* ((custom (openai-request-fn backend))
         (url (%join (openai-base-url backend) path))
         (content (or content (and object (stack-json:encode object))))
         (headers (%headers backend
                            :content-type (cond (content-type)
                                                (object "application/json"))
                            :accept (or accept
                                        (if want-stream
                                            "text/event-stream"
                                            "application/json")))))
    (%call-with-openai-transport-errors
     backend
     (lambda ()
       (multiple-value-bind (status body retry-after)
           (if custom
               ;; a custom transport keeps its call shape and owns its timeouts
               (funcall custom method url :headers headers :content content
                                          :want-stream want-stream)
               (%http-request method url :headers headers :content content
                                         :want-stream want-stream
                                         :binary binary
                                         :timeout (%request-timeout-spec
                                                   backend want-stream)))
         (values status body retry-after))))))

(defun %error-message (obj fallback)
  (cond
    ((and (hash-table-p obj) (hash-table-p (gethash "error" obj)))
     (or (gethash "message" (gethash "error" obj)) fallback))
    ((and (hash-table-p obj) (gethash "error" obj))
     (let ((err (gethash "error" obj)))
       (if (stringp err) err (princ-to-string err))))
    (t fallback)))

(defun %error-field (obj key)
  "KEY (\"code\", \"type\") of the \"error\" object in OBJ, a decoded error
body, or NIL."
  (let ((err (and (hash-table-p obj) (gethash "error" obj))))
    (and (hash-table-p err) (gethash key err))))

(defun %decode (backend status body &key retry-after model)
  "BODY as decoded JSON for a 2xx STATUS. Any other STATUS signals its typed
LLM-HTTP-ERROR (%OPENAI-HTTP-ERROR, src/errors.lisp: the server's
error.message, error.code and error.type, RETRY-AFTER, the request's MODEL)
with 0.6's RETRY and USE-VALUE restarts; USE-VALUE's value is returned in
place of the decoded body."
  (let ((obj (ignore-errors (stack-json:decode body))))
    (cond
      ((<= 200 status 299) (or obj (error 'llm-error :message "empty JSON body")))
      (t
       (%signal-openai-http-error
        (%openai-http-error backend status
                            :body body
                            :message (%error-message obj nil)
                            :code (%error-field obj "code")
                            :type (%error-field obj "type")
                            :retry-after retry-after
                            :model model))))))

(defun %call-endpoint (backend method path &key object model content content-type)
  "One non-streaming call: %REQUEST, then %DECODE with its Retry-After and
MODEL (the request's model, or NIL) → the decoded JSON object, or USE-VALUE's
value. CONTENT and CONTENT-TYPE: a non-JSON request body (%REQUEST)."
  (multiple-value-bind (status text retry-after)
      (%request backend method path :object object
                                    :content content :content-type content-type)
    (%decode backend status (%body-text text) :retry-after retry-after :model model)))

(defun %body-text (body)
  "BODY as a string: octets are decoded as UTF-8."
  (if (typep body '(vector (unsigned-byte 8)))
      (babel:octets-to-string body :encoding :utf-8)
      body))

(defun %call-endpoint-raw (backend method path &key object accept model
                                                 content content-type)
  "%CALL-ENDPOINT for an answer that is not JSON (audio, file content, text
transcripts): a 2xx body → octets, any other status → the typed LLM-HTTP-ERROR
of %DECODE (USE-VALUE's value is returned)."
  (multiple-value-bind (status body retry-after)
      (%request backend method path :object object :accept accept :binary t
                                    :content content :content-type content-type)
    (if (and (integerp status) (<= 200 status 299))
        (%body-octets body)
        (%decode backend status (%body-text body)
                 :retry-after retry-after :model model))))

(defun %str (x)
  (cond
    ((or (null x) (eq x :null)) "")
    ((stringp x) x)
    (t (princ-to-string x))))

(defun %blank-text-p (x)
  (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return) (%str x)))))

(defun %effective-max-tokens (backend model settings)
  "Apply catalog :min-completion-tokens as a floor on SETTINGS max-tokens."
  (let* ((requested (and settings (llm-settings-max-tokens settings)))
         (floor (openai-model-flag backend model :min-completion-tokens)))
    (if (and (integerp floor) (plusp floor) (integerp requested))
        (max requested floor)
        requested)))

(defun %maybe-reasoning-as-content (backend model content thinking)
  "When :reasoning-as-content is on and chat content is blank, use reasoning."
  (if (and backend
           (openai-model-flag backend model :reasoning-as-content)
           (%blank-text-p content)
           (not (%blank-text-p thinking)))
      (%str thinking)
      content))

(defun %usb8-p (x)
  (and (vectorp x)
       (not (stringp x))
       (or (zerop (length x))
           (integerp (aref x 0)))))

(defun %base64 (octets)
  "RFC 4648 base64 (padded) of OCTETS via encoding-protocol."
  (encoding-protocol:encode (coerce octets '(vector (unsigned-byte 8))) :encoding :base64))

(defun %image-data-base64 (part)
  (let ((data (llm-image-part-data part)))
    (cond
      ((null data) nil)
      ((and (stringp data) (eql 0 (search "data:" data))) data)
      ((stringp data) data)
      ((%usb8-p data) (%base64 data))
      (t (princ-to-string data)))))

(defun %image-data-url (part)
  (let ((data (%image-data-base64 part)))
    (cond
      ((null data) nil)
      ((and (stringp data) (eql 0 (search "data:" data))) data)
      (t (format nil "data:~a;base64,~a"
                 (or (llm-image-part-media-type part) "image/png")
                 data)))))

(defun encode-image-part (part &key (style :chat))
  "Encode LLM-IMAGE-PART for the OpenAI wire (url or base64 data + media-type).
   :chat → {type:image_url, image_url:{url}}
   :responses → {type:input_image, image_url}"
  (check-type part llm-image-part)
  (let ((url (or (llm-image-part-url part) (%image-data-url part))))
    (ecase style
      (:chat
       (%ht "type" "image_url"
            "image_url" (%ht "url" url)))
      (:responses
       (%ht "type" "input_image"
            "image_url" url)))))

(defparameter +openai-audio-formats+
  '(("audio/wav" . "wav") ("audio/x-wav" . "wav") ("audio/wave" . "wav")
    ("audio/vnd.wave" . "wav") ("audio/mpeg" . "mp3") ("audio/mp3" . "mp3")
    ("audio/mpeg3" . "mp3") ("audio/x-mpeg-3" . "mp3"))
  "Media type → the input_audio \"format\" chat/completions takes.")

(defun %unsupported-part (why)
  "Signal LLM-UNSUPPORTED with message WHY, for a part this wire cannot send.
USE-VALUE sends the caller's block in its place; NIL drops the part."
  (restart-case (error 'llm-unsupported :message why)
    (use-value (block)
      :report "Send another content block in place of the part (NIL drops it)"
      block)))

(defun %audio-data-base64 (part)
  "PART's audio as base64 text, or NIL: a string (a data: URL's payload is
taken from after the comma) or octets."
  (let ((data (llm-audio-part-data part)))
    (cond
      ((and (stringp data) (eql 0 (search "data:" data)))
       (let ((comma (position #\, data)))
         (and comma (subseq data (1+ comma)))))
      ((stringp data) data)
      ((%usb8-p data) (%base64 data))
      (t nil))))

(defun encode-audio-part (part)
  "Encode LLM-AUDIO-PART for chat/completions:
{type: input_audio, input_audio: {data: <base64>, format: wav | mp3}}.
Signals LLM-UNSUPPORTED (restart USE-VALUE) for a media type with no format,
or a part with no inline data (the API takes no audio URL)."
  (check-type part llm-audio-part)
  (let* ((media (llm-audio-part-media-type part))
         (format (cdr (assoc (and (stringp media) (string-downcase media))
                             +openai-audio-formats+ :test #'equal)))
         (data (%audio-data-base64 part)))
    (cond
      ((null format)
       (%unsupported-part (format nil "chat/completions input_audio takes wav or mp3, not ~a"
                                       (or media "an audio part with no media type"))))
      ((null data)
       (%unsupported-part "chat/completions input_audio needs inline base64 data, not a URL"))
      (t (%ht "type" "input_audio"
              "input_audio" (%ht "data" data "format" format))))))

(defgeneric %wire-part (part)
  (:method ((part llm-text-part))
    (%ht "type" "text" "text" (or (llm-text-part-text part) "")))
  (:method ((part llm-image-part))
    (encode-image-part part :style :chat))
  (:method ((part llm-audio-part))
    (encode-audio-part part))
  (:method ((part llm-thinking-part))
    nil)
  ;; Tool calls and results travel in their own fields (%WIRE-TURN); other
  ;; part classes (another provider's blocks) are not sent.
  (:method ((part llm-part))
    nil))

(defun %wire-tool-call (part)
  (%ht "id" (or (llm-tool-call-part-id part) "call_0")
       "type" "function"
       "function" (%ht "name" (llm-tool-call-part-name part)
                       "arguments"
                       (let ((a (llm-tool-call-part-arguments part)))
                         (if (stringp a) a (stack-json:encode a))))))

(defun %wire-tool-result (r)
  (%ht "role" "tool"
       "tool_call_id" (llm-tool-result-part-id r)
       "name" (llm-tool-result-part-name r)
       "content" (or (llm-tool-result-part-content r) "")))

(defun %wire-turn (turn)
  "TURN as a list of chat messages: one role tool message per tool-result part
(#31: a :TOOL turn may hold several, and a :USER turn may carry them), then
the turn's own message unless it held only tool results."
  (let* ((turn (coerce-turn turn))
         (role (string-downcase (symbol-name (llm-turn-role turn))))
         (texts (remove nil (mapcar #'%wire-part (llm-turn-parts turn))))
         (calls (remove-if-not #'llm-tool-call-part-p (llm-turn-parts turn)))
         (results (remove-if-not #'llm-tool-result-part-p (llm-turn-parts turn)))
         (thinking (find-if #'llm-thinking-part-p (llm-turn-parts turn))))
    (cond
      ((eq (llm-turn-role turn) :tool)
       (mapcar #'%wire-tool-result
               (or results
                   (list (make-llm-tool-result-part :id nil :content (turn-text turn))))))
      (t
       (append
        (mapcar #'%wire-tool-result results)
        (when (or texts calls thinking (null results))
          (let ((content (cond
                           ((and texts (null (rest texts))
                                 (equal (gethash "type" (first texts)) "text")
                                 (null calls))
                            (gethash "text" (first texts)))
                           (texts (map 'vector #'identity texts))
                           (t ""))))
            (let ((h (%ht "role" role "content" content)))
              (when calls
                (setf (gethash "tool_calls" h)
                      (map 'vector #'%wire-tool-call calls)))
              (when thinking
                (setf (gethash "reasoning_content" h) (llm-thinking-part-text thinking)))
              (list h)))))))))

(defun %wire-tool (tool)
  (cond
    ((llm-tool-p tool)
     (%ht "type" "function"
          "function" (%ht "name" (llm-tool-name tool)
                          "description" (llm-tool-description tool)
                          "parameters" (or (llm-tool-parameters tool)
                                           (%ht "type" "object"
                                                "properties" (%ht))))))
    ((hash-table-p tool) tool)
    ((and (consp tool) (keywordp (car tool)))
     (%wire-tool (make-llm-tool :name (getf tool :name)
                                :description (getf tool :description)
                                :parameters (getf tool :parameters))))
    (t (error 'llm-error :message (format nil "not a tool: ~s" tool)))))

(defun %wire-responses-tool (tool)
  (cond
    ((llm-tool-p tool)
     (%ht "type" "function"
          "name" (llm-tool-name tool)
          "description" (llm-tool-description tool)
          "parameters" (or (llm-tool-parameters tool)
                           (%ht "type" "object" "properties" (%ht)))))
    ((hash-table-p tool) tool)
    ((and (consp tool) (keywordp (car tool)))
     (%wire-responses-tool (make-llm-tool :name (getf tool :name)
                                          :description (getf tool :description)
                                          :parameters (getf tool :parameters))))
    (t (error 'llm-error :message (format nil "not a tool: ~s" tool)))))

(defun %wire-tool-choice (choice)
  (etypecase choice
    (null nil)
    ((eql :auto) "auto")
    ((eql :none) "none")
    ((eql :required) "required")
    (string (%ht "type" "function" "function" (%ht "name" choice)))
    (hash-table choice)))

(defun %wire-item-part (part inputp)
  (etypecase part
    (llm-text-part
     (%ht "type" (if inputp "input_text" "output_text")
          "text" (or (llm-text-part-text part) "")))
    (llm-image-part
     (encode-image-part part :style :responses))
    (llm-audio-part
     (%unsupported-part "the Responses API path does not send audio input yet; use generate (chat/completions)"))
    (llm-part nil)))

(defun %wire-reasoning-item (item)
  "Responses reasoning input item: id + encrypted_content (the item's signature)
+ summary, so a stateless (store: false) turn can replay it (#28). Empty text
goes out as an empty summary."
  (let ((text (or (llm-reasoning-item-text item) ""))
        (id (llm-item-id item))
        (blob (llm-reasoning-item-signature item)))
    (%ht "type" "reasoning"
         "id" (and (stringp id) (plusp (length id)) id)
         "encrypted_content" (and (stringp blob) (plusp (length blob)) blob)
         "summary" (if (plusp (length text))
                       (vector (%ht "type" "summary_text" "text" text))
                       (vector)))))

(defun %wire-item (item)
  (etypecase item
    (llm-message-item
     (let* ((role (llm-message-item-role item))
            (inputp (not (eq role :assistant)))
            (parts (remove nil (mapcar (lambda (p) (%wire-item-part p inputp))
                                       (llm-message-item-parts item)))))
       (%ht "type" "message"
            "role" (string-downcase (symbol-name role))
            "content" (map 'vector #'identity parts))))
    (llm-function-call-item
     (%ht "type" "function_call"
          "call_id" (or (llm-function-call-item-call-id item) (llm-item-id item))
          "name" (llm-function-call-item-name item)
          "arguments" (let ((a (llm-function-call-item-arguments item)))
                        (if (stringp a) a (stack-json:encode a)))))
    (llm-function-call-output-item
     (%ht "type" "function_call_output"
          "call_id" (llm-function-call-output-item-call-id item)
          "output" (or (llm-function-call-output-item-output item) "")))
    (llm-reasoning-item
     (%wire-reasoning-item item))))

(defun %scalar-user-input (items)
  (when (and (null (rest items))
             (llm-message-item-p (first items))
             (eq :user (llm-message-item-role (first items)))
             (= 1 (length (llm-message-item-parts (first items))))
             (llm-text-part-p (first (llm-message-item-parts (first items)))))
    (llm-text-part-text (first (llm-message-item-parts (first items))))))

(defun %finish-reason (raw)
  (cond
    ((or (null raw) (eq raw :null)) :stop)
    ((string-equal raw "stop") :stop)
    ((string-equal raw "length") :length)
    ((or (string-equal raw "tool_calls") (string-equal raw "tool_use")) :tool-use)
    ((string-equal raw "content_filter") :content-filter)
    (t :stop)))

(defun %cached-tokens (obj)
  "cached_tokens from prompt_tokens_details (chat) or input_tokens_details
(responses), or NIL when the provider did not report it."
  (loop for key in '("prompt_tokens_details" "input_tokens_details")
        for details = (gethash key obj)
        for n = (and (hash-table-p details) (gethash "cached_tokens" details))
        when (integerp n) return n))

(defun %usage (obj)
  "OpenAI counts cached tokens inside prompt_tokens / input_tokens; llm-usage
keeps INPUT-TOKENS uncached and puts the cached share in CACHE-READ-TOKENS, so
LLM-USAGE-PROMPT-TOKENS is the reported prompt size. OpenAI reports no cache
writes. TOTAL-TOKENS is passed through."
  (when (hash-table-p obj)
    (let ((prompt (or (gethash "prompt_tokens" obj) (gethash "input_tokens" obj)))
          (cached (%cached-tokens obj)))
      (make-llm-usage
       :input-tokens (if (and (integerp prompt) cached)
                         (max 0 (- prompt cached))
                         prompt)
       :output-tokens (or (gethash "completion_tokens" obj) (gethash "output_tokens" obj))
       :total-tokens (gethash "total_tokens" obj)
       :cache-read-tokens cached))))

(defun %logprobs (choice)
  "choices[0].logprobs as LLM-RESPONSE-LOGPROBS. The chosen token is added when
the alternatives leave it out."
  (let* ((logprobs (and choice (gethash "logprobs" choice)))
         (content (and (hash-table-p logprobs) (gethash "content" logprobs))))
    (flet ((pair (cell) (cons (gethash "token" cell) (gethash "logprob" cell))))
      (loop for cell in (and (not (eq content :null)) (llm-protocol:as-list content))
            for chosen = (pair cell)
            for top = (gethash "top_logprobs" cell)
            for pairs = (mapcar #'pair (and (not (eq top :null))
                                            (llm-protocol:as-list top)))
            collect (sort (if (assoc (car chosen) pairs :test #'equal)
                              pairs
                              (cons chosen pairs))
                          #'> :key #'cdr)))))

(defun %parse-response (obj requested-model &optional backend)
  (let* ((choice (let ((cs (gethash "choices" obj)))
                   (and cs (plusp (length cs)) (elt cs 0))))
         (msg (and choice (gethash "message" choice)))
         (raw-content (and msg (gethash "content" msg)))
         (tcs (let ((v (and msg (gethash "tool_calls" msg))))
                ;; Some servers send "tool_calls": null on a text answer.
                (if (eq v :null) nil v)))
         (server-thinking (and msg (or (gethash "reasoning_content" msg)
                                       (gethash "thinking" msg))))
         (server-thinking (if (eq server-thinking :null) nil server-thinking))
         (refusal (let ((v (and msg (gethash "refusal" msg))))
                    ;; #32: message.refusal is the answer's text, finish :REFUSAL
                    (and (stringp v) (plusp (length v)) v))))
    ;; #18: a leading <think>…</think> in the content is thinking
    (multiple-value-bind (inline-thinking raw-content unterminated)
        (if (%inline-think-tags-p backend requested-model)
            (split-inline-think raw-content)
            (values nil raw-content nil))
      (let* ((thinking (cond ((and server-thinking inline-thinking)
                              (concatenate 'string (%str server-thinking) inline-thinking))
                             (t (or server-thinking inline-thinking))))
             (content (%maybe-reasoning-as-content backend requested-model
                                                   raw-content thinking))
             (parts (append
                     (and thinking
                          (list (make-llm-thinking-part :text (%str thinking))))
                     (cond ((and content (not (eq content :null)) (plusp (length (%str content))))
                            (list (make-llm-text-part :text (%str content))))
                           (refusal (list (make-llm-text-part :text refusal))))
                     (mapcar #'llm-protocol:coerce-tool-call-part
                             (llm-protocol:as-list tcs)))))
        (make-llm-response
         :parts parts
         :model (or (gethash "model" obj) requested-model)
         :finish-reason (if unterminated
                            :incomplete
                            (let ((finish (%finish-reason (and choice (gethash "finish_reason" choice)))))
                              (if (and refusal (eq finish :stop)) :refusal finish)))
         :usage (%usage (and obj (gethash "usage" obj))) :logprobs (%logprobs choice))))))

(defun %parts-from-items (items)
  (loop for it in items
        append (etypecase it
                 (llm-message-item (copy-list (llm-message-item-parts it)))
                 (llm-function-call-item
                  (list (make-llm-tool-call-part
                         :id (or (llm-function-call-item-call-id it) (llm-item-id it))
                         :name (llm-function-call-item-name it)
                         :arguments (or (llm-function-call-item-arguments it) "{}"))))
                 (llm-reasoning-item
                  (list (make-llm-thinking-part
                         :text (or (llm-reasoning-item-text it) "")
                         :signature (llm-reasoning-item-signature it))))
                 (llm-function-call-output-item nil))))

(defun %responses-finish (obj items &optional refused)
  "#30: an incomplete answer keeps :LENGTH / :CONTENT-FILTER even with a
function call in it. #32: REFUSED (refusal content) is :REFUSAL."
  (let* ((status (and (hash-table-p obj) (gethash "status" obj)))
         (details (and (hash-table-p obj) (gethash "incomplete_details" obj)))
         (reason (and (hash-table-p details) (gethash "reason" details))))
    (cond
      ((and (stringp status) (string-equal status "incomplete")
            (equal reason "max_output_tokens"))
       :length)
      ((and (stringp status) (string-equal status "incomplete")
            (equal reason "content_filter"))
       :content-filter)
      ((find-if #'llm-function-call-item-p items) :tool-use)
      (refused :refusal)
      (t :stop))))

(defun %coerce-output-item (raw)
  "COERCE-ITEM plus a reasoning item's encrypted_content kept as its signature (#28)."
  (let ((item (coerce-item raw)))
    (when (and (llm-reasoning-item-p item)
               (hash-table-p raw)
               (null (llm-reasoning-item-signature item)))
      (let ((blob (gethash "encrypted_content" raw)))
        (when (and (stringp blob) (plusp (length blob)))
          (setf (llm-reasoning-item-signature item) blob))))
    item))

(defun %refusal-text (raw)
  "#32: the refusal text of a raw Responses message item (its `refusal`
content parts), or NIL."
  (let ((content (and (hash-table-p raw) (gethash "content" raw))))
    (when (and (vectorp content) (not (stringp content)))
      (let ((texts (loop for c across content
                         when (and (hash-table-p c)
                                   (equal (gethash "type" c) "refusal")
                                   (stringp (gethash "refusal" c)))
                           collect (gethash "refusal" c))))
        (and texts (format nil "~{~a~}" texts))))))

(defun %with-refusal-text (item refusal)
  "ITEM (a message item) with REFUSAL as a text part in place of the empty
text parts its refusal content became."
  (when (and refusal (llm-message-item-p item))
    (setf (llm-message-item-parts item)
          (append (remove-if (lambda (p)
                               (and (llm-text-part-p p)
                                    (zerop (length (or (llm-text-part-text p) "")))))
                             (llm-message-item-parts item))
                  (list (make-llm-text-part :text refusal)))))
  item)

(defun %parse-responses (obj requested-model)
  (let* ((raw (llm-protocol:as-list
               (or (and (hash-table-p obj) (gethash "output" obj)) #())))
         (refusals (mapcar #'%refusal-text raw))
         (items (mapcar (lambda (r refusal)
                          (%with-refusal-text (%coerce-output-item r) refusal))
                        raw refusals)))
    (make-llm-response
     :id (and (hash-table-p obj) (gethash "id" obj))
     :items items
     :parts (%parts-from-items items)
     :model (or (and (hash-table-p obj) (gethash "model" obj)) requested-model)
     :finish-reason (%responses-finish obj items (some #'identity refusals))
     :usage (%usage (and (hash-table-p obj) (gethash "usage" obj))))))

(defun %schema-name (schema)
  (cond
    ((symbolp schema) (string-downcase (symbol-name schema)))
    ((and (hash-table-p schema) (gethash "title" schema))
     (princ-to-string (gethash "title" schema)))
    (t "output")))

(defun %wire-chat-response-format (settings)
  (or (and settings (llm-settings-response-format settings))
      (let ((out (and settings (llm-settings-output settings))))
        (when out
          (%ht "type" "json_schema"
               "json_schema"
               (%ht "name" (%schema-name out)
                    "strict" t
                    "schema" (structured-output-json-schema out)))))))

(defun %wire-responses-text (settings)
  (let ((raw (and settings (llm-settings-response-format settings)))
        (out (and settings (llm-settings-output settings))))
    (cond
      (raw (%ht "format" raw))
      (out (%ht "format"
                (%ht "type" "json_schema"
                     "name" (%schema-name out)
                     "strict" t
                     "schema" (structured-output-json-schema out)))))))

(defun %chat-completion-body (backend turns &key model settings tools tool-choice
                              stream)
  (let* ((settings (coerce-settings settings))
         (model (or model (openai-default-model backend)))
         (body (%ht "model" model
                    "messages" (coerce (mapcan #'%wire-turn (coerce-turns turns)) 'vector)
                    "temperature" (and settings (llm-settings-temperature settings))
                    "max_tokens" (%effective-max-tokens backend model settings)
                    "stop" (and settings (llm-settings-stop settings))
                    "top_p" (and settings (llm-settings-top-p settings))
                    "response_format" (%wire-chat-response-format settings)
                    "tools" (and tools (map 'vector #'%wire-tool
                                            (llm-protocol:as-list tools)))
                    "tool_choice" (%wire-tool-choice tool-choice)
                    "prompt_cache_key" (%prompt-cache-key backend settings)
                    "logprobs"
                    (if (and settings (llm-settings-top-logprobs settings))
                        t
                        :omit)
                    "top_logprobs"
                    (and settings (llm-settings-top-logprobs settings))
                    "stream" (if stream t :omit)
                    "stream_options" (if stream (%ht "include_usage" t) :omit))))
    (%apply-settings-extra body settings)
    (values model body)))

(defun %responses-body (backend items &key model settings tools tool-choice stream)
  (let* ((settings (coerce-settings settings))
         (model (or model (openai-default-model backend)))
         (normalized (coerce-items items))
         (input (or (%scalar-user-input normalized)
                    (map 'vector #'%wire-item normalized)))
         (body (%ht "model" model
                    "input" input
                    "temperature" (and settings (llm-settings-temperature settings))
                    "max_output_tokens" (%effective-max-tokens backend model settings)
                    "top_p" (and settings (llm-settings-top-p settings))
                    "text" (%wire-responses-text settings)
                    "tools" (and tools (map 'vector #'%wire-responses-tool
                                            (llm-protocol:as-list tools)))
                    "tool_choice" (%wire-tool-choice tool-choice)
                    "prompt_cache_key" (%prompt-cache-key backend settings)
                    "stream" (if stream t :omit))))
    (%apply-settings-extra body settings)
    (values model body)))

(defmethod generate ((backend openai-compat-backend) turns &key model settings
                     tools tool-choice output)
  (declare (ignore output))
  (multiple-value-bind (model body)
      (%chat-completion-body backend turns :model model :settings settings
                             :tools tools :tool-choice tool-choice)
    (%parse-response
     (%call-endpoint backend :post "/chat/completions" :object body :model model)
     model backend)))

(defmethod respond ((backend openai-compat-backend) items &key model settings
                    tools tool-choice output)
  (declare (ignore output))
  (multiple-value-bind (model body)
      (%responses-body backend items :model model :settings settings
                       :tools tools :tool-choice tool-choice)
    (%parse-responses
     (%call-endpoint backend :post "/responses" :object body :model model)
     model)))

(defun %fetch-model-entries (backend)
  "GET <base>/models → its \"data\" entries as a list (JSON objects, or
whatever else the server put there). Signals what %CALL-ENDPOINT signals."
  (let* ((obj (%call-endpoint backend :get "/models"))
         (data (and (hash-table-p obj) (gethash "data" obj))))
    (typecase data
      (string '())
      (list data)
      (vector (coerce data 'list))
      (t '()))))

(defmethod list-models ((backend openai-compat-backend) &key)
  "A fresh GET <base>/models. Each LLM-MODEL-INFO carries the entry's context
window when the server reports one (src/errors.lisp's key order), and the
listing refreshes the windows OPENAI-MODEL-CONTEXT-WINDOW caches."
  (let ((entries (%fetch-model-entries backend)))
    (setf (slot-value backend 'model-windows) (%model-windows-table entries))
    (mapcar (lambda (m)
              (make-llm-model-info
               :id (if (hash-table-p m) (gethash "id" m) (princ-to-string m))
               :owned-by (and (hash-table-p m) (gethash "owned_by" m))
               :context-window (%entry-context-window m)))
            entries)))

(defun %float-vec (seq)
  (map 'vector (lambda (x) (float x 1f0)) (llm-protocol:as-list seq)))

(defun %parse-embeddings (obj requested-model)
  (let* ((raw (and (hash-table-p obj) (gethash "data" obj)))
         (rows (sort (copy-list (llm-protocol:as-list raw)) #'<
                     :key (lambda (row)
                            (or (and (hash-table-p row) (gethash "index" row)) 0))))
         (embs (loop for row in rows
                     for i from 0
                     for vec = (and (hash-table-p row) (gethash "embedding" row))
                     do (when (stringp vec)
                          (error 'llm-unsupported
                                 :message "base64 embeddings are not supported"))
                     collect (make-llm-embedding
                              :vector (%float-vec vec)
                              :index (or (and (hash-table-p row) (gethash "index" row))
                                         i)))))
    (make-llm-embed-result
     :embeddings embs
     :model (or (and (hash-table-p obj) (gethash "model" obj)) requested-model)
     :usage (%usage (and (hash-table-p obj) (gethash "usage" obj))))))

(defmethod embed ((backend openai-compat-backend) inputs &key model dimensions
                  encoding-format)
  (when (and encoding-format
             (not (member encoding-format '(:float "float") :test #'equal)))
    (error 'llm-unsupported
           :message (format nil "wave-1 embeddings are float-only, got ~s"
                            encoding-format)))
  (let* ((texts (coerce-embed-inputs inputs))
         (model (or model (openai-embedding-model backend)))
         (body (%ht "model" model
                    "input" (if (null (rest texts)) (first texts)
                                (map 'vector #'identity texts))
                    "dimensions" (or dimensions :omit)
                    "encoding_format" "float")))
    (%parse-embeddings
     (%call-endpoint backend :post "/embeddings" :object body :model model)
     model)))
