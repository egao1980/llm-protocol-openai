(in-package #:llm-protocol-openai/tests)

;;; 0.9.0 (#23): llm-audio-part → input_audio.

(defun %audio-capture-fn (bodies)
  (lambda (method url &key content &allow-other-keys)
    (declare (ignore method url))
    (push (stack-json:decode content) (car bodies))
    (values 200
            (stack-json:encode
             (%ht "choices" (vector (%ht "message" (%ht "content" "heard")
                                         "finish_reason" "stop")))))))

(defun %audio-user-turn (&rest audio-args)
  (llm-protocol:user-turn "listen" (apply #'llm-protocol:make-llm-audio-part audio-args)))

(defun %sent-content (bodies)
  (gethash "content" (aref (gethash "messages" (first (car bodies))) 0)))

(deftest encode-audio-part-rows
  (dolist (row '(("audio/wav" "wav") ("audio/x-wav" "wav") ("audio/mpeg" "mp3") ("AUDIO/MP3" "mp3")))
    (destructuring-bind (media format) row
      (let ((b (llm-protocol-openai:encode-audio-part
                (llm-protocol:make-llm-audio-part :media-type media :data "UklGRg=="))))
        (ok (equal "input_audio" (gethash "type" b)))
        (ok (equal format (gethash "format" (gethash "input_audio" b))) media)
        (ok (equal "UklGRg==" (gethash "data" (gethash "input_audio" b)))))))
  (testing "octets and data: URLs become base64"
    (ok (equal "AQID" (gethash "data" (gethash "input_audio"
                                               (llm-protocol-openai:encode-audio-part
                                                (llm-protocol:make-llm-audio-part
                                                 :media-type "audio/wav"
                                                 :data (make-array 3 :element-type '(unsigned-byte 8)
                                                                     :initial-contents '(1 2 3))))))))
    (ok (equal "AQID" (gethash "data" (gethash "input_audio"
                                               (llm-protocol-openai:encode-audio-part
                                                (llm-protocol:make-llm-audio-part
                                                 :media-type "audio/mpeg"
                                                 :data "data:audio/mpeg;base64,AQID"))))))))

(deftest audio-part-in-chat-request
  (let* ((bodies (list nil))
         (b (llm-protocol-openai:make-openai-compat-backend :request-fn (%audio-capture-fn bodies))))
    (llm-protocol:generate b (list (%audio-user-turn :media-type "audio/wav" :data "UklGRg==")))
    (let ((content (%sent-content bodies)))
      (ok (= 2 (length content)))
      (ok (equal "text" (gethash "type" (aref content 0))))
      (ok (equal "input_audio" (gethash "type" (aref content 1)))))))

(deftest audio-part-unsupported
  (let ((b (llm-protocol-openai:make-openai-compat-backend
            :request-fn (%audio-capture-fn (list nil)))))
    (ok (signals (llm-protocol:generate b (list (%audio-user-turn :media-type "audio/ogg" :data "T2dn")))
                 'llm-protocol:llm-unsupported)
        "no format for ogg")
    (ok (signals (llm-protocol:generate b (list (%audio-user-turn :media-type "audio/wav"
                                                                  :url "https://x.test/a.wav")))
                 'llm-protocol:llm-unsupported)
        "no audio URL")
    (ok (signals (llm-protocol:respond b (list (%audio-user-turn :media-type "audio/wav" :data "UklGRg==")))
                 'llm-protocol:llm-unsupported)
        "Responses path"))
  (testing "USE-VALUE NIL drops the part"
    (let* ((bodies (list nil))
           (b (llm-protocol-openai:make-openai-compat-backend :request-fn (%audio-capture-fn bodies))))
      (handler-bind ((llm-protocol:llm-unsupported (lambda (c) (use-value nil c))))
        (llm-protocol:generate b (list (%audio-user-turn :media-type "audio/ogg" :data "T2dn"))))
      (ok (equal "listen" (%sent-content bodies))))))

(defclass %foreign-part (llm-protocol:llm-part) ()
  (:documentation "A part class this backend does not know (another provider's block)."))

(deftest unknown-part-class-is-not-sent
  ;; An unknown part class (e.g. another provider's block kept in history) is
  ;; dropped, not signalled: the conversation still goes through.
  (let* ((bodies (list nil))
         (b (llm-protocol-openai:make-openai-compat-backend :request-fn (%audio-capture-fn bodies))))
    (llm-protocol:generate b (list (llm-protocol:user-turn "hi" (make-instance '%foreign-part))))
    (ok (equal "hi" (%sent-content bodies)))))
