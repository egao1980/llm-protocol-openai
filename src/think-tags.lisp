(in-package #:llm-protocol-openai)

;;; 0.9.0 — inline <think>…</think> in message content (#18).
;;;
;;; Servers without a reasoning parser (llama.cpp, some Qwen / DeepSeek
;;; templates, vLLM without --reasoning-parser) put the model's reasoning in
;;; the content itself. Model flag :INLINE-THINK-TAGS (catalog; default :AUTO):
;;; when the content begins with "<think>" (after optional whitespace), the
;;; text up to the matching "</think>" becomes an LLM-THINKING-PART and is
;;; removed from the text, with the whitespace after the close tag. NIL turns
;;; it off. Content that does not begin with the tag is left alone.
;;; An unterminated "<think>" is all thinking, and the finish reason is
;;; :INCOMPLETE. Streams handle tags split across deltas.

(defparameter +think-open+ "<think>")
(defparameter +think-close+ "</think>")

(defun %ws-char-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return)))

(defun %inline-think-tags-p (backend model)
  "True when BACKEND splits inline think tags for MODEL (flag, default :AUTO)."
  (and (if backend
           (openai-model-flag backend model :inline-think-tags :auto)
           :auto)
       t))

(defun split-inline-think (content)
  "→ (values thinking text unterminated-p). THINKING is the text inside a
leading <think>…</think> of CONTENT (NIL when CONTENT does not begin with the
tag); TEXT is the rest, without the whitespace after the close tag."
  (let* ((s (if (stringp content) content ""))
         (start (or (position-if-not #'%ws-char-p s) (length s))))
    (if (and (stringp content)
             (<= (+ start (length +think-open+)) (length s))
             (string= +think-open+ s :start2 start :end2 (+ start (length +think-open+))))
        (let* ((inner (+ start (length +think-open+)))
               (close (search +think-close+ s :start2 inner)))
          (if close
              (let ((after (+ close (length +think-close+))))
                (values (subseq s inner close)
                        (subseq s (or (position-if-not #'%ws-char-p s :start after)
                                      (length s)))
                        nil))
              (values (subseq s inner) "" t)))
        (values nil content nil))))

;;; --- streaming ---------------------------------------------------------------

(defstruct (%think-splitter (:constructor %make-think-splitter ()))
  "Stream state: :START (deciding), :THINKING, :AFTER (dropping whitespace
after the close tag), :TEXT (pass through)."
  (state :start)
  (buffer ""))

(defun %tag-prefix-tail (s tag)
  "Length of the longest proper suffix of S that is a prefix of TAG."
  (loop for n from (min (1- (length tag)) (length s)) downto 1
        when (string= s tag :start1 (- (length s) n) :end2 n)
          return n
        finally (return 0)))

(defun %think-feed (splitter chunk)
  "Feed CHUNK (a content delta). → a list of (:thinking . text) / (:text . text)
to emit, in order."
  (let ((out '()))
    (labels ((emit (kind text)
               (when (plusp (length text))
                 (push (cons kind text) out)))
             (run (input)
               (ecase (%think-splitter-state splitter)
                 (:text (emit :text input))
                 (:after
                  (let ((at (position-if-not #'%ws-char-p input)))
                    (when at
                      (setf (%think-splitter-state splitter) :text)
                      (emit :text (subseq input at)))))
                 (:start
                  (let* ((buf (concatenate 'string (%think-splitter-buffer splitter) input))
                         (at (or (position-if-not #'%ws-char-p buf) (length buf)))
                         (rest (subseq buf at))
                         (n (min (length rest) (length +think-open+))))
                    (cond
                      ((and (>= (length rest) (length +think-open+))
                            (string= +think-open+ rest :end2 (length +think-open+)))
                       (setf (%think-splitter-state splitter) :thinking
                             (%think-splitter-buffer splitter) "")
                       (run (subseq rest (length +think-open+))))
                      ((string= rest +think-open+ :end2 n)
                       ;; only whitespace, or a prefix of the tag so far
                       (setf (%think-splitter-buffer splitter) buf))
                      (t
                       (setf (%think-splitter-state splitter) :text
                             (%think-splitter-buffer splitter) "")
                       (emit :text buf)))))
                 (:thinking
                  (let* ((buf (concatenate 'string (%think-splitter-buffer splitter) input))
                         (close (search +think-close+ buf)))
                    (if close
                        (progn
                          (emit :thinking (subseq buf 0 close))
                          (setf (%think-splitter-state splitter) :after
                                (%think-splitter-buffer splitter) "")
                          (run (subseq buf (+ close (length +think-close+)))))
                        (let ((keep (%tag-prefix-tail buf +think-close+)))
                          (emit :thinking (subseq buf 0 (- (length buf) keep)))
                          (setf (%think-splitter-buffer splitter)
                                (subseq buf (- (length buf) keep))))))))))
      (run chunk))
    (nreverse out)))

(defun %think-finish (splitter)
  "End of stream. → (values emissions unterminated-p): what is still buffered,
and T when a <think> was never closed."
  (let ((buf (%think-splitter-buffer splitter))
        (state (%think-splitter-state splitter)))
    (setf (%think-splitter-buffer splitter) "")
    (case state
      (:start (values (and (plusp (length buf)) (list (cons :text buf))) nil))
      (:thinking (values (and (plusp (length buf)) (list (cons :thinking buf))) t))
      (t (values nil nil)))))
