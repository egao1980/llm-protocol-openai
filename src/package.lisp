(defpackage #:llm-protocol-openai
  (:use #:cl #:llm-protocol)
  (:nicknames #:stack-llm-openai)
  (:export #:openai-compat-backend
           #:make-openai-compat-backend
           #:use-openai-compat-backend
           #:openai-base-url
           #:openai-api-key
           #:openai-default-model
           #:openai-embedding-model
           #:openai-model-catalog
           #:openai-prompt-cache-key
           #:openai-request-timeout
           #:openai-stream-idle-timeout
           #:openai-connect-timeout
           #:+default-openai-request-timeout+
           #:+default-openai-stream-idle-timeout+
           #:+default-openai-connect-timeout+
           #:openai-model-flags
           #:openai-model-flag
           #:lookup-model-flags
           #:model-catalog-flag
           #:copy-default-model-catalog
           #:+default-openai-base-url+
           #:+default-openai-embedding-model+
           #:+default-local-model-flags+
           #:encode-image-part
           #:encode-audio-part
           #:+openai-audio-formats+
           #:split-inline-think
           ;; 0.8.0 (src/errors.lisp)
           #:+openai-context-overflow-markers+
           #:openai-context-overflow-text-p
           #:openai-model-context-window
           ;; 0.10.0 (src/files.lisp, #26)
           #:openai-file #:openai-file-p #:openai-file-id #:openai-file-bytes
           #:openai-file-created-at #:openai-file-expires-at #:openai-file-filename
           #:openai-file-purpose #:openai-file-status #:openai-file-raw
           #:openai-upload-file #:openai-list-files #:openai-retrieve-file
           #:openai-delete-file #:openai-file-content
           #:openai-batch #:openai-batch-p #:openai-batch-id #:openai-batch-status
           #:openai-batch-endpoint #:openai-batch-input-file-id
           #:openai-batch-output-file-id #:openai-batch-error-file-id
           #:openai-batch-completion-window #:openai-batch-created-at
           #:openai-batch-completed-at #:openai-batch-expires-at
           #:openai-batch-request-counts #:openai-batch-errors
           #:openai-batch-metadata #:openai-batch-raw
           #:openai-create-batch #:openai-retrieve-batch #:openai-cancel-batch
           #:openai-list-batches
           #:openai-encode-jsonl #:openai-decode-jsonl #:openai-batch-request
           #:openai-chat-batch-request #:openai-batch-results
           #:openai-transcription #:openai-transcription-p
           #:openai-transcription-text #:openai-transcription-language
           #:openai-transcription-duration #:openai-transcription-segments
           #:openai-transcription-words #:openai-transcription-usage
           #:openai-transcription-raw
           #:openai-transcribe #:openai-translate #:openai-speech
           #:+default-openai-transcription-model+ #:+default-openai-speech-model+))

(in-package #:llm-protocol-openai)
