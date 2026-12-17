(in-package #:llm-protocol-openai/tests)

;;; 0.11.1 (#32, item 15): llm-protocol is used through its exports only.

(defun %lisp-files-under (dir)
  (directory (merge-pathnames "**/*.lisp" dir)))

(defun %files-mentioning (needle dirs)
  (loop for dir in dirs
        append (loop for file in (%lisp-files-under dir)
                     when (search needle (uiop:read-file-string file)
                                  :test #'char-equal)
                       collect (file-namestring file))))

(deftest no-llm-protocol-internals
  (let ((needle (concatenate 'string "llm-protocol" "::"))
        (dirs (list (asdf:system-relative-pathname "llm-protocol-openai" "src/")
                    (asdf:system-relative-pathname "llm-protocol-openai" "tests/"))))
    (ok (null (%files-mentioning needle dirs))
        "src/ and tests/ use only llm-protocol's exports")))
