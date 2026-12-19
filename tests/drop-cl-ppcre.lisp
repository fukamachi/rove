(defpackage #:rove/tests/drop-cl-ppcre
  (:use #:cl #:rove)
  (:import-from #:cl-ppcre))
(in-package #:rove/tests/drop-cl-ppcre)

(defun base-wild-card (pattern)
  (cl-ppcre:create-scanner
   (format nil "^~{~A~}$"
           (mapcar (lambda (part)
                     (if (string= "*" part)
                         ".*"
                         (cl-ppcre:quote-meta-chars part)))
                   (cl-ppcre:split "(\\*)" pattern :with-registers-p t)))))

(defun short-strings (alphabet)
  (labels ((strings-of-length (length)
             (if (zerop length)
                 (list "")
                 (loop for suffix in (strings-of-length (1- length))
                       append (loop for character across alphabet
                                    collect (concatenate 'string (string character) suffix))))))
    (loop for length from 0 to 4 append (strings-of-length length))))

(deftest wildcard-matches-like-the-base
  (let ((values (short-strings (format nil "a./~%"))))
    (dolist (pattern (short-strings (format nil "a.*/~%")))
      (let ((reference (base-wild-card pattern))
            (matcher (rove::compile-wild-card pattern)))
        (dolist (value values)
          (assert (eql (not (null (cl-ppcre:scan reference value)))
                       (funcall matcher value))
                  (pattern value) "Wildcard mismatch for pattern ~S and value ~S."
                  pattern value)))))
  (ok t "All short pattern and value pairs match the base"))
