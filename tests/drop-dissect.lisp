(defpackage #:rove/tests/drop-dissect
  (:use #:cl #:rove)
  (:import-from #:cl-ppcre)
  (:import-from #:rove/reporter #:*report-stream*)
  (:import-from #:rove/misc/color #:*enable-colors*)
  (:import-from #:rove/tests/quiet-reporter #:call-with-fixture))
(in-package #:rove/tests/drop-dissect)

(defun frame-position (name output)
  (cl-ppcre:scan (format nil "(?m)^ +[0-9]+: \\((?:[^(): ]+::)?~A " name) output))

(deftest spec-reports-error-frames-in-call-order
  (call-with-fixture
   "(declaim (notinline inner outer))
    (defun inner (value)
      (error \"Unexpected value ~D\" value))
    (defun outer (value)
      (declare (optimize (debug 3)))
      (inner value))
    (deftest error-in-ok
      (ok (outer 1)))
    (deftest error-in-body
      (outer 1))"
   (lambda (system)
     (let ((package (string-upcase system)))
       (dolist (name '("ERROR-IN-OK" "ERROR-IN-BODY"))
         (testing name
           (let* ((*enable-colors* nil)
                  (output (with-output-to-string (*standard-output*)
                            (let ((*report-stream* *standard-output*))
                              (run-tests (list (find-symbol name package)) :style :spec))))
                  (inner (frame-position "INNER" output))
                  (outer (frame-position "OUTER" output)))
             (ok (and inner outer (< inner outer))))))))))
