(defpackage #:rove/tests/summary-deftest-names
  (:use #:cl #:rove)
  (:import-from #:rove/core/stats #:*stats*))
(in-package #:rove/tests/summary-deftest-names)

(defun summary-names (output)
  (let ((summary (search "Summary:" output)))
    (when summary
      (with-input-from-string (stream output :start summary)
        (loop for line = (read-line stream nil)
              while line
              when (eql 0 (search "    - " line))
                collect (subseq line 6))))))

(defun check-summary (runner passed expected-names &optional count)
  (let* ((*enable-colors* nil)
         (result nil)
         (output (with-output-to-string (*report-stream*)
                   (let ((*stats* nil))
                     (setf result (funcall runner))))))
    (ok (eq passed result))
    (when count
      (ok (search count output)))
    (when expected-names
      (let ((names (summary-names output)))
        (ok (equal expected-names names))))))

(deftest summary-deftest-names
  (uiop:with-temporary-file (:pathname marker :prefix "rove-summary-")
    (let* ((name (string-downcase (pathname-name marker)))
           (package-name (string-upcase name))
           (definition (make-pathname :name name :type "asd" :defaults marker))
           (source (make-pathname :name name :type "lisp" :defaults marker))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq)))
      (unwind-protect
           (progn
             (with-open-file (stream definition :direction :output)
               (format stream "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file ~S)))~%"
                       name name))
             (with-open-file (stream source :direction :output)
               (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%"
                       package-name package-name)
               (write-line "(deftest many (ok t) (ok nil) (ok t))" stream)
               (write-line "(deftest good (ok t))" stream)
               (write-line "(setup (ok nil) (testing \"outside group\" (ok nil)))" stream))
             (asdf:load-asd definition)
             (asdf:load-system name)
             (let* ((package (find-package package-name))
                    (many (find-symbol "MANY" package))
                    (good (find-symbol "GOOD" package))
                    (qualified (format nil "~A::many" name))
                    (mixed (list "Expect NIL to be true." "outside group" qualified)))
               (check-summary (lambda () (run-tests (list many))) nil (list qualified)
                              "1 of 1 test failed")
               (check-summary (lambda () (run-suite package)) nil mixed)
               (check-summary (lambda () (run name :style :spec)) nil mixed)
               (check-summary (lambda () (run name :style :spec)) nil nil "3 of 4 tests failed")
               (check-summary (lambda () (run-tests (list good))) t nil)
               (check-summary (lambda () (run-test many)) nil nil)
               (check-summary (lambda () (run-test good)) t nil)))
        (asdf:clear-system name)
        (when (find-package package-name)
          (delete-package package-name))
        (when (probe-file source)
          (delete-file source))
        (when (probe-file definition)
          (delete-file definition))))))
