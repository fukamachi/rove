(defpackage #:rove/tests/cli-help
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry))
(in-package #:rove/tests/cli-help)

(deftest help-exits-before-running-targets
  (rove/tests/cli-entry::call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (rove/tests/cli-entry::write-fixture-source
      source package "(deftest sample-test (ok t))")
     (let ((target (namestring source))
           (failed-file (make-pathname :type "failed" :defaults source)))
       (unwind-protect
            (multiple-value-bind (status usage errors)
                (rove/tests/cli-entry::capture-cli "--help")
              (ok (= 0 status))
              (ok (plusp (length usage)))
              (with-input-from-string (stream usage)
                (ok (equal "Guide: https://github.com/fukamachi/rove/blob/master/docs/agent-guide.md"
                           (first (last (uiop:slurp-stream-lines stream))))))
              (ok (string= "" errors))
              (dolist (arguments
                       (list '("-h")
                             (list "--help" target)
                             (list target "-h")
                             '("--unknown" "--help")
                             '("--timeout" "invalid" "-h")
                             (list "--reporter" "jsonl" target "--help")
                             (list "--unknown" "--failed-file" (namestring failed-file) "-h")))
                (multiple-value-bind (status output errors)
                    (apply #'rove/tests/cli-entry::capture-cli arguments)
                  (ok (= 0 status))
                  (ok (string= usage output))
                  (ok (string= "" errors))))
              (ok (null (find-package package)))
              (ok (null (probe-file failed-file))))
         (when (probe-file failed-file)
           (delete-file failed-file)))))))

(deftest help-token-can-be-an-option-value
  (multiple-value-bind (status output errors)
      (rove/tests/cli-entry::capture-cli "--system" "--help")
    (ok (= 2 status))
    (ok (string= "" output))
    (ok (plusp (length errors)))))
