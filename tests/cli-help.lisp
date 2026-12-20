(defpackage #:rove/tests/cli-help
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry)
  (:import-from #:rove/tests/agent-default-reporter #:with-agent-environment))
(in-package #:rove/tests/cli-help)

(defparameter *guide-url* "https://github.com/fukamachi/rove/blob/master/docs/agent-guide.md")

(deftest help-exits-before-running-targets
  (rove/tests/cli-entry::call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (rove/tests/cli-entry::write-fixture-source
      source package "(deftest sample-test (ok t))")
     (let ((ordinary-usage
             (with-agent-environment nil
               (nth-value 1 (rove/tests/cli-entry::capture-cli "--help"))))
           (target (namestring source))
           (failed-file (make-pathname :type "failed" :defaults source)))
       (unwind-protect
            (with-agent-environment '(("CLAUDECODE" . "1"))
              (multiple-value-bind (status usage errors)
                  (rove/tests/cli-entry::capture-cli "--help")
                (ok (= 0 status))
                (ok (plusp (length usage)))
                (ok (string= usage
                             (format nil "~AGuide: ~A~%" ordinary-usage *guide-url*)))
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
                (ok (null (probe-file failed-file)))))
         (when (probe-file failed-file)
           (delete-file failed-file)))))))

(deftest help-omits-guide-outside-agent-environments
  (multiple-value-bind (status ordinary-usage errors)
      (with-agent-environment nil
        (rove/tests/cli-entry::capture-cli "--help"))
    (ok (= 0 status))
    (ok (string= "" errors))
    (ok (plusp (length ordinary-usage)))
    (ok (null (search *guide-url* ordinary-usage)))
    (with-agent-environment '(("CLAUDECODE" . "1") ("ROVE_AGENT" . "0"))
      (multiple-value-bind (status usage errors)
          (rove/tests/cli-entry::capture-cli "--help")
        (ok (= 0 status))
        (ok (string= "" errors))
        (ok (string= ordinary-usage usage))))))

(deftest help-token-can-be-an-option-value
  (multiple-value-bind (status output errors)
      (rove/tests/cli-entry::capture-cli "--system" "--help")
    (ok (= 2 status))
    (ok (string= "" output))
    (ok (plusp (length errors)))))
