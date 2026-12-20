(defpackage #:rove/tests/current-behavior
  (:use #:cl #:rove)
  (:import-from #:cl-ppcre)
  (:import-from #:rove/core/stats #:*stats* #:stats #:stats-results)
  (:import-from #:rove/core/suite/package #:suite-tests))
(in-package #:rove/tests/current-behavior)

(defun write-fixture (directory name body)
  (let ((source (merge-pathnames (format nil "~A.lisp" name) directory))
        (definition (merge-pathnames (format nil "~A.asd" name) directory)))
    (with-open-file (stream source :direction :output)
      (format stream "(defpackage #:~A (:use #:cl #:rove))~%(in-package #:~A)~%~A~%"
              name name body))
    (with-open-file (stream definition :direction :output)
      (format stream "(asdf:defsystem ~S :depends-on (~S) :components ((:file ~S)))~%"
              name "rove" name))
    (asdf:load-asd definition)))

(defun check-result (result class name passed failed pending)
  (ok (typep result class))
  (ok (equal name (test-name result)))
  (ok (equal (list passed failed pending)
             (mapcar #'length (list (passed-tests result)
                                    (failed-tests result)
                                    (pending-tests result))))))

(defun check-system (system class name test-name)
  (check-result system class name (if (eq class 'passed-test) 1 0)
                (if (eq class 'failed-test) 1 0) 0)
  (let* ((suite (first (or (passed-tests system) (failed-tests system))))
         (test (first (or (passed-tests suite) (failed-tests suite)))))
    (check-result suite class name (if (eq class 'passed-test) 1 0)
                  (if (eq class 'failed-test) 1 0) 0)
    (check-result test class test-name 1 (if (eq class 'failed-test) 1 0) 1)
    (ok (typep (first (passed-tests test)) 'passed-assertion))
    (ok (typep (first (pending-tests test)) 'pending-assertion))
    (when (eq class 'failed-test)
      (ok (typep (first (failed-tests test)) 'failed-assertion)))))

(defun reporter-output (name style)
  (let ((*enable-colors* nil)
        (*package* (symbol-package name)))
    (with-output-to-string (*report-stream*)
      (run-suite (symbol-package name) :style style))))

(defun normalize-output (output)
  (cl-ppcre:regex-replace-all
   " +\\([0-9]+ms\\)"
   (cl-ppcre:regex-replace-all "(?m)^ +at .*\\n" output "")
   ""))

(defun expected-report (style)
  (ecase style
    (:spec "
;; testing 'rove-behavior-bad'
sample
  ✓ Expect T to be true.
  × 0) Expect (= (1+ X) 12) to be true.
  - later

× 1 of 1 test failed

0) SAMPLE
   Expect (= (1+ X) 12) to be true.

         left:  11
         right: 12
     (= #1=(1+ X) 12)
         X = 10
         #1# = 11

Summary:
  1 test failed.
    - rove-behavior-bad::sample
")
    (:dot "...

× 1 of 1 test failed

0) SAMPLE
   Expect (= (1+ X) 12) to be true.

         left:  11
         right: 12
     (= #1=(1+ X) 12)
         X = 10
         #1# = 11
")))

(deftest existing-entry-points
  (uiop:with-temporary-file (:pathname marker :prefix "rove-behavior-")
    (let ((directory (uiop:ensure-directory-pathname
                      (make-pathname :type nil :defaults marker)))
          (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
          (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq))
          (good "rove-behavior-good")
          (bad "rove-behavior-bad"))
      (ensure-directories-exist directory)
      (unwind-protect
           (progn
             (write-fixture directory good
                            "(deftest sample (ok t) (skip \"later\"))")
             (write-fixture directory bad
                            "(deftest sample (ok t) (let ((x 10)) (ok (= (1+ x) 12))) (skip \"later\"))")
             (multiple-value-bind (success results)
                 (let ((*stats* nil))
                   (run (list good bad) :style :none))
               (ok (null success))
               (ok (= 2 (length results)))
               (let ((good-test (find-symbol "SAMPLE" (string-upcase good)))
                     (bad-test (find-symbol "SAMPLE" (string-upcase bad))))
                 (check-system (first results) 'failed-test bad bad-test)
                 (check-system (second results) 'passed-test good good-test)
                 (let ((function (get-test good-test))
                       (stats (make-instance 'stats))
                       (suite (find-suite (symbol-package good-test))))
                   (ok (functionp function))
                   (let ((*stats* stats))
                     (funcall function))
                   (check-result (first (stats-results stats)) 'passed-test good-test 1 0 1)
                   (dolist (runner (list (lambda () (run-test-functions (list function)))
                                         (lambda () (run-tests (list good-test) :style :none))))
                     (destructuring-bind (success results)
                         (let ((*stats* (make-instance 'stats)))
                           (multiple-value-list (funcall runner)))
                       (ok (eq t success))
                       (ok (= 1 (length results)))
                       (check-result (first results) 'passed-test good-test 1 0 1)))
                   (ok (member suite (all-suites)))
                   (ok (equal (list good-test) (suite-tests suite)))
                   (remove-test good-test)
                   (ok (null (get-test good-test))))
                 (dolist (style '(:spec :dot))
                   (ok (string= (expected-report style)
                                (normalize-output (reporter-output bad-test style))))))))
        (asdf:clear-system good)
        (asdf:clear-system bad)
        (uiop:delete-directory-tree directory :validate t)))))

(deftest custom-assertion-details
  (uiop:with-temporary-file (:pathname marker :prefix "rove-custom-")
    (let ((directory (uiop:ensure-directory-pathname
                      (make-pathname :type nil :defaults marker)))
          (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
          (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq))
          (name "rove-behavior-custom"))
      (ensure-directories-exist directory)
      (unwind-protect
           (progn
             (write-fixture directory name
                            "(deftest sample
                               (rove/stats:record rove/stats:*stats*
                                 (make-instance 'failed-assertion
                                   :form '(null x) :steps '((null x))
                                   :args '(x) :values '((1 2 3))))
                               (failing \"expected failure\"
                                 (rove/stats:record rove/stats:*stats*
                                   (make-instance 'passed-assertion
                                     :form '(identity y) :steps '((identity y))
                                     :args '(y) :values '((4 5))))))")
             (asdf:load-system name)
             (let ((sample (find-symbol "SAMPLE" (string-upcase name))))
               (dolist (style '(:spec :dot))
                 (let ((output (reporter-output sample style)))
                   (ok (search "X = (1 2 3)" output) (string style))
                   (ok (search "Y = (4 5)" output) (string style))))))
        (asdf:clear-system name)
        (uiop:delete-directory-tree directory :validate t)))))

(defvar *fixture-stats*)

(defun run-failing-fixture (body)
  (let ((name (gensym "FAILING-FIXTURE"))
        (*fixture-stats* nil)
        (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq)))
    (unwind-protect
         (progn
           (let ((*package* (find-package :cl-user)))
             (eval `(deftest ,name
                      (failing "expected failure"
                        (setf *fixture-stats* *stats*)
                        ,@body))))
           (let ((*stats* nil))
             (values (run-test name :style :none)
                     (first (stats-results *fixture-stats*)))))
      (remove-test name))))

(deftest expected-failures-and-no-stats
  (let ((value (let ((*stats* nil)) (ok nil))))
    (ok (null value)))
  (ok (run-failing-fixture '((ok nil) (ok nil))))
  (multiple-value-bind (success result)
      (run-failing-fixture '((ok nil) (ok t)))
    (ok (null success))
    (let* ((test (first (failed-tests (first (failed-tests result)))))
           (assertion (first (failed-tests test))))
      (ok (= 1 (length (failed-tests test))))
      (ok (typep assertion 'failed-assertion))
      (ok (eql 0 (search "Expected to fail:" (assertion-description assertion)))))))

(deftest public-exports
  (dolist (name '("*AFTER-TEST-HOOKS*" "*BEFORE-TEST-HOOKS*" "*DEBUG-ON-ERROR*"
         "*DEFAULT-ENV*" "*DEFAULT-REPORTER*" "*DEFAULT-TEST-COMPILATION-TIME*"
         "*DEFAULT-TEST-TIMEOUT*" "*ENABLE-COLORS*" "*LAST-SUITE-REPORT*"
         "*PRINT-ASSERTION*" "*QUIT-ON-FAILURE*" "*REPORT-STREAM*"
         "*ROVE-ERROR-OUTPUT*" "*ROVE-STANDARD-OUTPUT*"
         "*SUPPRESS-ASSERTION-PRINTING*" "ALL-SUITES" "ASSERT-NG" "ASSERT-OK"
         "ASSERTION" "ASSERTION-ARGS" "ASSERTION-DESCRIPTION"
         "ASSERTION-DURATION" "ASSERTION-FORM" "ASSERTION-LABELS"
         "ASSERTION-REASON" "ASSERTION-SOURCE-LOCATION" "ASSERTION-STACKS"
         "ASSERTION-STEPS" "ASSERTION-VALUES" "DEFHOOK" "DEFTEST" "DIAG"
         "DUMP-DETAILS" "EXPANDS" "FAIL" "FAILED" "FAILED-ASSERTION"
         "FAILED-TEST" "FAILED-TESTS" "FAILING" "FIND-SUITE" "FORM-DESCRIPTION"
         "GET-TEST" "INVOKE-REPORTER" "NG" "OK" "OUTPUTS" "PASS" "PASSED"
         "PASSED-ASSERTION" "PASSED-TEST" "PASSED-TESTS" "PASSEDP" "PENDING"
         "PENDING-ASSERTION" "PENDING-TESTS" "PLAN" "QUIT-EARLY" "REMOVE-TEST"
         "REPORTER" "REPORTER-STREAM" "RUN" "RUN*" "RUN-SUITE"
         "RUN-SUITE-TESTS" "RUN-SYSTEM" "RUN-TEST" "RUN-TEST-FUNCTIONS"
         "RUN-TESTS" "SETUP" "SIGNALS" "SKIP" "TEARDOWN" "TEST"
         "TEST-DESCRIPTION" "TEST-NAME" "TESTING" "USE-REPORTER"
         "WITH-LOCAL-ENVS" "WITH-REPORTER"))
    (ok (eq :external (nth-value 1 (find-symbol name :rove))))))
