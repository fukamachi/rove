(defpackage #:rove/tests/junit-outside
  (:use #:cl #:rove)
  (:import-from #:rove/core/stats #:*stats*)
  (:import-from #:rove/tests/system-hooks #:call-with-hook-project)
  (:import-from #:rove/tests/junit-outside-sample
                #:*fail-suite* #:*fail-system* #:*fail-load*))
(in-package #:rove/tests/junit-outside)

(defun run-junit-sample (file &optional (target "rove/tests/junit-outside-sample"))
  (let ((*stats* nil)
        (rove/reporter::*report-invocation* nil)
        (passed nil))
    (values (with-output-to-string (*report-stream*)
              (setf passed (if file
                               (run target :style :none :junit-file file)
                               (run target :style :junit))))
            passed)))

(defun check-junit-sample (file)
  (dolist (fail '(t nil))
    (let ((*fail-suite* fail)
          (*fail-system* fail))
      (multiple-value-bind (output passed) (run-junit-sample file)
        (let ((xml (if file (uiop:read-file-string file) output)))
          (ok (eql fail (not passed)))
          (dolist (header '("<testsuites name=\"rove\"" "<testsuite name=\"rove/tests/junit-outside-sample\""))
            (ok (search (format nil "~A tests=\"~D\" failures=\"~D\""
                                header (if fail 3 1) (if fail 2 0))
                        xml)))
          (when fail
            (dolist (description '("suite setup assertion" "suite teardown assertion"
                                   "system setup assertion" "outside a deftest"))
              (ok (search description xml))))
          (ng (search "passing teardown assertion" xml)))))))

(deftest junit-outside
  (check-junit-sample nil)
  (uiop:with-temporary-file (:pathname file :direction :output)
    (check-junit-sample file)
    (dolist (destination (list nil file))
      (asdf:clear-system "rove/tests/junit-outside-sample")
      (let ((*fail-load* t))
        (multiple-value-bind (output passed) (run-junit-sample destination)
          (let ((xml (if destination (uiop:read-file-string destination) output)))
            (ng passed)
            (ok (search "<testsuites name=\"rove\" tests=\"2\" failures=\"1\"" xml))
            (ok (search "<testsuite name=\"rove\" tests=\"1\" failures=\"1\"" xml))
            (ok (search "<testcase classname=\"rove\" name=\"Assertions outside a deftest\"" xml))
            (ok (search "<failure message=\"load assertion\"" xml))))))))

(deftest repeated-suite-failures
  (let ((name "rove/tests/junit-outside-sample")
        (*fail-suite* t))
    (uiop:with-temporary-file (:pathname file :direction :output)
      (dolist (destination (list nil file))
        (multiple-value-bind (output passed) (run-junit-sample destination (list name name))
          (let ((xml (if destination (uiop:read-file-string destination) output)))
            (ng passed)
            (ok (search "<testsuites name=\"rove\" tests=\"3\" failures=\"1\"" xml))
            (let* ((failure (search "<failure " xml))
                   (start (and failure (position #\> xml :start failure)))
                   (end (and start (search "</failure>" xml :start2 start))))
              (dolist (description '("suite setup assertion" "suite teardown assertion"))
                (let ((first (and end (search description xml :start2 start :end2 end))))
                  (ok (and first
                           (search description xml :start2 (+ first (length description))
                                                   :end2 end))))))))))))

(deftest inferred-system-hook-owners
  (call-with-hook-project
   t
   (lambda (system first second root delegated)
     (declare (ignore second root delegated))
     (asdf:load-system system)
     (dolist (owner (list system first))
       (let ((setup (format nil "Setup for ~A." owner))
             (teardown (format nil "Teardown for ~A." owner)))
         (rove/core/suite/system::register-system-hook
          owner :system-setup (lambda () (ok nil setup)) nil)
         (rove/core/suite/system::register-system-hook
          owner :system-teardown (lambda () (ok nil teardown)) nil)))
     (uiop:with-temporary-file (:pathname file :direction :output)
       (dolist (destination (list nil file))
         (multiple-value-bind (output passed) (run-junit-sample destination system)
           (let ((xml (if destination (uiop:read-file-string destination) output)))
             (ng passed)
             (ok (search "<testsuites name=\"rove\" tests=\"5\" failures=\"2\"" xml))
             (dolist (owner (list system first))
               (let* ((testcase (format nil "<testcase classname=\"~A\" name=\"Assertions outside a deftest (system)\""
                                        owner))
                      (start (search testcase xml)))
                 (ok (and start
                          (let ((end (search "</testcase>" xml :start2 start)))
                            (and (search (format nil "Setup for ~A." owner) xml :start2 start :end2 end)
                                 (search (format nil "Teardown for ~A." owner) xml :start2 start :end2 end))))))))))))
   :subsystem-p t))
