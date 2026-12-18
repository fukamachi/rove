(defpackage #:rove/tests/rove-ros-exit-codes
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:write-fixture-definition
                #:write-fixture-source)
  (:import-from #:rove/tests/cli-json #:read-json-output #:field)
  (:import-from #:rove/tests/update-snapshots-in-test-op))
(in-package #:rove/tests/rove-ros-exit-codes)

#+sbcl
(defun roswell-status (main &rest arguments)
  (let ((quit (fdefinition 'uiop:quit))
        (*default-reporter* :none)
        (*standard-output* (make-string-output-stream))
        (*report-stream* (make-synonym-stream '*standard-output*))
        (*error-output* (make-broadcast-stream)))
    (unwind-protect
         (values
          (block invocation
            (setf (fdefinition 'uiop:quit)
                  (lambda (&optional status &rest options)
                    (declare (ignore options))
                    (return-from invocation status)))
            (handler-case (progn (apply main arguments) 0)
              (error (condition) condition)))
          (get-output-stream-string *standard-output*))
      (setf (fdefinition 'uiop:quit) quit))))

#+sbcl
(defun call-with-roswell-fixture (body function &rest test-op)
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package body)
     (apply #'write-fixture-definition definition name test-op)
     (asdf:load-asd definition)
     (funcall function (namestring definition)))))

#+sbcl
(defun check-roswell-fixture (main expected body &rest test-op)
  (apply #'call-with-roswell-fixture
         body
         (lambda (target)
           (let ((status (roswell-status main target)))
             (ok (eql expected status) (format nil "Expected exit ~D, got ~A" expected status))))
         test-op))

#+sbcl
(defun check-target-reporter (main test-op-only)
  (call-with-cli-fixture
   (lambda (name package source definition)
     (let ((reporter (string-upcase name)))
       (write-fixture-source
        source package
        (format nil "(defclass target-reporter (rove/reporter:reporter) ())
(defmethod rove/core/stats:summarize :after ((reporter target-reporter))
  (write-line ~S (rove/reporter:reporter-stream reporter)))
(rove/reporter/registry:add-reporter ~S 'target-reporter)
(deftest check (ok t))" reporter reporter))
       (write-fixture-definition definition name `(rove:run ,name))
       (asdf:load-asd definition)
       (flet ((check (target)
                (multiple-value-bind (status output)
                    (roswell-status main "-r" name target)
                  (ok (eql 0 status))
                  (ok (member reporter (uiop:split-string output :separator '(#\Newline))
                              :test #'string=)))))
         (unwind-protect
              (if test-op-only
                  (call-with-roswell-fixture "" #'check `(asdf:test-system ,name))
                  (check (namestring definition)))
           (remhash reporter rove/reporter/registry::*registry*)))))))

(deftest rove-ros-exit-codes
  #+sbcl
  (let ((main (rove/tests/update-snapshots-in-test-op::load-roswell-main)))
    (testing "Passing, failing, empty and unloadable targets"
      (check-roswell-fixture main 0 "(deftest check (ok t))")
      (check-roswell-fixture main 1 "(deftest check (ok nil))")
      (check-roswell-fixture main 2 "")
      (check-roswell-fixture main 2 "(error \"Fixture load error\")"))
    (testing "A later error or successful run preserves a reported failure"
      (check-roswell-fixture main 1
                             "(deftest check (ok nil))
(defhook always :after (error \"Fixture cleanup error\"))")
      (check-roswell-fixture main 1 "(deftest check (ok nil))"
                             '(uiop:symbol-call :rove :run cl-user::system)
                             '(error "Fixture test-op error"))
      (check-roswell-fixture main 1
                             "(defvar *passes* nil)
(deftest check (ok *passes*))"
                             '(progn
                                (uiop:symbol-call :rove :run cl-user::system)
                                (set (find-symbol "*PASSES*"
                                                  (string-upcase
                                                   (asdf:component-name cl-user::system)))
                                     t)
                                (uiop:symbol-call :rove :run cl-user::system))))
    (testing "Reporter and color options"
      (call-with-roswell-fixture
       "(deftest check (ok (not *enable-colors*)))"
       (lambda (target)
         (let ((*enable-colors* t))
           (multiple-value-bind (status output)
               (roswell-status main "-r" "jsonl" "--disable-colors" target)
             (ok (eql 0 status))
             (ok (find "total" (read-json-output output)
                       :key (lambda (record) (field record "type"))
                       :test #'string=)))))))
    (testing "Reporter registered when loading the target"
      (check-target-reporter main nil))
    (testing "Reporter registered by a system loaded only by test-op"
      (check-target-reporter main t))
    (testing "Invalid arguments"
      (call-with-roswell-fixture
       "(deftest check (ok t))"
       (lambda (target)
         (ok (eql 2 (roswell-status main "--reporter" "unknown" target)))
         (ok (eql 2 (roswell-status main target target)))))
      (call-with-roswell-fixture
       "(deftest check (ok t))"
       (lambda (target)
         (ok (eql 2 (roswell-status main "-r" "unknown" target))))
       '(rove:run cl-user::system :style :none))
      (uiop:with-temporary-file (:pathname file :type "txt")
        (dolist (arguments (list nil
                                 (list (namestring file))
                                 (list (namestring (make-pathname :type "asd" :defaults file)))
                                 (list "-r")))
          (ok (eql 2 (apply #'roswell-status main arguments)))))))
  #-sbcl
  (skip "The Roswell entry point is tested on SBCL."))
