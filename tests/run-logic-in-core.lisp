(defpackage #:rove/tests/run-logic-in-core
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:write-fixture-definition
                #:write-fixture-source))
(in-package #:rove/tests/run-logic-in-core)

(defvar *events* nil)

(deftest run-keywords
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source
      source package
      "(setup (push :setup rove/tests/run-logic-in-core::*events*))
       (deftest (other :marks :fast) (ok nil))
       (deftest (selected :marks :fast)
         (push :selected rove/tests/run-logic-in-core::*events*)
         (ok t))")
     (uiop:with-temporary-file (:pathname path)
       (let ((*events* nil))
         (with-open-file (stream path :direction :output :if-exists :supersede)
           (format stream "~A::selected~%" name))
         (write-fixture-definition definition name
                                   `(rove:run ,name :rerun ,(namestring path)))
         (asdf:load-asd definition)
         (multiple-value-bind (passed results info)
             (apply #'run* name (list :style :none :rerun path :list t))
           (declare (ignore results))
           (ok passed)
           (ok (equal (list :tests (list (find-symbol "SELECTED" package))) info))
           (ok (null *events*)))
         (multiple-value-bind (status output errors)
             (capture-cli (namestring definition) "--list" "--marks" ":fast")
           (ok (= 0 status))
           (ok (equal (format nil "~A::selected~%" name) output))
           (ok (equal "" errors))
           (ok (null *events*)))
         (multiple-value-bind (passed results info)
             (apply #'run name (list :style :none :rerun path :failed-file path :durations 1))
           (declare (ignore results))
           (ok passed)
           (ok (equal '(:selected :setup) *events*))
           (ok (null (uiop:read-file-lines path)))
           (ok (equal (list (find-symbol "SELECTED" package))
                      (mapcar #'car (getf info :durations)))))
         (setf *events* nil)
         (let ((values (multiple-value-list (run name :style :none :rerun path))))
           (ok (first values))
           (ok (= 2 (length values))))
         (ok (null *events*)))))))

(defun rerun-all-line ()
  (format nil "~Cfailure outside a deftest or incomplete run" #\Tab))

(deftest failed-file-after-teardown-error
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package
                           "(deftest fails (ok nil))
                            (teardown (error \"Teardown failed.\"))")
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (uiop:with-temporary-file (:pathname path)
       (ok (signals (run name :style :none :failed-file path) 'simple-error))
       (ok (equal (list (rerun-all-line) (format nil "~A::fails" name))
                  (uiop:read-file-lines path)))))))

(deftest failed-file-with-no-selected-tests
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package "(deftest excluded (ok nil))")
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (uiop:with-temporary-file (:pathname path)
       (let* ((listed (nth-value 2 (run name :style :none :list t :shard 0 :shards 2)))
              (empty-shard (if (getf listed :tests) 1 0)))
         (dolist (options (list '(:marks :absent) (list :shard empty-shard :shards 2)))
           (ok (apply #'run name :style :none :failed-file path options))
           (ok (equal (list (rerun-all-line)) (uiop:read-file-lines path)))))
       (with-open-file (stream path :direction :output :if-exists :supersede)
         (format stream "~A::excluded~%" name))
       (ok (run name :style :none :rerun path :marks :absent :failed-file path))
       (ok (equal (list (rerun-all-line)) (uiop:read-file-lines path)))))))

(deftest failed-file-with-empty-system
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package "")
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (uiop:with-temporary-file (:pathname path)
       (handler-bind ((rove/core/suite::no-tests-found #'muffle-warning))
         (ok (run name :style :none :failed-file path)))
       (ok (equal (list (rerun-all-line)) (uiop:read-file-lines path)))))))
