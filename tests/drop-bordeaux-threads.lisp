(defpackage #:rove/tests/drop-bordeaux-threads
  (:use #:cl #:rove)
  (:import-from #:rove/tests/drop-dissect #:fresh-sbcl)
  (:import-from #:rove/tests/quiet-reporter #:call-with-fixture)
  (:import-from #:rove/tests/cli-json #:read-json-output #:record-types #:field))
(in-package #:rove/tests/drop-bordeaux-threads)

#+sbcl
(deftest rove-loads-without-bordeaux-threads
  (multiple-value-bind (output errors status)
      (fresh-sbcl :after-load (list "(princ (asdf:component-loaded-p \"bordeaux-threads\"))"))
    (unless (zerop status) (format *error-output* "~A~%~A~%" output errors))
    (ok (zerop status))
    (ok (string= "NIL" output) output)))

#+sbcl
(defun load-fixture-definition (system)
  (format nil "(asdf:load-asd ~S)" (asdf:system-source-file system)))

#+sbcl
(deftest timeout-stops-only-the-current-test
  (call-with-fixture
   "(defvar *sleep-completed* nil)
    (deftest (slow :timeout 0.1f0)
      (sleep 10)
      (setf *sleep-completed* t))
    (deftest after-timeout
      (ok t \"after-timeout marker\"))"
   (lambda (system)
     (multiple-value-bind (output errors status)
         (fresh-sbcl :after-load
                     (list (load-fixture-definition system)
                           (format nil "(let ((passed (rove:run ~S :style :spec)))
                                          (assert (null (symbol-value
                                                         (find-symbol \"*SLEEP-COMPLETED*\" ~S)))
                                                  () \"Timed test ran past sleep\")
                                          (assert (null passed)))"
                                   system (string-upcase system))))
       (unless (zerop status) (format *error-output* "~A~%~A~%" output errors))
       (ok (zerop status))
       (ok (search "Test exceeded timeout" output))
       (ok (search "after-timeout marker" output))))
   :preload nil))

#+sbcl
(defun worker-test-source ()
  (with-output-to-string (stream)
    (write-line "(defvar *worker-value* nil) (defvar *expected-worker-value* nil)" stream)
    (dolist (api '("BT" "BT2"))
      (format stream "
(deftest ~A-worker
  (~A:join-thread
   (~A:make-thread
    (lambda ()
      (write-line \"~A worker stdout\")
      (~A:join-thread
       (~A:make-thread
        (lambda ()
          (write-line \"~A nested stdout\")
          (ok (eql *worker-value* *expected-worker-value*) \"~A preserves user bindings\"))))
      (ok nil \"~A worker failure\")))))~%"
              api api api api api api api api api))))

#+sbcl
(defun worker-run-form (system &optional style)
  (format nil "(assert (null (rove:run ~S~@[ :style ~S~])))"
          (intern (string-upcase system) :keyword) style))

#+sbcl
(deftest worker-failures-reach-the-current-run
  (call-with-fixture
   (worker-test-source)
   (lambda (system)
     (multiple-value-bind (output errors status)
         (fresh-sbcl :after-load
                     (list (load-fixture-definition system)
                           "(setf rove:*default-reporter* :spec)"
                           (worker-run-form system)))
       (unless (zerop status) (format *error-output* "~A~%~A~%" output errors))
       (ok (zerop status))
       (ok (search "2 tests failed." output))
       (dolist (api '("BT" "BT2"))
         (ok (search (format nil "~A worker failure" api) output)))))
   :preload nil :depends-on '("rove" "bordeaux-threads")))

#+sbcl
(deftest jsonl-captures-workers-when-bordeaux-threads-loads-during-the-run
  (call-with-fixture
   (worker-test-source)
   (lambda (system)
     (multiple-value-bind (output errors status)
         (fresh-sbcl
          :after-load
          (list
           (load-fixture-definition system)
           (worker-run-form system :jsonl)
           (format nil "(let* ((value (find-symbol \"*WORKER-VALUE*\" ~S))
                               (expected (find-symbol \"*EXPECTED-WORKER-VALUE*\" ~S))
                               (bt-bindings (acons value :user bt:*default-special-bindings*))
                               (bt2-bindings (acons value :user bt2:*default-special-bindings*))
                               (bt:*default-special-bindings* bt-bindings)
                               (bt2:*default-special-bindings* bt2-bindings))
                          (setf (symbol-value expected) :user)
                          ~A
                          (assert (eq bt:*default-special-bindings* bt-bindings))
                          (assert (eq bt2:*default-special-bindings* bt2-bindings)))"
                   (string-upcase system) (string-upcase system)
                   (worker-run-form system :jsonl))))
       (unless (zerop status) (format *error-output* "~A~%~A~%" output errors))
       (ok (zerop status))
       (let* ((lines (rove/tests/quiet-reporter::output-lines output))
              (batches (loop for start from 0 below (length lines) by 3
                             collect (subseq lines start (min (+ start 3) (length lines))))))
         (ok (= 2 (length batches)))
         (dolist (batch batches)
           (multiple-value-bind (records log)
               (read-json-output (format nil "~{~A~%~}" batch))
             (ok (equal '("fail" "fail" "total") (record-types records)))
             (ok (eq :false (field (car (last records)) "ok")))
             (dolist (marker '("BT worker stdout" "BT2 worker stdout"
                               "BT nested stdout" "BT2 nested stdout"))
               (ok (and log (search marker log)))))))))
   :preload nil :depends-on '("rove" "bordeaux-threads")))
