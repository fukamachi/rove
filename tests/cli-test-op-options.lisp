(defpackage #:rove/tests/cli-test-op-options
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry #:call-with-cli-fixture #:write-fixture-source)
  (:import-from #:rove/tests/cli-target #:invoke-cli))
(in-package #:rove/tests/cli-test-op-options)

(defvar *events* nil)

(defun record-event (event)
  (push (list event (uiop:getenv "ROVE_TEST_OP_A") (uiop:getenv "ROVE_TEST_OP_B")) *events*))

(defun call-with-options-project (function)
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore package source))
     (let ((systems (loop for suffix in '("a" "b" "plain" "direct" "empty")
                          collect (format nil "~A/~A" name suffix))))
       (unwind-protect
            (progn
              (with-open-file (stream definition :direction :output)
                (format stream "(asdf:defsystem ~S)~%" name)
                (loop for system in systems
                      for suffix in '("a" "b" "plain" "direct" "empty")
                      for tests = (concatenate 'string system "/tests")
                      do (unless (string= suffix "direct")
                           (format stream "(asdf:defsystem ~S :perform (asdf:test-op (o c) (rove:run ~S~A)))~%"
                                   system tests
                                   (cond ((string= suffix "a") " :marks :fast :env '((\"ROVE_TEST_OP_A\" . \"a\"))")
                                         ((string= suffix "b") " :marks :slow :env '((\"ROVE_TEST_OP_B\" . \"b\"))")
                                         ((string= suffix "empty") " :marks :missing")
                                         (t ""))))
                         (format stream "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file ~S)))~%"
                                 tests (format nil "~A-~A" name suffix)))
                (format stream "(asdf:defsystem ~S :perform (asdf:test-op (o c) (rove:run ~S :marks :fast :env '((\"ROVE_TEST_OP_A\" . \"a\"))) (rove:run ~S :env '((\"ROVE_TEST_OP_A\" . \"second\")))))~%"
                        (concatenate 'string name "/repeat")
                        (concatenate 'string (first systems) "/tests")
                        (concatenate 'string (first systems) "/tests")))
              (loop for system in systems
                    for suffix in '("a" "b" "plain" "direct" "empty")
                    for file = (make-pathname :name (format nil "~A-~A" name suffix)
                                              :type "lisp" :defaults definition)
                    do (write-fixture-source
                        file (string-upcase (concatenate 'string system "/tests"))
                        (format nil "~{(~A (rove/tests/cli-test-op-options::record-event ~S))~%~}~
                                     (deftest (fast :marks :fast) (rove/tests/cli-test-op-options::record-event :fast) (ok t))~
                                     (deftest (slow :marks :slow) (rove/tests/cli-test-op-options::record-event :slow) (ok t))"
                                '("setup" :setup "defhook :before" :before "defhook :after" :after "teardown" :teardown))))
              (asdf:load-asd definition)
              (apply function systems))
         (asdf:clear-system (concatenate 'string name "/repeat"))
         (loop for system in systems
               for suffix in '("a" "b" "plain" "direct" "empty")
               for tests = (concatenate 'string system "/tests")
               do (asdf:clear-system system)
                  (asdf:clear-system tests)
                  (when (find-package (string-upcase tests))
                    (delete-package (string-upcase tests)))
                  (delete-file (make-pathname :name (format nil "~A-~A" name suffix)
                                              :type "lisp" :defaults definition))))))))

(defun invoke-options-cli (&rest args)
  (rove/core/suite/file::call-with-fresh-asdf-cache
   (lambda () (apply #'invoke-cli args))))

(defun run-events (&rest args)
  (let ((*events* nil))
    (multiple-value-bind (status output errors) (apply #'invoke-options-cli args)
      (ok (= 0 status) errors)
      (values (reverse *events*) output))))

(deftest test-op-options
  (call-with-options-project
   (lambda (a b plain direct empty)
     (let ((direct (concatenate 'string direct "/tests"))
           (slow (concatenate 'string a "/tests::slow"))
           (repeat (concatenate 'string (subseq a 0 (position #\/ a)) "/repeat")))
       (let ((before-a (uiop:getenv "ROVE_TEST_OP_A"))
             (before-b (uiop:getenv "ROVE_TEST_OP_B")))
         (run-events a b)
         (ok (equal #+(and sbcl unix) before-a
                    #-(and sbcl unix) (or before-a "")
                    (uiop:getenv "ROVE_TEST_OP_A")))
         (ok (equal #+(and sbcl unix) before-b
                    #-(and sbcl unix) (or before-b "")
                    (uiop:getenv "ROVE_TEST_OP_B"))))
       (with-local-envs '(("ROVE_TEST_OP_A" . "before") ("ROVE_TEST_OP_B" . ""))
         (let ((a-events (run-events a))
               (b-events (run-events b))
               (plain-events (run-events plain))
               (direct-events (run-events direct)))
           (ok (equal a-events (mapcar (lambda (event) (list event "a" ""))
                                       '(:setup :before :fast :after :teardown))))
           (ok (equal b-events (mapcar (lambda (event) (list event "before" "b"))
                                       '(:setup :before :slow :after :teardown))))
           (ok (equal (append a-events b-events) (run-events a b)))
           (ok (equal (append a-events b-events) (run-events b a)))
           (ok (equal (append a-events
                              (mapcar (lambda (event) (list event "second" ""))
                                      '(:setup :before :slow :after :teardown)))
                      (run-events repeat a)))
           (ok (equal (append a-events b-events direct-events plain-events)
                      (run-events a b plain direct)))
           (ok (equal (append a-events (run-events slow)) (run-events a a slow)))
           (ok (equal (run-events a "--marks" ":fast")
                      (run-events a b "--marks" ":fast")))
           (multiple-value-bind (events output) (run-events a b "--list")
             (ok (null events))
             (ok (equal (format nil "~A/tests::fast~%~A/tests::slow~%" a b) output)))
           (let ((*events* nil))
             (multiple-value-bind (status output errors) (invoke-options-cli a empty)
               (declare (ignore output))
               (ok (= 2 status))
               (ok (search empty errors))
               (ok (null *events*))))
           (let ((*default-env* '(("ROVE_TEST_OP_B" . "default"))))
             (ok (equal (append (run-events a) (run-events direct))
                        (run-events a direct))))
           (ok (equal "before" (uiop:getenv "ROVE_TEST_OP_A")))
           (ok (equal "" (uiop:getenv "ROVE_TEST_OP_B")))))))))
