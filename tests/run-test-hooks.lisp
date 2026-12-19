(defpackage #:rove/tests/run-test-hooks
  (:use #:cl #:rove)
  (:export #:imported-test))
(in-package #:rove/tests/run-test-hooks)

(defvar *events* nil)
(defvar *fail-setup* nil)
(define-condition setup-failure (error) ())

(defpackage #:rove/tests/run-test-hooks/a
  (:use #:cl #:rove)
  (:import-from #:rove/tests/run-test-hooks #:imported-test))
(in-package #:rove/tests/run-test-hooks/a)

(setup
  (push :a-setup rove/tests/run-test-hooks::*events*)
  (when rove/tests/run-test-hooks::*fail-setup*
    (error 'rove/tests/run-test-hooks::setup-failure)))
(teardown (push :a-teardown rove/tests/run-test-hooks::*events*))
(defhook :before (push :a-before rove/tests/run-test-hooks::*events*))
(defhook :after (push :a-after rove/tests/run-test-hooks::*events*))
(deftest imported-test
  (push (if (eq *package* (find-package '#:rove/tests/run-test-hooks/a))
            :imported
            :wrong-package)
        rove/tests/run-test-hooks::*events*)
  42)
(deftest second-test (push :second rove/tests/run-test-hooks::*events*))

(defpackage #:rove/tests/run-test-hooks/b
  (:use #:cl #:rove))
(in-package #:rove/tests/run-test-hooks/b)

(setup (push :b-setup rove/tests/run-test-hooks::*events*))
(teardown (push :b-teardown rove/tests/run-test-hooks::*events*))
(defhook :before (push :b-before rove/tests/run-test-hooks::*events*))
(defhook :after (push :b-after rove/tests/run-test-hooks::*events*))
(deftest third-test (push :third rove/tests/run-test-hooks::*events*))

(in-package #:rove/tests/run-test-hooks)

(defun check-events (expected function)
  (let ((*events* nil)
        (*before-test-hooks* (list (lambda () (push :before *events*))))
        (*after-test-hooks* (list (lambda () (push :after *events*)))))
    (funcall function)
    (assert (equal expected (reverse *events*)) (expected *events*)
            "Expected ~S, observed ~S" expected (reverse *events*))))

(defun check-single-test ()
  (let ((expected '(:a-setup :before :a-before :imported :a-after :after :a-teardown)))
    (let ((rove/core/suite/package::*test-filter*
            (lambda (name &optional suite) (declare (ignore suite)) (eq name 'imported-test))))
      (check-events expected (lambda () (run-suite '#:rove/tests/run-test-hooks/a :style :none))))
    (check-events expected
                  (lambda ()
                    (assert (equal '(t 42) (multiple-value-list
                                            (run-test 'imported-test :style :none)))))))
  (let ((rove/core/suite/package::*test-filter* (constantly nil)))
    (check-events nil (lambda () (run-test 'imported-test :style :none))))
  (let ((*fail-setup* t))
    (check-events '(:a-setup :a-teardown)
                  (lambda ()
                    (assert (handler-case (progn (run-test 'imported-test :style :none) nil)
                              (setup-failure () t)))))))

(defun check-multiple-tests ()
  (let* ((first '(:before :a-before :imported :a-after :after))
         (second '(:before :a-before :second :a-after :after))
         (third '(:b-setup :before :b-before :third :b-after :after :b-teardown))
         (a1 (append '(:a-setup) first '(:a-teardown)))
         (a2 (append '(:a-setup) second '(:a-teardown)))
         (second-name 'rove/tests/run-test-hooks/a::second-test)
         (third-name 'rove/tests/run-test-hooks/b::third-test))
    (check-events (append '(:a-setup) first second '(:a-teardown) third)
                  (lambda ()
                    (multiple-value-bind (passed results)
                        (run-tests (list 'imported-test second-name third-name) :style :none)
                      (assert passed)
                      (assert (equal (list 'imported-test second-name third-name)
                                     (mapcar #'rove:test-name (reverse results)))))))
    (check-events (append a1 third a2)
                  (lambda () (run-tests (list 'imported-test third-name second-name) :style :none)))
    (let ((rove/core/suite/package::*test-filter* (lambda (name) (not (eq name third-name)))))
      (check-events (append '(:a-setup) first second '(:a-teardown))
                    (lambda () (run-tests (list 'imported-test third-name second-name) :style :none))))))

(setup
  (check-single-test)
  (check-multiple-tests))

(deftest nested-partial-runs
  (let ((rove/core/stats:*stats* (make-instance 'rove/core/stats:stats))
        (*package* (find-package '#:rove/tests/run-test-hooks/a)))
    (check-events '(:imported :third)
                  (lambda ()
                    (run-test 'imported-test :style :none)
                    (run-tests '(rove/tests/run-test-hooks/b::third-test) :style :none)))))
