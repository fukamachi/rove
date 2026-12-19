(defpackage #:rove/tests/cheaper-ok
  (:use #:cl)
  (:import-from #:rove)
  (:import-from #:rove/tests/snapshot
                #:call-with-fixture
                #:run-fixture))
(in-package #:rove/tests/cheaper-ok)

(defparameter *report-fixture*
  "(defvar *calls* nil)
(defun fail-argument () (error \"second argument\"))
(deftest report
  (setf *calls* nil)
  (let ((x 1) (y 2) (n 0))
    (flet ((f (&optional (value \"actual\"))
             (push (list :f value) *calls*) value)
           (g (value) (push (list :g value) *calls*) value))
      (ok (= (f x) (g y)))
      (ok (= (f x) (fail-argument) (g y)))
      (ng (= x x))
      (ok (signals (f) 'type-error))
      (ok (outputs (f) \"a\"))
      (ok (= (incf n) (incf n) 99))
      (ok (progn (incf n) nil) (format nil \"increments: ~D\" n))
      (ok (and (f x) nil))
      (ok (equal (f) \"wrong\"))
      (ok (= 1 1))
      (ok t \"desc\")
      (dotimes (i 2)
        (ok t (format nil \"before-~D\" i))
        (format t \"MARK-~D~%\" i)
        (ok nil (format nil \"after-~D\" i)))))
  (format t \"CALLS ~S~%\" (reverse *calls*)))")

(rove:deftest compiled-report-and-print-order
  (call-with-fixture
   *report-fixture*
   (lambda (file package system fasl)
     (declare (ignore file fasl))
     (asdf:load-system system)
     (multiple-value-bind (passed output) (run-fixture system)
       (rove:ng passed)
       (rove:ok (equal (symbol-value (find-symbol "*CALLS*" package))
                       '((:f "actual") (:f 1) (:f "actual") (:f "actual")
                         (:f 1) (:g 2) (:f 1))))
       (rove:ok (search "increments: 3" output))
       (let ((position 0))
         (dolist (marker '("✓ before-0" "MARK-0" "after-0"
                           "✓ before-1" "MARK-1" "after-1"))
           (let ((found (search marker output :start2 position)))
             (rove:ok found)
             (when found
               (setf position (+ found (length marker)))))))))))

(defparameter *debug-fixture*
  "(define-condition fixture-error (error) ())
(defvar *fixture-error* (make-condition 'fixture-error))
(deftest propagate-error
  (ok t)
  (ok (error *fixture-error*)))")

(rove:deftest debug-propagates-original-condition
  (call-with-fixture
   *debug-fixture*
   (lambda (file package system fasl)
     (declare (ignore file fasl))
     (asdf:load-system system)
     (let* ((rove:*debug-on-error* t)
            (test (find-symbol "PROPAGATE-ERROR" package))
            (expected (symbol-value (find-symbol "*FIXTURE-ERROR*" package)))
            (caught (handler-case
                        (let ((*standard-output* (make-broadcast-stream)))
                          (rove:run-test test))
                      (error (condition) condition))))
       (rove:ok (eq expected caught))))))

(rove:deftest assertion-expansion-shares-error-handler
  (labels ((contains-handler-p (form)
             (and (consp form)
                  (or (eq (first form) 'handler-bind)
                      (some #'contains-handler-p form)))))
    (rove:ng (contains-handler-p (macroexpand '(rove:ok (= (+ 1 1) 2)))))))
