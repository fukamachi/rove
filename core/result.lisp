(in-package #:cl-user)
(uiop:define-package #:rove/core/result
  (:use #:cl)
  (:export #:passed
           #:failed
           #:pending

           #:form-description

           #:*print-assertion*
           #:*suppress-assertion-printing*
           #:assertion
           #:assertion-form
           #:assertion-steps
           #:assertion-args
           #:assertion-values
           #:assertion-captures
           #:assertion-reason
           #:assertion-duration
           #:assertion-stacks
           #:assertion-labels
           #:assertion-description
           #:assertion-source-location
           #:assertion-hook-system
           #:assertion-diff
           #:dump-details

           #:test
           #:test-definition
           #:find-test-definition
           #:definition-name
           #:definition-marks
           #:definition-timeout
           #:test-name
           #:test-duration
           #:test-results
           #:test-description
           #:passed-tests
           #:failed-tests
           #:pending-tests
           #:passedp

           #:passed-assertion
           #:failed-assertion
           #:pending-assertion
           #:passed-test
           #:failed-test))
(in-package #:rove/core/result)

(defvar *print-assertion* nil)
(defvar *suppress-assertion-printing* nil)

(defclass passed () ())
(defclass failed () ())
(defclass pending () ())

(defclass assertion ()
  ((form :initarg :form
         :reader assertion-form)
   (steps :initarg :steps
          :initform nil
          :reader assertion-steps)
   (args :initarg :args
         :initform nil
         :reader assertion-args)
   (values :initarg :values
           :initform nil
           :reader assertion-values)
   (captures :initarg :captures
             :initform nil
             :reader assertion-captures
             :writer (setf stored-assertion-captures))
   (reason :initarg :reason
           :initform nil
           :reader assertion-reason)
   (duration :initarg :duration
             :initform nil
             :reader assertion-duration)
   (stacks :initarg :stacks
           :initform nil
           :reader assertion-stacks)
   (labels :initarg :labels
           :initform nil
           :reader assertion-labels)
   (desc :initarg :desc
         :initform nil)
   (negative :initarg :negative
             :initform nil)
   (source-location :initarg :source-location
                    :initform nil
                    :reader assertion-source-location)
   (hook-system :initform nil
                :accessor assertion-hook-system)
   (diff :initarg :diff
         :initform nil
         :reader assertion-diff)))

(defmethod print-object ((assertion assertion) stream)
  (cond
    (*print-assertion*
     (format stream "~{~S~^~%~}" (assertion-steps assertion))
     (if (eq *print-assertion* :captures)
         (loop for (form . value) in (assertion-captures assertion)
               do (format stream "~&    ~A = ~A" form value))
         (loop for form in (assertion-args assertion)
               for value in (assertion-values assertion)
               unless (constantp form)
                 do (format stream "~&    ~A = ~W" form value))))
    (t (call-next-method))))

(defgeneric form-description (function args values &key negative)
  (:method (function args values &key negative)
    (declare (ignore values))
    (format nil "Expect ~W to be ~:[true~;false~]." `(,function ,@args) negative))
  (:method ((function (eql 'cl:typep)) args values &key negative)
    (declare (ignore values))
    (let* ((type (second args))
           (type
             (if (and (consp type)
                      (eq (first type) 'quote))
                 (second type)
                 type)))
      (format nil "Expect ~W~:[~; not~] to be an instance of ~A."
              (first args)
              negative
              type)))
  (:method ((function (eql 'cl:not)) args values &key negative)
    (declare (ignore values))
    (format nil "Expect ~W to be ~:[false~;true~]."
            (first args)
            negative)))

(defgeneric assertion-description (assertion)
  (:documentation "Returns a string to print description of
                   an object of class `assertion'.

                   Useful, when you write your own assertions based
                   on Rove's and want to customize their representation
                   in test results."))

(defmethod assertion-description ((assertion t))
  (with-slots (desc form values negative) assertion
    (or desc
        ;; Default description
        (setf desc
              (if (consp form)
                (form-description (first form) (rest form) values :negative negative)
                  (format nil "Expect ~W to be ~:[true~;false~]." form negative))))))

(defgeneric definition-timeout (definition)
  (:documentation "Return the test definition timeout in seconds."))

(defclass test-definition ()
  ((name :initarg :name :reader definition-name)
   (marks :initarg :marks :reader definition-marks :writer set-definition-marks)
   (timeout :initarg :timeout :reader definition-timeout)))

(defun find-test-definition (name)
  (check-type name symbol)
  (get name 'test-definition))

(defun set-test-definition (definition name)
  (if definition
      (setf (get name 'test-definition) definition)
      (remprop name 'test-definition))
  definition)

(defgeneric test-duration (test)
  (:documentation "Return the test duration in milliseconds."))

(defclass test ()
  ((name :initarg :name
         :reader test-name)
   (description :initarg :description
                :reader test-description)
   ;; :SYSTEM or :SUITE for the groups around the tests, NIL otherwise
   (kind :initarg :kind
         :initform nil
         :reader test-kind)
   (definition :initarg :definition
               :initform nil
               :reader test-definition)
   (plan :initarg :plan
         :initform nil
         :reader test-plan)
   (plan-failure :initform nil
                 :accessor test-plan-failure)
   (duration :initarg :duration
             :initform 0
             :reader test-duration)
   (results :initarg :results
            :initform nil
            :reader test-results)
   (passed :initarg :passed
           :initform nil
           :accessor test-passed-tests)
   (failed :initarg :failed
           :initform nil
           :accessor test-failed-tests)
   (pending :initarg :pending
            :initform nil
            :accessor test-pending-tests)))

(defmethod print-object ((test test) stream)
  (print-unreadable-object (test stream :type t)
    (format stream "~A (PASSED=~D, FAILED=~D)"
            (test-name test)
            (length (test-passed-tests test))
            (length (test-failed-tests test)))))

(defgeneric passedp (object)
  (:method ((object test))
    (= 0 (length (test-failed-tests object)))))

(defgeneric passed-tests (object)
  (:method ((object test))
    (test-passed-tests object)))
(defgeneric failed-tests (object)
  (:method ((object test))
    (test-failed-tests object)))
(defgeneric pending-tests (object)
  (:method ((object test))
    (test-pending-tests object)))

(defclass passed-assertion (assertion passed) ())
(defclass provisional-assertion (passed-assertion) ())
(defclass failed-assertion (assertion failed) ())
(defclass pending-assertion (assertion pending) ())

(defclass passed-test (test passed) ())
(defclass failed-test (test failed) ())

(defmethod passedp ((object failed-test))
  nil)
