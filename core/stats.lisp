(in-package #:cl-user)
(defpackage #:rove/stats
  (:nicknames #:rove/core/stats)
  (:use #:cl
        #:rove/core/result)
  (:export #:*stats*
           #:stats
           #:stats-plan
           #:stats-context
           #:stats-context-labels
           #:stats-results
           #:stats-snapshot-run
           #:reclassify-results
           #:report-resolved-snapshot
           #:stats-passed-tests
           #:stats-failed-tests
           #:stats-pending-tests
           #:context-test-count
           #:record
           #:call-with-report-phase
           #:plan
           #:test-begin
           #:test-finish
           #:*bail-state*
           #:make-bail-state
           #:stopped-after
           #:deftest-withheld-p
           #:passedp
           #:with-context
           #:suite-begin
           #:suite-finish
           #:system-tests-begin
           #:system-tests-finish
           #:initialize
           #:summarize
           #:toplevel-stats-p
           #:all-failed-assertions))
(in-package #:rove/core/stats)

(defvar *stats* nil)

(defclass stats ()
  ((passed :initform (make-array 0 :adjustable t :fill-pointer 0)
           :accessor stats-passed-tests)
   (failed :initform (make-array 0 :adjustable t :fill-pointer 0)
           :accessor stats-failed-tests)
   (pending :initform (make-array 0 :adjustable t :fill-pointer 0)
            :accessor stats-pending-tests)
   (results :initform '()
            :accessor stats-results)
   (snapshot-run :initform nil
                 :accessor stats-snapshot-run)
   (deferred-failing :initform nil
                     :accessor stats-deferred-failing-p)
   (expect-failure :initarg :expect-failure
                   :initform nil
                   :reader stats-expect-failure-p)
   (plan :initarg :plan
         :initform nil
         :accessor stats-plan)

   (name :initarg :name
         :initform nil
         :accessor stats-name)

   (kind :initarg :kind
         :initform nil
         :reader stats-kind)

   ;; TODO: lock
   (contexts :initform nil)))

(defmethod print-object ((stats stats) stream)
  (print-unreadable-object (stats stream :type t)
    (format stream "PASSED=~D, FAILED=~D"
            (length (stats-passed-tests stats))
            (length (stats-failed-tests stats)))))

(defmethod passed-tests ((object stats))
  (coerce (stats-passed-tests object) 'list))

(defmethod failed-tests ((object stats))
  (coerce (stats-failed-tests object) 'list))

(defmethod pending-tests ((object stats))
  (coerce (stats-pending-tests object) 'list))

(defgeneric stats-context (stats)
  (:documentation "Returns the current stats to record.")
  (:method ((stats stats))
    (or (first (slot-value stats 'contexts))
        stats)))

(defgeneric stats-context-labels (stats)
  (:documentation "Returns the labels of the current contexts (including nested ones)")
  (:method ((stats stats))
    (cdr
     (reduce (lambda (labels label)
               (cons label labels))
             (slot-value stats 'contexts)
             :key #'stats-name
             :initial-value nil))))

(defgeneric context-test-count (context)
  (:method ((context stats))
    (+ (length (stats-failed-tests context))
       (length (stats-passed-tests context))
       (length (stats-pending-tests context)))))

(defun new-context (stats test-name kind expect-failure)
  (let ((context (make-instance 'stats :name test-name :kind kind
                                        :expect-failure expect-failure)))
    (push context (slot-value stats 'contexts))
    context))

(defun leave-context (stats)
  (pop (slot-value stats 'contexts)))

(defun capture-value (value)
  (handler-case
      (let ((*package* (find-package :cl-user))
            (*print-circle* t)
            (*print-pretty* t)
            (*print-length* nil)
            (*print-level* nil)
            (*print-lines* nil))
        (format nil "~W" value))
    (error () "<could not be printed>")))

(defun capture-arguments (arguments)
  (loop for (form . value) in arguments
        unless (constantp form)
          collect (cons form (capture-value value))))

(defun capture-assertion-p (class context)
  (or (subtypep class 'failed-assertion)
      (and (stats-expect-failure-p context)
           (subtypep class 'passed-assertion))))

(defgeneric call-with-report-phase (stats phase target file function)
  (:method (stats phase target file function)
    (declare (ignore stats phase target file))
    (funcall function)))

(defgeneric record (stats object)
  (:method ((stats stats) (object passed))
    (vector-push-extend object (stats-passed-tests (stats-context stats)))
    (push object (stats-results (stats-context stats))))
  (:method ((stats stats) (object failed))
    (vector-push-extend object (stats-failed-tests (stats-context stats)))
    (push object (stats-results (stats-context stats))))
  (:method ((stats stats) (object pending))
    (vector-push-extend object (stats-pending-tests (stats-context stats)))
    (push object (stats-results (stats-context stats))))
  (:method ((stats null) object)
    (declare (ignore object))))

(defmethod record :before ((stats stats) (assertion assertion))
  (when (and (null (assertion-captures assertion))
             (assertion-args assertion)
             (capture-assertion-p (class-of assertion) (stats-context stats)))
    (setf (rove/core/result::stored-assertion-captures assertion)
          (capture-arguments (mapcar #'cons
                                    (assertion-args assertion)
                                    (assertion-values assertion))))))

(defun plan (count)
  (check-type count integer)
  (setf (stats-plan (stats-context *stats*)) count))

(defgeneric test-begin (stats description &optional count)
  (:method (stats description &optional count)
    (declare (ignore stats description count))))

(defgeneric test-finish (stats description)
  (:method (stats description)
    (declare (ignore stats description))))

(defmethod passedp ((stats stats))
  (and (= 0 (length (stats-failed-tests stats)))
       (or (null (stats-plan stats))
           (= (stats-plan stats)
              (+ (length (stats-failed-tests stats))
                 (length (stats-passed-tests stats))
                 (length (stats-pending-tests stats)))))))

(defun calc-duration (start)
  (truncate (- (get-internal-real-time) start)
            (/ internal-time-units-per-second 1000)))

(defvar *deftest-finished-hook* nil)

(defstruct (bail-state (:constructor make-bail-state (limit)))
  (limit 1 :type (integer 1))
  (failures 0 :type (integer 0))
  (withheld-p nil :type boolean))

(defvar *bail-state* nil)

(defun stopped-after ()
  (when (and *bail-state* (bail-state-withheld-p *bail-state*))
    (bail-state-limit *bail-state*)))

(defun deftest-withheld-p ()
  (when (and *bail-state*
             (<= (bail-state-limit *bail-state*) (bail-state-failures *bail-state*)))
    (setf (bail-state-withheld-p *bail-state*) t)))

(defun finish-context (stats name description definition duration)
  (let* ((context (stats-context stats))
         (test (make-instance (if (passedp context) 'passed-test 'failed-test)
                              :name name
                              :description description
                              :definition definition
                              :kind (stats-kind context)
                              :plan (stats-plan context)
                              :deferred-failing (stats-deferred-failing-p context)
                              :duration duration
                              :results (reverse (stats-results context))
                              :passed (passed-tests context)
                              :failed (failed-tests context)
                              :pending (pending-tests context))))
    (leave-context stats)
    (when (and definition *bail-state* (typep test 'failed-test))
      (incf (bail-state-failures *bail-state*)))
    (when (and definition *deftest-finished-hook*)
      (funcall *deftest-finished-hook* test))
    (record stats test)))

(defmacro with-context ((context &key name description definition kind expect-failure) &body body)
  (let ((start (gensym "START")))
    `(let ((,start (get-internal-real-time))
           (,context (new-context *stats* ,name ,kind ,expect-failure)))
       (declare (ignorable ,context))
       (unwind-protect (progn ,@body)
         (finish-context *stats* ,name ,description ,definition
                         (calc-duration ,start))))))

(defun finish-failing (context)
  (when (some (lambda (result) (typep result 'rove/core/result::provisional-assertion))
              (stats-results context))
    (setf (stats-deferred-failing-p context) t)
    (return-from finish-failing nil))
  (let ((unexpected-passes (passed-tests context))
        (results (remove-if (lambda (result) (typep result 'failed))
                            (stats-results context)))
        (*suppress-assertion-printing* t))
    (setf (stats-passed-tests context) (make-array 0 :adjustable t :fill-pointer 0)
          (stats-failed-tests context) (make-array 0 :adjustable t :fill-pointer 0)
          (stats-results context) (remove-if-not (lambda (result) (typep result 'pending))
                                                 results))
    (dolist (assertion unexpected-passes)
      (change-class assertion 'failed-assertion)
      (setf (slot-value assertion 'rove/core/result::desc)
            (format nil "Expected to fail: ~A" (assertion-description assertion)))
      (record *stats* assertion))
    (setf (stats-results context) results)
    nil))

(defun resolve-failing-results (results)
  (loop for result in results
        unless (typep result 'failed)
          collect (if (typep result 'passed-assertion)
                      (let ((description (assertion-description result)))
                        (change-class result 'failed-assertion
                                      :desc (format nil "Expected to fail: ~A" description)))
                      result)))

(defun reclassify-test (object changed)
  (when (typep object 'test)
    (let ((results (test-results object))
          (deferred (rove/core/result::test-deferred-failing-p object))
          (plan (rove/core/result::test-plan object)))
      (dolist (result results)
        (reclassify-test result changed))
      (when (or deferred (some (lambda (result) (gethash result changed)) results))
        (when deferred
          (setf results (resolve-failing-results results)))
        (let ((failed (remove-if-not (lambda (result) (typep result 'failed)) results)))
          (change-class object
                        (if (or failed (and plan (/= plan (length results))))
                            'failed-test
                            'passed-test)
                        :results results
                        :failed failed
                        :passed (remove-if-not (lambda (result) (typep result 'passed)) results)
                        :pending (remove-if-not (lambda (result) (typep result 'pending)) results)
                        :deferred-failing nil))
        (setf (gethash object changed) t)))))

(defun reclassify-results (stats changed)
  (let ((results (stats-results stats)))
    (dolist (result results)
      (reclassify-test result changed))
    (when (some (lambda (result) (gethash result changed)) results)
      (setf (fill-pointer (stats-passed-tests stats)) 0
            (fill-pointer (stats-failed-tests stats)) 0
            (fill-pointer (stats-pending-tests stats)) 0)
      (dolist (result (reverse results))
        (vector-push-extend result
                            (etypecase result
                              (passed (stats-passed-tests stats))
                              (failed (stats-failed-tests stats))
                              (pending (stats-pending-tests stats))))))))

(defgeneric report-resolved-snapshot (stats assertion)
  (:method (stats assertion)
    (declare (ignore stats assertion))))

(defgeneric suite-begin (stats suite-name)
  (:method (stats suite-name)
    (declare (ignore stats suite-name))))

(defgeneric suite-finish (stats suite-name)
  (:method (stats suite-name)
    (declare (ignore stats suite-name))))

(defgeneric system-tests-begin (stats system)
  (:method (stats system)
    (declare (ignore stats system))))

(defgeneric system-tests-finish (stats system)
  (:method (stats system)
    (declare (ignore stats system))))

(defgeneric initialize (stats)
  (:method (stats)
    (declare (ignore stats)))
  (:method :before (stats)
    (with-slots (passed failed pending plan contexts) stats
      (setf passed (make-array 0 :adjustable t :fill-pointer 0)
            failed (make-array 0 :adjustable t :fill-pointer 0)
            pending (make-array 0 :adjustable t :fill-pointer 0)
            plan nil
            contexts nil))))

(defgeneric summarize (stats)
  (:method (stats)
    (declare (ignore stats))))

(defun toplevel-stats-p (stats)
  (null (slot-value stats 'contexts)))

(defun deftest-context-p (stats)
  (and stats (find :deftest (slot-value stats 'contexts) :key #'stats-kind)))

(defun all-failed-assertions (stats)
  (loop for context in (cons stats
                             (slot-value stats 'contexts))
        append (coerce (stats-failed-tests context) 'list)))
