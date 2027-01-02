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
           #:in-expected-failure-p
           #:snapshot-updating-p
           #:reclassify-results
           #:report-resolved-snapshot
           #:stats-passed-tests
           #:stats-failed-tests
           #:stats-pending-tests
           #:context-test-count
           #:record
           #:test-error-assertion
           #:call-with-report-phase
           #:*system-hook-context*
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
(defvar *system-hook-context* nil)

(defstruct thread-run
  (open-p t)
  (open-contexts nil))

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

   (contexts :initform nil)
   (finished-test :initform nil :accessor context-finished-test)
   (failing-finished-p :initform nil :accessor context-failing-finished-p)
   (thread-run :initform (make-thread-run) :accessor stats-thread-run)
   #+sbcl
   (lock :initform (sb-thread:make-mutex :name "Rove results") :reader stats-lock)))

(defvar *thread-reporter* nil)
(defvar *thread-contexts* nil)
(defvar *thread-run* nil)

(defun stats-contexts (stats)
  (if (eq stats *thread-reporter*)
      *thread-contexts*
      (slot-value stats 'contexts)))

(defun (setf stats-contexts) (contexts stats)
  (if (eq stats *thread-reporter*)
      (setf *thread-contexts* contexts)
      (setf (slot-value stats 'contexts) contexts)))

(defmacro with-results-lock ((stats) &body body)
  #+sbcl
  `(sb-thread:with-recursive-lock ((stats-lock ,stats)) ,@body)
  #-sbcl
  (progn stats `(progn ,@body)))

(defun closed-worker-p (stats)
  (and (eq stats *thread-reporter*)
       *thread-run*
       (not (thread-run-open-p *thread-run*))))

(defun close-thread-results (stats)
  (with-results-lock (stats)
    (setf (thread-run-open-p (stats-thread-run stats)) nil
          (thread-run-open-contexts (stats-thread-run stats)) nil)))

(defun finalize-results (stats finish)
  (with-results-lock (stats)
    (dolist (entry (thread-run-open-contexts (stats-thread-run stats)))
      (funcall (cdr entry)))
    (funcall finish)
    (multiple-value-prog1 (values (passedp stats) (stats-results stats))
      (close-thread-results stats))))

#+sbcl
(defun thread-context-function (function)
  (let ((reporter *stats*)
        (contexts (stats-contexts *stats*))
        (run (if (eq *stats* *thread-reporter*)
                 *thread-run*
                 (stats-thread-run *stats*))))
    (lambda (&rest args)
      (let ((*stats* reporter)
            (*thread-reporter* reporter)
            (*thread-contexts* contexts)
            (*thread-run* run))
        (apply function args)))))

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
    (or (first (stats-contexts stats))
        stats)))

(defgeneric stats-context-labels (stats)
  (:documentation "Returns the labels of the current contexts (including nested ones)")
  (:method ((stats stats))
    (cdr
     (reduce (lambda (labels label)
               (cons label labels))
             (stats-contexts stats)
             :key #'stats-name
             :initial-value nil))))

(defun in-expected-failure-p (stats)
  (some #'stats-expect-failure-p (stats-contexts stats)))

(defun snapshot-updating-p (stats)
  (and stats
       (stats-snapshot-run stats)
       (not (in-expected-failure-p stats))))

(defgeneric context-test-count (context)
  (:method ((context stats))
    (+ (length (stats-failed-tests context))
       (length (stats-passed-tests context))
       (length (stats-pending-tests context)))))

(defun new-context (stats test-name kind expect-failure)
  (let* ((expect-failure (or expect-failure
                             (when (and (null kind)
                                        (stats-expect-failure-p (stats-context stats)))
                               :testing)))
         (context (make-instance 'stats :name test-name :kind kind
                                        :expect-failure expect-failure)))
    (push context (stats-contexts stats))
    context))

(defun leave-context (stats)
  (pop (stats-contexts stats)))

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

(defun rebuild-result-counts (context)
  (setf (fill-pointer (stats-passed-tests context)) 0
        (fill-pointer (stats-failed-tests context)) 0
        (fill-pointer (stats-pending-tests context)) 0)
  (dolist (result (reverse (stats-results context)))
    (vector-push-extend result
                        (etypecase result
                          (passed (stats-passed-tests context))
                          (failed (stats-failed-tests context))
                          (pending (stats-pending-tests context))))))

(defun refresh-finished-contexts (stats)
  (loop for context in (append (stats-contexts stats) (list stats))
        for finished = (context-finished-test context)
        do (rebuild-result-counts context)
        while finished
        do (change-class finished
                         (if (passedp context) 'passed-test 'failed-test)
                         :results (reverse (stats-results context))
                         :passed (passed-tests context)
                         :failed (failed-tests context)
                         :pending (pending-tests context))))

(defun mark-unexpected-pass (assertion)
  (change-class assertion 'failed-assertion)
  (setf (slot-value assertion 'rove/core/result::desc)
        (format nil "Expected to fail: ~A" (assertion-description assertion))))

(defclass test-error-assertion (failed-assertion) ())

(defun test-error-result-p (result)
  (or (typep result 'test-error-assertion)
      (and (typep result 'test)
           (some #'test-error-result-p (failed-tests result)))))

(defun record-incomplete-failing (context)
  (with-results-lock (*stats*)
    (unless (or (closed-worker-p *stats*)
                (some #'test-error-result-p (stats-results context)))
      (record *stats*
              (make-instance 'test-error-assertion
                             :form (stats-name context)
                             :labels (stats-context-labels *stats*)
                             :desc "Left failing block before completing its body.")))))

(defun expected-failure-result (context result)
  (cond ((test-error-result-p result) result)
        ((and (typep result 'test)
              (eq (rove/core/result::test-kind result) :failing))
         (expected-failure-result
          context
          (make-instance (if (typep result 'passed) 'passed-assertion 'failed-assertion)
                         :form (test-name result)
                         :desc (test-description result)
                         :labels (stats-context-labels *stats*))))
        ((typep result 'passed-assertion)
         (mark-unexpected-pass result)
         result)
        ((typep result 'failed-assertion)
         (when (eq (stats-expect-failure-p context) :testing)
           (change-class result 'passed-assertion)))
        (t result)))

(defmethod record :around ((stats stats) object)
  (with-results-lock (stats)
    (cond ((closed-worker-p stats)
           (when (typep object 'failed-assertion)
             (format #+sbcl (sb-ext:symbol-global-value '*error-output*)
                     #-sbcl *error-output*
                     "~&WARNING: Assertion after the run ended in ~S.~%"
                     (stats-name (deftest-context-p stats)))))
          ((and (eq stats *thread-reporter*)
                (context-finished-test (deftest-context-p stats))
                (typep object 'passed)
                (or (not (typep object 'test))
                    (null (test-results object))))
           nil)
          ((and (context-failing-finished-p (stats-context stats))
                (eq (stats-expect-failure-p (stats-context stats)) t)
                (typep object 'failed-assertion)
                (not (test-error-result-p object)))
           nil)
          (t
           (let ((context (stats-context stats)))
             (multiple-value-prog1 (call-next-method)
               (when (context-failing-finished-p context)
                 (let ((result (expected-failure-result context object)))
                   (if result
                       (setf (first (stats-results context)) result)
                       (pop (stats-results context))))
                 (rebuild-result-counts context))
               (when (context-finished-test context)
                 (refresh-finished-contexts stats))))))))

(defmethod record :before ((stats stats) (assertion assertion))
  (when (and *system-hook-context*
             (eq (car *system-hook-context*) (stats-context stats)))
    (setf (assertion-hook-system assertion) (cdr *system-hook-context*)))
  (when (and (null (assertion-captures assertion))
             (assertion-args assertion)
             (capture-assertion-p (class-of assertion) (stats-context stats)))
    (setf (rove/core/result::stored-assertion-captures assertion)
          (capture-arguments (mapcar #'cons
                                    (assertion-args assertion)
                                    (assertion-values assertion))))))

(defvar *plan-context-override* nil)

(defun plan (count)
  (check-type count integer)
  (let ((context (stats-context *stats*)))
    (when (eq context (car *plan-context-override*))
      (setf context (cdr *plan-context-override*)))
    (when context
      (setf (stats-plan context) count))
    count))

(defgeneric test-begin (stats description &optional count)
  (:method (stats description &optional count)
    (declare (ignore stats description count))))

(defgeneric test-finish (stats description)
  (:method (stats description)
    (declare (ignore stats description))))

(defmethod test-begin :around ((stats stats) description &optional count)
  (declare (ignore description count))
  (with-results-lock (stats)
    (unless (closed-worker-p stats)
      (call-next-method))))

(defmethod test-finish :around ((stats stats) description)
  (declare (ignore description))
  (with-results-lock (stats)
    (unless (closed-worker-p stats)
      (call-next-method))))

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

(defun register-worker-context (stats context finish)
  (when (eq stats *thread-reporter*)
    (with-results-lock (stats)
      (unless (closed-worker-p stats)
        (let ((contexts (stats-contexts stats))
              (run *thread-run*))
          (push (cons context
                      (lambda ()
                        (let ((*stats* stats)
                              (*thread-reporter* stats)
                              (*thread-contexts* contexts)
                              (*thread-run* run))
                          (funcall finish))))
                (thread-run-open-contexts run)))))))

(defun finish-context (stats name description definition duration)
  (with-results-lock (stats)
    (cond ((closed-worker-p stats)
           (leave-context stats))
          (t
           (when (stats-expect-failure-p (stats-context stats))
             (finish-failing (stats-context stats)))
           (let* ((context (stats-context stats))
                  (test (make-instance (if (passedp context) 'passed-test 'failed-test)
                                       :name name
                                       :description description
                                       :definition definition
                                       :kind (stats-kind context)
                                       :plan (stats-plan context)
                                       :duration duration
                                       :results (reverse (stats-results context))
                                       :passed (passed-tests context)
                                       :failed (failed-tests context)
                                       :pending (pending-tests context))))
             (when (eq stats *thread-reporter*)
               (setf (thread-run-open-contexts *thread-run*)
                     (remove context (thread-run-open-contexts *thread-run*) :key #'car)))
             (setf (context-finished-test context) test)
             (leave-context stats)
             (when (and definition *bail-state* (typep test 'failed-test))
               (incf (bail-state-failures *bail-state*)))
             (when (and definition *deftest-finished-hook*)
               (funcall *deftest-finished-hook* test))
             (record stats test))))))

(defmacro with-context ((context &key name description definition kind expect-failure) &body body)
  (let ((start (gensym "START"))
        (finish (gensym "FINISH")))
    `(let ((,start (get-internal-real-time))
           (,context (new-context *stats* ,name ,kind ,expect-failure)))
       (flet ((,finish ()
                (finish-context *stats* ,name ,description ,definition
                                (calc-duration ,start))))
         (register-worker-context *stats* ,context #',finish)
         (unwind-protect (progn ,@body)
           (,finish))))))

(defun finish-failing (context)
  (with-results-lock (*stats*)
    (unless (or (closed-worker-p *stats*) (context-failing-finished-p context))
      (let ((results (loop for object in (stats-results context)
                           for result = (expected-failure-result context object)
                           when result collect result))
            (*suppress-assertion-printing* t))
        (setf (stats-results context) (remove-if (lambda (result) (typep result 'failed-assertion))
                                                 results))
        (rebuild-result-counts context)
        (dolist (result (reverse results))
          (when (typep result 'failed-assertion)
            (record *stats* result)))
        (setf (stats-results context) results
              (context-failing-finished-p context) t)
        (rebuild-result-counts context)))))

(defun reclassify-test (object changed)
  (when (typep object 'test)
    (let ((results (test-results object))
          (plan (rove/core/result::test-plan object)))
      (dolist (result results)
        (reclassify-test result changed))
      (when (some (lambda (result) (gethash result changed)) results)
        (let ((failed (remove-if-not (lambda (result) (typep result 'failed)) results)))
          (change-class object
                        (if (or failed (and plan (/= plan (length results))))
                            'failed-test
                            'passed-test)
                        :failed failed
                        :passed (remove-if-not (lambda (result) (typep result 'passed)) results)
                        :pending (remove-if-not (lambda (result) (typep result 'pending)) results)))
        (setf (gethash object changed) t)))))

(defun reclassify-results (stats changed)
  (let ((results (stats-results stats)))
    (dolist (result results)
      (reclassify-test result changed))
    (when (some (lambda (result) (gethash result changed)) results)
      (rebuild-result-counts stats))))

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
    (with-results-lock (stats)
      (with-slots (passed failed pending plan contexts) stats
        (setf passed (make-array 0 :adjustable t :fill-pointer 0)
              failed (make-array 0 :adjustable t :fill-pointer 0)
              pending (make-array 0 :adjustable t :fill-pointer 0)
              plan nil
              contexts nil)
        (close-thread-results stats)
        (setf (stats-thread-run stats) (make-thread-run))))))

(defgeneric summarize (stats)
  (:method (stats)
    (declare (ignore stats))))

(defun toplevel-stats-p (stats)
  (null (stats-contexts stats)))

(defun deftest-context-p (stats)
  (and stats (find :deftest (stats-contexts stats) :key #'stats-kind)))

(defun all-failed-assertions (stats)
  (loop for context in (cons stats
                             (stats-contexts stats))
        append (coerce (stats-failed-tests context) 'list)))
