(in-package #:cl-user)
(defpackage #:rove/reporter
  (:use #:cl)
  (:import-from #:rove/core/stats
                #:stats
                #:*stats*
                #:stats-results)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/reporter/registry
                #:get-reporter)
  (:import-from #:rove/core/result
                #:passed
                #:failed
                #:pending
                #:test
                #:test-definition
                #:test-kind
                #:passed-tests
                #:failed-tests
                #:pending-tests)
  #-sbcl
  (:import-from #:bordeaux-threads)
  (:export #:reporter
           #:reporter-stream
           #:*report-stream*
           #:diag
           #:with-reporter
           #:invoke-reporter
           #:use-reporter))
(in-package #:rove/reporter)

(defvar *report-stream* (make-synonym-stream '*standard-output*))
(defvar *single-test-summarize-preference* t)

(defclass reporter (stats)
  ((stream :initarg :stream
           :accessor reporter-stream)
   (load-plan-package :initform nil :accessor reporter-load-plan-package)
   (suite-selections :initform (make-hash-table :test 'eq) :reader reporter-suite-selections)))

(defclass report-invocation ()
  ((load-stats :initarg :load-stats :reader invocation-load-stats)
   (run-style :initarg :run-style :initform nil :reader invocation-run-style)
   (load-result-entries :initform (make-hash-table :test 'eq)
                        :reader invocation-load-result-entries)
   (run-results :initform nil :accessor invocation-run-results)
   (run-context-test-count :initform 0 :accessor invocation-run-context-test-count)
   (plan-mismatch :initform nil :accessor invocation-plan-mismatch-p)
   (summary-failures :initform nil :accessor invocation-summary-failures)))

(defvar *report-invocation* nil)
(defvar *check-run-plans* t)
(defvar *load-plan-files* nil)

(defmethod (setf rove/core/stats:stats-plan) :around (count (reporter reporter))
  (if (and *load-plan-files*
           *report-invocation*
           (eq reporter (invocation-load-stats *report-invocation*))
           (not (member (or *load-pathname* *compile-file-pathname*)
                        *load-plan-files* :test #'equal)))
      count
      (progn
        (setf (reporter-load-plan-package reporter)
              (when (or *load-pathname* *compile-file-pathname*) *package*))
        (call-next-method))))

(defun enclosing-run-invocation ()
  (and *report-invocation*
       (not (rove/core/stats::deftest-context-p *stats*))
       *report-invocation*))

(defmethod rove/core/suite::call-with-system-load-output :around ((reporter reporter) function)
  (declare (ignore function))
  (let ((invocation (enclosing-run-invocation))
        (previous-results (stats-results reporter)))
    (multiple-value-prog1 (call-next-method)
      (when invocation
        (let ((load-entries (invocation-load-result-entries invocation)))
          (loop for entry on (stats-results reporter)
                until (eq entry previous-results)
                do (setf (gethash entry load-entries) t)))))))

(defun group-result-p (object)
  (and (typep object 'test)
       (member (test-kind object) '(:system :suite))))

(defun inner-results (test)
  (append (passed-tests test)
          (failed-tests test)
          (pending-tests test)))

(defun plan-failure-p (result)
  (and (typep result 'test)
       (eq (test-kind result) :plan-mismatch)))

(defclass plan-mismatch-test (rove/core/result:failed-test)
  ((planned :initarg :planned :reader plan-mismatch-planned)
   (actual :initarg :actual :reader plan-mismatch-actual)))

(defun make-plan-failure (plan actual &optional name)
  (let ((label (if name (format nil "Plan mismatch (~A)" name) "Plan mismatch"))
        (assertion (make-instance 'rove/core/result:failed-assertion
                                  :form nil
                                  :desc (format nil "Planned ~D tests, ran ~D." plan actual))))
    (make-instance 'plan-mismatch-test
                   :planned plan
                   :actual actual
                   :name label
                   :description (when name label)
                   :kind :plan-mismatch
                   :results (list assertion)
                   :failed (list assertion))))

(defun group-plan-failure (group)
  (let ((plan (rove/core/result::test-plan group))
        (actual (length (rove/core/result:test-results group))))
    (when (and plan (/= plan actual))
      (or (rove/core/result::test-plan-failure group)
          (setf (rove/core/result::test-plan-failure group)
                (make-plan-failure plan actual (rove/core/result:test-name group)))))))

(defun open-groups (results)
  (loop for object in results
        if (group-result-p object)
          append (append (open-groups (inner-results object))
                         (let ((failure (group-plan-failure object)))
                           (when failure (list failure))))
        else
          collect object))

(defun summary-results (reporter)
  (let* ((load-entries (when *report-invocation*
                         (invocation-load-result-entries *report-invocation*)))
         (results (nreverse
                   (loop for entry on (stats-results reporter)
                         for result = (first entry)
                         unless (and load-entries (gethash entry load-entries)
                                     (not (typep result 'failed)))
                           collect result))))
    (if (and (typep (first results) 'test)
             (not (test-definition (first results)))
             (not (group-result-p (first results)))
             (null (rest results)))
        (open-groups (inner-results (first results)))
        (open-groups results))))

(defun invocation-results (invocation)
  (append (remove-if-not (lambda (result) (typep result 'failed))
                         (reverse (stats-results (invocation-load-stats invocation))))
          (loop for results in (reverse (invocation-run-results invocation))
                append results)))

(defun note-plan-mismatch (invocation plan actual)
  (setf (invocation-plan-mismatch-p invocation) t)
  (push (make-plan-failure plan actual)
        (invocation-summary-failures invocation)))

(defgeneric report-plan-mismatch (reporter plan actual)
  (:method ((reporter reporter) plan actual)
    (note-plan-mismatch *report-invocation* plan actual)
    (format (reporter-stream reporter) "~&ERROR Planned ~D tests, ran ~D.~%" plan actual)))

(defmethod rove/core/stats:stats-plan :around ((reporter reporter))
  (let* ((plan (call-next-method))
         (package (reporter-load-plan-package reporter))
         (suite (when (and plan package) (rove/core/suite/package:find-suite package))))
    (if suite
        (multiple-value-bind (selected selected-p)
            (gethash suite (reporter-suite-selections reporter))
          (when (or (not (or selected-p
                             (and *report-invocation*
                                  (eq reporter (invocation-load-stats *report-invocation*)))))
                    (subsetp (rove/core/suite/package:suite-tests suite) selected))
            plan))
        plan)))

(defmethod rove/core/stats:initialize :after ((reporter reporter))
  (setf (reporter-load-plan-package reporter) nil)
  (clrhash (reporter-suite-selections reporter)))

(defun check-report-plan (reporter actual)
  (let ((plan (rove/core/stats:stats-plan reporter)))
    (when (and plan (/= plan actual))
      (report-plan-mismatch reporter plan actual))))

(defmethod rove/core/suite/package::note-suite-selection ((reporter reporter) suite tests)
  (flet ((note (reporter)
           (let ((selections (reporter-suite-selections reporter)))
             (setf (gethash suite selections)
                   (union tests (gethash suite selections))))))
    (note reporter)
    (let ((invocation (enclosing-run-invocation)))
      (when invocation
        (note (invocation-load-stats invocation))))))

(defun check-load-plan (invocation file-tests-p)
  (let ((reporter (invocation-load-stats invocation)))
    (check-report-plan reporter
                       (+ (rove/core/stats:context-test-count reporter)
                          (if file-tests-p
                              (reduce #'+ (invocation-run-results invocation)
                                      :key (lambda (results)
                                             (count-if-not #'plan-failure-p results)))
                              (invocation-run-context-test-count invocation))))))

(defun call-with-report-invocation (invocation function)
  (let ((*report-invocation* nil))
    (invoke-reporter
     (invocation-load-stats invocation)
     (lambda ()
       (let ((*report-invocation* invocation))
         (funcall function))))))

(defgeneric finish-report-invocation (invocation results)
  (:method (invocation results)
    (declare (ignore invocation results))))

(defmethod passed-tests ((reporter reporter))
  (if *single-test-summarize-preference*
      (remove-if-not (lambda (object) (typep object 'passed))
                     (summary-results reporter))
      (call-next-method)))

(defmethod failed-tests ((reporter reporter))
  (if *single-test-summarize-preference*
      (remove-if-not (lambda (object) (typep object 'failed))
                     (summary-results reporter))
      (call-next-method)))

(defmethod pending-tests ((reporter reporter))
  (if *single-test-summarize-preference*
      (remove-if-not (lambda (object) (typep object 'pending))
                     (summary-results reporter))
      (call-next-method)))

(defun make-reporter (style &key (stream *report-stream*))
  (let* ((invocation (enclosing-run-invocation))
         (style (or (and invocation (invocation-run-style invocation)) style))
         (class-name (get-reporter style)))
    (if class-name
        (make-instance class-name :stream stream)
        (let* ((package-name
                 (string-upcase (format nil "~A/~A" '#:rove/reporter style)))
               (package (find-package package-name)))
          (unless package
            (rove/core/suite::load-system (string-downcase package-name) :silent t :prompt nil)
            (setf package (find-package package-name)))
          (make-instance
           (intern (string-upcase (format nil "~A-~A" style '#:reporter)) package)
           :stream stream)))))

(defgeneric print-message (reporter desc)
  (:method ((reporter reporter) desc)
    (princ desc (reporter-stream reporter))))

(defun diag (desc &rest args)
  (when (typep *stats* 'reporter)
    (print-message *stats*
                   (if args
                       (apply #'format nil desc args)
                       desc))))

(defmacro with-reporter (reporter-style &body body)
  `(invoke-reporter (make-reporter ,reporter-style)
                    (lambda () ,@body)))

(defvar *worker-bindings* nil)
(defvar *bound-worker-defaults* nil)

(defgeneric reporter-worker-bindings (reporter)
  (:method (reporter)
    (declare (ignore reporter))
    nil))

(defun worker-default-symbols ()
  (loop for name in '("BORDEAUX-THREADS" "BORDEAUX-THREADS-2")
        for package = (find-package name)
        for symbol = (when package (find-symbol "*DEFAULT-SPECIAL-BINDINGS*" package))
        when (and symbol (boundp symbol))
          collect symbol))

(defun call-with-worker-bindings (symbols function)
  (let* ((*bound-worker-defaults* symbols)
         (defaults nil)
         (inherit-defaults
           (loop for symbol in symbols
                 collect (let ((symbol symbol))
                           (cons symbol `(funcall ',(lambda () (cdr (assoc symbol defaults)))))))))
    (setf defaults
          (loop for symbol in symbols
                collect (cons symbol (append *worker-bindings* inherit-defaults
                                             (symbol-value symbol)))))
    (progv symbols (mapcar #'cdr defaults)
      (funcall function))))

(defmethod rove/core/suite::call-with-system-tests ((reporter reporter) function)
  (let ((symbols (worker-default-symbols)))
    (if (equal symbols *bound-worker-defaults*)
        (funcall function)
        (call-with-worker-bindings symbols function))))

(defgeneric summarize-interrupted (reporter)
  (:method (reporter)
    (declare (ignore reporter))))

(defun call-with-interrupted-report (reporter function)
  (let* ((previous-note rove/core/suite/package::*note-each-teardown-error*)
         (teardown-error nil)
         (escaping-error nil)
         (completed nil)
         (rove/core/suite/package::*note-each-teardown-error*
           (lambda (condition)
             (when (eq *stats* reporter)
               (setf teardown-error condition))
             (when previous-note
               (funcall previous-note condition)))))
    (unwind-protect
         (handler-bind ((error (lambda (condition)
                                 (setf escaping-error condition))))
           (multiple-value-prog1 (funcall function)
             (setf completed t)))
      (when (and (not completed) teardown-error (eq teardown-error escaping-error)
                 (failed-tests reporter))
        (summarize-interrupted reporter)))))

(defgeneric invoke-reporter (reporter function))

(defmethod invoke-reporter (reporter function)
  (let ((*report-invocation* (enclosing-run-invocation))
        (*stats* reporter)
        (*worker-bindings* (acons '*stats* `',reporter (reporter-worker-bindings reporter))))
    (multiple-value-prog1
        (call-with-interrupted-report
         reporter
         (lambda ()
           (unwind-protect
                (call-with-worker-bindings (worker-default-symbols) function)
             (rove/core/stats::close-thread-results reporter))))
      (when *report-invocation*
        (let ((actual (rove/core/stats:context-test-count reporter))
              (results (summary-results reporter)))
          (when *check-run-plans*
            (check-report-plan reporter actual))
          (when results
            (incf (invocation-run-context-test-count *report-invocation*) actual))
          (push results (invocation-run-results *report-invocation*)))))))

(defun use-reporter (style)
  (setf *stats* (make-reporter style)))
