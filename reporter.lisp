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
           :accessor reporter-stream)))

(defclass report-invocation ()
  ((load-stats :initarg :load-stats :reader invocation-load-stats)
   (run-style :initarg :run-style :initform nil :reader invocation-run-style)
   (load-result-entries :initform (make-hash-table :test 'eq)
                        :reader invocation-load-result-entries)
   (run-results :initform nil :accessor invocation-run-results)))

(defvar *report-invocation* nil)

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

(defun open-groups (results)
  (loop for object in results
        if (group-result-p object)
          append (open-groups (inner-results object))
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
             (null (rest results)))
        (open-groups (inner-results (first results)))
        (open-groups results))))

(defun invocation-results (invocation)
  (append (remove-if-not (lambda (result) (typep result 'failed))
                         (reverse (stats-results (invocation-load-stats invocation))))
          (loop for results in (reverse (invocation-run-results invocation))
                append results)))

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
                 (format nil "~A/~A"
                         '#:rove/reporter
                         style))
               (package (find-package package-name)))
          (unless package
            #+quicklisp (ql:quickload (string-downcase package-name) :silent t)
            #-quicklisp (asdf:load-system (string-downcase package-name))
            (setf package (find-package package-name)))
          (make-instance
           (intern (format nil "~A-~A" style '#:reporter) package)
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

(defgeneric invoke-reporter (reporter function))

(defmethod invoke-reporter (reporter function)
  (let ((*report-invocation* (enclosing-run-invocation))
        (*stats* reporter)
        (*worker-bindings* (acons '*stats* `',reporter (reporter-worker-bindings reporter))))
    (multiple-value-prog1
        (call-with-worker-bindings (worker-default-symbols) function)
      (when *report-invocation*
        (push (summary-results reporter) (invocation-run-results *report-invocation*))))))

(defun use-reporter (style)
  (setf *stats* (make-reporter style)))
