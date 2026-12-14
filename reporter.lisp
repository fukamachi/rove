(in-package #:cl-user)
(defpackage #:rove/reporter
  (:use #:cl)
  (:import-from #:rove/core/stats
                #:stats
                #:*stats*
                #:stats-results)
  (:import-from #:rove/reporter/registry
                #:get-reporter)
  (:import-from #:rove/core/result
                #:passed
                #:failed
                #:pending
                #:test
                #:test-kind
                #:passed-tests
                #:failed-tests
                #:pending-tests)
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

;; The results to summarize: system and package suite groups are opened,
;; so each DEFTEST is counted once. A single top-level result is opened too.
(defun summary-results (reporter)
  (let ((results (reverse (stats-results reporter))))
    (if (and (typep (first results) 'test)
             (null (rest results)))
        (open-groups (inner-results (first results)))
        (open-groups results))))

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
  (let ((class-name (get-reporter style)))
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

(defgeneric invoke-reporter (repoter function))
(defmethod invoke-reporter (reporter function)
  (let ((*stats* reporter)
        (bt2:*default-special-bindings*
          (append `((*stats* . ,*stats*))
                  bt2:*default-special-bindings*)))
    (funcall function)))

(defun use-reporter (style)
  (setf *stats* (make-reporter style)))
