(defpackage #:rove/reporter/jsonl
  (:use #:cl)
  (:import-from #:rove/core/result)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/core/suite/file)
  (:import-from #:rove/core/test)
  (:import-from #:rove/reporter #:invoke-reporter #:reporter-stream #:*report-stream*)
  (:import-from #:rove/reporter/quiet #:quiet-reporter)
  (:import-from #:rove/utils/reporter #:safe-print-to-string)
  (:export #:jsonl-reporter))
(in-package #:rove/reporter/jsonl)

(defclass jsonl-reporter (quiet-reporter)
  ((cli-owner :initarg :cli-owner :initform nil :reader cli-owner-p)
   (recorded :initform (make-hash-table :test 'eq) :reader recorded)))

(defclass jsonl-invocation (rove/reporter/quiet::quiet-invocation)
  ()
  (:default-initargs :run-style :jsonl))

(defun make-jsonl-invocation (stream)
  (make-instance 'jsonl-invocation :load-stats (make-instance 'jsonl-reporter :stream stream :cli-owner t)))

(defmethod rove/reporter/quiet::call-with-quiet-log ((reporter jsonl-reporter) function)
  (if rove/reporter/quiet::*log-copy-stream*
      (funcall function)
      (call-next-method)))

(defmethod rove/core/suite::call-with-system-load-output ((reporter jsonl-reporter) function)
  (declare (ignore reporter))
  (let ((rove/core/suite::*capture-system-load-output* t))
    (funcall function)))

(defun write-json-string (value stream)
  (format stream "\"~A\"" (rove/reporter/quiet::escape-field value nil t)))

(defun write-json (value stream)
  (etypecase value
    (null (write-string "null" stream))
    ((eql :true) (write-string "true" stream))
    ((eql :false) (write-string "false" stream))
    (string (write-json-string value stream))
    (integer (format stream "~D" value))
    (ratio (format stream "~,6F" value))
    (vector
     (write-char #\[ stream)
     (loop for item across value
           for index from 0
           do (unless (zerop index) (write-char #\, stream))
              (write-json item stream))
     (write-char #\] stream))
    (cons
     (write-char #\{ stream)
     (loop for ((key . item) . rest) on value
           do (write-json-string key stream)
              (write-char #\: stream)
              (write-json item stream)
              (when rest (write-char #\, stream)))
     (write-char #\} stream))))

(defun emit (reporter fields)
  (let ((stream (reporter-stream reporter)))
    (write-json fields stream)
    (terpri stream)
    (finish-output stream)))

(defun condition-fields (condition)
  (list (cons "type" (princ-to-string (type-of condition)))
        (cons "message"
              (let ((*print-length* nil)
                    (*print-level* nil)
                    (*print-lines* nil)
                    (*print-circle* t))
                (safe-print-to-string condition)))))

(defun value-field (value)
  (typecase value
    (string (copy-seq value))
    (condition (condition-fields value))
    (t (rove/core/stats::capture-value value))))

(defun capture-values (assertion)
  (coerce
   (loop for form in (rove/core/result:assertion-args assertion)
         for value in (rove/core/result:assertion-values assertion)
         unless (constantp form)
           collect (list (cons "form" (rove/core/stats::capture-value form))
                         (cons "value" (value-field value))))
   'vector))

(defmethod rove/core/stats:record :before ((reporter jsonl-reporter) (assertion rove/core/result:assertion))
  (when (and (rove/reporter/quiet::reporter-output reporter)
             (or (typep assertion 'rove/core/result::provisional-assertion)
                 (rove/core/stats::capture-assertion-p
                  (class-of assertion) (rove/core/stats:stats-context reporter))))
    (let ((entries (recorded reporter)))
      (unless (gethash assertion entries)
        (setf (gethash assertion entries)
              (cons (string-downcase (package-name *package*)) (capture-values assertion)))))))

(defmethod rove/core/stats:record :before ((reporter jsonl-reporter) (test rove/core/result:failed-test))
  (when (and (rove/reporter/quiet::reporter-output reporter)
             (null (rove/core/result:test-definition test)))
    (setf (gethash test (recorded reporter))
          (list (string-downcase (package-name *package*))))))

(defun failure-fields (type package test descriptions file line form)
  (list (cons "type" type)
        (cons "package" package)
        (cons "test" test)
        (cons "descriptions" (map 'vector #'value-field descriptions))
        (cons "file" file)
        (cons "line" line)
        (cons "form" form)))

(defun emit-assertion (reporter assertion package test descriptions captures)
  (let* ((form (rove/core/result:assertion-form assertion))
         (reason (rove/core/result:assertion-reason assertion))
         (type (cond ((and (consp form) (eq (first form) 'rove/core/test::timeout)) "timeout")
                     (reason "error")
                     (t "fail")))
         (location (rove/core/result:assertion-source-location assertion))
         (description (slot-value assertion 'rove/core/result::desc)))
    (emit reporter
          (append (failure-fields type package test descriptions
                                  (first location) (second location)
                                  (rove/core/stats::capture-value form))
                  (list (cons "description" (and description (value-field description)))
                        (cons "values" (or captures #())))
                  (when reason (list (cons "condition" (condition-fields reason))))))))

(defun emit-plan-mismatch (reporter package test descriptions plan actual &optional group-p)
  (when (and plan (/= plan actual))
    (let ((invocation rove/reporter::*report-invocation*))
      (when (typep invocation 'jsonl-invocation)
        (setf (rove/reporter::invocation-plan-mismatch-p invocation) t)
        (unless (or test group-p)
          (rove/reporter::note-plan-mismatch invocation plan actual))))
    (emit reporter
          (append (failure-fields "plan-mismatch" package test descriptions nil nil nil)
                  (list (cons "planned" plan) (cons "actual" actual))))))

(defun emit-failure (reporter failure package test descriptions)
  (let* ((output (rove/reporter/quiet::reporter-output reporter))
         (seen (rove/reporter/quiet::quiet-output-reported output))
         (entry (gethash failure (recorded reporter)))
         (package (if test package (or (car entry) package)))
         (seen-p (gethash failure seen)))
    (when (or (typep failure 'rove/core/result:test) (not seen-p))
      (setf (gethash failure seen) t)
      (etypecase failure
        (rove/reporter::plan-mismatch-test
         (unless seen-p
           (emit-plan-mismatch reporter package test descriptions
                               (rove/reporter::plan-mismatch-planned failure)
                               (rove/reporter::plan-mismatch-actual failure) t)))
        (rove/core/result:assertion
         (emit-assertion reporter failure package test descriptions (cdr entry)))
        (rove/core/result:test
         (let* ((definition (rove/core/result:test-definition failure))
                (name (when definition (rove/core/result:definition-name definition)))
                (test (if name (string-downcase (symbol-name name)) test))
                (package (if (and name (symbol-package name))
                             (string-downcase (package-name (symbol-package name)))
                             package))
                (description (unless definition (rove/core/result:test-description failure)))
                (descriptions (if description (append descriptions (list description)) descriptions))
                (plan (rove/core/result::test-plan failure))
                (actual (length (rove/core/result:test-results failure))))
           (dolist (child (rove/core/result:failed-tests failure))
             (emit-failure reporter child package test descriptions))
           (unless seen-p
             (emit-plan-mismatch reporter package test descriptions plan actual
                                 (rove/reporter::group-result-p failure)))))))))

(defmethod rove/reporter/quiet::report-failure ((reporter jsonl-reporter) failure)
  (emit-failure reporter failure nil nil nil))

(defun emit-failures (reporter)
  (dolist (failure (reverse (rove/core/stats:stats-results reporter)))
    (when (typep failure 'rove/core/result:failed)
      (rove/reporter/quiet::report-failure reporter failure))))

(defmethod rove/reporter::report-plan-mismatch ((reporter jsonl-reporter) plan actual)
  (emit-plan-mismatch reporter nil nil nil plan actual))

(defmethod rove/core/stats:summarize ((reporter jsonl-reporter))
  (when (rove/reporter/quiet::reporter-output reporter)
    (emit-failures reporter)
    (unless (rove/reporter::enclosing-run-invocation)
      (rove/reporter::check-report-plan reporter (rove/core/stats:context-test-count reporter)))))

(defun emit-total (reporter results ok)
  (multiple-value-bind (passed failed skipped)
      (rove/reporter/quiet::result-counts
       (remove-if-not (lambda (result)
                        (or (typep result 'rove/core/result:pending)
                            (rove/reporter::plan-failure-p result)
                            (and (typep result 'rove/core/result:test)
                                 (rove/core/result:test-definition result))))
                      results))
    (let* ((output (rove/reporter/quiet::reporter-output reporter))
           (seconds (/ (- (get-internal-real-time)
                          (rove/reporter/quiet::quiet-output-start-time output))
                       internal-time-units-per-second)))
      (finish-output *standard-output*)
      (emit reporter
            (list (cons "type" "total")
                  (cons "tests" (+ passed failed))
                  (cons "passed" passed)
                  (cons "failed" failed)
                  (cons "skipped" skipped)
                  (cons "seconds" seconds)
                  (cons "ok" (if ok :true :false))
                  (cons "log" (namestring (rove/reporter/quiet::quiet-output-log-path output))))))))

(defun compile-condition-component (condition)
  (loop for argument in (uiop/lisp-build::compile-condition-context-arguments condition)
        for component = (if (consp argument) (cdr argument) argument)
        when (typep component 'asdf:component)
          return component))

(defun action-source-file (condition)
  (typecase condition
    (asdf:load-system-definition-error (asdf:error-pathname condition))
    (asdf:compile-condition
     (let ((component (compile-condition-component condition)))
       (when component (asdf:component-pathname component))))))

(defun active-source-file (initial-load initial-compile)
  (or (unless (equal *compile-file-pathname* initial-compile)
        *compile-file-pathname*)
      (unless (equal *load-pathname* initial-load)
        (rove/core/suite/file:resolve-file *load-pathname*))))

(defun emit-condition (reporter condition phase target file)
  (let* ((output (rove/reporter/quiet::reporter-output reporter))
         (seen (rove/reporter/quiet::quiet-output-reported output))
         (file (if (pathnamep file) (namestring file) file)))
    (unless (gethash condition seen)
      (setf (gethash condition seen) t)
      (emit reporter
            (append (if (eq phase :load)
                        (list (cons "type" "load-error") (cons "system" target) (cons "file" file))
                        (append (failure-fields "error" target nil nil file nil nil)
                                (when phase (list (cons "phase" (string-downcase phase))))))
                    (list (cons "condition" (condition-fields condition))))))))

(defmethod rove/core/stats:call-with-report-phase ((reporter jsonl-reporter) phase target file function)
  (cond ((rove/reporter/quiet::reporter-output reporter)
         (let ((condition nil)
               (condition-path nil)
               (loading nil)
               (initial-load *load-pathname*)
               (initial-compile *compile-file-pathname*)
               (completed nil))
           (unwind-protect
                (handler-bind ((error (lambda (error)
                                        (setf condition error)
                                        (when (member phase '(:load :test-op))
                                          (setf condition-path
                                                (or (action-source-file error)
                                                    (active-source-file initial-load initial-compile))
                                                loading
                                                (or (eq phase :load)
                                                    condition-path
                                                    (typep error '(or asdf:compile-condition
                                                                     asdf:system-definition-error
                                                                     asdf:missing-component))))))))
                  (multiple-value-prog1 (funcall function)
                    (setf completed t)))
             (when (and condition (not completed) (or loading (not (eq phase :test-op))))
               (emit-condition reporter condition (if loading :load phase) target
                               (or condition-path file
                                   (when (and loading (typep condition 'file-error))
                                     (file-error-pathname condition))))))))
        (t (funcall function))))

(defmethod rove/reporter::reporter-worker-bindings ((reporter jsonl-reporter))
  (when (rove/reporter/quiet::reporter-output reporter)
    `((*standard-output* . ',*standard-output*)
      (*error-output* . ',*error-output*))))

(defmethod invoke-reporter :around ((reporter jsonl-reporter) function)
  (let ((invocation (rove/reporter::enclosing-run-invocation)))
    (call-next-method
     reporter
     (lambda ()
       (let ((output (rove/reporter/quiet::reporter-output reporter)))
         (cond (output
                (let ((rove/reporter/quiet::*log-copy-stream*
                        (or rove/reporter/quiet::*log-copy-stream* *standard-output*))
                      (*report-stream* (make-synonym-stream '*standard-output*))
                      (*trace-output* *standard-output*)
                      (ok nil))
                  (unwind-protect
                       (multiple-value-call
                           (lambda (&rest values)
                             (setf ok (first values))
                             (values-list values))
                         (rove/core/stats:call-with-report-phase reporter nil nil nil function))
                    (emit-failures reporter)
                    (unless (or (typep invocation 'jsonl-invocation) (cli-owner-p reporter))
                      (emit-total reporter (rove/reporter::summary-results reporter) ok)))))
               (t (funcall function))))))))

(defun finish-jsonl-invocation (invocation results ok condition)
  (let ((reporter (rove/reporter::invocation-load-stats invocation)))
    (when condition
      (emit-condition reporter condition nil nil nil))
    (emit-failures reporter)
    (emit-total reporter results ok)))
