(defpackage #:rove/reporter/quiet
  (:use #:cl)
  (:import-from #:rove/core/result)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/reporter #:reporter #:reporter-stream #:invoke-reporter)
  (:import-from #:rove/core/test)
  (:import-from #:rove/utils/reporter #:package-qualified-name)
  (:export #:quiet-reporter))
(in-package #:rove/reporter/quiet)

(defclass quiet-reporter (reporter)
  ((log-path :accessor log-path)
   (start-time :accessor start-time)
   (load-output :accessor load-output)
   (load-errors :accessor load-errors)
   (reported :reader reported :initform (make-hash-table :test 'eq))))

(defun resolve-stream (stream)
  (loop while (typep stream 'synonym-stream)
        do (setf stream (symbol-value (synonym-stream-symbol stream)))
        finally (return stream)))

(defmethod invoke-reporter :around ((reporter quiet-reporter) function)
  (let* ((output (resolve-stream (or rove/core/suite:*rove-standard-output* *standard-output*)))
         (errors (resolve-stream (or rove/core/suite:*rove-error-output* *error-output*)))
         (stream (reporter-stream reporter))
         (*standard-output* output)
         (*error-output* errors))
    (setf (reporter-stream reporter) (resolve-stream stream)
          (load-output reporter) output
          (load-errors reporter) errors)
    (unwind-protect
         (uiop:with-temporary-file (:stream log :pathname path :prefix "rove-" :type "log" :keep t)
           (setf (log-path reporter) path
                 (start-time reporter) (get-internal-real-time))
           (clrhash (reported reporter))
           (let ((*standard-output* log)
                 (*error-output* log)
                 (rove/core/suite:*rove-standard-output* log)
                 (rove/core/suite:*rove-error-output* log))
             (call-next-method)))
      (setf (reporter-stream reporter) stream))))

(defmethod rove/core/suite::call-with-system-load-output ((reporter quiet-reporter) function)
  (let ((*standard-output* (load-output reporter))
        (*error-output* (load-errors reporter))
        (rove/core/suite:*rove-standard-output* (load-output reporter))
        (rove/core/suite:*rove-error-output* (load-errors reporter)))
    (funcall function)))

(defmethod rove/reporter::print-message ((reporter quiet-reporter) description)
  (declare (ignore reporter))
  (princ description *standard-output*))

(defun escape-field (string &optional limit)
  (with-output-to-string (stream)
    (loop with width = 0
          for char across string
          for escaped = (case char
                          (#\Newline "\\n")
                          (#\Return "\\r")
                          (#\Tab "\\t")
                          (#\\ "\\\\")
                          (otherwise
                           (let ((code (char-code char)))
                             (if (or (< code 32) (<= 127 code 159)
                                     (= code #x2028) (= code #x2029))
                                 (format nil "\\u~4,'0X" code)
                                 (string char)))))
          do (incf width (length escaped))
             (when (and limit (< limit width))
               (write-string "..." stream)
               (return))
             (write-string escaped stream))))

(defun printed-field (object &optional readable)
  (escape-field
   (handler-case
       (let ((*print-circle* t)
             (*print-readably* nil)
             (*print-pretty* nil)
             (*print-length* 20)
             (*print-level* 8))
         (if readable (prin1-to-string object) (princ-to-string object)))
     (error () "<could not be printed>"))
   240))

(defun qualified-name (name)
  (escape-field (or (package-qualified-name name)
                    (string-downcase (symbol-name name)))))

(defun assertion-details (assertion stream)
  (let ((form (rove/core/result:assertion-form assertion))
        (reason (rove/core/result:assertion-reason assertion)))
    (cond ((and (consp form) (eq (first form) 'rove/core/test::timeout))
           (let ((seconds (second form)))
             (if (integerp seconds)
                 (format stream "timeout ~Ds" seconds)
                 (format stream "timeout ~Fs" seconds))))
          (reason
           (unless (eq form t)
             (format stream "~A  " (printed-field form t)))
           (format stream "~A: ~A" (printed-field (type-of reason)) (printed-field reason)))
          (t
           (format stream "~A" (printed-field form t))
           (let ((description (slot-value assertion 'rove/core/result::desc)))
             (when description
               (format stream "  ~A" (printed-field description))))))
    (dolist (capture (rove/core/result:assertion-captures assertion))
      (format stream "  ~A=~A" (printed-field (car capture) t)
              (escape-field (cdr capture) 240)))))

(defun print-failure (stream seen object name descriptions)
  (when (gethash object seen)
    (return-from print-failure))
  (setf (gethash object seen) t)
  (typecase object
    (rove/core/result:test
     (let* ((definition (rove/core/result:test-definition object))
            (test-name (and definition (rove/core/result:definition-name definition)))
            (name (if test-name (qualified-name test-name) name))
            (description (and (null definition) (rove/core/result:test-description object)))
            (descriptions (if description (append descriptions (list description)) descriptions))
            (*package* (or (and test-name (symbol-package test-name)) *package*))
            (failures (rove/core/result:failed-tests object)))
       (cond (failures
              (dolist (failure failures)
                (print-failure stream seen failure name descriptions)))
             (t
              (format stream "ERROR ~A~{ > ~A~}: planned ~D tests, ran ~D~%"
                      name (mapcar (lambda (desc) (printed-field desc t)) descriptions)
                      (rove/core/result::test-plan object) (length (rove/core/result:test-results object)))))))
    (rove/core/result:assertion
     (format stream "ERROR ~A~{ > ~A~}"
             name (mapcar (lambda (desc) (printed-field desc t)) descriptions))
     (let ((location (rove/core/result:assertion-source-location object)))
       (when location
         (format stream " ~A:~D" (escape-field (first location)) (second location))))
     (write-string ": " stream)
     (assertion-details object stream)
     (terpri stream))))

(defun report-failure (reporter failure)
  (unless (gethash failure (reported reporter))
    (let ((stream (reporter-stream reporter)))
      (print-failure stream (reported reporter) failure "setup" nil)
      (finish-output stream))))

(defmethod rove/core/stats:record :after ((reporter quiet-reporter) (failure rove/core/result:failed))
  (when (and (slot-boundp reporter 'log-path)
             (not (rove/core/stats:stats-snapshot-run reporter))
             (not (rove/reporter::group-result-p failure))
             (every (lambda (context) (member (rove/core/stats::stats-kind context) '(:system :suite)))
                    (slot-value reporter 'rove/core/stats::contexts)))
    (report-failure reporter failure)))

(defmethod rove/core/stats:summarize ((reporter quiet-reporter))
  (let* ((stream (reporter-stream reporter))
         (passed (length (rove/core/result:passed-tests reporter)))
         (failures (rove/core/result:failed-tests reporter))
         (failed (length failures))
         (skipped (length (rove/core/result:pending-tests reporter)))
         (total (if (zerop failed) passed (+ passed failed skipped)))
         (seconds (/ (- (get-internal-real-time) (start-time reporter))
                     internal-time-units-per-second)))
    (dolist (failure failures)
      (report-failure reporter failure))
    (finish-output *standard-output*)
    (format stream "TOTAL ~D tests: ~D passed, ~D failed, ~D skipped (~,2Fs)  log: ~A~%"
            total passed failed skipped seconds (namestring (log-path reporter)))
    (finish-output stream)))
