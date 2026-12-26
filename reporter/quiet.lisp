(defpackage #:rove/reporter/quiet
  (:use #:cl)
  (:import-from #:rove/core/result)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/core/suite/package
                #:*teardown-error-stream-redirect*
                #:teardown-error-stream)
  (:import-from #:rove/reporter #:reporter #:reporter-stream #:invoke-reporter)
  (:import-from #:rove/core/test)
  (:import-from #:rove/utils/reporter #:package-qualified-name #:safe-print-to-string)
  (:export #:quiet-reporter))
(in-package #:rove/reporter/quiet)

(defstruct quiet-output
  log-path
  start-time
  load-output
  load-errors
  (reported (make-hash-table :test 'eq)))

(defclass quiet-reporter (reporter)
  ((output :initform nil :accessor reporter-output)))

(defclass quiet-invocation (rove/reporter::report-invocation) ()
  (:default-initargs :run-style :quiet))

(defun make-quiet-invocation (stream)
  (make-instance 'quiet-invocation :load-stats (make-instance 'quiet-reporter :stream stream)))

(defun invocation-output (invocation)
  (reporter-output (rove/reporter::invocation-load-stats invocation)))

(defun invocation-log-path (invocation)
  (when (typep invocation 'quiet-invocation)
    (let ((output (invocation-output invocation)))
      (when output (quiet-output-log-path output)))))

(defun resolve-stream (stream)
  (loop while (typep stream 'synonym-stream)
        do (setf stream (symbol-value (synonym-stream-symbol stream)))
        finally (return stream)))

(defvar *log-copy-stream* nil)
(defvar *bypass-streams* nil)

(defun call-with-bypass-output (function)
  (if *bypass-streams*
      (funcall function)
      (let ((*bypass-streams* nil)
            (terminal (resolve-stream *terminal-io*)))
        (flet ((track (stream)
                 (let* ((stream (resolve-stream stream))
                        (entry (assoc stream *bypass-streams*)))
                   (or (cdr entry)
                       (let ((copy (make-broadcast-stream stream (make-string-output-stream))))
                         (push (cons stream copy) *bypass-streams*)
                         copy)))))
          (let ((*terminal-io*
                  (make-two-way-stream terminal
                                       (track (if (typep terminal 'two-way-stream)
                                                  (two-way-stream-output-stream terminal)
                                                  terminal))))
                #+sbcl (sb-sys:*stdout* (track sb-sys:*stdout*))
                #+sbcl (sb-sys:*stderr* (track sb-sys:*stderr*)))
            (funcall function))))))

(defun finish-bypass-lines ()
  (loop for (destination . copy) in *bypass-streams*
        for mirror = (second (broadcast-stream-streams copy))
        for text = (get-output-stream-string mirror)
        when (plusp (length text))
          do (unless (char= (char text (1- (length text))) #\Newline)
               (terpri destination))
             (finish-output destination)))

#+(and sbcl unix)
(defun quiet-log-exists-error-p (condition)
  (and (typep condition (find-symbol "SYSCALL-ERROR" :sb-posix))
       (= (uiop:symbol-call :sb-posix :syscall-errno condition)
          (symbol-value (find-symbol "EEXIST" :sb-posix)))))

#+(and sbcl unix)
(defun create-posix-quiet-log ()
  (loop with state = (make-random-state t)
        for path = (merge-pathnames
                    (format nil "rove-~36,8,'0R-tmp.log" (random (expt 36 8) state))
                    (uiop:temporary-directory))
        for fd = (handler-case
                     (uiop:symbol-call :sb-posix :open path
                                       (logior (symbol-value (find-symbol "O-WRONLY" :sb-posix))
                                               (symbol-value (find-symbol "O-CREAT" :sb-posix))
                                               (symbol-value (find-symbol "O-EXCL" :sb-posix)))
                                       #o600)
                   ((satisfies quiet-log-exists-error-p) () nil))
        when fd
          do (unwind-protect
                  (uiop:symbol-call :sb-posix :fchmod fd #o600)
               (uiop:symbol-call :sb-posix :close fd))
             (return path)))

(defun create-quiet-log ()
  #+(and sbcl unix)
  (when (handler-case (progn (require "SB-POSIX") t)
          (error () nil))
    (return-from create-quiet-log (create-posix-quiet-log)))
  (uiop:with-temporary-file (:pathname path :prefix "rove-" :type "log" :keep t)
    path))

(defun call-with-worker-output (destination function)
  #-sbcl (declare (ignore destination))
  #-sbcl (funcall function)
  #+sbcl
  (let ((output (sb-ext:symbol-global-value '*standard-output*))
        (errors (sb-ext:symbol-global-value '*error-output*)))
    (unwind-protect
         (progn
           (setf (sb-ext:symbol-global-value '*standard-output*) destination
                 (sb-ext:symbol-global-value '*error-output*) destination)
           (funcall function))
      (setf (sb-ext:symbol-global-value '*standard-output*) output
            (sb-ext:symbol-global-value '*error-output*) errors))))

(defgeneric call-with-quiet-log (reporter function))

(defmethod call-with-quiet-log ((reporter quiet-reporter) function)
  (let* ((output (resolve-stream (or rove/core/suite:*rove-standard-output* *standard-output*)))
         (errors (resolve-stream (or rove/core/suite:*rove-error-output* *error-output*)))
         (stream (reporter-stream reporter))
         (*standard-output* output)
         (*error-output* errors))
    (setf (reporter-stream reporter) (resolve-stream stream))
    (unwind-protect
         (let ((path (create-quiet-log)))
           (let ((log (open path :direction :output :if-exists :append
                                 :if-does-not-exist :error
                                 :external-format uiop:*utf-8-external-format*)))
             (unwind-protect
                  (progn
                    (setf (reporter-output reporter)
                          (make-quiet-output :log-path path :start-time (get-internal-real-time)
                                             :load-output output :load-errors errors))
                    (let* ((destination (if *log-copy-stream*
                                            (make-broadcast-stream log *log-copy-stream*)
                                            log))
                           (*teardown-error-stream-redirect*
                             (cons destination (teardown-error-stream errors)))
                           (*standard-output* destination)
                           (*error-output* destination)
                           (rove/core/suite:*rove-standard-output* destination)
                           (rove/core/suite:*rove-error-output* destination))
                      (call-with-worker-output destination function)))
               (close log))))
      (setf (reporter-stream reporter) stream))))

(defmethod invoke-reporter :around ((reporter quiet-reporter) function)
  (let ((invocation (rove/reporter::enclosing-run-invocation)))
    (cond ((typep invocation 'quiet-invocation)
           (let ((owner (rove/reporter::invocation-load-stats invocation))
                 (stream (reporter-stream reporter)))
             (setf (reporter-output reporter) (reporter-output owner)
                   (reporter-stream reporter) (reporter-stream owner))
             (unwind-protect (call-next-method)
               (setf (reporter-output reporter) nil
                     (reporter-stream reporter) stream))))
          (t (call-with-bypass-output
              (lambda () (call-with-quiet-log reporter #'call-next-method)))))))

(defun shared-output-p (reporter)
  (let ((invocation rove/reporter::*report-invocation*))
    (and (typep invocation 'quiet-invocation)
         (eq (reporter-output reporter) (invocation-output invocation)))))

(defmethod rove/core/suite::call-with-system-load-output ((reporter quiet-reporter) function)
  (if (shared-output-p reporter)
      (funcall function)
      (let* ((output (reporter-output reporter))
             (*standard-output* (quiet-output-load-output output))
             (*error-output* (quiet-output-load-errors output))
             (rove/core/suite:*rove-standard-output* *standard-output*)
             (rove/core/suite:*rove-error-output* *error-output*))
        (funcall function))))

(defmethod rove/reporter::print-message ((reporter quiet-reporter) description)
  (declare (ignore reporter))
  (princ description *standard-output*))

(defun escape-field (string &optional limit escape-quotes)
  (with-output-to-string (stream)
    (loop with width = 0
          for char across string
          for escaped = (case char
                          (#\" (if escape-quotes "\\\"" "\""))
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
   (let ((*print-circle* t)
         (*print-readably* nil)
         (*print-pretty* nil)
         (*print-length* 20)
         (*print-level* 8))
     (safe-print-to-string object readable))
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
  (let ((seen-p (gethash object seen)))
    (when (and seen-p (not (typep object 'rove/core/result:test)))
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
               ((not seen-p)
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
       (terpri stream)))))

(defgeneric report-failure (reporter failure))

(defmethod report-failure ((reporter quiet-reporter) failure)
  (let ((seen (quiet-output-reported (reporter-output reporter)))
        (stream (reporter-stream reporter)))
    (when (or (typep failure 'rove/core/result:test) (not (gethash failure seen)))
      (finish-bypass-lines)
      (print-failure stream seen failure "setup" nil)
      (finish-output stream))))

(defmethod rove/core/stats:record :after ((reporter quiet-reporter) (failure rove/core/result:failed))
  (when (and (reporter-output reporter)
             (not (rove/core/stats:stats-snapshot-run reporter))
             (not (rove/reporter::group-result-p failure))
             (every (lambda (context) (member (rove/core/stats::stats-kind context) '(:system :suite)))
                    (rove/core/stats::stats-contexts reporter)))
    (report-failure reporter failure)))

(defun print-total (reporter passed failed skipped)
  (let* ((output (reporter-output reporter))
         (stream (reporter-stream reporter))
         (total (if (zerop failed) passed (+ passed failed skipped)))
         (seconds (/ (- (get-internal-real-time) (quiet-output-start-time output))
                     internal-time-units-per-second)))
    (finish-output *standard-output*)
    (finish-bypass-lines)
    (format stream "TOTAL ~D tests: ~D passed, ~D failed, ~D skipped (~,2Fs)  log: ~A~%"
            total passed failed skipped seconds
            (namestring (quiet-output-log-path output)))
    (finish-output stream)))

(defun summarize-failures (reporter)
  (let ((failures (rove/core/result:failed-tests reporter)))
    (dolist (failure failures)
      (report-failure reporter failure))
    failures))

(defun summarize-single-test (reporter passed top-level-p)
  (summarize-failures reporter)
  (when (and top-level-p (not (shared-output-p reporter)))
    (print-total reporter (if passed 1 0) (if passed 0 1) 0)))

(defmethod rove/core/stats:summarize ((reporter quiet-reporter))
  (let ((failures (summarize-failures reporter)))
    (unless (shared-output-p reporter)
      (print-total reporter (length (rove/core/result:passed-tests reporter)) (length failures)
                   (length (rove/core/result:pending-tests reporter))))))

(defun result-counts (results)
  (values (count-if (lambda (result) (typep result 'rove/core/result:passed)) results)
          (count-if (lambda (result) (typep result 'rove/core/result:failed)) results)
          (count-if (lambda (result) (typep result 'rove/core/result:pending)) results)))

(defmethod rove/reporter::finish-report-invocation ((invocation quiet-invocation) results)
  (let ((reporter (rove/reporter::invocation-load-stats invocation)))
    (dolist (failure results)
      (when (typep failure 'rove/core/result:failed)
        (report-failure reporter failure)))
    (multiple-value-bind (passed failed skipped) (result-counts results)
      (print-total reporter passed failed skipped))))
