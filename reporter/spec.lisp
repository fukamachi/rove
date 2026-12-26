(in-package #:cl-user)
(defpackage #:rove/reporter/spec
  (:use #:cl
        #:rove/core/stats
        #:rove/core/result
        #:rove/reporter
        #:rove/misc/stream
        #:rove/misc/color
        #:rove/utils/reporter)
  (:export #:spec-reporter))
(in-package #:rove/reporter/spec)

(defclass spec-reporter (reporter)
  ((printed-assertions :initform (make-hash-table :test 'eq)
                       :reader printed-assertions)))

(defmethod initialize :after ((reporter spec-reporter))
  (clrhash (printed-assertions reporter)))

(defmethod initialize-instance :after ((reporter spec-reporter) &rest initargs &key stream &allow-other-keys)
  (declare (ignore initargs))
  (when stream
    (setf (reporter-stream reporter)
          (make-indent-stream stream))))

(defun print-duration (duration stream)
  (when duration
    (let ((color (cond
                   ((< 75 duration) :red)
                   ((< (/ 75 2) duration) :yellow))))
      (when color
        (princ
         (color-text color (format nil " (~Dms)" duration))
         stream)))))

(defmethod record ((reporter spec-reporter) (object passed-assertion))
  (call-next-method)
  (unless *suppress-assertion-printing*
    (let ((stream (reporter-stream reporter)))
      (fresh-line stream)
      (princ (color-text :green "✓ ") stream)
      (with-indent (stream +2)
        (princ (color-text :gray (assertion-description object)) stream)
        (print-duration (assertion-duration object) stream)
        (fresh-line stream)))))

(defmethod record ((reporter spec-reporter) (object failed-assertion))
  (call-next-method)
  (unless *suppress-assertion-printing*
    (setf (gethash object (printed-assertions reporter)) t)
    (let ((stream (reporter-stream reporter)))
      (fresh-line stream)
      (princ (color-text :red "× ") stream)
      (with-indent (stream +2)
        (princ
         (color-text :red
                     (format nil "~D) ~A"
                             (1- (length (all-failed-assertions *stats*)))
                             (assertion-description object)))
         stream)
        (print-duration (assertion-duration object) stream)
        (fresh-line stream)))))

(defmethod record ((reporter spec-reporter) (object pending-assertion))
  (call-next-method)
  (let ((stream (reporter-stream reporter)))
    (fresh-line stream)
    (princ (color-text :aqua "- ") stream)
    (with-indent (stream +2)
      (princ (color-text :aqua (assertion-description object)) stream)
      (fresh-line stream))))

(defmethod test-begin ((reporter spec-reporter) description &optional count)
  (declare (ignore count))
  (let ((stream (reporter-stream reporter)))
    (fresh-line stream)
    (when description
      (princ (color-text :white description) stream)
      (fresh-line stream)
      (incf (stream-indent-level stream) 2))))

(defmethod test-finish ((reporter spec-reporter) description)
  (let* ((context (stats-context reporter))
         (stream (reporter-stream reporter))
         (test-count (context-test-count context)))
    (when description
      (decf (stream-indent-level stream) 2))
    (when (and (not (member (rove/core/stats::stats-kind context) '(:suite :system)))
               (not (eq context reporter))
               (stats-plan context)
               (/= (stats-plan context) test-count))
      (princ
        (color-text :red
                    (format nil "× Looks like you planned ~D test~:*~P but ran ~A."
                            (stats-plan context)
                            test-count))
        stream)
      (fresh-line stream))
    (passedp context)))

(defmethod suite-begin ((reporter spec-reporter) suite-name)
  (format (reporter-stream reporter) "~2&;; testing '~A'~%" (string-downcase suite-name)))

(defmethod system-tests-begin ((reporter spec-reporter) system)
  (format (reporter-stream reporter) "~2&Testing System ~A~%" (asdf:component-name system)))

(defun summary-name (object)
  (if (typep object 'test)
      (let ((name (test-name object)))
        (or (and (test-definition object) (package-qualified-name name))
            name))
      (assertion-description object)))

(defun root-plan-mismatch-p (reporter)
  (let ((plan (stats-plan reporter)))
    (and plan
         (not (rove/reporter::enclosing-run-invocation))
         (/= plan (context-test-count reporter)))))

(defmethod summarize ((reporter spec-reporter))
  (let ((stream (reporter-stream reporter))
        (passed (passed-tests reporter))
        (failed (failed-tests reporter))
        (pending (pending-tests reporter)))
    (when (root-plan-mismatch-p reporter)
      (push (rove/reporter::make-plan-failure (stats-plan reporter)
                                             (context-test-count reporter))
            failed))
    (format-failure-tests stream passed failed pending)

    (format stream "~2&Summary:~%")
    (cond
      (failed
       (format stream "  ~D test~:*~P failed.~{~%    - ~A~}~%"
               (length failed)
               (mapcar #'summary-name failed)))
      ((or passed pending)
       (format stream "  All ~D test~:*~P passed.~%"
               (length passed)))
      (t
       (format stream "  No tests ran.~%")))))

(defmethod rove/reporter::summarize-interrupted ((reporter spec-reporter))
  (format-failure-tests (reporter-stream reporter)
                        (passed-tests reporter)
                        (failed-tests reporter)
                        (pending-tests reporter)
                        :printed-assertions (printed-assertions reporter)))
