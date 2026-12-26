(in-package #:cl-user)
(defpackage #:rove/reporter/none
  (:use #:cl
        #:rove/reporter)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/core/result)
  (:export #:none-reporter))
(in-package #:rove/reporter/none)

(defclass none-reporter (reporter) ())

(defmethod rove/core/stats:summarize ((reporter none-reporter))
  (dolist (result (rove/reporter::summary-results reporter))
    (when (rove/reporter::plan-failure-p result)
      (format (reporter-stream reporter) "~&~A~%"
              (rove/core/result:assertion-description
               (first (rove/core/result:test-results result)))))))
