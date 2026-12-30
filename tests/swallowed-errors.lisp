(defpackage #:rove/tests/swallowed-errors
  (:use #:cl #:rove)
  (:import-from #:rove/core/suite/system #:hooks-reachable-p)
  (:import-from #:rove/core/result #:failed-assertion)
  (:import-from #:rove/utils/reporter #:format-failure-tests))
(in-package #:rove/tests/swallowed-errors)

(defclass broken-aggregate (asdf:package-inferred-system) ())

(defmethod asdf:find-system ((system broken-aggregate) &optional error-p)
  (declare (ignore error-p))
  system)

(defmethod asdf:component-sideway-dependencies ((system broken-aggregate))
  (error "Cannot list dependencies"))

(deftest target-lookup-error
  (ok (signals (asdf:find-system 42 nil)))
  (ok (null (hooks-reachable-p "rove" 42))))

(deftest aggregate-listing-error
  (let ((system (make-instance 'broken-aggregate :name "broken-aggregate")))
    (ok (rove/core/suite/file:aggregate-system-p system))
    (ok (signals (rove/core/suite/file:package-inferred-system-component-names system)))
    (ok (null (hooks-reachable-p "broken-aggregate" system)))))

(defclass test-frame ()
  ((text :initarg :text :reader frame-text :initform nil)))

(defmethod print-object ((frame test-frame) stream)
  (if (frame-text frame)
      (princ (frame-text frame) stream)
      (error "Cannot print frame")))

#-sbcl
(defmethod dissect:present-object ((frame test-frame) stream)
  (if stream
      (princ frame stream)
      (princ-to-string frame)))

(deftest stack-printing-error
  (let ((first (make-instance 'failed-assertion
                              :form nil :desc "first failure"
                              :stacks (list (make-instance 'test-frame :text "first frame")
                                            (make-instance 'test-frame)
                                            (make-instance 'test-frame :text "omitted frame"))))
        (later (make-instance 'failed-assertion
                              :form nil :desc "later failure"
                              :stacks (list (make-instance 'test-frame :text "later frame"))))
        (rove/misc/color:*enable-colors* nil))
    (let ((output (with-output-to-string (stream)
                    (format-failure-tests stream nil (list first later) nil))))
      (ok (search "first failure" output))
      (ok (search "first frame" output))
      (ok (not (search "omitted frame" output)))
      (ok (search "later failure" output))
      (ok (search "later frame" output)))))
