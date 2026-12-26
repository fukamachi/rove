(defpackage #:rove/tests/backtrace
  (:use #:cl #:rove)
  (:import-from #:rove/core/backtrace #:capture-stack))
(in-package #:rove/tests/backtrace)

(defun total (numbers)
  (cerror "Go on" "boom")
  (reduce #'+ numbers))

(defun frames-of-total (numbers)
  (block nil
    (handler-bind ((error (lambda (e)
                            (declare (ignore e))
                            (return (capture-stack)))))
      (total numbers))))

(deftest large-frame-argument
  (let ((frame (find "TOTAL" (frames-of-total (make-list 1000 :initial-element 0))
                     :test #'search)))
    (ok (search "(0 0 0 0 0 0 0 0 0 0 ...)" frame)
        "a long argument is cut")))
