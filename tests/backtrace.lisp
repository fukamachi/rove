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
  (flet ((frame-of-total ()
           (find "TOTAL" (frames-of-total (make-list 1000 :initial-element 0))
                 :test #'search)))
    (let ((*print-length* nil))
      (ok (search "(0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 ...)" (frame-of-total))
          "a long argument is cut"))
    (let ((*print-length* 3))
      (ok (search "(0 0 0 ...)" (frame-of-total))
          "a bound *print-length* is respected"))))

(deftest long-string-frame-argument
  (let ((*print-length* nil)
        (string (make-string 100000 :initial-element #\x)))
    (flet ((frame-of-total (argument)
             (find "TOTAL" (frames-of-total argument) :test #'search)))
      (let ((limit (find-symbol "*PRINT-VECTOR-LENGTH*" :sb-ext)))
        (when limit
          (progv (list limit) (list nil)
            (dolist (argument (list string (list string)))
              (let ((frame (frame-of-total argument)))
                (ok (and frame (< (length frame) 2000)))
                (ok (and frame (search "xxxxxxxx" frame))))))
          (progv (list limit) (list 5)
            (let ((frame (frame-of-total string)))
              (ok (search "xxxxx" frame))
              (ng (search "xxxxxx" frame))))))
      (let ((*print-length* 1))
        (ok (search "(QUOTE ...)" (frame-of-total (list 'quote string)))))
      (let ((*print-level* 1))
        (ok (search "(TOTAL #)" (frame-of-total (list (list string)))))))))

(defvar *top-level-frames* nil)

(deftest top-level-frame-marker
  (let ((*top-level-frames* nil))
    (uiop:with-temporary-file (:stream stream :pathname source :type "lisp")
      (write-line "(setf rove/tests/backtrace::*top-level-frames* (rove/core/backtrace:capture-stack))" stream)
      :close-stream
      (uiop:with-temporary-file (:pathname compiled :type (uiop:compile-file-type))
        (load (compile-file source :output-file compiled))))
    (ok (some (lambda (frame) (search "[toplevel]" frame)) *top-level-frames*))))
