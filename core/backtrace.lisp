(defpackage #:rove/core/backtrace
  (:use #:cl)
  (:export #:capture-stack))
(in-package #:rove/core/backtrace)

(defun capture-stack ()
  (let ((frames nil)
        (index 0)
        (*print-readably* nil)
        (*print-circle* t)
        ;; A frame can hold arguments of any size.
        (*print-length* 10)
        (*print-level* 4))
    (sb-debug:map-backtrace
     (lambda (frame)
       (push (with-output-to-string (stream)
               (sb-debug::print-frame-call frame stream
                                          :number index :emergency-best-effort t))
             frames)
       (incf index))
     :from (or (sb-debug::resolve-stack-top-hint) :current-frame)
     :count 15)
    (nreverse frames)))
