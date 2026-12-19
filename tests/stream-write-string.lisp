(defpackage #:rove/tests/stream-write-string
  (:use #:cl #:rove)
  (:import-from #:rove/misc/stream #:make-indent-stream #:with-indent)
  (:import-from #:trivial-gray-streams
                #:fundamental-character-output-stream
                #:stream-write-char #:stream-write-string
                #:stream-line-column #:stream-start-line-p))
(in-package #:rove/tests/stream-write-string)

(defun check-position (stream column start-line-p)
  (ok (eql (stream-line-column stream) column))
  (ok (eql (stream-start-line-p stream) start-line-p)))

(defun write-mixed-output (stream)
  (with-indent (stream 3)
    (write-string "" stream)
    (write-string "abc" stream :start 1 :end 1)
    (check-position stream 3 t)
    (ok (null (fresh-line stream)))
    (write-string (format nil "~%é~%~%λ") stream)
    (check-position stream 4 nil)
    (with-indent (stream 2)
      (write-char #\! stream)
      (write-string "end" stream)
      (check-position stream 8 nil)
      (ok (fresh-line stream))
      (check-position stream 5 t)
      (write-string (format nil "x~%y~%z") stream :start 1 :end 4)
      (check-position stream 5 t))
    (let ((string (make-array 4 :element-type 'character
                               :initial-contents "tail" :fill-pointer 2)))
      (write-string string stream))
    (check-position stream 5 nil)
    (write-char #\? stream)
    (check-position stream 6 nil)
    (write-sequence "abcd" stream :start 1 :end 3)
    (write-sequence (list #\Newline #\!) stream)
    (check-position stream 4 nil)
    (ok (fresh-line stream))
    (ok (null (fresh-line stream)))
    (check-position stream 3 t)))

(deftest indented-string-output
  (let ((output (with-output-to-string (target)
                  (write-mixed-output (make-indent-stream target)))))
    (ok (string= output (format nil "~%   é~%~%   λ!end~%~%     y~%   ta?bc~%   !~%")))))

(deftest nested-indented-string-output
  (let ((output (with-output-to-string (target)
                  (let ((outer (make-indent-stream target)))
                    (with-indent (outer 2)
                      (write-mixed-output (make-indent-stream outer))
                      (check-position outer 2 t)
                      (write-char #\x outer)
                      (check-position outer 3 nil))))))
    (ok (string= output (format nil "~%     é~%~%     λ!end~%~%       y~%     ta?bc~%     !~%  x")))))

(defclass counting-output-stream (fundamental-character-output-stream)
  ((calls :initform 0 :accessor write-calls)))

(defmethod stream-write-char ((stream counting-output-stream) char)
  (incf (write-calls stream))
  char)

(defmethod stream-write-string ((stream counting-output-stream) string
                                &optional start end)
  (declare (ignore start end))
  (incf (write-calls stream))
  string)

(deftest long-string-target-calls
  (let* ((target (make-instance 'counting-output-stream))
         (stream (make-indent-stream target))
         (string (make-string 100000 :initial-element #\x)))
    (with-indent (stream 3)
      (write-string string stream))
    (let ((calls (write-calls target)))
      (ok (< calls 100) (format nil "~D target calls for 100,000 characters" calls)))))
