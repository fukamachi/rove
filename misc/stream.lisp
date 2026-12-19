(defpackage #:rove/misc/stream
  (:use #:cl)
  (:import-from #+sbcl #:sb-gray #-sbcl #:trivial-gray-streams
                #:fundamental-character-output-stream
                #:stream-write-char #:stream-write-string
                #:stream-line-column #:stream-start-line-p
                #:stream-finish-output #:stream-force-output #:stream-clear-output)
  #-sbcl
  (:import-from #:trivial-gray-streams #:trivial-gray-stream-mixin)
  (:export #:make-indent-stream
           #:stream-indent-level
           #:with-indent))
(in-package #:rove/misc/stream)

(defclass indent-stream (#-sbcl trivial-gray-stream-mixin
                         fundamental-character-output-stream)
  ((stream :initarg :stream
           :accessor stream-real-stream)
   (level :initarg :level
          :initform 0
          :accessor stream-indent-level)

   (line-column :initform 0
                :accessor indent-stream-line-column)
   (fresh-line-p :initform t
                 :accessor stream-fresh-line-p)))

(defun make-indent-stream (stream)
  (make-instance 'indent-stream :stream stream))

(defmacro with-indent ((stream level) &body body)
  (let ((g-level (gensym "LEVEL"))
        (g-stream (gensym "STREAM")))
    `(let ((,g-level ,level)
           (,g-stream ,stream))
       (incf (stream-indent-level ,g-stream) ,g-level)
       (unwind-protect (progn ,@body)
         (decf (stream-indent-level ,g-stream) ,g-level)))))

(defun new-line-char-p (char)
  (or (char= char #\Newline)
      (char= char #\Linefeed)))

(defun write-indentation (stream)
  (write-string
   (make-string (stream-indent-level stream) :initial-element #\Space)
   (stream-real-stream stream)))

(defmethod stream-write-char ((stream indent-stream) char)
  (cond
    ((new-line-char-p char)
     (write-char char (stream-real-stream stream))
     (setf (stream-fresh-line-p stream) t)
     (setf (indent-stream-line-column stream) 0))
    ((stream-fresh-line-p stream)
     (write-indentation stream)
     (write-char char (stream-real-stream stream))
     (setf (stream-fresh-line-p stream) nil)
     (setf (indent-stream-line-column stream) (1+ (stream-indent-level stream))))
    (t
     (write-char char (stream-real-stream stream))
     (incf (indent-stream-line-column stream)))))

(defmethod stream-line-column ((stream indent-stream))
  (if (stream-fresh-line-p stream)
      (stream-indent-level stream)
      (indent-stream-line-column stream)))

(defmethod stream-start-line-p ((stream indent-stream))
  (stream-fresh-line-p stream))

(defmethod stream-write-string ((stream indent-stream) string &optional (start 0) end)
  (let ((end (or end (length string))))
    (loop while (< start end)
          do (let ((line-end (or (position-if #'new-line-char-p string
                                             :start start :end end)
                                 end)))
               (when (< start line-end)
                 (let ((column (stream-line-column stream)))
                   (when (stream-fresh-line-p stream)
                     (write-indentation stream))
                   (write-string string (stream-real-stream stream)
                                 :start start :end line-end)
                   (setf (stream-fresh-line-p stream) nil
                         (indent-stream-line-column stream)
                         (+ column (- line-end start)))))
               (setf start line-end)
               (when (< start end)
                 (stream-write-char stream (char string start))
                 (incf start)))))
  string)

(defmethod stream-finish-output ((stream indent-stream))
  (stream-finish-output (stream-real-stream stream)))

(defmethod stream-force-output ((stream indent-stream))
  (stream-force-output (stream-real-stream stream)))

(defmethod stream-clear-output ((stream indent-stream))
  (stream-clear-output (stream-real-stream stream)))
