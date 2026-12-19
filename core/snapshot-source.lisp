(defpackage #:rove/core/snapshot-source
  (:use #:cl)
  (:import-from #:uiop)
  (:import-from #:rove/core/suite/file
                #:invalidate-snapshot-compile-outputs)
  (:export #:compiled-snapshot-source
           #:rewrite-snapshot-file
           #:snapshot-form-text))
(in-package #:rove/core/snapshot-source)

(defun snapshot-form-text (form package)
  (with-standard-io-syntax
    (let ((*package* package)
          (*print-readably* nil)
          (*print-circle* t))
      (prin1-to-string form))))

#+sbcl
(progn
  (defvar *compiled-sources* (make-hash-table :weakness :key :synchronized t))
  (defvar *rewrite-lock* (sb-thread:make-mutex :name "snapshot source replacement"))

  (defun source-bytes (file)
    (with-open-file (stream file :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
        (unless (and (= (length bytes) (read-sequence bytes stream))
                     (null (read-byte stream nil)))
          (error 'file-error :pathname file))
        bytes)))

  (defun compiled-snapshot-source ()
    (when (and *compile-file-truename* sb-c::*source-info*)
      (let* ((info sb-c::*source-info*)
             (file *compile-file-truename*)
             (stream (sb-c::source-info-stream info)))
        (when (and stream (equal file (truename stream)))
          (or (gethash info *compiled-sources*)
              (setf (gethash info *compiled-sources*)
                    (list file (sb-c::file-info-write-date (sb-c::source-info-file-info info))
                          (source-bytes file)
                          (stream-external-format stream))))))))

  (defun at-source-location (stream line column)
    (file-position stream 0)
    (loop repeat (1- line) do (read-line stream))
    (loop repeat column do (read-char stream))
    (unless (eql (peek-char nil stream) #\()
      (error 'reader-error :stream stream)))

  (defun reader-conditional-p (stream line column package)
    (with-standard-io-syntax
      (let ((*package* package)
            (*readtable* (copy-readtable nil))
            (*read-eval* nil)
            (*read-suppress* t)
            (found nil))
        (dolist (subchar '(#\+ #\-))
          (let ((reader (get-dispatch-macro-character #\# subchar)))
            (set-dispatch-macro-character
             #\# subchar (lambda (input char argument)
                            (setf found t)
                            (funcall reader input char argument)))))
        (at-source-location stream line column)
        (read stream)
        found)))

  (defun skip-source-comments (stream)
    (loop for char = (peek-char t stream)
          do (case char
               (#\;
                (funcall (get-macro-character char) stream (read-char stream)))
               (#\#
                (let ((position (file-position stream)))
                  (read-char stream)
                  (unless (eql (peek-char nil stream) #\|)
                    (file-position stream position)
                    (return))
                  (funcall (get-dispatch-macro-character #\# #\|)
                           stream (read-char stream) nil)))
               (otherwise (return)))))

  (defun reader-label-p (stream)
    (let ((*readtable* (copy-readtable *readtable*))
          (*read-suppress* t)
          (start (file-position stream)))
      (let ((reader (get-dispatch-macro-character #\# #\=)))
        (set-dispatch-macro-character
         #\# #\= (lambda (input char argument)
                    (when argument
                      (return-from reader-label-p t))
                    (funcall reader input char argument))))
      (unwind-protect
           (progn
             (read-preserving-whitespace stream)
             nil)
        (file-position stream start))))

  (defun literal-bounds (stream line column package expected ok predicate index matches)
    (with-standard-io-syntax
      (let ((*package* package)
            (*read-eval* nil))
        (at-source-location stream line column)
        (read-char stream)
        (unless (eq (read stream) ok)
          (return-from literal-bounds nil))
        (skip-source-comments stream)
        (unless (eql (read-char stream) #\()
          (return-from literal-bounds nil))
        (let ((previous-start (file-position stream)))
          (unless (eq (read-preserving-whitespace stream) (or predicate matches))
            (return-from literal-bounds nil))
          (loop repeat index
                do (setf previous-start (file-position stream))
                   (let ((*read-suppress* t))
                     (read-preserving-whitespace stream)))
          (let ((previous-end (file-position stream)))
            (skip-source-comments stream)
            (when (and predicate (reader-label-p stream))
              (return-from literal-bounds
                (values nil nil "Cannot rewrite a literal that holds a reader label.")))
            (let ((start (file-position stream))
                  (literal (read-preserving-whitespace stream))
                  (end (file-position stream)))
              (when (if predicate
                        (string= (snapshot-form-text literal package) expected)
                        (and (stringp literal) (string= literal expected)))
                (values (list start end)
                        (if (= previous-end start) previous-start previous-end)))))))))

  (defun literal-edge-space (character)
    (when (and character
               (not (find character '(#\Space #\Tab #\Newline #\Return #\Page #\( #\)))))
      " "))

  (defun literal-replacement-text (stream start preceding-start replacement)
    (let ((next (peek-char nil stream nil)))
      (file-position stream preceding-start)
      (let ((previous (loop for character = (read-char stream)
                            when (= (file-position stream) start)
                              return character)))
        (concatenate 'string
                     (literal-edge-space previous)
                     replacement
                     (literal-edge-space next)))))

  (defun snapshot-literal (text)
    (with-output-to-string (stream)
      (write-char #\" stream)
      (loop for char across text
            do (when (find char "\\\"")
                 (write-char #\\ stream))
               (write-char char stream))
      (write-char #\" stream)))

  (defun replace-source (file original date edits)
    (let ((mode (uiop:symbol-call :sb-posix :stat-mode (uiop:symbol-call :sb-posix :stat file))))
      (uiop:with-temporary-file (:stream stream :pathname staging
                                 :directory (uiop:pathname-directory-pathname file)
                                 :direction :output :element-type '(unsigned-byte 8))
        (let ((end (length original))
              (pieces nil))
          (dolist (edit (sort edits (lambda (left right) (< (first right) (first left)))))
            (destructuring-bind (start stop replacement) edit
              (push (subseq original stop end) pieces)
              (push replacement pieces)
              (setf end start)))
          (write-sequence original stream :end end)
          (dolist (piece pieces)
            (write-sequence piece stream)))
        :close-stream
        (uiop:symbol-call :sb-posix :chmod staging (logand mode #o7777))
        (when (and (eql date (file-write-date file))
                   (equalp original (source-bytes file)))
          (invalidate-snapshot-compile-outputs file)
          (uiop:symbol-call :sb-posix :rename staging file)
          t))))

  (defun prepare-snapshot-edit (file request original date ok matches)
    (destructuring-bind ((source date-at-compile bytes external-format)
                         (line column) package expected actual predicate index) request
      (declare (ignore source))
      (unless (and (eql date date-at-compile) (equalp original bytes))
        (return-from prepare-snapshot-edit (values nil "Source changed since compilation.")))
      (handler-case
          (with-open-file (stream file :external-format external-format)
            (when (reader-conditional-p stream line column package)
              (return-from prepare-snapshot-edit
                (values nil "Cannot rewrite an OK form whose arguments depend on a reader conditional.")))
            (multiple-value-bind (bounds preceding-start problem)
                (literal-bounds stream line column package expected ok predicate index matches)
              (if bounds
                  (destructuring-bind (start end) bounds
                    (let ((replacement (if predicate
                                           (literal-replacement-text stream start preceding-start actual)
                                           (snapshot-literal actual))))
                      (list start end (sb-ext:string-to-octets replacement :external-format external-format))))
                  (values nil (or problem "Could not locate the compiled snapshot literal.")))))
        ((or reader-error end-of-file sb-int:character-coding-error) (condition)
          (values nil (format nil "Could not read or encode the snapshot literal: ~A"
                              condition))))))

  (defun rewrite-snapshot-file (file requests ok matches)
    (require "SB-POSIX")
    (sb-thread:with-mutex (*rewrite-lock*)
      (handler-case
          (let ((original (source-bytes file))
                (date (file-write-date file))
                edits results)
            (dolist (request requests)
              (multiple-value-bind (edit problem)
                  (prepare-snapshot-edit file request original date ok matches)
                (when edit
                  (push edit edits))
                (push (cons request problem) results)))
            (when (and edits (not (replace-source file original date edits)))
              (dolist (result results)
                (unless (cdr result)
                  (setf (cdr result) "Source changed during the snapshot update."))))
            results)
        (error (condition)
          (unless (or (typep condition '(or file-error stream-error))
                      (typep condition (find-symbol "SYSCALL-ERROR" "SB-POSIX")))
            (error condition))
          (loop for request in requests
                collect (cons request (format nil "Could not update snapshot source: ~A" condition))))))))

#-sbcl
(defun compiled-snapshot-source () nil)

#-sbcl
(defun rewrite-snapshot-file (file requests ok matches)
  (declare (ignore file ok matches))
  (loop for request in requests
        collect (cons request "Snapshot updates require SBCL compile-file.")))
