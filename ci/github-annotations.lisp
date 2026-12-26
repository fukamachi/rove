(defpackage #:rove/ci/github-annotations
  (:use #:cl)
  (:import-from #:rove/core/suite #:*rove-error-output*)
  (:import-from #:rove/core/stats #:*stats*)
  (:import-from #:rove/core/result
                #:failed #:assertion-description #:assertion-reason #:assertion-source-location
                #:test-definition #:definition-name #:failed-tests)
  (:import-from #:uiop)
  (:import-from #:rove/reporter)
  (:import-from #:rove/reporter/quiet #:resolve-stream)
  (:import-from #:rove/utils/reporter #:package-qualified-name #:safe-print-to-string)
  (:export #:call-with-annotation-output #:emit-annotations))
(in-package #:rove/ci/github-annotations)

(defvar *annotation-run-active* nil)

(defun annotation-error-stream ()
  (let* ((invocation (rove/reporter::enclosing-run-invocation))
         (output (when (typep invocation 'rove/reporter/quiet::quiet-invocation)
                   (rove/reporter/quiet::invocation-output invocation))))
    (resolve-stream (or (when output (rove/reporter/quiet::quiet-output-load-errors output))
                        *rove-error-output*
                        *error-output*))))

(defun call-with-annotation-output (function)
  (when *annotation-run-active*
    (return-from call-with-annotation-output (funcall function nil)))
  (let* ((output (when (and (not (rove/core/stats::deftest-context-p *stats*))
                            (equal (uiop:getenv "GITHUB_ACTIONS") "true"))
                   (annotation-error-stream)))
         (*annotation-run-active* t))
    (funcall function output)))

(defmethod rove/reporter::reporter-worker-bindings :around ((reporter rove/reporter:reporter))
  (if *annotation-run-active*
      (acons '*annotation-run-active* t (call-next-method))
      (call-next-method)))

(defun escape-command-field (value &key property)
  (with-output-to-string (stream)
    (loop for char across value
          for escape = (case char
                         (#\% "%25")
                         (#\Return "%0D")
                         (#\Newline "%0A")
                         (#\: (when property "%3A"))
                         (#\, (when property "%2C")))
          do (cond (escape (write-string escape stream))
                   (t (write-char char stream))))))

(defun workspace-directory ()
  (let ((value (uiop:getenvp "GITHUB_WORKSPACE")))
    (when value
      (let ((path (uiop:ensure-directory-pathname (uiop:parse-native-namestring value))))
        (or (uiop:directory-exists-p path) path)))))

(defun annotation-file (file workspace)
  (let* ((path (pathname file))
         (file (or (uiop:file-exists-p path) path))
         (relative (when workspace (uiop:subpathp file workspace))))
    (escape-command-field (uiop:native-namestring (or relative file)) :property t)))

(defun emit-assertion-annotation (assertion name workspace stream)
  (let* ((location (assertion-source-location assertion))
         (located (and (first location) (typep (second location) '(integer 1))))
         (reason (assertion-reason assertion))
         (description (assertion-description assertion))
         (message (cond (reason (format nil "~A ~A" description (safe-print-to-string reason)))
                        (t description))))
    (format stream "~&::error ~@[file=~A,~]~@[line=~D,~]title=~A::~A~%"
            (when located (annotation-file (first location) workspace))
            (when located (second location))
            (escape-command-field name :property t)
            (escape-command-field message))))

(defun emit-annotations (stream results)
  (when (and stream results)
    (let ((seen (make-hash-table :test 'eq))
          (workspace (workspace-directory)))
      (labels ((visit (result name)
                 (when (and (typep result 'failed) (not (gethash result seen)))
                   (setf (gethash result seen) t)
                   (typecase result
                     (rove/core/result:test
                      (let* ((definition (test-definition result))
                             (name (or (and definition
                                            (package-qualified-name (definition-name definition)))
                                       name)))
                        (dolist (child (failed-tests result))
                          (visit child name))))
                     (rove/core/result:assertion
                      (emit-assertion-annotation result name workspace stream))))))
        (dolist (result results)
          (visit result "setup"))))))
