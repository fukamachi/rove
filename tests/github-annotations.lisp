(defpackage #:rove/tests/github-annotations
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture #:write-fixture-source #:write-fixture-definition
                #:capture-cli #:read-cli-log)
  (:import-from #:rove/tests/quiet-reporter #:capture-run)
  (:import-from #:rove/tests/cli-json #:read-json-output))
(in-package #:rove/tests/github-annotations)

(defun annotation-lines (output)
  (remove-if-not (lambda (line) (uiop:string-prefix-p "::error " line))
                 (uiop:split-string output :separator '(#\Newline))))

(defun call-with-top-level-run (function)
  (let ((rove/ci/github-annotations::*annotation-run-active* nil)
        (rove/core/stats:*stats* nil)
        (rove/reporter::*report-invocation* nil)
        (*last-suite-report* nil)
        (*enable-colors* nil))
    (funcall function)))

(defun capture-annotation-run (name style)
  (call-with-top-level-run
   (lambda ()
     (capture-run (lambda () (rove:run name :style style)) :colors nil))))

(defun capture-annotation-cli (target style)
  (call-with-top-level-run
   (lambda () (capture-cli "-r" style target))))

(defun check-no-log-annotations (output)
  (let ((log (read-cli-log output)))
    (ok (and log (null (annotation-lines log))))))

(defun check-annotation-output (errors name enabled)
  (let ((lines (annotation-lines errors)))
    (cond (enabled
           (let ((title (format nil "~A%3A%3Afails" name))
                 (file (format nil "~A%2Cfailure.lisp" name)))
             (ok (= 2 (length lines)))
             (ok (find (format nil "::error file=~A,line=5,title=~A::percent%25%0D%0Acolon: comma,"
                               file title)
                       lines :test #'equal))
             (ok (some (lambda (line)
                         (uiop:string-prefix-p (format nil "::error file=~A,line=6,title=~A::" file title)
                                               line))
                       lines))))
          (t (ok (null lines))))))

(defun check-system-annotations (definition name)
  (dolist (actions '("true" ""))
    (with-local-envs (list (cons "GITHUB_ACTIONS" actions))
      (let ((api-lines nil))
        (dolist (style '(:spec :dot :quiet))
          (multiple-value-bind (passed output errors) (capture-annotation-run name style)
            (ok (null passed) passed)
            (ok (null (annotation-lines output)))
            (check-annotation-output errors name (equal actions "true"))
            (when (eq style :spec)
              (setf api-lines (annotation-lines errors)))
            (when (eq style :quiet)
              (check-no-log-annotations output))))
        (loop for (target style) in (list (list name "spec") (list name "quiet") (list name "jsonl")
                                          (list (namestring definition) "spec"))
              do (multiple-value-bind (status output errors) (capture-annotation-cli target style)
                   (ok (= 1 status) errors)
                   (ok (null (annotation-lines output)))
                   (ok (equal api-lines (annotation-lines errors)))
                   (cond ((string= style "jsonl")
                          (multiple-value-bind (records log) (read-json-output output)
                            (ok (and records log (null (annotation-lines log))))))
                         ((string= style "quiet")
                          (check-no-log-annotations output)))))))))

(defun run-in-annotation-workers (name)
  (let ((output *standard-output*)
        (errors *error-output*)
        (file-packages rove/core/suite/file::*file-package*)
        (package-suites rove/core/suite/package::*package-suites*))
    (bt2:join-thread
     (bt2:make-thread
      (lambda ()
        (bt:join-thread
         (bt:make-thread
          (lambda ()
            (let ((*standard-output* output)
                  (*error-output* errors)
                  (rove/core/suite/file::*file-package* file-packages)
                  (rove/core/suite/package::*package-suites* package-suites))
              (rove:run name :style :none))))))))))

(defun check-nested-annotations (name)
  (call-with-cli-fixture
   (lambda (outer-name outer-package outer-source outer-definition)
     (write-fixture-source
      outer-source outer-package
      (format nil "(deftest outer
  (ok (not (rove:run ~S :style :none)))
  (ok (not (rove/tests/github-annotations::run-in-annotation-workers ~S))))~%" name name))
     (write-fixture-definition outer-definition outer-name)
     (asdf:load-asd outer-definition)
     ;; The fixture binds fresh suite tables, so the inner system must be loaded again to register its tests there.
     (let ((inner-definition (asdf:system-source-file name)))
       (asdf:clear-system name)
       (asdf:load-asd inner-definition))
     (asdf:load-system name)
     (multiple-value-bind (passed output errors) (capture-annotation-run outer-name :spec)
       (ok (eq t passed) (if (typep passed 'error) passed output))
       (ok (null (annotation-lines output)))
       (ok (null (annotation-lines errors)))))))

(deftest github-annotations
  (call-with-cli-fixture
   (lambda (name package source definition)
     (let* ((source-name (concatenate 'string name ",failure"))
            (source (make-pathname :name source-name :defaults source)))
       (unwind-protect
            (progn
              (write-fixture-source
               source package
               (format nil "(deftest passes (ok t))~%(deftest fails~%  (ok nil (format nil ~S #\\Return #\\Newline))~%  (ok nil))~%"
                       "percent%~C~Ccolon: comma,"))
              (with-open-file (stream definition :direction :output)
                (format stream "(asdf:defsystem ~S :components ((:file ~S)))~%" name source-name))
              (asdf:load-asd definition)
              (with-local-envs (list (cons "GITHUB_ACTIONS" "true")
                                     (cons "GITHUB_WORKSPACE"
                                           (uiop:native-namestring
                                            (uiop:pathname-directory-pathname definition))))
                (check-system-annotations definition name)
                (multiple-value-bind (status output errors)
                    (capture-annotation-cli (namestring source) "quiet")
                  (ok (= 1 status) errors)
                  (ok (null (annotation-lines output)))
                  (ok (null (annotation-lines errors)))
                  (check-no-log-annotations output))
                (check-nested-annotations name)))
         (when (probe-file source)
           (delete-file source)))))))
