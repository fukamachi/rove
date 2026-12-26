(defpackage #:rove/tests/teardown-body-error
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture #:write-fixture-source
                #:write-fixture-definition #:capture-cli #:read-cli-log))
(in-package #:rove/tests/teardown-body-error)

(defvar *events* nil)
(defvar *fail-teardown* t)

(defun occurrences (marker output)
  (loop for start = 0 then (+ position (length marker))
        for position = (search marker output :start2 start)
        while position count position))

(deftest teardown-body-error
  (dolist (body '("(error \"body-marker\")" "(ok nil \"body-marker\")"))
    (call-with-cli-fixture
     (lambda (name package source definition)
       (write-fixture-source
        source package
        (format nil "(each-teardown
                       (push :teardown rove/tests/teardown-body-error::*events*)
                       (when rove/tests/teardown-body-error::*fail-teardown*
                         (error \"teardown-marker\")))
                     (deftest sample ~A)
                     (deftest later (push :later rove/tests/teardown-body-error::*events*))"
                body))
       (write-fixture-definition definition name
                                 `(unless (rove:run ,name :style :none)
                                    (error "Fixture failed.")))
       (asdf:load-asd definition)
       (uiop:with-temporary-file (:pathname failed)
         (uiop:with-temporary-file (:pathname junit)
           (dolist (style '("spec" "dot" "quiet" "jsonl" "junit"))
             (let ((*events* nil))
               (multiple-value-bind (status output errors)
                   (rove/core/suite/file::call-with-fresh-asdf-cache
                    (lambda ()
                      (capture-cli "-r" style "--failed-file" (namestring failed)
                                   "--junit-file" (namestring junit) name)))
                 (ok (= 1 status))
                 (ok (equal '(:teardown) *events*))
                 (ok (search "body-marker" output) output)
                 (unless (and (string= style "junit") (search "ok" body))
                   (ok (= 1 (occurrences "body-marker" output))))
                 (ok (= 1 (occurrences "teardown-marker"
                                      (if (member style '("jsonl" "junit") :test #'string=)
                                          output errors))))
                 (ok (member (format nil "~A::sample" name)
                             (uiop:read-file-lines failed) :test #'string=))
                 (let ((xml (uiop:read-file-string junit)))
                   (ok (search "body-marker" xml))
                   (ok (= 2 (occurrences "<failure " xml)))
                   (ok (= 1 (occurrences "teardown-marker" xml)) xml))
                 (read-cli-log (concatenate 'string output errors)))))))
       (dolist (style '(:spec :dot))
         (let* ((*events* nil)
                (output (make-string-output-stream))
                (*report-stream* output))
           (ok (handler-case (progn (run name :style style) nil)
                 (simple-error (condition)
                   (string= "teardown-marker" (princ-to-string condition)))))
           (ok (= 1 (occurrences "body-marker" (get-output-stream-string output))))
           (ok (equal '(:teardown) *events*))))
       (dolist (function (list (lambda () (run name :style :none))
                               (lambda () (asdf:test-system name))))
         (let ((*events* nil))
           (ok (handler-case (progn (funcall function) nil)
                 (simple-error (condition)
                   (string= "teardown-marker" (princ-to-string condition)))))
           (ok (equal '(:teardown) *events*))))
       (let ((*fail-teardown* nil)
             (*events* nil))
         (ok (not (run name :style :none)))
         (ok (equal '(:teardown :later :teardown) *events*)))))))

(deftest teardown-after-passing-body
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source
      source package
      "(each-teardown
         (push :teardown rove/tests/teardown-body-error::*events*)
         (when rove/tests/teardown-body-error::*fail-teardown*
           (error \"teardown-marker\")))
       (deftest sample (ok t))")
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (dolist (*fail-teardown* '(nil t))
       (dolist (style '("spec" "dot" "quiet" "jsonl"))
         (let ((*events* nil))
           (multiple-value-bind (status output errors)
               (rove/core/suite/file::call-with-fresh-asdf-cache
                (lambda () (capture-cli "-r" style name)))
             (ok (= (if *fail-teardown* 2 0) status))
             (ok (equal '(:teardown) *events*))
             (ok (= (if *fail-teardown* 1 0)
                    (occurrences "teardown-marker"
                                 (if (string= style "jsonl") output errors))))
             (read-cli-log (concatenate 'string output errors)))))))))
