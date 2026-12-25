(defpackage #:rove/tests/cli-target
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:read-cli-log
                #:write-fixture-definition
                #:write-fixture-source)
  (:import-from #:rove/tests/cli-json
                #:json-cli
                #:record-types))
(in-package #:rove/tests/cli-target)

(defvar *events* nil)
(defvar *pass* t)
(defvar *nested-run* nil)

(defun invoke-cli (&rest arguments)
  (multiple-value-bind (status output errors) (apply #'capture-cli arguments)
    (or (read-cli-log output) (read-cli-log errors))
    (values status output errors)))

(defun write-target-project (root name inferred-p dependency sibling-p)
  (let* ((system (format nil "~A/tests" name))
         (definition (merge-pathnames (format nil "~A.asd" name) root))
         (foo (concatenate 'string system "/foo"))
         (bar (concatenate 'string system "/bar"))
         (sibling (when sibling-p (concatenate 'string system "-extra"))))
    (with-open-file (stream (ensure-directories-exist definition)
                            :direction :output :if-exists :supersede)
      (format stream "(asdf:defsystem ~S~A)~%" name
              (if inferred-p " :class :package-inferred-system" ""))
      (if inferred-p
          (format stream "(asdf:defsystem ~S :class :package-inferred-system :depends-on (~S ~S~@[ ~S~]))~%"
                  system foo bar sibling)
          (format stream "(asdf:defsystem ~S :depends-on (\"rove\"~@[ ~S~]) :serial t :components ((:file \"tests/code\") (:file \"tests/foo\") (:file \"tests/bar\")))~%"
                  system dependency)))
    (with-open-file (stream (ensure-directories-exist (merge-pathnames "tests/code.lisp" root))
                            :direction :output)
      (format stream "(defpackage ~S (:use #:cl) (:export #:add))~%" (string-upcase (concatenate 'string system "/code"))))
    (with-open-file (stream (merge-pathnames "tests/foo.lisp" root) :direction :output)
      (format stream "(defpackage ~S (:use #:cl #:rove) (:import-from ~S #:add))~%(in-package ~S)~%"
              (string-upcase foo) (string-upcase (concatenate 'string system "/code")) (string-upcase foo))
      (write-string "(setup (push :setup rove/tests/cli-target::*events*))
        (defhook :before (push :before rove/tests/cli-target::*events*))
        (defhook :after (push :after rove/tests/cli-target::*events*))
        (teardown (push :teardown rove/tests/cli-target::*events*))
        (deftest one
          (push :one rove/tests/cli-target::*events*)
          (when rove/tests/cli-target::*nested-run*
            (ok (funcall rove/tests/cli-target::*nested-run*)))
          (ok rove/tests/cli-target::*pass*))
        (deftest (parse-int :marks :fast) (push :foo rove/tests/cli-target::*events*) (ok t))
        (deftest add (push :add rove/tests/cli-target::*events*) (ok rove/tests/cli-target::*pass*))
        (deftest parse.dotted (ok t))" stream))
    (with-open-file (stream (merge-pathnames "tests/bar.lisp" root) :direction :output)
      (unless inferred-p
        (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%"
                (string-upcase system) (string-upcase system))
        (write-line "(deftest main (push :main rove/tests/cli-target::*events*) (ok t))" stream))
      (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%"
              (string-upcase bar) (string-upcase bar))
      (write-line "(deftest parse-int (push :bar rove/tests/cli-target::*events*) (ok t))" stream))
    (when sibling
      (write-fixture-source (merge-pathnames "tests-extra.lisp" root)
                            (string-upcase sibling)
                            "(deftest parse-extra (push :extra rove/tests/cli-target::*events*) (ok t))"))
    (asdf:load-asd definition)
    (values system foo bar)))

(defun call-with-target-project (inferred-p function &key dependency sibling-p)
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore package source))
     (let ((root (uiop:ensure-directory-pathname (make-pathname :type nil :defaults definition))))
       (unwind-protect
            (multiple-value-bind (system foo bar) (write-target-project root name inferred-p dependency sibling-p)
              (funcall function system foo bar))
         (dolist (suffix '("/tests/foo" "/tests/bar" "/tests/code" "/tests-extra" "/tests"))
           (let* ((name (concatenate 'string name suffix))
                  (package (find-package (string-upcase name))))
             (asdf:clear-system name)
             (when package (delete-package package))))
         (uiop:delete-directory-tree root :validate t))))))

(deftest named-package-and-deftest
  (dolist (inferred-p '(nil t))
    (call-with-target-project
     inferred-p
     (lambda (system foo bar)
       (let ((*events* nil)
             (one (concatenate 'string foo "::one")))
         (ok (= 0 (invoke-cli foo)))
         (when inferred-p
           (ok (null (find-package (string-upcase bar)))))
         (ok (equal '(:setup :before :one :after :before :foo :after :before :add
                      :after :before :after :teardown)
                    (reverse *events*)))
         (dolist (*pass* '(t nil))
           (setf *events* nil)
           (ok (= (if *pass* 0 1) (invoke-cli one)))
           (ok (equal '(:setup :before :one :after :teardown) (reverse *events*))))
         (setf *events* nil)
         (ok (= 0 (invoke-cli system)))
         (ok (member :bar *events*))
         (ok (member :one *events*))
         (unless inferred-p (ok (member :main *events*)))
         (setf *events* nil)
         (let ((*nested-run* (lambda ()
                               (if inferred-p
                                   (rove:run bar :style :none)
                                   (rove:run-suite (string-upcase bar) :style :none)))))
           (ok (= 0 (invoke-cli one)))
           (ok (equal '(:setup :before :one :bar :after :teardown) (reverse *events*)))))))))

(deftest unknown-targets-and-list-labels
  (dolist (inferred-p '(nil t))
    (call-with-target-project
     inferred-p
     (lambda (system foo bar)
       (declare (ignore bar))
       (let ((*events* nil)
             (add (concatenate 'string foo "::add")))
         (dolist (target (list (concatenate 'string system "/unknown")
                               (concatenate 'string foo "::unknown")
                               (concatenate 'string foo "::unknown*")))
           (dolist (options '(nil ("--list")))
             (multiple-value-bind (status output errors) (apply #'invoke-cli target options)
               (declare (ignore output))
               (ok (= 2 status))
               (ok (search target errors)))
             (multiple-value-bind (status records errors log) (apply #'json-cli target options)
               (declare (ignore log))
               (ok (= 2 status))
               (ok (search target errors))
               (ok (equal "total" (car (last (record-types records)))))))
           (ok (null *events*)))
         (multiple-value-bind (status output) (invoke-cli (concatenate 'string foo "::*") "--list")
           (ok (= 0 status))
           (ok (member add (uiop:split-string output :separator '(#\Newline)) :test #'string=))
           (ok (null *events*)))
         (multiple-value-bind (status output) (invoke-cli add "--list")
           (ok (= 0 status))
           (ok (equal (format nil "~A~%" add) output))
           (ok (null *events*))
           (ok (= 0 (invoke-cli (string-right-trim '(#\Newline) output))))
           (ok (equal '(:setup :before :add :after :teardown) (reverse *events*))))
         (ok (= 0 (invoke-cli (concatenate 'string foo "::parse.dotted")))))))))

(deftest rerun-imported-test-name
  (dolist (inferred-p '(nil t))
    (call-with-target-project
     inferred-p
     (lambda (system foo bar)
       (declare (ignore bar))
       (let ((target (concatenate 'string foo "::add"))
             (*events* nil))
         (uiop:with-temporary-file (:pathname path)
           (let ((file (namestring path)))
             (multiple-value-bind (status listed) (invoke-cli target "--list")
               (ok (= 0 status))
               (let ((*pass* nil))
                 (ok (= 1 (invoke-cli target "--failed-file" file))))
               (let ((failed (uiop:read-file-string path)))
                 (ok (equal (format nil "~A/code::add~%" system) failed))
                 (dolist (contents (list listed failed (concatenate 'string listed failed listed)))
                   (with-open-file (stream path :direction :output :if-exists :supersede)
                     (write-string contents stream))
                   (dolist (*pass* '(nil t))
                     (setf *events* nil)
                     (ok (= (if *pass* 0 1) (invoke-cli system "--rerun" file)))
                     (ok (equal '(:setup :before :add :after :teardown) (reverse *events*)))
                     (setf *events* nil)
                     (ok (eq *pass* (rove:run system :rerun file :style :none)))
                     (ok (equal '(:setup :before :add :after :teardown) (reverse *events*)))))))
             (with-open-file (stream path :direction :output :if-exists :supersede)
               (format stream "~A::missing~%" foo))
             (ok (= 2 (invoke-cli system "--rerun" file))))))))))

(deftest fallback-system-and-test-op
  (call-with-cli-fixture
   (lambda (name package source definition)
     (let* ((tests (concatenate 'string name "/tests"))
            (target (concatenate 'string name "-unrelated"))
            (root (uiop:ensure-directory-pathname (make-pathname :type nil :defaults definition)))
            (definition (merge-pathnames (file-namestring definition) root)))
       (declare (ignore package source))
       (ensure-directories-exist definition)
       (unwind-protect
            (progn
              (write-fixture-source
               (merge-pathnames "unrelated.lisp" root) (string-upcase target)
               "(deftest parse-one (push :selected rove/tests/cli-target::*events*) (ok t))")
              (dolist (delegation '(:in-order-to :perform))
                (asdf:clear-system name)
                (asdf:clear-system tests)
                (let ((*package* (find-package :cl-user)))
                  (with-open-file (stream definition :direction :output :if-exists :supersede)
                    (format stream "(asdf:defsystem ~S ~A)~%" name
                            (ecase delegation
                              (:in-order-to (format nil ":in-order-to ((asdf:test-op (asdf:test-op ~S)))" tests))
                              (:perform (format nil ":perform (asdf:test-op (o c) (assert (rove:run ~S)) (rove:run-test (find-symbol \"PARSE-ONE\" ~S)) (rove:run-tests (list (find-symbol \"PARSE-ONE\" ~S))))"
                                                tests (string-upcase target) (string-upcase target)))))
                    (format stream "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file \"unrelated\")) :perform (asdf:test-op (o c) (assert (rove:run ~S))))~%"
                            tests tests)))
                (asdf:load-asd definition)
                (dolist (options (list (list "--system" tests)
                                       (list "--system" name)
                                       (list "--system" (namestring definition))
                                       nil))
                  (let ((*events* nil))
                    (uiop:with-current-directory (root)
                      (multiple-value-bind (status output errors) (apply #'invoke-cli target options)
                        (declare (ignore output))
                        (ok (= 0 status) errors)))
                    (ok (equal '(:selected) *events*))))))
         (when (find-package (string-upcase target))
           (delete-package (string-upcase target)))
         (uiop:delete-directory-tree root :validate t))))))

(deftest wildcard-and-options
  (call-with-cli-fixture
   (lambda (dependency package source definition)
     (let* ((dependency-package (concatenate 'string package "-PACKAGE"))
            (dependency-target (concatenate 'string (string-downcase dependency-package) "::parse-dependency")))
       (write-fixture-source source dependency-package
                             "(deftest parse-dependency (push :dependency rove/tests/cli-target::*events*) (ok t))")
       (write-fixture-definition definition dependency)
       (asdf:load-asd definition)
       (unwind-protect
            (call-with-target-project
             nil
             (lambda (system foo bar)
               (let ((foo-target (concatenate 'string foo "::parse-*"))
                     (foo-label (concatenate 'string foo "::parse-int"))
                     (bar-label (concatenate 'string bar "::parse-int")))
                 (let ((*events* nil))
                   (ok (= 0 (invoke-cli "--system" system "*::parse-*")))
                   (ok (equal '(:bar :teardown :after :foo :before :setup) *events*))
                   (setf *events* nil)
                   (ok (= 0 (invoke-cli foo-target)))
                   (ok (equal '(:teardown :after :foo :before :setup) *events*))
                   (setf *events* nil)
                   (dolist (options '(nil ("--list")))
                     (ok (= 2 (apply #'invoke-cli "--system" system "*::missing-*" options))))
                   (multiple-value-bind (status output)
                       (invoke-cli "--system" system "*::parse-*" "--list")
                     (ok (= 0 status))
                     (ok (equal (format nil "~A~%~A~%" bar-label foo-label) output)))
                   (multiple-value-bind (status output)
                       (invoke-cli "--system" system "*::parse-*" "--list" "--marks" ":fast")
                     (ok (= 0 status))
                     (ok (equal (format nil "~A~%" foo-label) output)))
                   (let* ((symbol (find-symbol "PARSE-INT" (string-upcase foo)))
                          (shard (rove/core/suite/package:test-shard symbol 2)))
                     (dolist (options (list '("--marks" ":unknown")
                                            (list "--shard" (format nil "~D/2" (- 1 shard)))))
                       (multiple-value-bind (status output) (apply #'invoke-cli foo-target "--list" options)
                         (ok (= 0 status))
                         (ok (equal "" output)))))
                   (uiop:with-temporary-file (:pathname rerun)
                     (multiple-value-bind (status output) (invoke-cli foo-target "--list" "--rerun" (namestring rerun))
                       (ok (= 0 status))
                       (ok (equal "" output)))
                     (with-open-file (stream rerun :direction :output :if-exists :supersede)
                       (write-line foo-label stream))
                     (multiple-value-bind (status output)
                         (invoke-cli "--system" system "*::parse-*" "--list" "--rerun" (namestring rerun))
                       (ok (= 0 status))
                       (ok (equal (format nil "~A~%" foo-label) output))))
                   (ok (null *events*))
                   (ok (= 0 (invoke-cli "--system" system dependency-target)))
                   (ok (equal '(:dependency) *events*)))))
             :dependency dependency)
         (when (find-package dependency-package)
           (delete-package dependency-package)))))))

(deftest inferred-wildcards-exclude-sibling-systems
  (call-with-target-project
   t
   (lambda (system foo bar)
     (let ((*events* nil))
       (ok (= 0 (invoke-cli "--system" system "*::parse-*")))
       (ok (find-package (string-upcase (concatenate 'string system "-extra"))))
       (ok (member :foo *events*))
       (ok (member :bar *events*))
       (ok (member :extra *events*)))
     (multiple-value-bind (status output)
         (invoke-cli (concatenate 'string system "/*::parse-*") "--list")
       (ok (= 0 status))
       (ok (equal (format nil "~A::parse-int~%~A::parse-int~%" bar foo) output))))
   :sibling-p t))
