(defpackage #:rove/tests/no-suite-warning
  (:use #:cl #:rove))
(in-package #:rove/tests/no-suite-warning)

(defvar *fixture-runs* 0)
(defvar *setup-runs* 0)

(defun write-fixture (directory file control &rest arguments)
  (let ((path (ensure-directories-exist (merge-pathnames file directory))))
    (with-open-file (stream path :direction :output)
      (apply #'format stream control arguments))))

(defun write-fixture-package (directory file name body)
  (write-fixture directory file
                 "(defpackage ~S (:use #:cl) (:import-from #:rove))~%
                  (in-package ~S)~%~A~%"
                 (string-upcase name) (string-upcase name) body))

(defun call-with-fixtures (function)
  (uiop:with-temporary-file (:pathname marker :prefix "rove-no-suite-")
    (let* ((root (merge-pathnames (format nil "~A/" (pathname-name marker))
                                 (truename (uiop:pathname-directory-pathname marker))))
           (module (merge-pathnames "classic/" root))
           (output (merge-pathnames "compiled/" root))
           (classic "rove-warning-module")
           (empty "rove-warning-setup")
           (inferred "rove-warning-inferred")
           (leaf "rove-warning-inferred/a")
           (test "(rove:deftest counted-test
                     (incf rove/tests/no-suite-warning::*fixture-runs*)
                     (rove:ok t))")
           (registry asdf:*central-registry*)
           (translations asdf/output-translations:*output-translations*)
           (translation-parameter asdf/output-translations:*output-translations-parameter*)
           (rove/core/suite/file::*translation-probe-warned* nil)
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq))
           (*fixture-runs* 0))
      (unwind-protect
           (progn
             (write-fixture module "rove-warning-module.asd"
                            "(asdf:defsystem ~S :depends-on (\"rove\")
                               :components ((:module \"nested\" :components ((:file \"checks\")))))"
                            classic)
             (write-fixture-package module "nested/checks.lisp" classic test)
             (write-fixture root "rove-warning-setup.asd"
                            "(asdf:defsystem ~S :depends-on (\"rove\")
                               :components ((:file \"setup-only\")))"
                            empty)
             (write-fixture-package root "setup-only.lisp" empty "(rove:setup nil)")
             (write-fixture root "rove-warning-inferred.asd"
                            "(asdf:defsystem ~S :class :package-inferred-system
                               :depends-on (~S))"
                            inferred leaf)
             (write-fixture-package root "a.lisp" leaf test)
             (setf asdf:*central-registry* (list* root module registry))
             (asdf:initialize-output-translations
              `(:output-translations (,(uiop:wilden module) ,(uiop:wilden output))
                :enable-user-cache :ignore-inherited-configuration))
             (funcall function classic empty inferred leaf output))
        (setf asdf:*central-registry* registry
              asdf/output-translations:*output-translations* translations
              asdf/output-translations:*output-translations-parameter* translation-parameter)
        (dolist (name (list leaf inferred empty classic))
          (asdf:clear-system name)
          (let ((package (find-package (string-upcase name))))
            (when package
              (delete-package package))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(defun warnings-during (function)
  (let ((warnings '()))
    (handler-bind ((warning (lambda (condition)
                             (push condition warnings)
                             (muffle-warning condition))))
      (values (funcall function) (nreverse warnings)))))

(defun no-test-warnings (warnings)
  (let ((class (find-class 'rove/core/suite::no-tests-found nil)))
    (when class
      (remove-if-not (lambda (condition) (typep condition class)) warnings))))

(defun warning-mentions-p (text condition)
  (search text (princ-to-string condition)))

(defun run-fixture (system &rest options)
  (let ((rove/core/stats:*stats* nil)
        (rove/core/suite:*last-suite-report* nil))
    (apply #'rove:run system :style :none options)))

(deftest per-system-output-translation
  (call-with-fixtures
   (lambda (classic empty inferred leaf output)
     (declare (ignore empty inferred leaf))
     (multiple-value-bind (passed warnings)
         (warnings-during (lambda ()
                            (asdf:load-system classic)
                            (run-fixture classic)))
       (let* ((module (asdf:find-component classic "nested"))
              (file (asdf:find-component module "checks"))
              (fasl (first (asdf:output-files (asdf:make-operation 'asdf:compile-op) file))))
         (ok (uiop:subpathp fasl output))
         (ng (uiop:subpathp fasl asdf:*user-cache*)))
       (ok passed)
       (ok (= 1 *fixture-runs*))
       (ng (some (lambda (warning) (warning-mentions-p "could not map FASL" warning))
                 warnings))
       (ng (no-test-warnings warnings))))))

(deftest setup-without-tests
  (call-with-fixtures
   (lambda (classic empty inferred leaf output)
     (declare (ignore classic inferred leaf output))
     (multiple-value-bind (passed warnings)
         (warnings-during (lambda () (run-fixture empty)))
       (let ((no-tests (no-test-warnings warnings)))
         (ok (null passed))
         (ok (= 1 (length no-tests)))
         (ok (some (lambda (warning) (warning-mentions-p empty warning)) no-tests)))))))

(deftest systems-with-registered-tests
  (call-with-fixtures
   (lambda (classic empty inferred leaf output)
     (declare (ignore empty output))
     (dolist (system (list leaf inferred classic))
       (let ((before *fixture-runs*))
         (multiple-value-bind (passed warnings)
             (warnings-during (lambda () (run-fixture system)))
           (ok passed)
           (ok (= (1+ before) *fixture-runs*))
           (ng (no-test-warnings warnings)))))
     (let ((before *fixture-runs*))
       (multiple-value-bind (passed warnings)
           (warnings-during (lambda () (run-fixture classic :marks :excluded)))
         (ok passed)
         (ok (= before *fixture-runs*))
         (ng (no-test-warnings warnings)))))))

(deftest warns-only-for-the-empty-system-in-a-list
  (call-with-fixtures
   (lambda (classic empty inferred leaf output)
     (declare (ignore inferred leaf output))
     (multiple-value-bind (passed warnings)
         (warnings-during (lambda () (run-fixture (list classic empty))))
       (let ((no-tests (no-test-warnings warnings)))
         (ng passed)
         (ok (= 1 *fixture-runs*))
         (ok (= 1 (length no-tests)))
         (ok (some (lambda (warning) (warning-mentions-p empty warning)) no-tests))
         (ng (some (lambda (warning) (warning-mentions-p classic warning)) no-tests)))))))

(deftest failed-output-translation-probe
  (uiop:with-temporary-file (:pathname compiled :type (uiop:compile-file-type))
    (let ((rove/core/suite/file::*translation-probe-warned* nil)
          (translate (fdefinition 'asdf:apply-output-translations)))
      (unwind-protect
           (progn
             (setf (fdefinition 'asdf:apply-output-translations)
                   (lambda (path)
                     (declare (ignore path))
                     (error "Test translation failure")))
             (multiple-value-bind (source warnings)
                 (warnings-during
                  (lambda ()
                    (rove/core/suite/file:resolve-file compiled)
                    (rove/core/suite/file:resolve-file compiled)))
               (ok (equal source (uiop:lispize-pathname compiled)))
               (ok (= 1 (length warnings)))
               (ok (some (lambda (warning)
                           (warning-mentions-p "output translation probe failed" warning))
                         warnings))))
        (setf (fdefinition 'asdf:apply-output-translations) translate)))))

(defun call-with-empty-run-fixtures (function)
  (uiop:with-temporary-file (:pathname marker :prefix "rove-empty-run-")
    (let* ((root (merge-pathnames (format nil "~A/" (pathname-name marker))
                                  (truename (uiop:pathname-directory-pathname marker))))
           (passing "rove-empty-run-a")
           (empty "rove-empty-run-empty")
           (app "rove-empty-app")
           (foo "rove-empty-app/tests/foo")
           (none "rove-empty-app/tests/none")
           (asdf:*central-registry* (cons root asdf:*central-registry*))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq))
           (*fixture-runs* 0)
           (*setup-runs* 0)
           (test "(rove:deftest counted-test
                    (incf rove/tests/no-suite-warning::*fixture-runs*)
                    (rove:ok t))"))
      (unwind-protect
           (progn
             (loop for (name body) in (list (list passing test) (list empty "(rove:setup nil)"))
                   do (write-fixture root (format nil "~A.asd" name)
                                     "(asdf:defsystem ~S :depends-on (\"rove\")
                                        :components ((:file ~S)))"
                                     name name)
                      (write-fixture-package root (format nil "~A.lisp" name) name body))
             (write-fixture root "rove-empty-app.asd"
                            "(asdf:defsystem ~S :class :package-inferred-system)
                             (asdf:defsystem ~S :class :package-inferred-system
                               :depends-on (~S ~S))"
                            app "rove-empty-app/tests" foo none)
             (write-fixture-package root "tests/foo.lisp" foo
                                    (format nil "(rove:system-setup \"rove-empty-app/tests\"
                                                   (incf rove/tests/no-suite-warning::*setup-runs*))~%~A"
                                            test))
             (write-fixture-package root "tests/none.lisp" none "(rove:setup nil)")
             (funcall function passing empty foo none))
        (dolist (name (list foo none "rove-empty-app/tests" app empty passing))
          (asdf:clear-system name)
          (let ((package (find-package (string-upcase name))))
            (when package
              (delete-package package))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(defun check-run (expected-passed expected-empty function)
  "Call FUNCTION and check its first value and the systems it warns about."
  (multiple-value-bind (passed warnings)
      (warnings-during function)
    (ok (eq expected-passed passed))
    (let ((no-tests (no-test-warnings warnings)))
      (ok (= (length expected-empty) (length no-tests)))
      (ok (every #'warning-mentions-p expected-empty no-tests)))))

(defun run-pattern (pattern)
  (let ((rove/core/stats:*stats* nil)
        (rove/core/suite:*last-suite-report* nil))
    (rove:run* pattern :style :none)))

(deftest inferred-system-without-tests
  (call-with-empty-run-fixtures
   (lambda (passing empty foo none)
     (declare (ignore empty foo))
     (check-run nil (list none) (lambda () (run-fixture none)))
     (check-run t '() (lambda () (run-fixture passing))))))

(deftest empty-system-among-others
  (call-with-empty-run-fixtures
   (lambda (passing empty foo none)
     (check-run nil (list empty) (lambda () (run-fixture (list passing empty))))
     (ok (= 1 *fixture-runs*))
     ;; foo's system-setup also covers "none", so foo's run takes its suite.
     (check-run nil (list none) (lambda () (run-fixture (list foo none))))
     (ok (= 2 *fixture-runs*))
     (ok (= 1 *setup-runs*)))))

(deftest wildcard-run-with-empty-systems
  (call-with-empty-run-fixtures
   (lambda (passing empty foo none)
     (declare (ignore foo none))
     (asdf:find-system passing)
     (asdf:find-system empty)
     (check-run t (list empty) (lambda () (run-pattern "rove-empty-run-*")))
     (ok (= 1 *fixture-runs*))
     (check-run nil (list empty) (lambda () (run-pattern "rove-empty-run-e*"))))))

(deftest failed-file-of-empty-system-reruns-everything
  (call-with-empty-run-fixtures
   (lambda (passing empty foo none)
     (declare (ignore foo none))
     (uiop:with-temporary-file (:pathname path)
       (check-run nil (list empty)
                  (lambda () (run-fixture (list passing empty) :failed-file path)))
       (check-run nil (list empty)
                  (lambda () (run-fixture (list passing empty) :rerun path :failed-file path)))
       (ok (= 2 *fixture-runs*))))))

(deftest selections-that-leave-nothing-pass
  (call-with-empty-run-fixtures
   (lambda (passing empty foo none)
     (declare (ignore empty foo none))
     (uiop:with-temporary-file (:pathname path)
       (dolist (options (list (list :marks :absent)
                              (list :rerun path)
                              (list :list t)))
         (multiple-value-bind (passed warnings)
             (warnings-during (lambda () (apply #'run-fixture passing options)))
           (ok (eq t passed))
           (ng (no-test-warnings warnings))))
       ;; One of two shards holds the only test, so the other is empty.
       (dolist (shard '(0 1))
         (check-run t '() (lambda () (run-fixture passing :shard shard :shards 2))))
       (ok (= 1 *fixture-runs*))))))

(deftest spec-report-without-tests
  (call-with-empty-run-fixtures
   (lambda (passing empty foo none)
     (declare (ignore foo none))
     (flet ((report (system)
              (with-output-to-string (stream)
                (let ((rove:*enable-colors* nil)
                      (rove/reporter::*report-stream* stream))
                  (warnings-during (lambda ()
                                     (let ((rove/core/stats:*stats* nil)
                                           (rove/core/suite:*last-suite-report* nil))
                                       (rove:run system :style :spec))))))))
       (let ((output (report empty)))
         (ng (search "tests passed" output)))
       (ok (search "1 test passed" (report passing)))))))
