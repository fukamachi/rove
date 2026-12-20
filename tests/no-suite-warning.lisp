(defpackage #:rove/tests/no-suite-warning
  (:use #:cl #:rove))
(in-package #:rove/tests/no-suite-warning)

(defvar *fixture-runs* 0)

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
         (ok (eq t passed))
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
         (ok passed)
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
