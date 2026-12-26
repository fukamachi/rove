(defpackage #:rove/tests/hidden-test-package
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry)
  (:import-from #:rove/tests/no-suite-warning))
(in-package #:rove/tests/hidden-test-package)

(defvar *events* nil)
(defvar *passes* nil)

(defun check-run (system cli-p expected)
  (let ((*events* nil))
    (if cli-p
        (multiple-value-bind (status output errors)
            (rove/tests/cli-entry::capture-cli system)
          (ok (= status (if *passes* 0 1)))
          (ok (equal errors ""))
          (rove/tests/cli-entry::read-cli-log output))
        (ok (eq *passes* (not (null (rove/tests/no-suite-warning::run-fixture system))))))
    (ok (equal (sort (copy-list *events*) #'string<) expected))))

(deftest hidden-test-package
  (uiop:with-temporary-file (:pathname marker :prefix "rove-hidden-package-")
    (let* ((root (merge-pathnames (format nil "~A/" (pathname-name marker))
                                  (uiop:pathname-directory-pathname marker)))
           (plain "rove-hidden-plain")
           (aggregate "rove-hidden")
           (leaf "rove-hidden/checks")
           (extra "rove-hidden/checks/extra")
           (packages (list leaf extra "rove-hidden-tests"))
           (asdf:*central-registry* (cons root asdf:*central-registry*)))
      (unwind-protect
           (progn
             (rove/tests/no-suite-warning::write-fixture
              root "rove-hidden-plain.asd"
              "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file \"checks/extra\") (:file \"checks\")))" plain)
             (rove/tests/no-suite-warning::write-fixture
              root "rove-hidden.asd"
              "(asdf:defsystem ~S :class :package-inferred-system :depends-on (~S))"
              aggregate leaf)
             (rove/tests/no-suite-warning::write-fixture
              root "checks.lisp"
              "(defpackage ~S (:use #:cl #:rove) (:import-from ~S))~%(in-package ~S)~%
               (setup (push \"setup\" rove/tests/hidden-test-package::*events*))~%
               (defpackage \"ROVE-HIDDEN-TESTS\" (:use #:cl #:rove))~%(in-package \"ROVE-HIDDEN-TESTS\")~%
               (deftest hidden (push \"hidden\" rove/tests/hidden-test-package::*events*) (ok rove/tests/hidden-test-package::*passes*))"
              (string-upcase leaf) (string-upcase extra) (string-upcase leaf))
             (rove/tests/no-suite-warning::write-fixture-package
              root "checks/extra.lisp" extra
              "(rove:deftest extra (push \"extra\" rove/tests/hidden-test-package::*events*) (rove:ok t))")
             (dolist (system (list plain leaf aggregate))
               (dolist (cli-p '(nil t))
                 (let ((rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
                       (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq)))
                   (dolist (name (list plain leaf extra aggregate))
                     (asdf:clear-system name))
                   (dolist (*passes* '(nil nil t))
                     (check-run system cli-p '("extra" "hidden" "setup")))))))
        (dolist (name (list plain leaf extra aggregate))
          (asdf:clear-system name))
        (dolist (name packages)
          (let ((package (find-package (string-upcase name))))
            (when package (delete-package package))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
