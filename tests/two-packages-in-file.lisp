(defpackage #:rove/tests/two-packages-in-file
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry)
  (:import-from #:rove/tests/no-suite-warning))
(in-package #:rove/tests/two-packages-in-file)

(defvar *events* nil)

(defun write-checks (stream package test passes)
  (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%"
          package package)
  (dolist (phase '(:setup :before :after :teardown))
    (format stream "~A (push '~S rove/tests/two-packages-in-file::*events*))~%"
            (case phase
              (:setup "(setup")
              (:teardown "(teardown")
              (:before "(defhook before :before")
              (:after "(defhook after :after"))
            (list package phase)))
  (format stream "(deftest ~A (push '~S rove/tests/two-packages-in-file::*events*) (ok ~S))~%"
          test (list package :test) passes))

(defun expected-events ()
  (loop for package in '("ROVE-TWO-PACKAGES/CHECKS" "ROVE-TWO-PACKAGES")
        append (loop for phase in '(:setup :before :test :after :teardown)
                     collect (list package phase))))

(defun check-system (name)
  (let ((*events* nil))
    (ng (rove/tests/no-suite-warning::run-fixture name))
    (ok (equal (reverse *events*) (expected-events))))
  (let ((*events* nil))
    (multiple-value-bind (status output errors)
        (rove/tests/cli-entry::capture-cli name)
      (ok (= 1 status))
      (ok (equal "" errors))
      (ok (search "second-fails" output :test #'char-equal))
      (ok (equal (reverse *events*) (expected-events)))
      (rove/tests/cli-entry::read-cli-log output))))

(deftest two-packages-in-file
  (uiop:with-temporary-file (:pathname marker :prefix "rove-two-packages-")
    (let* ((root (merge-pathnames (format nil "~A/" (pathname-name marker))
                                  (uiop:pathname-directory-pathname marker)))
           (source (merge-pathnames "checks.lisp" root))
           (plain "rove-two-packages-plain")
           (inferred "rove-two-packages")
           (leaf "rove-two-packages/checks")
           (asdf:*central-registry* (cons root asdf:*central-registry*))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq)))
      (unwind-protect
           (progn
             (rove/tests/no-suite-warning::write-fixture
              root "rove-two-packages-plain.asd"
              "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file \"checks\")))" plain)
             (rove/tests/no-suite-warning::write-fixture
              root "rove-two-packages.asd"
              "(asdf:defsystem ~S :class :package-inferred-system :depends-on (~S))" inferred leaf)
             (with-open-file (stream source :direction :output)
               (write-checks stream "ROVE-TWO-PACKAGES/CHECKS" "first-passes" t)
               (write-checks stream "ROVE-TWO-PACKAGES" "second-fails" nil))
             (dolist (system (list plain inferred leaf))
               (check-system system))
             (load source)
             (dolist (system (list plain inferred leaf))
               (check-system system)))
        (dolist (name (list plain inferred leaf))
          (asdf:clear-system name))
        (dolist (name '("ROVE-TWO-PACKAGES/CHECKS" "ROVE-TWO-PACKAGES"))
          (let ((package (find-package name)))
            (when package
              (delete-package package))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
