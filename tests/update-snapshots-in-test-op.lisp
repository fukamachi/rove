#+sbcl
(eval-when (:compile-toplevel :load-toplevel :execute)
  (require "SB-POSIX"))

(defpackage #:rove/tests/update-snapshots-in-test-op
  (:use #:cl)
  (:import-from #:rove/tests/snapshot))
(in-package #:rove/tests/update-snapshots-in-test-op)

#+sbcl
(progn
  (defvar *fixture-compilations* 0)

  (defun call-with-test-op-fixture (body function &key inferred)
    (uiop:with-temporary-file (:pathname file :prefix "rove-test-op-" :type "lisp")
      (let* ((system (string-downcase (pathname-name file)))
             (file-name (if inferred (concatenate 'string system "-checks") system))
             (subsystem (format nil "~A/~A" system file-name))
             (package (if inferred subsystem system))
             (source (make-pathname :name file-name :defaults file))
             (definition (make-pathname :name system :type "asd" :defaults file))
             (rove/core/suite/package::*package-suites* (make-hash-table))
             (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
             (fasl nil))
        (unwind-protect
             (progn
               (rove/tests/snapshot::write-fixture source package body)
               (with-open-file (stream definition :direction :output :if-exists :error)
                 (format stream "(asdf:defsystem ~S ~A ~
                                 :perform (asdf:test-op (o c) (uiop:symbol-call :rove :run c)))"
                         system
                         (if inferred
                             (format nil ":class :package-inferred-system :depends-on (~S \"rove\")" subsystem)
                             (format nil ":depends-on (\"rove\") :components ((:file ~S) ~
                                          (:file ~S :if-feature (:and :sbcl (:not :sbcl))))"
                                     file-name (concatenate 'string system "-disabled")))))
               (asdf:load-asd definition)
               (setf fasl (asdf:output-file
                           'asdf:compile-op
                           (if inferred
                               (first (asdf:component-children (asdf:find-system subsystem)))
                               (asdf:find-component system file-name))))
               (funcall function system definition source fasl))
          (when inferred
            (asdf:clear-system subsystem))
          (asdf:clear-system system)
          (uiop:delete-file-if-exists source)
          (uiop:delete-file-if-exists definition)
          (when fasl
            (uiop:delete-file-if-exists fasl))
          (when (find-package package)
            (delete-package package))))))

  (defun fixture-passed-p ()
    (let ((report rove/core/suite:*last-suite-report*))
      (and report (every #'rove:passedp report))))

  (defun check-test-op (system expected &key update)
    (let ((rove:*update-snapshots* update)
          (rove:*default-reporter* :none)
          (rove/core/suite:*last-suite-report* nil))
      (let ((failure (handler-case
                         (rove/core/suite/file::call-with-fresh-asdf-cache
                          (lambda ()
                            (asdf:test-system system)
                            nil))
                       ((or uiop:parameter-error file-error) (condition) condition))))
        (rove:ok (and (null failure)
                      rove/core/suite:*last-suite-report*
                      (eql expected (fixture-passed-p)))
                 (when failure (princ-to-string failure))))))

  (defparameter *snapshot-checks*
    "(eval-when (:compile-toplevel)
       (incf rove/tests/update-snapshots-in-test-op::*fixture-compilations*))
(deftest checks
  (ok (matches \"actual\" \"old\"))
  (ok (equal \"stale\" (identity \"replacement\"))))")

  (defun check-rewritten-literals (file)
    (let ((source (uiop:read-file-string file)))
      (rove:ok (search "(matches \"actual\" \"actual\")" source))
      (rove:ok (search "(equal \"replacement\" (identity \"replacement\"))" source))))

  (defun backdate-source (file)
    (let ((date (1- (sb-posix:stat-mtime (sb-posix:stat file)))))
      (sb-posix:utime file date date)))

  (defun check-test-op-update (inferred)
    (call-with-test-op-fixture
     *snapshot-checks*
     (lambda (system definition source fasl)
       (declare (ignore definition))
       (let ((*fixture-compilations* 0))
         (check-test-op system nil)
         (rove:ok (= 1 *fixture-compilations*))
         (backdate-source source)
         (check-test-op system nil)
         (rove:ok (= 1 *fixture-compilations*))
         (rove:ok (probe-file fasl))
         (check-test-op system t :update t)
         (check-rewritten-literals source)
         (when (uiop:version< (asdf:asdf-version) "3.3")
           (sleep 1.1d0))
         (let ((updated (rove/tests/snapshot::fixture-bytes source))
               (date (file-write-date source)))
           (check-test-op system t)
           (rove:ok (equalp updated (rove/tests/snapshot::fixture-bytes source)))
           (rove:ok (eql date (file-write-date source)))
           (let ((compilations *fixture-compilations*))
             (check-test-op system t)
             (rove:ok (= compilations *fixture-compilations*))))))
     :inferred inferred))

  (defun load-roswell-main ()
    (let* ((existing (find-package "ROS"))
           (package (or existing (make-package "ROS" :use nil))))
      (unwind-protect
           (progn
             (unless existing
               (let ((ensure-asdf (intern "ENSURE-ASDF" package))
                     (getenv (intern "GETENV" package)))
                 (export (list ensure-asdf getenv) package)
                 (setf (fdefinition ensure-asdf) (constantly t)
                       (fdefinition getenv) #'uiop:getenv)))
             (with-open-file (script (asdf:system-relative-pathname "rove" "roswell/rove.ros"))
               (read-line script)
               (load script))
             (find-symbol "MAIN" "ROS.SCRIPT.ROSWELL/ROVE.3697685121"))
        (unless existing
          (delete-package package)))))

  (defun run-roswell-main (definition)
    (let ((main (load-roswell-main))
          (quit (fdefinition 'uiop:quit))
          (rove:*default-reporter* :none)
          (rove/core/suite:*last-suite-report* nil))
      (unwind-protect
           (block cli
             (setf (fdefinition 'uiop:quit)
                   (lambda (&optional status &rest options)
                     (declare (ignore options))
                     (return-from cli (and (eql 0 status) (fixture-passed-p)))))
             (rove/core/suite/file::call-with-fresh-asdf-cache
              (lambda ()
                (funcall main "--update-snapshots" (namestring definition))
                nil)
              :override-forcing t))
        (setf (fdefinition 'uiop:quit) quit))))

  (rove:deftest update-snapshots-in-test-op
    (rove:testing "An existing FASL for a regular system"
      (check-test-op-update nil))
    (rove:testing "An existing FASL for a package-inferred subsystem"
      (check-test-op-update t))
    (rove:testing "Roswell main reports success"
      (call-with-test-op-fixture
       *snapshot-checks*
       (lambda (system definition source fasl)
         (declare (ignore fasl))
         (check-test-op system nil)
         (rove:ok (run-roswell-main definition))
         (check-rewritten-literals source))))
    (rove:testing "A reader conditional leaves the assertion failed and the file unchanged"
      (call-with-test-op-fixture
       "(deftest checks (ok (matches (progn #-nil \"actual\") \"old\")))"
       (lambda (system definition source fasl)
         (declare (ignore definition fasl))
         (let ((before (rove/tests/snapshot::fixture-bytes source)))
           (check-test-op system nil :update t)
           (rove:ok (equalp before (rove/tests/snapshot::fixture-bytes source)))))))))
