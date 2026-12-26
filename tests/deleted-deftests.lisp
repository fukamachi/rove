(defpackage #:rove/tests/deleted-deftests
  (:use #:cl #:rove)
  (:import-from #:rove/tests/no-suite-warning))
(in-package #:rove/tests/deleted-deftests)

(defvar *events* nil)
(defvar *reload* nil)

(defun write-checks (root file package body)
  (rove/tests/no-suite-warning::write-fixture-package root file package body))

(defun rewrite-checks (root file package body)
  (sleep 1.1)
  (let ((path (merge-pathnames file root)))
    (when (probe-file path)
      (delete-file path)))
  (write-checks root file package body))

(defun deftest-results (results)
  (loop for result in results
        when (typep result 'rove:test)
          append (if (rove/core/result:test-definition result)
                     (list result)
                     (deftest-results (rove:test-results result)))))

(defun call-fixture-operation (function &rest arguments)
  (rove/core/suite/file::call-with-fresh-asdf-cache
   (lambda () (apply function arguments))
   :override-forcing t))

(defun run-fixture (system)
  (call-fixture-operation #'rove/tests/no-suite-warning::run-fixture system))

(defun run-checks (system expected passed)
  (let ((*events* nil)
        (results nil))
    (multiple-value-bind (result warnings)
        (rove/tests/no-suite-warning::warnings-during
         (lambda ()
           (multiple-value-bind (passed results-value)
               (run-fixture system)
             (setf results results-value)
             passed)))
      (ok (= (length expected) (length (deftest-results results))))
      (ok (eq result passed))
      (ok (equal (sort *events* #'string<) expected))
      (ok (eq (null expected)
              (not (null (rove/tests/no-suite-warning::no-test-warnings warnings))))))))

(deftest deleted-deftests
  (uiop:with-temporary-file (:pathname marker :prefix "rove-deleted-")
    (let* ((root (merge-pathnames (format nil "~A/" (pathname-name marker))
                                  (uiop:pathname-directory-pathname marker)))
           (system "rove-deleted-fixture")
           (asdf:*central-registry* (cons root asdf:*central-registry*))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq))
           (keep "(rove:deftest keep (push \"keep\" rove/tests/deleted-deftests::*events*) (rove:ok t))")
           (gone "(rove:deftest gone (push \"gone\" rove/tests/deleted-deftests::*events*) (rove:ok nil))"))
      (unwind-protect
           (progn
             (rove/tests/no-suite-warning::write-fixture
              root "rove-deleted-fixture.asd"
              "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file \"checks\")))" system)
             (write-checks root "checks.lisp" system (format nil "~A~%~A" keep gone))
             (run-checks system '("gone" "keep") nil)
             (rewrite-checks root "checks.lisp" system keep)
             (run-checks system '("keep") t)
             (rewrite-checks root "checks.lisp" system "")
             (run-checks system nil nil)
             (let ((results nil))
               (rove/tests/no-suite-warning::warnings-during
                (lambda ()
                  (setf results (nth-value 1 (run-fixture system)))))
               (ok (null (rove:test-results (first results))))))
        (asdf:clear-system system)
        (when (find-package (string-upcase system))
          (delete-package (find-package (string-upcase system))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(deftest reload-operations
  (uiop:with-temporary-file (:pathname marker :prefix "rove-deleted-ops-")
    (let* ((root (merge-pathnames (format nil "~A/" (pathname-name marker))
                                  (uiop:pathname-directory-pathname marker)))
           (system "rove-deleted-ops")
           (leaf "rove-deleted-ops/checks")
           (asdf:*central-registry* (cons root asdf:*central-registry*))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq))
           (one "(rove:deftest one (push \"one\" rove/tests/deleted-deftests::*events*) (rove:ok t))")
           (two "(rove:deftest two (push \"two\" rove/tests/deleted-deftests::*events*) (rove:ok t))"))
      (unwind-protect
           (progn
             (rove/tests/no-suite-warning::write-fixture
              root "rove-deleted-ops.asd"
              "(asdf:defsystem ~S :class :package-inferred-system :depends-on (~S))" system leaf)
             (write-checks root "checks.lisp" leaf (format nil "~A~%~A" one two))
             (run-checks system '("one" "two") t)
             (rewrite-checks root "checks.lisp" leaf two)
             (call-fixture-operation #'asdf:operate 'asdf:compile-op leaf :force t)
             (ok (rove:get-test (find-symbol "ONE" (string-upcase leaf))))
             (call-fixture-operation #'asdf:load-system leaf :force t)
             (run-checks system '("two") t)
             (rewrite-checks root "checks.lisp" leaf one)
             (call-fixture-operation #'asdf:operate 'asdf:load-source-op leaf :force t)
             (ok (null (rove:get-test (find-symbol "TWO" (string-upcase leaf)))))
             (rewrite-checks root "checks.lisp" leaf "")
             (call-fixture-operation #'asdf:load-system leaf :force t)
             (run-checks system nil nil))
        (dolist (name (list leaf system))
          (asdf:clear-system name)
          (when (find-package (string-upcase name))
            (delete-package (find-package (string-upcase name)))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(deftest keep-other-definitions
  (uiop:with-temporary-file (:pathname marker :prefix "rove-deleted-other-")
    (let* ((root (merge-pathnames (format nil "~A/" (pathname-name marker))
                                  (uiop:pathname-directory-pathname marker)))
           (system "rove-deleted-other")
           (asdf:*central-registry* (cons root asdf:*central-registry*))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq))
           (one "(rove:deftest one (push \"one\" rove/tests/deleted-deftests::*events*) (rove:ok t))")
           (two "(rove:deftest two (push \"two\" rove/tests/deleted-deftests::*events*) (rove:ok t))")
           (three "(defmacro make-test () '(rove:deftest three (push \"three\" rove/tests/deleted-deftests::*events*) (rove:ok t))) (make-test)"))
      (unwind-protect
           (progn
             (rove/tests/no-suite-warning::write-fixture
              root "rove-deleted-other.asd"
              "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file \"a\") (:file \"b\")))" system)
             (write-checks root "a.lisp" system (format nil "~A~%~A" one three))
             (write-checks root "b.lisp" system two)
             (run-checks system '("one" "three" "two") t)
             (rewrite-checks root "a.lisp" system
                             "(eval-when (:compile-toplevel) (error \"Compile error\"))")
             (ok (handler-case (progn (call-fixture-operation #'asdf:load-system system) nil)
                   (error () t)))
             (ok (rove:get-test (find-symbol "ONE" (string-upcase system))))
             (ok (rove:get-test (find-symbol "THREE" (string-upcase system))))
             (rewrite-checks root "a.lisp" system (format nil "~A~%(error \"Load error\")" three))
             (ok (handler-case (progn (call-fixture-operation #'asdf:load-system system) nil)
                   (error () t)))
             (ok (rove:get-test (find-symbol "ONE" (string-upcase system))))
             (ok (rove:get-test (find-symbol "TWO" (string-upcase system))))
             (rewrite-checks root "a.lisp" system three)
             (rewrite-checks root "b.lisp" system (format nil "~A~%~A" one two))
             (run-checks system '("one" "three" "two") t)
             (rewrite-checks root "b.lisp" system two)
             (run-checks system '("three" "two") t)
             (rewrite-checks root "b.lisp" system (format nil "~A~%~A" one two))
             (run-checks system '("one" "three" "two") t)
             (let ((*package* (find-package (string-upcase system))))
               (eval (read-from-string one)))
             (rewrite-checks root "b.lisp" system two)
             (run-checks system '("one" "three" "two") t))
        (asdf:clear-system system)
        (when (find-package (string-upcase system))
          (delete-package (find-package (string-upcase system))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(deftest nested-reload
  (uiop:with-temporary-file (:pathname marker :prefix "rove-deleted-nested-")
    (let* ((root (merge-pathnames (format nil "~A/" (pathname-name marker))
                                  (uiop:pathname-directory-pathname marker)))
           (system "rove-deleted-nested")
           (asdf:*central-registry* (cons root asdf:*central-registry*))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq))
           (keep "(rove:deftest keep (push \"keep\" rove/tests/deleted-deftests::*events*) (rove:ok t))"))
      (unwind-protect
           (progn
             (rove/tests/no-suite-warning::write-fixture
              root "rove-deleted-nested.asd"
              "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file \"checks\")))" system)
             (write-checks root "checks.lisp" system
                           (format nil "(rove:deftest reload (funcall rove/tests/deleted-deftests::*reload*) (rove:ok t))~%
                                        (rove:deftest gone (rove:ok nil))~%~A" keep))
             (let ((*reload* (lambda ()
                               (let ((*reload* nil))
                                 (rewrite-checks root "checks.lisp" system keep)
                                 (assert (run-fixture system))))))
               (ok (run-fixture system)))
             (run-checks system '("keep") t))
        (asdf:clear-system system)
        (when (find-package (string-upcase system))
          (delete-package (find-package (string-upcase system))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
