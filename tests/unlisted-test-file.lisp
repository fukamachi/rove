(defpackage #:rove/tests/unlisted-test-file
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-target
                #:call-with-target-project
                #:invoke-cli
                #:*events*
                #:*pass*))
(in-package #:rove/tests/unlisted-test-file)

(deftest unlisted-file-dependencies
  (dolist (explicit-p '(nil t))
    (dolist (*pass* '(t nil))
      (call-with-target-project
       t
       (lambda (system foo bar)
         (declare (ignore bar))
         (let ((root (asdf:system-source-directory system))
               (extra (string-upcase (concatenate 'string system "/extra")))
               (*events* nil))
           (unwind-protect
                (progn
                  (with-open-file (stream (merge-pathnames "tests/foo.lisp" root)
                                          :direction :output :if-exists :append)
                    (format stream "~%(defpackage ~S (:use #:cl #:rove ~S))~%(in-package ~S)~%"
                            extra (string-upcase foo) extra)
                    (write-line "(deftest dependency-test (push :dependency rove/tests/cli-target::*events*) (ok nil))" stream))
                  (with-open-file (stream (merge-pathnames "tests/extra.lisp" root)
                                          :direction :output)
                    (format stream "(defpackage ~S (:use #:cl #:rove ~S))~%(in-package ~S)~%"
                            extra (string-upcase foo) extra)
                    (write-line "(deftest extra (push :extra rove/tests/cli-target::*events*) (ok rove/tests/cli-target::*pass*))" stream))
                  (uiop:with-current-directory (root)
                    (dotimes (run 2)
                      (setf *events* nil)
                      (multiple-value-bind (status output errors)
                          (apply #'invoke-cli "tests/extra.lisp"
                                 (when explicit-p (list "--system" system)))
                        (declare (ignore output))
                        (ok (= (if *pass* 0 1) status) errors))
                      (ok (equal '(:extra) *events*))))
                  (ok (find-package (string-upcase (concatenate 'string system "/code")))))
             (when (find-package extra) (delete-package extra)))))))))

(deftest direct-and-missing-dependency
  (dolist (inferred-p '(nil t))
    (dolist (kind '(:direct :no-package :warning :prelude :missing))
      (call-with-target-project
       inferred-p
       (lambda (system foo bar)
         (declare (ignore foo bar))
         (let ((root (asdf:system-source-directory system))
               (extra (string-upcase (concatenate 'string system "/extra")))
               (missing (string-upcase (concatenate 'string system "/missing"))))
           (unwind-protect
                (progn
                  (with-open-file (stream (merge-pathnames "tests/extra.lisp" root)
                                          :direction :output)
                    (when (eq kind :prelude)
                      (format stream "(make-package ~S :use '(\"CL\"))~%" missing))
                    (unless (eq kind :no-package)
                      (format stream "(defpackage ~S (:use #:cl #:rove~@[ ~S~]))~%(in-package ~S)~%"
                              extra (when (member kind '(:missing :prelude)) missing) extra))
                    (when (eq kind :warning)
                      (write-line "(defun warning-fixture () unknown-variable)" stream))
                    (write-line "(rove:deftest extra (rove:ok t))" stream))
                  (uiop:with-current-directory (root)
                    (multiple-value-bind (status output errors)
                        (invoke-cli "tests/extra.lisp")
                      (declare (ignore output))
                      (ok (= (if (eq kind :missing) 2 0) status) errors)
                      (when (eq kind :missing)
                        (ok (search missing errors :test #'char-equal))))))
             (when (find-package extra) (delete-package extra))
             (when (find-package missing) (delete-package missing))
             (when (eq kind :no-package)
               (rove/core/suite/package::remove-test 'cl-user::extra)))))))))
