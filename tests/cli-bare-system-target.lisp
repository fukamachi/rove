(defpackage #:rove/tests/cli-bare-system-target
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:write-fixture-source)
  (:import-from #:rove/tests/cli-target
                #:invoke-cli))
(in-package #:rove/tests/cli-bare-system-target)

(defvar *pass* t)
(defvar *runs* nil)

(defun call-with-unregistered-project (function &optional (suffix "/tests"))
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore package source))
     (let* ((root (uiop:ensure-directory-pathname (make-pathname :type nil :defaults definition)))
            (definition (merge-pathnames (file-namestring definition) root))
            (system (concatenate 'string name suffix))
            (test-package (concatenate 'string system "/x"))
            (*runs* nil))
       (unwind-protect
            (progn
              (with-open-file (stream (ensure-directories-exist definition) :direction :output)
                (format stream "(asdf:defsystem ~S :in-order-to ((asdf:test-op (asdf:test-op ~S))))~%"
                        name system)
                (format stream "(asdf:defsystem ~S :depends-on (\"rove\") :components ((:file \"tests/x\")) :perform (asdf:test-op (op system) (declare (ignore op)) (rove:run system)))~%"
                        system))
              (write-fixture-source
               (ensure-directories-exist (merge-pathnames "tests/x.lisp" root))
               (string-upcase test-package)
               "(deftest one
                  (push :one rove/tests/cli-bare-system-target::*runs*)
                  (ok rove/tests/cli-bare-system-target::*pass*))
                (deftest two
                  (push :two rove/tests/cli-bare-system-target::*runs*)
                  (ok t))")
              (uiop:with-current-directory (root)
                (ok (null (asdf:find-system name nil)))
                (funcall function name system test-package definition)))
         (asdf:clear-system system)
         (when (find-package (string-upcase test-package))
           (delete-package (string-upcase test-package)))
         (uiop:delete-directory-tree root :validate t))))))

(defun check-cli-run (arguments expected-status expected-runs)
  (multiple-value-bind (status output errors) (apply #'invoke-cli arguments)
    (declare (ignore output))
    (ok (= expected-status status) errors)
    (ok (equal expected-runs (reverse *runs*)))))

(deftest bare-system-target
  (dolist (explicit-p '(nil t))
    (dolist (*pass* '(t nil))
      (call-with-unregistered-project
       (lambda (name system package definition)
         (declare (ignore name package))
         (check-cli-run (if explicit-p
                            (list "--system" (file-namestring definition) system)
                            (list system))
                        (if *pass* 0 1) '(:one :two)))))))

(deftest bare-system-without-default-test-system
  (call-with-unregistered-project
   (lambda (name system package definition)
     (declare (ignore system package definition))
     (check-cli-run (list name) 0 '(:one :two)))
   "/checks"))

(deftest package-deftest-file-and-multiple-targets
  (dolist (kind '(:package :deftest :asd :multiple))
    (call-with-unregistered-project
     (lambda (name system package definition)
       (declare (ignore name))
       (let ((deftest (concatenate 'string package "::one")))
         (ecase kind
           (:package (check-cli-run (list package) 0 '(:one :two)))
           (:deftest (check-cli-run (list deftest) 0 '(:one)))
           (:asd (check-cli-run (list (file-namestring definition)) 0 '(:one :two)))
           (:multiple (check-cli-run (list system deftest) 0 '(:one :two)))))))))

(deftest unknown-target-after-loading-definition
  (dolist (suffix '("/tests" "/checks"))
    (call-with-unregistered-project
     (lambda (name system package definition)
       (declare (ignore name system package))
       (let ((target "missing-system-or-package"))
         (multiple-value-bind (status output errors) (invoke-cli target)
           (declare (ignore output))
           (ok (= 2 status))
           (ok (search target errors))
           (ok (search (namestring (truename definition)) errors))
           (ok (null *runs*)))))
     suffix)))
