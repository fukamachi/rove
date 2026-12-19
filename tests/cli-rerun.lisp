(defpackage #:rove/tests/cli-rerun
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:cli-total
                #:read-cli-log
                #:write-fixture-definition
                #:write-fixture-source))
(in-package #:rove/tests/cli-rerun)

(defun rerun-cli (&rest arguments)
  (multiple-value-bind (status output errors) (apply #'capture-cli arguments)
    (or (read-cli-log output) (read-cli-log errors))
    (values status output errors)))

(deftest cli-rerun
  (testing "A repeated failure is written once and still counts in TOTAL"
    (call-with-cli-fixture
     (lambda (name package source definition)
       (write-fixture-source source package "(deftest fails (ok nil)) (deftest passes (ok t))")
       (write-fixture-definition definition name `(rove:run ,name) `(rove:run ,name))
       (uiop:with-temporary-file (:pathname path)
         (multiple-value-bind (status output)
             (rerun-cli (namestring definition) "--failed-file" (namestring path))
           (ok (= 1 status))
           (ok (search "TOTAL 4 tests: 2 passed, 2 failed" output))
           (ok (equal (list (format nil "~A::fails" name)) (uiop:read-file-lines path)))))))))

(defvar *events* nil)
(defvar *fixed* nil)

(deftest rerun-preserves-suite-lifecycle
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore definition))
     (write-fixture-source
      source package
      "(setup (push :setup rove/tests/cli-rerun::*events*))
       (defhook log-before :before (push :before rove/tests/cli-rerun::*events*))
       (defhook log-after :after (push :after rove/tests/cli-rerun::*events*))
       (teardown (push :teardown rove/tests/cli-rerun::*events*))
       (deftest other (push :other rove/tests/cli-rerun::*events*) (ok t))
       (deftest selected
         (push :selected rove/tests/cli-rerun::*events*)
         (ok rove/tests/cli-rerun::*fixed*))")
     (uiop:with-temporary-file (:pathname path)
       (let ((target (namestring source)) (file (namestring path)))
         (with-open-file (stream path :direction :output :if-exists :supersede)
           (format stream "~A::selected~%~:*~A::selected~%" name))
         (dolist (fixed '(nil t))
           (let ((*events* nil) (*fixed* fixed))
             (multiple-value-bind (status output errors)
                 (rerun-cli target "--rerun" file "--failed-file" file "--durations" "2")
               (ok (= (if fixed 0 1) status))
               (ok (equal "" errors))
               (ok (search (if fixed "TOTAL 1 tests: 1 passed, 0 failed"
                                    "TOTAL 1 tests: 0 passed, 1 failed")
                           (or (cli-total output) "")))
               (ok (search (format nil "DURATION ~A::selected " name) output))
               (ok (equal '(:setup :before :selected :after :teardown) (reverse *events*)))
               (ok (equal (unless fixed (list (format nil "~A::selected" name)))
                          (uiop:read-file-lines path)))))))))))

(deftest empty-missing-and-unknown-rerun
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore definition))
     (write-fixture-source source package
                           "(deftest fails (push :body rove/tests/cli-rerun::*events*) (ok nil))")
     (uiop:with-temporary-file (:pathname path)
       (let ((*events* nil)
             (target (namestring source))
             (file (namestring path)))
         (ok (= 0 (rerun-cli target "--rerun" file)))
         (ok (null *events*))
         (with-open-file (stream path :direction :output :if-exists :supersede)
           (format stream "~A::fails~%" name))
         (multiple-value-bind (status output errors)
             (rerun-cli target "--rerun" file "--marks" ":excluded")
           (declare (ignore output))
           (ok (= 2 status))
           (ok (search "No tests match" errors)))
         (with-open-file (stream path :direction :output :if-exists :append)
           (format stream "~A::missing~%" name))
         (multiple-value-bind (status output errors) (rerun-cli target "--rerun" file)
           (declare (ignore output))
           (ok (= 2 status))
           (ok (and (= 1 (count #\Newline errors)) (search "::missing" errors)))
           (ok (equal '(:body) *events*)))
         (delete-file path)
         (multiple-value-bind (status output errors) (rerun-cli target "--rerun" file)
           (ok (= 2 status))
           (ok (equal "" output))
           (ok (and (= 1 (count #\Newline errors)) (search file errors)))))))))

(deftest failure-outside-deftest-reruns-all
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore definition))
     (write-fixture-source
      source package
      "(ok rove/tests/cli-rerun::*fixed*)
       (deftest fails
         (push :fails rove/tests/cli-rerun::*events*)
         (ok rove/tests/cli-rerun::*fixed*))
       (deftest passes (push :passes rove/tests/cli-rerun::*events*) (ok t))")
     (uiop:with-temporary-file (:pathname path)
       (let ((target (namestring source))
             (file (namestring path))
             (*events* nil))
         (ok (= 1 (rerun-cli target "--failed-file" file)))
         (let ((lines (uiop:read-file-lines path)))
           (ok (= 2 (length lines)))
           (ok (member (format nil "~A::fails" name) lines :test #'equal)))
         (let ((*events* nil) (*fixed* t))
           (ok (= 0 (rerun-cli target "--rerun" file)))
           (ok (equal '(:passes :fails) *events*))))))))

(deftest readme-shows-run-and-rerun
  (let* ((readme (asdf:system-relative-pathname "rove" "README.markdown"))
         (lines (uiop:read-file-lines readme))
         (run (position "  --eval '(rove/cli:main)' --end-toplevel-options my-app/tests --failed-file failed-tests.txt"
                        lines :test #'equal))
         (rerun (position "  --eval '(rove/cli:main)' --end-toplevel-options my-app/tests --rerun failed-tests.txt"
                          lines :test #'equal)))
    (ok (and run rerun (< run rerun)))))

(deftest unknown-name-takes-precedence-over-a-failed-test-op
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package "(deftest fails (ok nil))")
     (write-fixture-definition definition name `(assert (rove:run ,name)))
     (uiop:with-temporary-file (:pathname path)
       (with-open-file (stream path :direction :output :if-exists :supersede)
         (format stream "~A::fails~%~A::unknown~%" name name))
       (multiple-value-bind (status output errors)
           (rerun-cli (namestring definition) "--rerun" (namestring path))
         (declare (ignore output))
         (ok (= 2 status))
         (ok (and (= 1 (count #\Newline errors)) (search "::unknown" errors))))))))

#+sbcl
(deftest failed-file-reflects-resolved-snapshots
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore definition))
     (write-fixture-source
      source package
      "(deftest updated (ok (matches \"actual\" \"stale\")))
       (deftest expected-mismatch
         (failing \"expected to fail\" (ok (matches \"actual\" \"stale\"))))
       (deftest conflicting-snapshots
         (dolist (value '(\"one\" \"two\"))
           (ok (matches value \"stale\"))))")
     (uiop:with-temporary-file (:pathname fasl :type "fasl")
       (compile-file source :output-file fasl)
       (uiop:with-temporary-file (:pathname driver :type "lisp")
         (with-open-file (stream driver :direction :output :if-exists :supersede)
           (format stream "(load ~S)~%(rove:run-suite (find-package ~S))~%" fasl package))
         (uiop:with-temporary-file (:pathname path)
           (let ((rove:*update-snapshots* t))
             (multiple-value-bind (status output errors)
                 (rerun-cli (namestring driver) "--failed-file" (namestring path))
               (ok (= 1 status) errors)
               (ok (search "TOTAL 3 tests: 2 passed, 1 failed" output))
               (ok (equal (list (format nil "~A::conflicting-snapshots" name))
                          (uiop:read-file-lines path)))))))))))

(deftest failed-file-ignores-nested-runs
  (call-with-cli-fixture
   (lambda (inner-name inner-package inner-source inner-definition)
     (write-fixture-source inner-source inner-package "(deftest inner (ok nil))")
     (write-fixture-definition inner-definition inner-name)
     (asdf:load-asd inner-definition)
     (call-with-cli-fixture
      (lambda (name package source definition)
        (declare (ignore definition))
        (asdf:load-system inner-name)
        (write-fixture-source
         source package
         (format nil "(deftest outer
                        (ok (not (rove:run ~S :style :none)))
                        (ok (not (rove:run-test (find-symbol \"INNER\" ~S) :style :none)))
                        (ok rove/tests/cli-rerun::*fixed*))"
                 inner-name inner-package))
        (uiop:with-temporary-file (:pathname path)
          (let ((target (namestring source)) (file (namestring path)))
            (ok (= 1 (rerun-cli target "--failed-file" file)))
            (ok (equal (list (format nil "~A::outer" name)) (uiop:read-file-lines path)))
            (let ((*fixed* t))
              (ok (= 0 (rerun-cli target "--rerun" file "--failed-file" file)))
              (ok (null (uiop:read-file-lines path)))))))))))
