(defpackage :rove/tests/main
  (:use :cl))
(in-package :rove/tests/main)

(rove:deftest example-test
  42)

(defun testing-returns-the-body-result ()
  (let ((expected 300)
        (actual (rove:testing "hello" 100 200 300)))
    (assert (equal expected actual))))

(defun run-test-returns-the-body-result ()
  (let ((expected 42)
        (actual (nth-value 1 (rove:run-test 'example-test :style :none))))
    (assert (equal expected actual))))

(rove:deftest test-failing-with-all-failures
  (rove:testing "failing block where all assertions fail (should pass)"
    (rove:failing "TODO: implement feature X"
      (rove:ok (= 1 0))
      (rove:ok (char= #\a #\b)))))

(rove:deftest test-failing-with-unexpected-success
  (rove:testing "failing block where assertions pass (should fail)"
    (rove:failing "This should fail but doesn't"
      (rove:ok (= 1 1)))))

(rove:deftest test-failing-with-mixed-results
  (rove:testing "failing block with mixed results (should fail because some pass)"
    (rove:failing "Mixed results"
      (rove:ok (= 1 1))
      (rove:ok (= 1 0)))))

(rove:deftest test-failing-with-no-assertions
  (rove:testing "failing block with no assertions (should fail)"
    (rove:failing "Empty block"
      nil)))

(defun system-packages-finds-a-package-recorded-under-its-fasl ()
  ;; What RESOLVE-FILE records when it cannot map a fasl back to its source
  ;; file: the fasl's own pathname with the source type.
  (let* ((component (first (asdf:component-children
                            (asdf:find-system "rove/tests/marks"))))
         (fasl (first (asdf:output-files (asdf:make-operation 'asdf:compile-op)
                                         component)))
         (package (find-package :rove/tests/marks))
         (rove/core/suite/file::*file-package* (make-hash-table :test 'equal)))
    (setf (rove/core/suite/file:file-package (uiop:lispize-pathname fasl))
          package)
    (assert (equal (list package)
                   (rove/core/suite/file::system-packages
                    (asdf:find-system "rove/tests"))))))

(defun run-all-tests ()
  (testing-returns-the-body-result)
  (run-test-returns-the-body-result)
  (assert (rove:run :rove/tests/atom-and-env))
  (assert (rove:run :rove/tests/literal-expectations))
  (system-packages-finds-a-package-recorded-under-its-fasl)
  (assert (rove:run :rove/tests/current-behavior))
  (assert (rove:run :rove/tests/run-test-hooks))
  (assert (rove:run :rove/tests/suite-around))
  (assert (rove:run :rove/tests/system-hooks))
  (assert (rove:run :rove/tests/aggregate-system))
  (assert (rove:run :rove/tests/cheaper-ok))
  (assert (rove:run :rove/tests/drop-cl-ppcre))
  (assert (rove:run :rove/tests/drop-dissect))
  #+sbcl
  (assert (rove:run :rove/tests/drop-bordeaux-threads))
  #+sbcl
  (assert (rove:run :rove/tests/thread-assertions))
  (assert (rove:run :rove/tests/stream-write-string))
  (assert (rove:run :rove/tests/nested-failing))
  (assert (rove:run :rove/tests/model))
  (assert (rove:run :rove/tests/marks))
  (assert (rove:run :rove/tests/parametrize))
  (assert (rove:run :rove/tests/no-suite-warning))
  (assert (rove:run :rove/tests/deleted-deftests))
  (assert (rove:run :rove/tests/two-packages-in-file))
  (assert (rove:run :rove/tests/hidden-test-package))
  (assert (rove:run :rove/tests/summary))
  (assert (rove:run :rove/tests/suite-plan-mismatch))
  (assert (rove:run :rove/tests/partial-selection-plan))
  (assert (rove:run :rove/tests/summary-deftest-names))
  (assert (rove:run :rove/tests/quiet-reporter))
  (assert (rove:run :rove/tests/run-test-total))
  #+sbcl
  (assert (rove:run :rove/tests/thread-output))
  (assert (rove:run :rove/tests/print-case))
  (assert (rove:run :rove/tests/quiet-line-start))
  (assert (rove:run :rove/tests/cli-entry))
  (assert (rove:run :rove/tests/cli-help))
  (assert (rove:run :rove/tests/cli-json))
  (assert (rove:run :rove/tests/cli-junit))
  (assert (rove:run :rove/tests/cli-select))
  (assert (rove:run :rove/tests/cli-target))
  (assert (rove:run :rove/tests/cli-target-lisp))
  (assert (rove:run :rove/tests/unlisted-test-file))
  (assert (rove:run :rove/tests/cli-target-multiple))
  (assert (rove:run :rove/tests/cli-test-op-options))
  (assert (rove:run :rove/tests/cli-bare-system-target))
  (assert (rove:run :rove/tests/cli-rerun))
  (assert (rove:run :rove/tests/rerun-after-quit))
  (assert (rove:run :rove/tests/cli-bail))
  (assert (rove:run :rove/tests/bail-inner-run))
  (assert (rove:run :rove/tests/cli-randomize))
  (assert (rove:run :rove/tests/run-logic-in-core))
  (assert (rove:run :rove/tests/github-annotations))
  (assert (rove:run :rove/tests/broken-condition-report))
  (assert (rove:run :rove/tests/swallowed-errors))
  (assert (rove:run :rove/tests/teardown-body-error))
  #+sbcl
  (assert (rove:run :rove/tests/backtrace))
  (assert (rove:run :rove/tests/agent-default-reporter))
  (assert (rove:run :rove/tests/rove-ros-exit-codes))
  (assert (rove:run :rove/tests/rove-command))
  #+(and sbcl unix)
  (assert (rove:run :rove/tests/installer-fixes))
  (assert (rove:run :rove/tests/snapshot))
  (assert (rove:run :rove/tests/report))
  (assert (rove:run :rove/tests/junit-outside))
  #+sbcl
  (assert (rove:run :rove/tests/update-snapshots-in-test-op)))
