(defsystem "rove"
  :class :package-inferred-system
  :version "0.10.0"
  :author "Eitaro Fukamachi"
  :license "BSD 3-Clause"
  :depends-on ("rove/main")
  :description "Yet another testing framework intended to be a successor of Prove"
  :in-order-to ((test-op (test-op "rove/tests"))))

(defsystem "rove/misc/stream"
  :depends-on #-sbcl ("trivial-gray-streams") #+sbcl ()
  :components
  ((:file "misc/stream")))

(defsystem "rove/cli"
  :depends-on ("rove")
  :components
  ((:file "cli")))

(defsystem "rove/tests"
  :class :package-inferred-system
  :depends-on ("rove"
               "bordeaux-threads"
               "cl-ppcre"
               "trivial-gray-streams"
               "rove/tests/main"
               "rove/tests/atom-and-env"
               "rove/tests/marks"
               "rove/tests/no-suite-warning"
               "rove/tests/two-packages-in-file"
               "rove/tests/hidden-test-package"
               "rove/tests/summary"
               "rove/tests/suite-plan-mismatch"
               "rove/tests/summary-deftest-names"
               "rove/tests/quiet-reporter"
               "rove/tests/thread-output"
               "rove/tests/print-case"
               "rove/tests/quiet-line-start"
               "rove/tests/cli-entry"
               "rove/tests/cli-help"
               "rove/tests/cli-json"
               "rove/tests/cli-junit"
               "rove/tests/cli-select"
               "rove/tests/cli-target"
               "rove/tests/cli-target-lisp"
               "rove/tests/cli-target-multiple"
               "rove/tests/cli-test-op-options"
               "rove/tests/cli-bare-system-target"
               "rove/tests/cli-rerun"
               "rove/tests/rerun-after-quit"
               "rove/tests/cli-bail"
               "rove/tests/bail-inner-run"
               "rove/tests/cli-randomize"
               "rove/tests/run-logic-in-core"
               "rove/tests/github-annotations"
               "rove/tests/broken-condition-report"
               "rove/tests/agent-default-reporter"
               "rove/tests/rove-ros-exit-codes"
               "rove/tests/rove-command"
               "rove/tests/installer-fixes"
               "rove/tests/current-behavior"
               "rove/tests/run-test-hooks"
               "rove/tests/suite-around"
               "rove/tests/system-hooks"
               "rove/tests/aggregate-system"
               "rove/tests/cheaper-ok"
               "rove/tests/drop-cl-ppcre"
               "rove/tests/drop-dissect"
               "rove/tests/drop-bordeaux-threads"
               "rove/tests/thread-assertions"
               "rove/tests/stream-write-string"
               "rove/tests/nested-failing"
               "rove/tests/model"
               "rove/tests/snapshot"
               "rove/tests/update-snapshots-in-test-op"
               "rove/tests/literal-expectations"
               "rove/tests/junit-outside"
               "rove/tests/report")
  :perform (test-op (o c) (symbol-call :rove/tests/main :run-all-tests)))
