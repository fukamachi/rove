(defpackage #:rove/tests/summary
  (:use #:cl #:rove))
(in-package #:rove/tests/summary)

;; The fixture systems are loaded by RUN, not imported here,
;; so running this package does not run them.

(defun run-fixture (system style)
  (let ((*enable-colors* nil)
        (passedp nil))
    (values (with-output-to-string (*standard-output*)
              (setf passedp (run system :style style)))
            passedp)))

(deftest count-deftests-in-a-package
  (multiple-value-bind (output passedp)
      (run-fixture :rove/tests/summary/fixture/pass :spec)
    (ok passedp)
    (ok (search "3 tests completed" output))
    (ok (search "All 3 tests passed." output)))
  (ok (search "3 tests completed"
              (run-fixture :rove/tests/summary/fixture/pass :dot))))

(deftest name-failed-deftests
  (multiple-value-bind (output passedp)
      (run-fixture :rove/tests/summary/fixture/fail :spec)
    (ng passedp)
    (ok (search "2 of 3 tests failed" output))
    (ok (search "- rove/core/test::failing" output))
    (ok (search "- rove/tests/summary/fixture/fail::bad-plan" output))))

(deftest count-deftests-across-packages
  (multiple-value-bind (output passedp)
      (run-fixture :rove/tests/summary/fixture :spec)
    (ng passedp)
    (ok (search "2 of 6 tests failed" output))))
