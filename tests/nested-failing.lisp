(defpackage #:rove/tests/nested-failing
  (:use #:cl #:rove)
  (:import-from #:rove/tests/quiet-reporter #:call-with-fixture #:capture-run)
  (:import-from #:rove/tests/cli-entry #:read-cli-log)
  (:import-from #:rove/tests/cli-json #:read-json-output #:field))
(in-package #:rove/tests/nested-failing)

(defun deftest-result (results)
  (loop for result in results
        thereis (when (typep result 'test)
                  (if (test-definition result)
                      result
                      (deftest-result (test-results result))))))

(deftest nested-failing
  (dolist (case '((nil (testing "n" (ok t "unexpected-one") (ok nil)) "unexpected-one")
                  (nil (testing "n" (testing "deep" (ok t "unexpected-two") (ok nil))) "unexpected-two")
                  (nil (progn (ok nil) (testing "n" (ok t "unexpected-three"))) "unexpected-three")
                  (nil (testing "n" (plan 2) (ok t "unexpected-plan")) "unexpected-plan")
                  (nil (failing "inner-block" (ok nil)) "inner-block")
                  (nil (testing "n" (ok t "unexpected-four") (ok t "unexpected-five"))
                       "unexpected-four" "unexpected-five")
                  (nil (progn (ok t "unexpected-direct") (testing "n" (ok nil))) "unexpected-direct")
                  (nil (progn (error "boom") (ok t)))
                  (nil (progn (ok nil) (error "boom")))
                  (nil (testing "n" (error "boom")))
                  (nil (failing "g" (error "boom")))
                  (nil (failing "g" (testing "n" (error "boom"))))
                  (nil (failing "g" (failing "h" (error "boom"))))
                  (t (ok (error "boom")))
                  (t (testing "n" (ok (error "boom"))))
                  (t (testing "n" (ok nil) (ok nil)))
                  (t (testing "n" (plan 2) (ok nil) (ok nil)))
                  (t (testing "n" (plan 0)))
                  (t (failing "inner-block" (ok t)))
                  (t (testing "n"))
                  (t (testing "n" (skip "later")))
                  (t (progn))
                  (t (skip "later"))))
    (destructuring-bind (expected body &rest descriptions) case
      (call-with-fixture
       (format nil "(deftest example (failing ~S ~S))" "outer" body)
       (lambda (system)
         (dolist (style '(:spec :dot :quiet :jsonl :junit :none))
           (let (result)
             (multiple-value-bind (passed output errors)
                 (capture-run (lambda ()
                                (multiple-value-bind (success results) (run system :style style)
                                  (setf result (deftest-result results))
                                  success))
                              :colors nil)
               (ok (eq expected passed) (format nil "~S ~S" style body))
               (ok (typep result (if expected 'passed-test 'failed-test)))
               (ok (string= "" errors))
               (ok (not (search "UNBOUND-SLOT" output :test #'char-equal)))
               (case style
                 (:quiet
                  (read-cli-log output)
                  (ok (search (if expected "1 passed, 0 failed" "0 passed, 1 failed") output)))
                 (:jsonl
                  (let ((total (car (last (read-json-output output)))))
                    (ok (= (if expected 0 1) (field total "failed")))))
                 (:junit
                  (ok (search (if expected "failures=\"0\"" "failures=\"1\"") output))))
               (unless (eq style :none)
                 (dolist (description descriptions)
                   (ok (search (format nil "Expected to fail: ~A" description) output))))))))))))

(deftest early-exit-from-failing
  (dolist (case '((nil (handler-case (failing "k" (ok nil) (error "boom")) (error () nil)))
                  (nil (handler-case (failing "k" (error "boom")) (error () nil)))
                  (nil (catch 'x (failing "k" (ok nil) (throw 'x nil))))
                  (nil (block nil (failing "k" (ok nil) (return nil))))
                  (nil (catch 'x (failing "k" (throw 'x nil))))
                  (nil (failing "k" (error "boom")))
                  (nil (failing "k" (catch 'x (failing "inner" (throw 'x nil)))))
                  (t (failing "k" (ok nil)))
                  (t (failing "k" (ok (error "boom"))))
                  (t (failing "k"))))
    (destructuring-bind (expected body) case
      (call-with-fixture
       (format nil "(deftest example ~S)" body)
       (lambda (system)
         (multiple-value-bind (passed results) (run system :style :none)
           (let* ((test (deftest-result results))
                  (block (first (test-results test))))
             (ok (eq expected passed) (prin1-to-string body))
             (ok (typep block (if expected 'passed-test 'failed-test)))
             (ok (= (if expected 0 1) (length (failed-tests block)))))))))))

(deftest failing-with-quit-on-failure
  (dolist (case '((t (ok nil) (testing "n" (ok nil)))
                  (nil (error "boom"))
                  (nil (testing "n" (failing "g" (error "boom"))))))
    (destructuring-bind (later-test-runs &rest body) case
      (call-with-fixture
       (format nil "(defvar *ran-b* nil)
                    (deftest a (failing \"f\" ~{~S~^ ~}))
                    (deftest b (setf *ran-b* t) (ok nil))" body)
       (lambda (system)
         (let ((*quit-on-failure* t))
           (multiple-value-bind (passed output errors)
               (capture-run (lambda () (run-suite (find-package (string-upcase system))
                                                  :style :none)))
             (declare (ignore output))
             (ok (null passed))
             (ok (eq later-test-runs
                     (symbol-value (find-symbol "*RAN-B*" (string-upcase system)))))
             (ok (string= "" errors)))))))))

(deftest timeout-inside-failing
  (call-with-fixture
   "(deftest (slow :timeout 0.05d0)
      (failing \"f\" (ok nil)
        (testing \"n\" (bt2:wait-on-semaphore (bt2:make-semaphore)))))"
   (lambda (system)
     (ok (null (capture-run (lambda () (run system :style :none))))))))
