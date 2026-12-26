(defpackage #:rove/tests/run-test-total
  (:use #:cl #:rove)
  (:import-from #:rove/tests/quiet-reporter
                #:call-with-fixture #:capture-run #:output-lines #:read-run-log)
  (:import-from #:rove/tests/cli-entry
                #:capture-cli #:cli-total #:read-cli-log))
(in-package #:rove/tests/run-test-total)

(deftest single-test-total
  (call-with-fixture
   "(deftest good (ok t) 42)
    (deftest bad (ok nil) (ok nil) 43)
    (deftest snapshot (ok (matches \"actual\" \"old\")))
    (deftest empty 44)"
   (lambda (system)
     (dolist (case '(("GOOD" t 0) ("BAD" nil 2) ("SNAPSHOT" nil 1) ("EMPTY" t 0)))
       (destructuring-bind (name expected failures) case
         (let* ((test (find-symbol name (string-upcase system)))
                (values (multiple-value-list (run-test test :style :none))))
           (multiple-value-bind (actual screen)
               (capture-run (lambda () (multiple-value-list (run-test test :style :quiet))))
             (let* ((lines (output-lines screen))
                    (total (car (last lines))))
               (ok (equal actual values))
               (ok (eql expected (first actual)))
               (ok (= (1+ failures) (length lines)))
               (ok (every (lambda (line) (uiop:string-prefix-p "ERROR " line)) (butlast lines)))
               (ok (and total
                        (uiop:string-prefix-p
                         (if expected "TOTAL 1 tests: 1 passed, 0 failed, 0 skipped ("
                             "TOTAL 1 tests: 0 passed, 1 failed, 0 skipped (")
                         total)))
               (ok (and total (read-run-log total)))))))))))

(deftest nested-test-total
  (call-with-fixture
   "(deftest snapshot (ok (matches \"actual\" \"old\")))
    (deftest outer (ok (not (run-test 'snapshot :style :quiet))))"
   (lambda (system)
     (let ((outer (find-symbol "OUTER" (string-upcase system))))
       (dolist (style '(:quiet :spec :dot :jsonl :junit :none))
         (multiple-value-bind (passed screen errors report)
             (capture-run (lambda () (run-test outer :style style)) :explicit-report t)
           (declare (ignore screen errors))
           (ok passed)
           (ok (= (if (eq style :quiet) 1 0)
                  (count-if (lambda (line) (uiop:string-prefix-p "TOTAL " line))
                            (output-lines report))))
           (when (eq style :quiet)
             (let ((total (car (last (output-lines report)))))
               (ok (and total (uiop:string-prefix-p "TOTAL 1 tests: 1 passed, 0 failed, 0 skipped (" total)))
               (when total (read-run-log total))))))))))

(deftest hook-test-total
  (call-with-fixture
   "(deftest snapshot (ok (matches \"actual\" \"old\")))
    (deftest outer (ok t))
    (defvar *inside-hook* nil)
    (setup
      (unless *inside-hook*
        (let ((*inside-hook* t))
          (run-test 'snapshot :style :quiet))))"
   (lambda (system)
     (let ((outer (find-symbol "OUTER" (string-upcase system))))
       (dolist (style '(:quiet :spec :dot :jsonl :junit :none))
         (multiple-value-bind (passed screen errors report)
             (capture-run
              (lambda ()
                (let ((rove/core/test::*running-deftest* nil))
                  (run-test outer :style style)))
              :explicit-report t)
           (declare (ignore screen errors))
           (ok passed)
           (ok (= (if (eq style :quiet) 1 0)
                  (count-if (lambda (line) (uiop:string-prefix-p "TOTAL " line))
                            (output-lines report))))
           (when (eq style :quiet)
             (let ((total (car (last (output-lines report)))))
               (ok (and total (uiop:string-prefix-p "TOTAL 1 tests: 1 passed, 0 failed, 0 skipped (" total)))
               (when total (read-run-log total))))))))))

(deftest cli-load-test-total
  (call-with-fixture
   "(deftest good (ok t))
    (run-test 'good :style :quiet)"
   (lambda (system)
     (multiple-value-bind (status screen)
         (capture-cli "-r" "quiet" system)
       (ok (eql 0 status))
       (ok (= 1 (count-if (lambda (line) (uiop:string-prefix-p "TOTAL " line))
                          (output-lines screen))))
       (ok (cli-total screen))
       (ok (read-cli-log screen))))
   :preload nil))
