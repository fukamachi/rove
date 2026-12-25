(defpackage #:rove/tests/bail-inner-run
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:write-fixture-source
                #:write-fixture-definition)
  (:import-from #:rove/tests/cli-bail
                #:check-run
                #:check-bail-run
                #:*fixed*))
(in-package #:rove/tests/bail-inner-run)

(deftest inner-runs
  (dolist (mode '(:single :separate :multiple :suite :own-limit))
    (call-with-cli-fixture
      (lambda (inner-name inner-package inner-source inner-definition)
        (write-fixture-source
         inner-source inner-package
         "(deftest first-failure (push :first rove/tests/cli-bail::*events*) (ok nil))
          (deftest second-failure (push :second rove/tests/cli-bail::*events*) (ok nil))")
        (write-fixture-definition inner-definition inner-name)
        (asdf:load-asd inner-definition)
        (call-with-cli-fixture
         (lambda (name package source definition)
           (asdf:load-system inner-name)
           (write-fixture-source
            source package
            (format nil
                    "(deftest (helper-one :marks :helper)
                       (push :first rove/tests/cli-bail::*events*) (ok nil))
                     (deftest (helper-two :marks :helper)
                       (push :second rove/tests/cli-bail::*events*) (ok nil))
                     (defun exercise ()
                       ~A
                       (ok rove/tests/cli-bail::*fixed*))
                     (deftest a (push :a rove/tests/cli-bail::*events*) (exercise))
                     (deftest b (push :b rove/tests/cli-bail::*events*) (exercise))
                     (deftest c (push :c rove/tests/cli-bail::*events*) (ok t))"
                    (ecase mode
                      (:single "(ok (not (run-test 'helper-one :style :none)))")
                      (:separate "(ok (not (run-test 'helper-one :style :none)))
                                  (ok (not (run-test 'helper-two :style :none)))")
                      (:multiple "(ok (not (run-tests '(helper-one helper-two) :style :none)))")
                      (:suite (format nil "(ok (not (run-suite ~S :style :none)))" inner-package))
                      (:own-limit
                       (format nil "(multiple-value-bind (passed results info)
                                         (run ~S :style :none :bail 1)
                                       (declare (ignore results))
                                       (ok (not passed))
                                       (ok (eql 1 (getf info :stopped-after))))" inner-name)))))
           (write-fixture-definition definition name)
           (asdf:load-asd definition)
           (let* ((helpers (if (member mode '(:single :own-limit))
                               '(:first)
                               '(:first :second)))
                  (first (cons :a helpers))
                  (second (append first (cons :b helpers)))
                  (all (append second '(:c))))
             (let ((*fixed* t))
               (check-run name '(:bail 1 :marks (not :helper)) all nil t)
               (check-bail-run (namestring source) '("--bail" "1" "--marks" "(not :helper)")
                               0 all 3 0 nil))
             (let ((*fixed* nil))
               (check-run name '(:bail 1 :marks (not :helper)) first 1)
               (check-run name '(:bail 2 :marks (not :helper)) second 2)
               (check-bail-run (namestring source) '("--bail" "1" "--marks" "(not :helper)")
                               1 first 0 1 t)
               (check-bail-run (namestring source) '("--bail" "2" "--marks" "(not :helper)")
                               1 second 0 2 t)))))))))
