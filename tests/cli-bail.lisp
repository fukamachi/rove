(defpackage #:rove/tests/cli-bail
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:cli-total
                #:read-cli-log
                #:write-fixture-definition
                #:write-fixture-source))
(in-package #:rove/tests/cli-bail)

(defvar *events* nil)
(defvar *fixed* nil)

(defun bail-cli (&rest arguments)
  (multiple-value-bind (status output errors) (apply #'capture-cli arguments)
    (or (read-cli-log output) (read-cli-log errors))
    (values status output errors)))

(defun check-bail-run (target options expected-status expected-events passed failed stops)
  (let ((*events* nil))
    (multiple-value-bind (status output errors) (apply #'bail-cli (append (list "-r" "quiet") options (list target)))
      (ok (= expected-status status) (concatenate 'string output errors))
      (ok (equal expected-events (reverse *events*)))
      (when (member status '(0 1))
        (ok (search (format nil "TOTAL ~D tests: ~D passed, ~D failed"
                            (+ passed failed) passed failed)
                    (or (cli-total output) ""))))
      (if stops
          (ok (and (= 1 (count #\Newline errors))
                   (search (format nil "~D failed deftest" failed) errors)
                   (search "Remaining tests were not run" errors)))
          (when (/= status 2)
            (ok (equal "" errors))))
      (values status errors))))

(defun check-run (name arguments expected-events stopped-after &optional expected-pass)
  (let ((*events* nil))
    (let ((results (multiple-value-list (apply #'rove:run name :style :none arguments))))
      (ok (eql expected-pass (first results)))
      (ok (equal expected-events (reverse *events*)))
      (if stopped-after
          (ok (eql stopped-after (getf (third results) :stopped-after)))
          (ok (= 2 (length results)))))))

(deftest cli-bail
  (call-with-cli-fixture
   (lambda (name package source definition)
     (call-with-cli-fixture
      (lambda (other-name other-package other-source other-definition)
        (declare (ignore other-definition))
        (write-fixture-source
         source package
         "(defhook check-after :after (push :after rove/tests/cli-bail::*events*))
          (teardown (push :teardown rove/tests/cli-bail::*events*))
          (deftest a (push :a rove/tests/cli-bail::*events*) (ok rove/tests/cli-bail::*fixed*))
          (deftest b (push :b rove/tests/cli-bail::*events*) (ok rove/tests/cli-bail::*fixed*))
          (deftest c (push :c rove/tests/cli-bail::*events*) (ok t))")
        (write-fixture-source
         other-source other-package
         "(deftest d (push :d rove/tests/cli-bail::*events*) (ok t))")
        (with-open-file (stream definition :direction :output)
          (format stream "(asdf:defsystem ~S :components ((:file ~S) (:file ~S)))~%"
                  name name other-name))
        (let ((target (namestring definition))
              (all-events '(:a :after :b :after :c :after :teardown :d)))
          (check-bail-run target '("--bail" "1") 1 '(:a :after :teardown) 0 1 t)
          (check-bail-run target '("--bail" "2") 1 '(:a :after :b :after :teardown) 0 2 t)
          (check-bail-run target '("--bail" "3") 1 all-events 2 2 nil)
          (check-bail-run target nil 1 all-events 2 2 nil)
          (let ((*fixed* t))
            (check-bail-run target '("--bail" "1") 0 all-events 4 0 nil))
          (uiop:with-temporary-file (:pathname path)
            (let ((file (namestring path)))
              (check-bail-run target (list "--bail" "1" "--failed-file" file)
                              1 '(:a :after :teardown) 0 1 t)
              (check-bail-run target (list "--rerun" file) 1 all-events 2 2 nil)
              (with-open-file (stream path :direction :output :if-exists :supersede)
                (format stream "~A::a~%~A::d~%" name other-name))
              (check-bail-run target (list "--rerun" file "--bail" "1")
                              1 '(:a :after :teardown) 0 1 t)
              (with-open-file (stream path :direction :output :if-exists :supersede)
                (format stream "~A::a~%" name))
              (check-bail-run target (list "--rerun" file "--bail" "1")
                              1 '(:a :after :teardown) 0 1 nil)))
          (dolist (arguments '(("--bail=1") ("--bail" "0") ("--bail" "x") ("--bail" "")))
            (multiple-value-bind (status errors)
                (check-bail-run target arguments 2 nil 0 0 nil)
              (declare (ignore status))
              (ok (search "--bail" errors))))
          (multiple-value-bind (status output errors) (bail-cli target "--bail")
            (declare (ignore output))
            (ok (= 2 status))
            (ok (search "--bail" errors)))
          (check-run name '(:bail 1) '(:a :after :teardown) 1)
          (check-run name '(:bail 2) '(:a :after :b :after :teardown) 2)
          (check-run name '(:bail 3) all-events nil)
          (check-run name nil all-events nil)
          (let ((*fixed* t))
            (check-run name '(:bail 1) all-events nil t))
          (let ((*events* nil))
            (ok (handler-case (progn (rove:run name :bail 0) nil)
                  (type-error () t)))
            (ok (null *events*))))))))
  (call-with-cli-fixture
   (lambda (inner-name inner-package inner-source inner-definition)
     (write-fixture-source
      inner-source inner-package
      "(deftest inner-failure
         (push :inner-failure rove/tests/cli-bail::*events*)
         (ok nil))
       (deftest inner-pass
         (push :inner-pass rove/tests/cli-bail::*events*)
         (ok t))")
     (write-fixture-definition inner-definition inner-name)
     (asdf:load-asd inner-definition)
     (call-with-cli-fixture
      (lambda (name package source definition)
        (asdf:load-system inner-name)
        (write-fixture-source
         source package
         (format nil "(deftest outer
                        (push :outer rove/tests/cli-bail::*events*)
                        (ok (not (rove:run ~S :style :none))))
                      (deftest next
                        (push :next rove/tests/cli-bail::*events*)
                        (ok t))" inner-name))
        (write-fixture-definition definition name)
        (asdf:load-asd definition)
        (let ((events '(:outer :inner-failure :inner-pass :next)))
          (check-run name '(:bail 1) events nil t)
          (check-bail-run (namestring source) '("--bail" "1") 0 events 2 0 nil))))))
  (ok (search "| `--bail N` |"
              (uiop:read-file-string
               (asdf:system-relative-pathname "rove" "README.markdown")))))
