(defpackage #:rove/tests/rerun-after-quit
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:read-cli-log
                #:write-fixture-definition
                #:write-fixture-source))
(in-package #:rove/tests/rerun-after-quit)

(defvar *events* nil)
(defvar *repaired* nil)

(defun check-run (target reporter file rerun expected-pass expected-events)
  (let ((*events* nil))
    (if reporter
        (multiple-value-bind (status output errors)
            (apply #'capture-cli target "-r" reporter "--failed-file" file
                   (when rerun (list "--rerun" file)))
          (read-cli-log output)
          (read-cli-log errors)
          (ok (= status (if expected-pass 0 1)) errors))
        (ok (eql expected-pass
                 (apply #'rove:run target :style :none :failed-file file
                        (when rerun (list :rerun file))))))
    (ok (equal expected-events (reverse *events*)))))

(deftest rerun-after-quit
  (dolist (mode '(:api :system-spec :system-quiet :file-spec :file-quiet))
    (dolist (quit '(t nil))
      (call-with-cli-fixture
       (lambda (name package source definition)
         (write-fixture-source
          source package
          (format nil "(setf rove:*quit-on-failure* ~S)
                        (deftest a (push :a rove/tests/rerun-after-quit::*events*)
                          (ok (member :a rove/tests/rerun-after-quit::*repaired*)))
                        (deftest b (push :b rove/tests/rerun-after-quit::*events*)
                          (ok (member :b rove/tests/rerun-after-quit::*repaired*)))
                        (deftest c (push :c rove/tests/rerun-after-quit::*events*) (ok t))" quit))
         (write-fixture-definition definition name)
         (asdf:load-asd definition)
         (uiop:with-temporary-file (:pathname path)
           (let ((*quit-on-failure* nil)
                 (*repaired* nil)
                 (file (namestring path))
                 (target (if (member mode '(:file-spec :file-quiet))
                             (namestring source)
                             name))
                 (reporter (case mode
                             ((:system-spec :file-spec) "spec")
                             ((:system-quiet :file-quiet) "quiet"))))
             (check-run target reporter file nil nil (if quit '(:a) '(:a :b :c)))
             (ok (equal (if quit
                            (list rove/core/run::*rerun-all-line* (format nil "~A::a" name))
                            (list (format nil "~A::a" name) (format nil "~A::b" name)))
                        (uiop:read-file-lines path)))
             (setf *repaired* '(:a))
             (check-run target reporter file t nil '(:a :b))
             (setf *repaired* '(:a :b))
             (check-run target reporter file t t (if quit '(:a :b :c) '(:b)))
             (ok (null (uiop:read-file-lines path))))))))))
