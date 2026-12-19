(defpackage #:rove/tests/cli-target-multiple
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-target
                #:call-with-target-project
                #:invoke-cli
                #:*events*
                #:*pass*)
  (:import-from #:rove/tests/cli-json
                #:json-cli
                #:record-types))
(in-package #:rove/tests/cli-target-multiple)

(deftest target-union
  (dolist (inferred-p '(nil t))
    (call-with-target-project
     inferred-p
     (lambda (system foo bar)
       (let ((one (concatenate 'string foo "::one"))
             (expected (if inferred-p
                           '(:bar :setup :before :one :after :teardown)
                           '(:setup :before :one :after :teardown :bar))))
         (dolist (*pass* '(t nil))
           (let ((*events* nil))
             (multiple-value-bind (status output errors) (invoke-cli bar one one)
               (ok (= (if *pass* 0 1) status) errors)
               (ok (= 1 (count-if (lambda (line) (uiop:string-prefix-p "TOTAL " line))
                                  (uiop:split-string output :separator '(#\Newline)))))
               (ok (equal expected (reverse *events*))))))
         (let ((*events* nil))
           (multiple-value-bind (status records errors) (json-cli one bar)
             (ok (= 0 status) errors)
             (ok (= 1 (count "total" (record-types records) :test #'equal)))
             (ok (equal expected (reverse *events*)))))
         (let ((*events* nil))
           (multiple-value-bind (status output errors)
               (invoke-cli "--system" system "*::parse-*" "*::one" one)
             (declare (ignore output))
             (ok (= 0 status) errors)
             (ok (equal '(:setup :before :one :after :before :foo :after :teardown :bar)
                        (reverse *events*))))))))))

(deftest resolve-all-targets-before-running
  (dolist (inferred-p '(nil t))
    (call-with-target-project
     inferred-p
     (lambda (system foo bar)
       (declare (ignore system))
       (let ((*events* nil))
         (dolist (bad (list (concatenate 'string foo "::missing")
                            (concatenate 'string bar "-missing")
                            "missing.asd"
                            "missing.lisp"))
           (multiple-value-bind (status output errors) (invoke-cli foo bar bad)
             (declare (ignore output))
             (ok (= 2 status))
             (ok (search bad errors))
             (ok (null *events*)))))))))

(deftest targets-in-independent-systems
  (call-with-target-project
   nil
   (lambda (first-system first-foo first-bar)
     (declare (ignore first-bar))
     (call-with-target-project
      nil
      (lambda (second-system second-foo second-bar)
        (declare (ignore second-foo))
        (let* ((*events* nil)
               (one (concatenate 'string first-foo "::one"))
               (foo-events '(:setup :before :one :after :teardown))
               (expected (if (string< first-system second-system)
                             (append foo-events '(:bar))
                             (cons :bar foo-events))))
          (dolist (targets (list (list one second-bar) (list second-bar one)))
            (setf *events* nil)
            (multiple-value-bind (status records errors) (apply #'json-cli targets)
              (ok (= 0 status) errors)
              (ok (= 1 (count "total" (record-types records) :test #'equal)))
              (ok (equal expected (reverse *events*)))))))))))
