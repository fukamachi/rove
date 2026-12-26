(defpackage #:rove/tests/literal-expectations
  (:use #:cl)
  (:import-from #:rove)
  (:import-from #:rove/tests/snapshot
                #:call-with-fixture
                #:compile-fixture
                #:fixture-bytes
                #:fixture-source
                #:run-fixture
                #+sbcl #:assertions-in))
(in-package #:rove/tests/literal-expectations)

#+sbcl
(rove:deftest rewrite-literal-expectations
  (let ((before "(deftest checks
  (let ((actual 7)) (ok (= actual 3)))
  (let ((actual -7)) (ok (= 3 actual)))
  (let ((actual (list :new))) (ok (equal actual '(old))))
  (let ((actual 'uiop:read-file-string)) (ok (equal 'old actual)))
  (let ((actual (list :new))) (ok (equalp actual '(old))))
  (let ((actual #\\Z)) (ok (equalp #\\a actual)))
  (let ((actual (format nil \"first~%~C\" #\\\"))) (ok (string= actual \"old\")))
  (let ((actual \"\")) (ok (string= \"old\" actual)))
  (let ((actual #\\Z)) (ok (eql actual #\\a))) (let ((actual 7)) (ok (eql 3 actual)))
  (let ((actual :new)) (ok (eq actual :old)))
  (let ((actual 'uiop:read-file-string)) (ok (eq 'old actual)))
  (let ((actual :same)) (ok (eq actual :same)))
  (let ((value 42)) (ok (equal \"old\"value)))
  (let ((value 42)) (ok (equal value\"old\")))
  (let ((value 42)) (ok (equal\"old\" value)))
  (let ((value 42)) (ok (equal \"old\" value)))
  (let ((value \"new\")) (ok (equal \"old\"value)))
  (let ((value \"new\")) (ok (equal value\"old\")))
  (let ((value (list :new))) (ok (equal \"old\"value)))
  (let ((value (list :new))) (ok (equal value\"old\")))
  (let ((actual 'uiop:read-file-string)) (ok (eq actual'old)))
  (let ((actual 'uiop:read-file-string)) (ok (eq'old actual)))
  (let ((value \"new\")) (ok (equal \"old\" value)))
  (let ((value \"new\")) (ok (equal value \"old\")))
  (let ((value \"new\")) (ok (equal \"old\"(identity value))))
  (let ((value \"new\")) (ok (equal (identity value)\"old\")))
  (let ((value \"new\")) (ok (equal value \"#1=\")))
  (let ((value (list :new))) (ok (equal value '(#\\\" |#1=| #| #1= |# ; #1=
                                               old))))
  (let ((actual 7)) (ok (= actual #| keep |# 3))))")
        (after "(deftest checks
  (let ((actual 7)) (ok (= actual 7)))
  (let ((actual -7)) (ok (= -7 actual)))
  (let ((actual (list :new))) (ok (equal actual '(:NEW))))
  (let ((actual 'uiop:read-file-string)) (ok (equal 'UIOP/STREAM:READ-FILE-STRING actual)))
  (let ((actual (list :new))) (ok (equalp actual '(:NEW))))
  (let ((actual #\\Z)) (ok (equalp #\\Z actual)))
  (let ((actual (format nil \"first~%~C\" #\\\"))) (ok (string= actual \"first
\\\"\")))
  (let ((actual \"\")) (ok (string= \"\" actual)))
  (let ((actual #\\Z)) (ok (eql actual #\\Z))) (let ((actual 7)) (ok (eql 7 actual)))
  (let ((actual :new)) (ok (eq actual :NEW)))
  (let ((actual 'uiop:read-file-string)) (ok (eq 'UIOP/STREAM:READ-FILE-STRING actual)))
  (let ((actual :same)) (ok (eq actual :same)))
  (let ((value 42)) (ok (equal 42 value)))
  (let ((value 42)) (ok (equal value 42)))
  (let ((value 42)) (ok (equal 42 value)))
  (let ((value 42)) (ok (equal 42 value)))
  (let ((value \"new\")) (ok (equal \"new\" value)))
  (let ((value \"new\")) (ok (equal value \"new\")))
  (let ((value (list :new))) (ok (equal '(:NEW) value)))
  (let ((value (list :new))) (ok (equal value '(:NEW))))
  (let ((actual 'uiop:read-file-string)) (ok (eq actual 'UIOP/STREAM:READ-FILE-STRING)))
  (let ((actual 'uiop:read-file-string)) (ok (eq 'UIOP/STREAM:READ-FILE-STRING actual)))
  (let ((value \"new\")) (ok (equal \"new\" value)))
  (let ((value \"new\")) (ok (equal value \"new\")))
  (let ((value \"new\")) (ok (equal \"new\"(identity value))))
  (let ((value \"new\")) (ok (equal (identity value)\"new\")))
  (let ((value \"new\")) (ok (equal value \"new\")))
  (let ((value (list :new))) (ok (equal value '(:NEW))))
  (let ((actual 7)) (ok (= actual #| keep |# 7))))"))
    (call-with-fixture
     before
     (lambda (file package system fasl)
       (declare (ignore fasl))
       (multiple-value-bind (passed output results) (run-fixture system :update t)
         (rove:ok passed (unless passed output))
         (rove:ok (= 30 (count-if (lambda (result) (typep result 'rove:passed-assertion))
                                 (assertions-in results)))))
       (let ((bytes (fixture-bytes file)))
         (rove:ok (equalp bytes (sb-ext:string-to-octets (fixture-source package after)
                                                        :external-format :utf-8)))
         (rove/core/suite/file::call-with-fresh-asdf-cache
          (lambda () (asdf:load-system system :force t))
          :override-forcing t)
         (rove:ok (run-fixture system :update t))
         (rove:ok (run-fixture system))
         (rove:ok (equalp bytes (fixture-bytes file))))))))

#+sbcl
(defun fixture-reads-to-eof-p (file package)
  (handler-case
      (let ((*package* (find-package package))
            (*read-eval* nil))
        (with-open-file (stream file :external-format :utf-8)
          (loop until (eq (read stream nil stream) stream))
          t))
    ((or reader-error end-of-file) () nil)))

#+sbcl
(rove:deftest refuse-unsafe-literal-expectations
  (dolist (scenario '(("(ok (equal (make-hash-table) 'old))" "unreadable")
                      ("(ok (eq (list :new) 'old))" "read back")
                      ("(ok (equal (lambda () 7) 'old))" "unreadable")
                      ("(ok (eq (gensym) 'old))" "gensym")
                      ("(ok (= (progn #+nil (error \"discarded\") 7) 3))" "reader conditional")
                      ("(ok (= (progn #-nil 7) 3))" "reader conditional")
                      ("(let ((x (list :new))) (ok (equal x '#1=(old))) '#1#)" "reader label")
                      ("(let ((x \"new\")) (ok (equal x #1=\"old\")) #1#)" "reader label")
                      ("(let ((x (list :new))) (ok (equal x '(#\\\" (#12=(old))))) '#12#)" "reader label")
                      ("(let ((x (list :new))) '#2=(other) (ok (equal x '(#2# #1=(old)))) '#1#)"
                       "reader label")
                      ("(dolist (actual '(3 7)) (ok (= actual 3)))" "conflicting values")
                      ("(let ((actual 7)) (ok (= actual 3)))" "changed since" :edited)))
    (destructuring-bind (form reason &optional edited) scenario
      (rove:testing form
        (call-with-fixture
         (format nil "(deftest checks ~A)" form)
         (lambda (file package system fasl)
           (when edited
             (compile-fixture file fasl)
             (with-open-file (stream file :direction :output :if-exists :append)
               (write-line "; changed after compilation" stream)))
           (let ((bytes (fixture-bytes file)))
             (multiple-value-bind (passed output)
                 (cond (edited (run-fixture package :entry #'rove:run-suite :update t))
                       (t (run-fixture system :update t)))
               (rove:ng passed)
               (rove:ok (search reason output) output))
             (rove:ok (equalp bytes (fixture-bytes file)))
             (rove:ok (fixture-reads-to-eof-p file package)))))))))

#+sbcl
(rove:deftest refuse-literal-expectations-without-load-form
  (dolist (scenario '(("(ok (equalp (make-point :x 3 :y 7) 'old))" "structure")
                      ("(ok (eql (make-point :x 3 :y 7) 'old))" "structure")
                      ("(ok (equalp (list (make-point :x 3 :y 7)) 'old))" "structure")
                      ("(ok (equalp (vector (make-point :x 3 :y 7)) 'old))" "structure")))
    (destructuring-bind (form reason) scenario
      (rove:testing form
        (call-with-fixture
         (format nil "(defstruct point x y)
(deftest checks ~A)" form)
         (lambda (file package system fasl)
           (declare (ignore package fasl))
           (let ((bytes (fixture-bytes file)))
             (multiple-value-bind (passed output) (run-fixture system :update t)
               (rove:ng passed)
               (rove:ok (search reason output) output))
             (rove:ok (equalp bytes (fixture-bytes file))))))))))

(defun ordinary-failure-output (system style update)
  (multiple-value-bind (passed output) (run-fixture system :style style :update update)
    (rove:ng passed)
    (subseq output (or (search "× 1 of 1 test failed" output) 0))))

(rove:deftest preserve-normal-comparisons
  (call-with-fixture
   "(deftest checks
  (let ((actual \"new\")) (ok (equal actual \"old\")))
  (let ((actual \"new\")) (ok (equal actual #1=\"old\")) #1#)
  (let ((actual \"new\")) (ok (equalp \"old\" actual)))
  (let ((actual \"new\")) (ok (string= actual \"old\")))
  (let ((actual 7)) (ok (= actual 3)))
  (let ((actual 7)) (ok (eql 3 actual)))
  (let ((actual :new)) (ok (eq actual :old))))"
   (lambda (file package system fasl)
     (declare (ignore package fasl))
     (let ((bytes (fixture-bytes file)))
       (dolist (style '(:spec :dot))
         (let ((output (ordinary-failure-output system style nil)))
           (dolist (predicate '("EQUAL " "EQUALP " "STRING= " "= " "EQL " "EQ "))
             (rove:ok (search (concatenate 'string "(" predicate) output) output))
           (rove:ok (search "1 of 1 test failed" output) output)
           (rove:ng (search "Snapshot" output))
           (rove:ng (search "reader label" output))))
       (rove:ok (equalp bytes (fixture-bytes file)))))))

#+sbcl
(rove:deftest ignore-ineligible-comparisons
  (call-with-fixture
   "(deftest checks
  (ok (= 3 7))
  (let ((a 3) (b 7)) (ok (= a b)))
  (ok (= (identity 3) (identity 7)))
  (let ((actual 3)) (ng (= actual 3)))
  (let ((actual 3)) (ok (> actual 7)))
  (let ((actual :new)) (ok (member actual '(:old))))
  (let ((actual \"new\")) (ok (search actual \"old\"))))"
   (lambda (file package system fasl)
     (declare (ignore package fasl))
     (let ((bytes (fixture-bytes file)))
       (dolist (style '(:spec :dot))
         (rove:ok (string= (ordinary-failure-output system style nil)
                           (ordinary-failure-output system style t))))
       (rove:ok (equalp bytes (fixture-bytes file)))))))
