(defpackage #:rove/tests/snapshot
  (:use #:cl))
(in-package #:rove/tests/snapshot)

(defun fixture-source (package body)
  (format nil "(defpackage #:~A (:use #:cl #:rove))~%(in-package #:~A)~%~A~%"
          package package body))

(defun write-fixture (file package body)
  (with-open-file (stream file :direction :output :if-exists :supersede
                               :external-format :utf-8)
    (write-string (fixture-source package body) stream)))

(defun fixture-bytes (file)
  (with-open-file (stream file :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))

(defun call-with-fixture (body function)
  (uiop:with-temporary-file (:pathname file :prefix "rove-snapshot-" :type "lisp")
    (let* ((name (pathname-name file))
           (system (string-downcase name))
           (package (string-upcase name))
           (definition (make-pathname :name system :type "asd" :defaults file))
           (fasl (compile-file-pathname file))
           (rove/core/suite/package::*package-suites* (make-hash-table))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal)))
      (unwind-protect
           (progn
             (write-fixture file package body)
             (with-open-file (stream definition :direction :output :if-exists :error)
               (format stream "(asdf:defsystem ~S :depends-on (\"rove\") :components~%  ((:file ~S)))"
                       system name))
             (asdf:load-asd definition)
             (funcall function file package system fasl))
        (asdf:clear-system system)
        (uiop:delete-file-if-exists definition)
        (uiop:delete-file-if-exists fasl)
        (when (find-package package)
          (delete-package package))))))

(defun run-fixture (target &key (entry #'rove:run) (style :spec) update)
  (let ((rove/core/stats:*stats* nil)
        (rove:*enable-colors* nil)
        (rove:*update-snapshots* update)
        result output)
    (setf output (with-output-to-string (*standard-output*)
                   (setf result (multiple-value-list (funcall entry target :style style)))))
    (values (first result) output (second result))))

(rove:deftest compare-snapshots
  (call-with-fixture
   "(deftest matching
  (ok (matches \"\" \"\"))
  (ok (matches \"literal\" \"literal\"))
  (ok (matches '(one :two) \"(ONE :TWO)\"))
  (ok (matches :keyword \":KEYWORD\"))
  (ok (matches 'local-symbol \"LOCAL-SYMBOL\")))
(deftest mismatch
  (ok (matches (format nil \"first~%actual middle~%last\") \"first
expected middle
last\")))"
   (lambda (file package system fasl)
     (declare (ignore package fasl))
     (let ((before (fixture-bytes file)))
       (dolist (style '(:spec :dot))
         (multiple-value-bind (passed output) (run-fixture system :style style)
           (rove:ng passed)
           (rove:ok (search "First differing line: 2" output))
           (rove:ok (search (format nil "first~%expected middle~%last") output))
           (rove:ok (search (format nil "first~%actual middle~%last") output))
           (rove:ok (search "1 of 2 tests failed" output))
           (rove:ok (equalp before (fixture-bytes file)))))))))

(defun compile-fixture (file fasl)
  (multiple-value-bind (compiled warnings failure)
      (compile-file file :output-file fasl :external-format :utf-8 :verbose nil :print nil)
    (declare (ignore warnings))
    (assert (and compiled (not failure)))
    (load compiled)))

#+sbcl
(defun assertions-in (results)
  (loop for object in results
        if (typep object 'rove:assertion)
          collect object
        else
          append (assertions-in (rove:test-results object))))

#+sbcl
(rove:deftest update-compiled-snapshots
  (let ((body "(deftest checks
  (ok (matches (format nil \"first~%~C~C~%last\" #\\\" #\\\\) \"\"))
  (ok (matches \"one\" \"old-a\")) (ok (matches \"two\" \"old-b\"))
  (testing \"inside\" (ok (matches :nested \"old-c\")))
  (loop repeat 2 do (ok (matches \"again\" \"old-d\")))
  (progn \"犬é\" (ok (matches \"雪\" \"old-e\")))
  (ok (matches (progn \"(()\" ; keep this ) comment
                      #+nil (error \"discarded\") \"reader\") \"old-f\"))
  (ok (matches \"same\" \"same\")))")
        (updated "(deftest checks
  (ok (matches (format nil \"first~%~C~C~%last\" #\\\" #\\\\) \"first
\\\"\\\\
last\"))
  (ok (matches \"one\" \"one\")) (ok (matches \"two\" \"two\"))
  (testing \"inside\" (ok (matches :nested \":NESTED\")))
  (loop repeat 2 do (ok (matches \"again\" \"again\")))
  (progn \"犬é\" (ok (matches \"雪\" \"雪\")))
  (ok (matches (progn \"(()\" ; keep this ) comment
                      #+nil (error \"discarded\") \"reader\") \"reader\"))
  (ok (matches \"same\" \"same\")))"))
    (call-with-fixture
     body
     (lambda (file package system fasl)
       (multiple-value-bind (passed output results) (run-fixture system :update t)
         (rove:ok passed (unless passed output))
         (let ((assertions (assertions-in results)))
           (rove:ok (= 9 (length assertions)))
           (rove:ok (every (lambda (result) (typep result 'rove:passed-assertion)) assertions))))
       (let ((after (fixture-bytes file)))
         (rove:ok (equalp after
                          (sb-ext:string-to-octets (fixture-source package updated)
                                                   :external-format :utf-8)))
         (compile-fixture file fasl)
         (rove:ok (run-fixture package :entry #'rove:run-suite))
         (rove:ok (equalp after (fixture-bytes file))))))))

#+sbcl
(rove:deftest update-suite-and-test
  (dolist (entry (list #'rove:run-suite #'rove:run-test))
    (call-with-fixture
     "(deftest checks (ok (matches \"actual\" \"old\")))"
     (lambda (file package system fasl)
       (declare (ignore system))
       (compile-fixture file fasl)
       (let ((target (if (eq entry #'rove:run-test)
                         (find-symbol "CHECKS" package)
                         package)))
         (rove:ok (run-fixture target :entry entry :update t))
         (rove:ok (string= (fixture-source package
                                           "(deftest checks (ok (matches \"actual\" \"actual\")))")
                           (uiop:read-file-string file :external-format :utf-8))))))))

#+sbcl
(rove:deftest reject-unsafe-updates
  (dolist (scenario
           '(("(deftest checks (ok (matches \"different\" \"stale\")))" :edited "changed since")
             ("(deftest (checks :compile-at :run-time) (ok (matches \"different\" \"\")))"
              :compiled "require a source location")
             ("(deftest checks (ok (matches \"different\" \"\")))" :source "require a source location")
             ("(defmacro assertion () '(ok (matches \"different\" \"\")))
(deftest checks (assertion))"
              :compiled "snapshot literal")
             ("(deftest checks
  (loop for value in '(\"one\" \"two\") do (ok (matches value \"\"))))"
              :compiled "conflicting values")
             ("(deftest checks
  (loop for value in '(\"one\" \"two\") do (ok (matches value \"one\"))))"
              :compiled "conflicting values")
             ("(deftest checks (ok (matches (make-hash-table) \"\")))" :compiled "address")
             ("(deftest checks (ok (matches (gensym) \"\")))" :compiled "gensym")))
    (destructuring-bind (body mode reason) scenario
      (call-with-fixture
       body
       (lambda (file package system fasl)
         (declare (ignore system))
         (ecase mode
           (:source (load file))
           ((:compiled :edited) (compile-fixture file fasl)))
         (when (eq mode :edited)
           (with-open-file (stream file :direction :output :if-exists :append)
             (write-line "; changed after compilation" stream)))
         (let ((before (fixture-bytes file)))
           (multiple-value-bind (passed output)
               (run-fixture (find-symbol "CHECKS" package) :entry #'rove:run-test :update t)
             (rove:ng passed)
             (let ((diagnosed (search reason output)))
               (rove:ok diagnosed (unless diagnosed output)))
             (rove:ok (equalp before (fixture-bytes file))))))))))

(rove:deftest negative-and-standalone-snapshots
  (call-with-fixture
   "(deftest checks
  (let ((calls 0))
    (ng (matches (princ-to-string (incf calls)) \"\"))
    (ok (= calls 1))))
(defun outside-run () (ok (matches \"different\" \"\")))"
   (lambda (file package system fasl)
     (declare (ignore fasl))
     (let ((before (fixture-bytes file)))
       (dolist (update '(nil t))
         (rove:ok (run-fixture system :update update)))
       (let ((rove/core/stats:*stats* nil)
             (rove:*update-snapshots* t))
         (rove:ng (funcall (find-symbol "OUTSIDE-RUN" package))))
       (rove:ok (equalp before (fixture-bytes file)))))))
