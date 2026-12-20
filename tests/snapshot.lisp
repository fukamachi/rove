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
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (asdf-fasl nil))
      (unwind-protect
           (progn
             (write-fixture file package body)
             (with-open-file (stream definition :direction :output :if-exists :error)
               (format stream "(asdf:defsystem ~S :depends-on (\"rove\") :components~%  ((:file ~S)))"
                       system name))
             (asdf:load-asd definition)
             (setf asdf-fasl (asdf:output-file 'asdf:compile-op (asdf:find-component system name)))
             (funcall function file package system fasl))
        (asdf:clear-system system)
        (uiop:delete-file-if-exists definition)
        (uiop:delete-file-if-exists fasl)
        (when asdf-fasl
          (uiop:delete-file-if-exists asdf-fasl))
        (when (find-package package)
          (delete-package package))))))

(defun run-fixture (target &key (entry #'rove:run) (style :spec) update)
  (let ((rove/core/stats:*stats* nil)
        (rove:*enable-colors* nil)
        (rove:*update-snapshots* update)
        result output)
    (setf output (with-output-to-string (stream)
                   (let ((*standard-output* stream)
                         (rove/core/suite:*rove-standard-output* stream)
                         (rove:*report-stream* stream))
                     (setf result (multiple-value-list (funcall entry target :style style))))))
    (values (first result) output (second result))))

(rove:deftest captures-fixture-print-output
  (call-with-fixture
   "(deftest prints-marker (ok t) (write-line \"FIXTURE-PRINT-MARKER\"))"
   (lambda (file package system fasl)
     (declare (ignore file package fasl))
     (multiple-value-bind (passed output) (run-fixture system)
       (rove:ok passed)
       (rove:ok (search "FIXTURE-PRINT-MARKER" output))))))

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
                      \"#+nil\") \"old-f\"))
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
                      \"#+nil\") \"#+nil\"))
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
(rove:deftest update-reloads-system
  (call-with-fixture
   "(incf (get 'cl-user::snapshot-fixture-loads 'count 0))
(deftest checks (ok (matches \"actual\" \"old\")))"
   (lambda (file package system fasl)
     (declare (ignore package fasl))
     (let ((counter 'cl-user::snapshot-fixture-loads)
           (before (fixture-bytes file)))
       (unwind-protect
            (progn
              (asdf:load-system system)
              (rove:ok (= 1 (get counter 'count)))
              (load file)
              (rove:ok (= 2 (get counter 'count)))
              (rove:ng (run-fixture system))
              (rove:ok (= 2 (get counter 'count)))
              (rove:ok (equalp before (fixture-bytes file)))
              (multiple-value-bind (passed output) (run-fixture system :update t)
                (rove:ok passed (unless passed output)))
              (rove:ok (= 3 (get counter 'count)))
              (rove:ok (search "(matches \"actual\" \"actual\")"
                               (uiop:read-file-string file :external-format :utf-8))))
         (remprop counter 'count))))))

#+sbcl
(rove:deftest update-preserves-reporter-on-reload
  (let ((body "~A~%(deftest checks (ok (matches \"actual\" ~S)))")
        (reload "(load (asdf:system-relative-pathname \"rove\" \"main.lisp\"))"))
    (call-with-fixture
     (format nil body reload "old")
     (lambda (file package system fasl)
       (declare (ignore fasl))
       (multiple-value-bind (passed output) (run-fixture system :update t)
         (rove:ok passed (unless passed output)))
       (rove:ok (string= (fixture-source package (format nil body reload "actual"))
                         (uiop:read-file-string file :external-format :utf-8)))))))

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
(defun check-rejected-snapshot (file test reason &key update)
  (let ((before (fixture-bytes file)))
    (multiple-value-bind (passed output) (run-fixture test :entry #'rove:run-test :update update)
      (rove:ng passed)
      (let ((diagnosed (search reason output)))
        (rove:ok diagnosed (unless diagnosed output)))
      (rove:ok (equalp before (fixture-bytes file))))))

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
             ("(deftest checks (ok (matches (make-hash-table) \"\")))" :compiled "unreadable")
             ("(defun make->adder (n) (lambda (x) (+ x n)))" :unreadable "unreadable")
             ("(deftest checks (ok (matches (gensym) \"\")))" :compiled "gensym")
             ("(deftest checks (ok (matches (progn #+nil (error \"discarded\") \"different\") \"\")))"
              :compiled "reader conditional")
             ("(deftest checks (ok (matches (progn #-nil \"different\") \"\")))"
              :compiled "reader conditional")
             ("(deftest checks (ok (matches \"different\" \"\") #+sbcl \"desc\"))"
              :compiled "reader conditional")))
    (destructuring-bind (body mode reason) scenario
      (call-with-fixture
       body
       (lambda (file package system fasl)
         (declare (ignore system))
         (let* ((make-adder (when (eq mode :unreadable)
                              (load file)
                              (find-symbol "MAKE->ADDER" package)))
                (adder (when make-adder (funcall make-adder 1))))
           (sb-sys:with-pinned-objects (adder)
             (ecase mode
               (:source (load file))
               (:compiled (compile-fixture file fasl))
               (:edited
                (compile-fixture file fasl)
                (with-open-file (stream file :direction :output :if-exists :append)
                  (write-line "; changed after compilation" stream)))
               (:unreadable
                (with-standard-io-syntax
                  (let ((*package* (find-package package))
                        (*print-readably* nil)
                        (*print-pretty* t)
                        (*print-right-margin* 80))
                    (write-fixture file package
                                   (format nil "~A~%(deftest checks (ok (matches (make->adder 1) ~S)))"
                                           body (write-to-string adder)))))
                (compile-fixture file fasl)
                (setf (fdefinition make-adder) (constantly adder))))
             (let ((test (find-symbol "CHECKS" package)))
               (when make-adder
                 (rove:testing "normal comparison"
                   (check-rejected-snapshot file test reason)))
               (rove:testing body
                 (check-rejected-snapshot file test reason :update t))))))))))

(rove:deftest snapshot-update-support
  (multiple-value-bind (support status)
      (find-symbol "REQUIRE-SNAPSHOT-UPDATE-SUPPORT" "ROVE/CORE/SNAPSHOT")
    (rove:ok (and (eq status :external) (fboundp support))
             "REQUIRE-SNAPSHOT-UPDATE-SUPPORT is exported and defined")
    (when (and support (fboundp support))
      (let ((rove:*update-snapshots* t))
        (rove:ok (rove:signals (funcall support "Clozure Common Lisp")))
        (rove:ok (not (rove:signals (funcall support "SBCL")))))
      (let ((rove:*update-snapshots* nil))
        (rove:ok (not (rove:signals (funcall support "Clozure Common Lisp"))))))))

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
       (dolist (update '(nil #+sbcl t))
         (rove:ok (run-fixture system :update update)))
       (let ((rove/core/stats:*stats* nil)
             (rove:*update-snapshots* t))
         (rove:ng (funcall (find-symbol "OUTSIDE-RUN" package))))
       (rove:ok (equalp before (fixture-bytes file)))))))

#+sbcl
(rove:deftest snapshots-inside-failing
  (let ((protected "(defun check-snapshots ()
  (ok (matches \"actual\" \"\"))
  (ok (= (identity 2) 1)))
(deftest expected-failures
  (failing \"direct\"
    (ok (matches \"actual\" \"old\"))
    (ok (= (identity 2) 1)))
  (failing \"nested\"
    (testing \"checks\"
      (ok (matches \"actual\" \"old\"))
      (ok (= (identity 2) 1))))
  (failing \"function call\"
    (loop repeat 2 do (check-snapshots))))"))
    (call-with-fixture
     protected
     (lambda (file package system fasl)
       (declare (ignore package fasl))
       (let ((before (fixture-bytes file)))
         (rove:ok (run-fixture system))
         (rove:ok (run-fixture system :update t))
         (rove:ok (equalp before (fixture-bytes file))))))
    (call-with-fixture
     (format nil "~A~%(deftest outside (ok (matches \"actual\" \"old\")))" protected)
     (lambda (file package system fasl)
       (declare (ignore fasl))
       (rove:ok (run-fixture system :update t))
       (rove:ok
        (equalp (fixture-bytes file)
                (sb-ext:string-to-octets
                 (fixture-source
                  package
                  (format nil "~A~%(deftest outside (ok (matches \"actual\" \"actual\")))"
                          protected))
                 :external-format :utf-8)))))))

#+sbcl
(rove:deftest snapshots-shared-with-failing
  (let ((helper "(defun check-snapshots ()
  (ok (matches \"actual\" \"old\"))
  (ok (= (identity 2) 1)))")
        (expected "(deftest expected-failures (failing \"shared\" (check-snapshots)))")
        (ordinary "(deftest ordinary-check (check-snapshots))")
        (outside "(deftest outside (ok (matches \"actual\" \"old\")))")
        (updated "(deftest outside (ok (matches \"actual\" \"actual\")))"))
    (dolist (tests (list (list expected ordinary) (list ordinary expected)))
      (let ((shared (format nil "~A~%~{~A~%~}" helper tests)))
        (call-with-fixture
         (concatenate 'string shared outside)
         (lambda (file package system fasl)
           (declare (ignore fasl))
           (rove:ng (run-fixture system))
           (rove:ng (run-fixture system :update t))
           (rove:ok
            (equalp (fixture-bytes file)
                    (sb-ext:string-to-octets
                     (fixture-source package (concatenate 'string shared updated))
                     :external-format :utf-8)))
           (rove:ng (run-fixture system))))))))
