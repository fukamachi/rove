(defpackage #:rove/tests/partial-selection-plan
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture #:write-fixture-source #:write-fixture-definition)
  (:import-from #:rove/tests/cli-target #:call-with-target-project)
  (:import-from #:rove/tests/quiet-reporter #:capture-run)
  (:import-from #:rove/tests/cli-json #:field #:read-json-output)
  (:import-from #:rove/tests/suite-plan-mismatch #:invoke-plan-cli))
(in-package #:rove/tests/partial-selection-plan)

(defvar *passes* t)

(deftest partial-selection-plan
  (dolist (top-level-p '(nil t))
    (dolist (*passes* '(t nil))
      (dolist (selection '(:name :marks :shard :rerun :file))
        (call-with-cli-fixture
         (lambda (name package source definition)
           (write-fixture-source
            source package
            (format nil "~A~%
                         (deftest (first-test :marks :first) (ok rove/tests/partial-selection-plan::*passes*))
                         (deftest (another-test :marks :second) (ok rove/tests/partial-selection-plan::*passes*))"
                    (if top-level-p "(plan 2)" "(setup (plan 2))")))
           (write-fixture-definition definition name)
           (asdf:load-asd definition)
           (uiop:with-temporary-file (:pathname rerun)
             (with-open-file (stream rerun :direction :output :if-exists :supersede)
               (format stream "~A::first-test~%" name))
             (let ((args (ecase selection
                           (:name (list (format nil "~A::first-test" name)))
                           (:marks (list name "--marks" ":first"))
                           (:shard (list name "--shard" "0/2"))
                           (:rerun (list name "--rerun" (namestring rerun)))
                           (:file (list (namestring source) "--marks" ":first")))))
               (multiple-value-bind (status output errors)
                   (apply #'invoke-plan-cli (first args) name nil "spec" (rest args))
                 (ok (= (if *passes* 0 1) status) (format nil "~S ~A ~A" selection output errors))
                 (ok (null (search "planned" (concatenate 'string output errors)
                                   :test #'char-equal))))))))))))

(deftest whole-selection-plan
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package
                           "(setup (plan 3))
                            (deftest (first-test :marks :all) (ok t))
                            (deftest (another-test :marks :all) (ok t))")
     (write-fixture-definition definition name `(assert (rove:run ,name)))
     (asdf:load-asd definition)
     (dolist (args (list (list name)
                         (list (format nil "~A::*" name))
                         (list name "--marks" ":all")
                         (list name "--shard" "0/1")))
       (multiple-value-bind (status output errors)
           (apply #'invoke-plan-cli (first args) name nil "spec" (rest args))
         (ok (= 1 status))
         (ok (search "planned" (concatenate 'string output errors) :test #'char-equal))))
     (ok (not (run name :style :none)))
     (ok (not (run-suite package :style :none)))
     (ok (handler-case (progn (asdf:test-system name) nil)
           (simple-error () t))))))

(deftest delegated-partial-plan
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package
                           "(plan 2)
                            (deftest (first-test :marks :first) (ok t))
                            (deftest another-test (ok t))")
     (write-fixture-definition definition name `(assert (rove:run ,name)))
     (asdf:load-asd definition)
     (multiple-value-bind (status output errors)
         (invoke-plan-cli name name nil "spec" "--marks" ":first")
       (ok (= 0 status) (format nil "~A ~A" output errors))
       (ok (null (search "planned" (concatenate 'string output errors) :test #'char-equal)))))))

(deftest file-partial-plan
  (dolist (top-level-p '(nil t))
    (dolist (*passes* '(t nil))
      (call-with-target-project
       nil
       (lambda (system foo bar)
         (let* ((root (asdf:system-source-directory system))
                (source (merge-pathnames "tests/foo.lisp" root))
                (other (merge-pathnames "tests/bar.lisp" root)))
           (with-open-file (stream source :direction :output :if-exists :supersede)
             (format stream "(defpackage ~S (:use #:cl #:rove)) (in-package ~S)~%~A~%
                             (deftest first-test (ok rove/tests/partial-selection-plan::*passes*))"
                     (string-upcase foo) (string-upcase foo)
                     (if top-level-p "(plan 2)" "(setup (plan 2))")))
           (with-open-file (stream other :direction :output :if-exists :supersede)
             (format stream "(in-package ~S) (deftest another-test (ok t))~%
                             (defpackage ~S (:use #:cl #:rove)) (in-package ~S)
                             (setup (plan 2)) (deftest (whole-test :marks :first) (ok t))"
                     (string-upcase foo) (string-upcase bar) (string-upcase bar)))
           (multiple-value-bind (status output errors)
               (invoke-plan-cli (namestring source) system t "spec")
             (ok (= (if *passes* 0 1) status) (format nil "~A ~A" output errors))
             (ok (null (search "planned" (concatenate 'string output errors) :test #'char-equal))))))))))

(deftest local-and-other-suite-plan
  (call-with-target-project
   nil
   (lambda (system foo bar)
     (let ((root (asdf:system-source-directory system)))
       (with-open-file (stream (merge-pathnames "tests/foo.lisp" root)
                               :direction :output :if-exists :supersede)
         (format stream "(defpackage ~S (:use #:cl #:rove)) (in-package ~S)
                         (setup (plan 3))
                         (deftest (first-test :marks :first) (ok t))
                         (deftest (bad-plan :marks :bad) (plan 2) (ok t))
                         (deftest another-test (ok t))"
                 (string-upcase foo) (string-upcase foo)))
       (with-open-file (stream (merge-pathnames "tests/bar.lisp" root)
                               :direction :output :if-exists :supersede)
         (format stream "(defpackage ~S (:use #:cl #:rove)) (in-package ~S)
                         (setup (plan 5)) (deftest (whole-test :marks :first) (ok t))"
                 (string-upcase bar) (string-upcase bar)))
       (multiple-value-bind (status output errors)
           (invoke-plan-cli system system nil "spec" "--marks" ":first")
         (ok (= 1 status))
         (ok (search "planned 5 tests, ran 1" (concatenate 'string output errors)
                     :test #'char-equal))
         (ok (null (search "planned 3" (concatenate 'string output errors) :test #'char-equal))))
       (multiple-value-bind (status output errors)
           (invoke-plan-cli (concatenate 'string foo "::bad-plan") system nil "quiet")
         (ok (= 1 status))
         (ok (search "planned 2" (concatenate 'string output errors) :test #'char-equal))
         (ok (null (search "planned 3" (concatenate 'string output errors) :test #'char-equal))))))))

(deftest individual-partial-plan
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source source package
                           "(setup (plan 2))
                            (deftest first-test (ok rove/tests/partial-selection-plan::*passes*))
                            (deftest another-test (ok t))")
     (load source)
     (let ((test (find-symbol "FIRST-TEST" package)))
       (dolist (*passes* '(t nil))
         (dolist (tests (list test (list test) (list test test)))
           (let* ((*report-stream* (make-string-output-stream))
                  (passed (let ((rove/core/test::*running-deftest* nil)
                                (rove/reporter::*report-invocation* nil))
                            (if (listp tests)
                                (run-tests tests :style :spec)
                                (run-test tests :style :spec))))
                  (output (get-output-stream-string *report-stream*)))
             (ok (eq *passes* (not (null passed))))
             (ok (null (search "planned" output :test #'char-equal))))))))))

(deftest run-partial-load-plan
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package
                           "(plan 2)
                            (deftest (first-test :marks :first) (ok t))
                            (deftest another-test (ok t))")
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (let ((*report-stream* (make-string-output-stream)))
       (ok (run name :style :spec :marks :first))
       (ok (null (search "planned" (get-output-stream-string *report-stream*)
                         :test #'char-equal)))))))

(deftest interleaved-individual-plans
  (call-with-target-project
   nil
   (lambda (system foo bar)
     (let ((root (asdf:system-source-directory system)))
       (with-open-file (stream (merge-pathnames "tests/foo.lisp" root)
                               :direction :output :if-exists :supersede)
         (format stream "(defpackage ~S (:use #:cl #:rove)) (in-package ~S)
                         (defvar *count* 2) (setup (plan *count*))
                         (deftest first-test (ok t)) (deftest another-test (ok t))"
                 (string-upcase foo) (string-upcase foo)))
       (with-open-file (stream (merge-pathnames "tests/bar.lisp" root)
                               :direction :output :if-exists :supersede)
         (format stream "(defpackage ~S (:use #:cl #:rove)) (in-package ~S)
                         (setup (plan 2))
                         (deftest first-test (ok t)) (deftest another-test (ok t))"
                 (string-upcase bar) (string-upcase bar)))
       (asdf:load-system system)
       (let ((first (find-symbol "FIRST-TEST" (string-upcase foo)))
             (another (find-symbol "ANOTHER-TEST" (string-upcase foo)))
             (other (find-symbol "FIRST-TEST" (string-upcase bar)))
             (count (find-symbol "*COUNT*" (string-upcase foo)))
             (rove/core/test::*running-deftest* nil))
         (dolist (planned '(2 3))
           (setf (symbol-value count) planned)
           (dolist (tests (list (list first another other) (list first other another)))
             (let* ((*report-stream* (make-string-output-stream))
                    (passed (run-tests tests :style :spec))
                    (output (get-output-stream-string *report-stream*)))
               (ok (eq (= planned 2) (not (null passed))))
               (ok (eq (= planned 3) (not (null (search "planned" output :test #'char-equal)))))))))))))

(deftest individual-jsonl-plan
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source source package
                           "(setup (plan 3))
                            (deftest first-test (ok t)) (deftest another-test (ok t))")
     (load source)
     (let ((tests (list (find-symbol "FIRST-TEST" package)
                        (find-symbol "ANOTHER-TEST" package)))
           (rove/core/test::*running-deftest* nil))
       (multiple-value-bind (passed output)
           (capture-run (lambda () (run-tests tests :style :jsonl)))
         (ok (null passed))
         (let* ((records (read-json-output output))
                (mismatches (remove-if-not (lambda (record)
                                            (equal "plan-mismatch" (field record "type")))
                                          records)))
           (ok (= 1 (length mismatches)))
           (ok (eql 3 (field (first mismatches) "planned")))
           (ok (eql 2 (field (first mismatches) "actual")))))))))
