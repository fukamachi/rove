(defpackage #:rove/tests/suite-plan-mismatch
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-target #:invoke-cli)
  (:import-from #:rove/tests/cli-entry #:call-with-cli-fixture #:write-fixture-source #:write-fixture-definition)
  (:import-from #:rove/tests/cli-json #:read-json-output #:record-types #:field))
(in-package #:rove/tests/suite-plan-mismatch)

(defun invoke-plan-cli (target name system-hook-p reporter &rest options)
  (let ((arguments (append (list target "--disable-colors") options
                           (when (and system-hook-p (uiop:string-suffix-p target ".lisp"))
                             (list "--system" name)))))
    (if (string= reporter "none")
        (let ((*default-reporter* :none))
          (apply #'rove/tests/cli-entry::capture-cli-output arguments))
        (apply #'invoke-cli "-r" reporter arguments))))

(deftest suite-plan-status
  (dolist (system-hook-p '(nil t))
    (dolist (matching-p '(nil t))
      (call-with-cli-fixture
       (lambda (name package source definition)
         (let ((plan (if system-hook-p (if matching-p 1 5) 2)))
           (write-fixture-source
            source package
            (format nil "~A~%(deftest good (ok t))~%~A"
                    (if system-hook-p
                        (format nil "(system-setup ~S (plan ~D))" name plan)
                        (format nil "(setup (plan ~D))" plan))
                    (if matching-p "(deftest other (ok t))" "")))
           (write-fixture-definition definition name)
           (asdf:load-asd definition)
           (dolist (target (list (namestring source) name))
             (dolist (reporter '("spec" "dot" "quiet" "none" "junit" "jsonl"))
               (multiple-value-bind (status output errors)
                   (invoke-plan-cli target name system-hook-p reporter)
                 (ok (= (if matching-p 0 1) status)
                     (format nil "~A ~A ~A ~A" system-hook-p reporter output errors))
                 (cond ((string= reporter "jsonl")
                        (let* ((records (read-json-output output))
                               (total (car (last records))))
                          (ok (= (if matching-p 0 1)
                                 (count "plan-mismatch" (record-types records) :test #'string=)))
                          (ok (= (if matching-p 0 1) (field total "failed")))
                          (ok (= (if matching-p 2 1) (field total "passed")))))
                       ((string= reporter "junit")
                        (ok (search (format nil "failures=~S" (if matching-p "0" "1")) output))
                        (ok (eq (not matching-p)
                                (not (null (search "planned" output :test #'char-equal))))))
                       (t
                        (ok (eq (not matching-p)
                                (not (null (search "planned" (concatenate 'string output errors)
                                                   :test #'char-equal))))))))))
           (multiple-value-bind (passed results) (run name :style :none)
             (ok (eq matching-p (not (null passed))))
             (ok (eq matching-p (not (null (passedp (first results))))))
             (unless system-hook-p
               (ok (eq matching-p
                       (not (null (passedp (first (rove:test-results (first results))))))))))))))))

(deftest failed-plan-result
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package
                           "(deftest bad-plan (plan 2) (ok t))
                            (deftest good (plan 1) (ok t))
                            (deftest bad (ok nil))")
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (multiple-value-bind (passed results) (run name :style :none)
       (ok (null passed))
       (let* ((suite (first (rove/core/result:test-results (first results))))
              (tests (rove/core/result:test-results suite)))
         (dolist (test tests)
           (ok (eq (typep test 'rove:passed) (not (null (passedp test)))))))))))

(deftest suite-plan-rerun
  (dolist (system-hook-p '(nil t))
    (dolist (test-fails-p '(nil t))
      (call-with-cli-fixture
       (lambda (name package source definition)
         (write-fixture-source
          source package
          (format nil "~A~%(deftest good (ok t))~%(deftest other (ok ~S))"
                  (if system-hook-p
                      (format nil "(system-setup ~S (plan 5))" name)
                      "(setup (plan 3))")
                  (not test-fails-p)))
         (write-fixture-definition definition name)
         (asdf:load-asd definition)
         (uiop:with-temporary-file (:pathname failed)
           (let ((path (namestring failed)))
             (dolist (target (list name (namestring source)))
               (multiple-value-bind (status output errors)
                   (invoke-plan-cli target name system-hook-p "jsonl" "--failed-file" path)
                 (declare (ignore output))
                 (ok (= 1 status) errors)
                 (ok (null (rove/core/run::read-rerun-file path))))
               (multiple-value-bind (status output errors)
                   (invoke-plan-cli target name system-hook-p "jsonl" "--rerun" path)
                 (ok (= 1 status) errors)
                 (let* ((records (read-json-output output))
                        (total (car (last records))))
                   (ok (= (if test-fails-p 1 2) (field total "passed")))
                   (ok (= (if test-fails-p 2 1) (field total "failed"))))))
             (ok (null (run name :style :none :failed-file path)))
             (ok (null (rove/core/run::read-rerun-file path))))))))))

(deftest individual-suite-plan
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source source package
                           "(defvar *count* 2)
                            (setup (plan *count*))
                            (deftest good (ok t))
                            (deftest other (ok t))")
     (load source)
     (let ((good (find-symbol "GOOD" package))
           (other (find-symbol "OTHER" package))
           (count (find-symbol "*COUNT*" package)))
       (dolist (planned '(2 3))
         (setf (symbol-value count) planned)
         (dolist (tests (list good (list good) (list good other)))
           (let* ((*enable-colors* nil)
                  (*report-stream* (make-string-output-stream))
                  (mismatch-p (and (= planned 3) (equal tests (list good other))))
                  (passed (let ((rove/core/test::*running-deftest* nil)
                                (rove/reporter::*report-invocation* nil))
                            (if (listp tests)
                                (run-tests tests :style :spec)
                                (run-test tests :style :spec))))
                  (output (get-output-stream-string *report-stream*)))
             (ok (eq (not mismatch-p) (not (null passed))))
             (ok (eq mismatch-p
                     (not (null (search "planned" output :test #'char-equal))))))))))))
