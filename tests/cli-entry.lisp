(defpackage #:rove/tests/cli-entry
  (:use #:cl #:rove)
  (:import-from #:rove/cli))
(in-package #:rove/tests/cli-entry)

(defun capture-cli (&rest arguments)
  (let ((*default-reporter* :quiet))
    (apply #'capture-cli-output arguments)))

(defun capture-cli-output (&rest arguments)
  (let ((*standard-output* (make-string-output-stream))
        (*error-output* (make-string-output-stream))
        (*rove-standard-output* nil)
        (*rove-error-output* nil))
    (let ((status (rove/cli::run-cli arguments)))
      (values status
              (get-output-stream-string *standard-output*)
              (get-output-stream-string *error-output*)))))

(defun read-cli-log (output)
  (let* ((marker "  log: ")
         (start (search marker output)))
    (when start
      (let* ((start (+ start (length marker)))
             (path (subseq output start (position #\Newline output :start start))))
        (when (probe-file path)
          (unwind-protect (uiop:read-file-string path)
            (delete-file path)))))))

(defun cli-total (output)
  (find-if (lambda (line) (uiop:string-prefix-p "TOTAL " line))
           (uiop:split-string output :separator '(#\Newline))))

(defun cli-failure-lines (output)
  (count-if (lambda (line) (uiop:string-prefix-p "ERROR " line))
            (uiop:split-string output :separator '(#\Newline))))

(defun call-with-cli-fixture (function)
  (uiop:with-temporary-file (:pathname marker :prefix "rove-cli-test-")
    (let* ((marker (truename marker))
           (name (string-downcase (pathname-name marker)))
           (package (string-upcase name))
           (source (make-pathname :name name :type "lisp" :defaults marker))
           (definition (make-pathname :name name :type "asd" :defaults marker))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq)))
      (unwind-protect
           (funcall function name package source definition)
        (asdf:clear-system name)
        (asdf:clear-system (format nil "~A/tests" name))
        (when (find-package package)
          (delete-package package))
        (dolist (path (list source definition))
          (when (probe-file path)
            (delete-file path)))))))

(defun write-fixture-source (path package body)
  (with-open-file (stream path :direction :output)
    (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%" package package)
    (write-string body stream)))

(defun write-fixture-definition (path name &rest test-op)
  (let ((*package* (find-package :cl-user)))
    (with-open-file (stream path :direction :output)
      (format stream "(asdf:defsystem ~S :components ((:file ~S))" name name)
      (when test-op
        (format stream "~% :perform (asdf:test-op (op system) ~{~S~^ ~})" test-op))
      (format stream ")~%"))))

(defun write-delegating-fixture-definition (path name subsystem signal-error &key dependency)
  (with-open-file (stream path :direction :output)
    (format stream "(asdf:defsystem ~S~@[ :depends-on (~S)~] :in-order-to ((asdf:test-op (asdf:test-op ~S))))~%"
            name dependency subsystem)
    (format stream "(asdf:defsystem ~S :depends-on (~S) :components ((:file ~S))~%"
            subsystem name name)
    (format stream " :perform (asdf:test-op (op system)~% (declare (ignore op))~% ~A))~%"
            (if signal-error
                "(unless (uiop:symbol-call :rove :run system) (error \"delegated tests failed\"))"
                "(uiop:symbol-call :rove :run system)"))))

#+(and sbcl unix)
(defun documented-cli-command ()
  (let* ((lines (uiop:read-file-lines (asdf:system-relative-pathname "rove" "docs/cli.md")))
         (section (member "### Running from SBCL" lines :test #'equal))
         (block (rest (member "```sh" section :test #'equal)))
         (end (member "```" block :test #'equal)))
    (unless (and end (not (eq block end)))
      (error "Missing shell command under Running from SBCL."))
    (string-right-trim '(#\Space #\Tab #\Return #\Newline)
                       (format nil "~{~A~^~%~}" (ldiff block end)))))

#+(and sbcl unix)
(defun loaded-source-registry ()
  (let ((directories
          (remove-duplicates
           (loop for name in (asdf:already-loaded-systems)
                 for system = (asdf:registered-system name)
                 for directory = (and system (asdf:system-source-directory system))
                 when directory collect directory)
           :test #'equal)))
    (mapcar (lambda (directory) (list :directory directory)) directories)))

#+(and sbcl unix)
(defun capture-cold-cli (cache target &key missing-cli)
  (let* ((registry (unless missing-cli (loaded-source-registry)))
         (command (documented-cli-command))
         (target-start (1+ (position #\Space command :from-end t))))
    (uiop:run-program
     (list "env" "CLAUDECODE=1" "ROVE_AGENT="
           (format nil "XDG_CACHE_HOME=~A" (namestring cache))
           "ASDF_OUTPUT_TRANSLATIONS=(:output-translations :enable-user-cache :ignore-inherited-configuration)"
           (format nil "CL_SOURCE_REGISTRY=~S"
                   `(:source-registry ,@registry :ignore-inherited-configuration))
           "sh" "-c"
           (format nil "~A\"$1\"" (subseq command 0 target-start))
           "documented-cli" (namestring target))
     :output :string :error-output :string :ignore-error-status t)))

(defvar *lisp-target-events* nil)

(deftest cli-entry
  (multiple-value-bind (status output errors) (capture-cli)
    (ok (= 2 status))
    (ok (equal "" output))
    (ok (= 1 (count #\Newline errors))))
  (dolist (passes '(t nil))
    (testing "A Lisp file runs the tests in both packages it defines"
      (call-with-cli-fixture
       (lambda (name package source definition)
         (declare (ignore name definition))
         (call-with-cli-fixture
          (lambda (other-name other-package other-source other-definition)
            (declare (ignore other-name other-source other-definition))
            (let ((*lisp-target-events* nil))
              (write-fixture-source
               source package
               "(deftest one (push :one rove/tests/cli-entry::*lisp-target-events*) (ok t))")
              (with-open-file (stream source :direction :output :if-exists :append)
                (format stream "~%(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%~
                                (deftest two (push :two rove/tests/cli-entry::*lisp-target-events*) (ok ~S))~%"
                        other-package other-package passes))
              (multiple-value-bind (status output errors) (capture-cli (namestring source))
                (ok (= (if passes 0 1) status))
                (ok (equal "" errors))
                (ok (equal '(:two :one) *lisp-target-events*))
                (ok (search (if passes
                                "TOTAL 2 tests: 2 passed, 0 failed"
                                "TOTAL 2 tests: 1 passed, 1 failed")
                            output))
                (read-cli-log output)))))))))
  (dolist (fixture '(("fixture cannot be loaded" "(error ~S)" nil)
                     ("later load error" "(ok nil)~%(error ~S)")
                     ("cleanup error" "(deftest fails (ok nil))~%(defhook always :after (error ~S))")
                     ("cleanup error after a load failure"
                      "(ok nil)~%(deftest passes (ok t))~%(defhook always :after (error ~S))"
                      "TOTAL 2 tests: 1 passed, 1 failed")))
    (destructuring-bind (reason body &optional (total "TOTAL 1 tests: 0 passed, 1 failed")) fixture
      (testing reason
        (call-with-cli-fixture
         (lambda (name package source definition)
           (declare (ignore name definition))
           (write-fixture-source source package (format nil body reason))
           (multiple-value-bind (status output errors) (capture-cli (namestring source))
             (ok (= (if total 1 2) status))
             (when total
               (ok (search total (or (cli-total output) ""))))
             (ok (and (uiop:string-prefix-p "ERROR " errors)
                      (= 1 (count #\Newline errors))
                      (search reason errors)))
             (read-cli-log output)
             (read-cli-log errors)))))))
  (testing "An earlier Lisp suite failure counts when a later suite's before hook errors"
    (call-with-cli-fixture
     (lambda (name package source definition)
       (declare (ignore name definition))
       (call-with-cli-fixture
        (lambda (other-name other-package other-source other-definition)
          (declare (ignore other-name other-source other-definition))
          (let ((reason "before hook error in the second suite"))
            (write-fixture-source source package
                                  "(deftest fails (ok nil))
                                   (rove:run-suite *package*)")
            (with-open-file (stream source :direction :output :if-exists :append)
              (format stream "~%(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%~
                              (deftest passes (ok t))~%(defhook fixture :before (error ~S))~%~
                              (rove:run-suite *package*)~%"
                      other-package other-package reason))
            (multiple-value-bind (status output errors) (capture-cli (namestring source))
              (ok (= 1 status))
              (ok (search "TOTAL 1 tests: 0 passed, 1 failed" (or (cli-total output) "")))
              (ok (and (uiop:string-prefix-p "ERROR " errors)
                       (= 1 (count #\Newline errors))
                       (search reason errors)))
              (read-cli-log output)
              (read-cli-log errors))))))))
  (dolist (fixture '((:parent-pass 0) (:parent-fail 1) (:parent-error 1)
                     (:subsystem 0) (:no-test-op 0)))
    (destructuring-bind (shape expected-status) fixture
      (testing (format nil "System named directly (~A)" shape)
        (call-with-cli-fixture
         (lambda (name package source definition)
           (let ((subsystem (format nil "~A/tests" name)))
             (write-fixture-source source package
                                   (format nil "(deftest once (ok ~S))" (zerop expected-status)))
             (if (eq shape :no-test-op)
                 (write-fixture-definition definition name)
                 (write-delegating-fixture-definition definition name subsystem
                                                     (eq shape :parent-error)))
             (asdf:load-asd definition)
             (multiple-value-bind (status output errors)
                 (capture-cli (if (eq shape :subsystem) subsystem name))
               (ok (= expected-status status))
               (ok (search (format nil "TOTAL 1 tests: ~D passed, ~D failed"
                                   (- 1 expected-status) expected-status)
                           output))
               (if (eq shape :parent-error)
                   (ok (uiop:string-prefix-p "ERROR delegated tests failed" errors))
                   (ok (equal "" errors)))
               (read-cli-log output)
               (read-cli-log errors))))))))
  (testing "A dependency run during load does not skip the named system's test-op"
    (call-with-cli-fixture
     (lambda (helper-name helper-package helper-source helper-definition)
       (write-fixture-source helper-source helper-package
                             "(deftest helper-passes (ok t)) (rove:run-suite *package*)")
       (write-fixture-definition helper-definition helper-name)
       (asdf:load-asd helper-definition)
       (call-with-cli-fixture
        (lambda (name package source definition)
          (write-fixture-source source package "(deftest fails (ok nil))")
          (write-delegating-fixture-definition definition name (format nil "~A/tests" name) nil
                                              :dependency helper-name)
          (asdf:load-asd definition)
          (multiple-value-bind (status output errors) (capture-cli name)
            (ok (= 1 status))
            (ok (equal "" errors))
            (ok (search "TOTAL 2 tests: 1 passed, 1 failed" output))
            (read-cli-log output)))))))
  (dolist (reporter '("quiet" "spec" "dot"))
    (testing (format nil "~A reporter for a suite run during source load" reporter)
      (call-with-cli-fixture
       (lambda (name package source definition)
         (declare (ignore name definition))
         (write-fixture-source source package
                               "(defvar *runs* 0)
                                (deftest second-run-passes (ok (= 2 (incf *runs*))))
                                (rove:run-suite *package*)")
         (multiple-value-bind (status output errors)
             (capture-cli "-r" reporter "--disable-colors" (namestring source))
           (ok (= 1 status))
           (ok (equal "" errors))
           (ok (= 2 (symbol-value (find-symbol "*RUNS*" package))))
           (when (equal "quiet" reporter)
             (ok (uiop:string-prefix-p "ERROR " output))
             (ok (search "TOTAL 2 tests: 1 passed, 1 failed" output))
             (read-cli-log output)))))))
  (dolist (form '("(testing \"load-time\" (ok t))" "(rove:plan 1)"
                  "(failing \"load-time\" (ok nil))"))
    (dolist (reporter '("quiet" "spec" "dot"))
      (testing (format nil "~A reporter loads ~A" reporter form)
        (call-with-cli-fixture
         (lambda (name package source definition)
           (declare (ignore name definition))
           (write-fixture-source source package
                                 (format nil "~A~%(deftest passes (ok t))" form))
           (multiple-value-bind (status output errors)
               (capture-cli "-r" reporter "--disable-colors" (namestring source))
             (ok (= 0 status))
             (ok (equal "" errors))
             (when (equal "quiet" reporter)
               (ok (uiop:string-prefix-p "TOTAL 1 tests: 1 passed, 0 failed" output))
               (read-cli-log output))))))))
  (dolist (reporter '("quiet" "spec" "dot"))
    (dolist (shape '(:wrapped :wrapped-ok :load-testing :load-ok :test-op))
      (testing (format nil "~A reporter counts ~A failures" reporter shape)
        (call-with-cli-fixture
         (lambda (name package source definition)
           (let* ((wrapped (member shape '(:wrapped :wrapped-ok)))
                  (load-time (member shape '(:load-testing :load-ok)))
                  (run `(rove:run ,name))
                  (target (if load-time source definition)))
             (write-fixture-source
              source package
              (case shape
                ((:wrapped :wrapped-ok)
                 "(defvar *runs* 0) (deftest second-run-passes (ok (= 2 (incf *runs*))))")
                (:load-testing "(testing \"load-time\" (ok nil)) (deftest passes (ok t))")
                (:load-ok "(ok nil) (deftest passes (ok t))")
                (:test-op "(deftest passes (ok t))")))
             (unless load-time
               (apply #'write-fixture-definition definition name
                      (case shape
                        (:wrapped `((rove:testing "all" ,run)))
                        (:wrapped-ok `((rove:testing "all" (rove:ok ,run))))
                        (:test-op `((rove:testing "outer" (rove:ok nil)) ,run)))))
             (multiple-value-bind (status output errors)
                 (capture-cli "-r" reporter "--disable-colors" (namestring target))
               (ok (= 1 status))
               (ok (zerop (cli-failure-lines errors)))
               (when wrapped
                 (ok (= 1 (symbol-value (find-symbol "*RUNS*" package)))))
               (when (equal "quiet" reporter)
                 (ok (equal "" errors))
                 (let ((passed (if wrapped 0 1))
                       (failed (if (eq shape :wrapped-ok) 2 1))
                       (total (cli-total output)))
                   (ok (and total
                            (uiop:string-prefix-p
                             (format nil "TOTAL ~D tests: ~D passed, ~D failed, 0 skipped ("
                                     (+ passed failed) passed failed)
                             total)))
                   (ok (= failed (cli-failure-lines output)))
                   (read-cli-log (or total "")))))))))))
  (testing "A test-op that runs a suite directly"
    (call-with-cli-fixture
     (lambda (name package source definition)
       (write-fixture-source source package
                             "(defvar *runs* 0)
                              (deftest fails-first (ok (< 1 (incf *runs*))))")
       (write-fixture-definition definition name `(rove:run-suite (find-package ,package)))
       (multiple-value-bind (status output errors) (capture-cli (namestring definition))
         (ok (= 1 status))
         (ok (equal "" errors))
         (ok (uiop:string-prefix-p "ERROR " output))
         (ok (= 2 (symbol-value (find-symbol "*RUNS*" package))))
         (ok (search "TOTAL 2 tests: 1 passed, 1 failed" output))
         (read-cli-log output)))))
  (dolist (selection '(("dot" nil) ("dot" :spec) ("spec" :dot)))
    (destructuring-bind (reporter style) selection
      (testing (format nil "CLI reporter ~A overrides test-op suite style ~A" reporter style)
        (call-with-cli-fixture
         (lambda (name package source definition)
           (write-fixture-source source package "(deftest passes (ok t))")
           (write-fixture-definition
            definition name
            `(uiop:symbol-call :rove :run-suite (find-package ,package)
                               ,@(when style (list :style style))))
           (multiple-value-bind (status output errors)
               (capture-cli "-r" reporter "--disable-colors" (namestring definition))
             (ok (= 0 status))
             (ok (zerop (cli-failure-lines errors)))
             (let ((lines (uiop:split-string output :separator '(#\Newline))))
               (cond ((equal "dot" reporter)
                      (ok (member "." lines :test #'equal))
                      (ok (not (search "Summary:" output))))
                     (t
                      (ok (not (member "." lines :test #'equal)))
                      (ok (search "Summary:" output)))))))))))
  (dolist (passes '(t nil))
    (testing (format nil "Named system with only a load-time assertion of ~A" passes)
      (call-with-cli-fixture
       (lambda (name package source definition)
         (write-fixture-source source package (format nil "(testing \"load-time\" (ok ~S))" passes))
         (write-fixture-definition definition name)
         (asdf:load-asd definition)
         (multiple-value-bind (status output errors) (capture-cli name)
           (if passes
               (progn
                 (ok (= 2 status))
                 (ok (search (format nil "No tests found for ~S." name) errors)))
               (progn
                 (ok (= 1 status))
                 (ok (search "TOTAL 1 tests: 0 passed, 1 failed" output))))
           (read-cli-log output)
           (read-cli-log errors))))))
  (testing "An ASD test-op runs one suite before the CLI runs the whole system"
    (call-with-cli-fixture
     (lambda (name package source definition)
       (call-with-cli-fixture
        (lambda (other-name other-package other-source other-definition)
          (declare (ignore other-definition))
          (write-fixture-source source package "(deftest passes (ok t))")
          (write-fixture-source other-source other-package "(deftest fails (ok nil))")
          (with-open-file (stream definition :direction :output)
            (format stream "(asdf:defsystem ~S :serial t :components ((:file ~S) (:file ~S))~
                            ~% :perform (asdf:test-op (op system) (rove:run-suite (find-package ~S))))~%"
                    name name other-name package))
          (multiple-value-bind (status output errors) (capture-cli (namestring definition))
            (ok (= 1 status))
            (ok (equal "" errors))
            (ok (uiop:string-prefix-p (format nil "ERROR ~A::fails" (string-downcase other-package))
                                      output))
            (ok (search "TOTAL 3 tests: 2 passed, 1 failed" output))
            (read-cli-log output)))))))
  (testing "A different system's run does not replace the ASD target's run"
    (call-with-cli-fixture
     (lambda (other-name other-package other-source other-definition)
       (write-fixture-source other-source other-package "(deftest passes (ok t))")
       (write-fixture-definition other-definition other-name)
       (asdf:load-asd other-definition)
       (call-with-cli-fixture
        (lambda (name package source definition)
          (write-fixture-source source package "(deftest fails (ok nil))")
          (write-fixture-definition definition name `(rove:run ,other-name))
          (multiple-value-bind (status output errors) (capture-cli (namestring definition))
            (ok (= 1 status))
            (ok (equal "" errors))
            (ok (search "TOTAL 2 tests: 1 passed, 1 failed" output))
            (read-cli-log output)))))))
  (testing "A system loaded by name runs its suite during load"
    (call-with-cli-fixture
     (lambda (name package source definition)
       (write-fixture-source source package
                             "(defvar *runs* 0)
                              (deftest second-run-passes (ok (= 2 (incf *runs*))))
                              (rove:run-suite *package*)")
       (write-fixture-definition definition name)
       (asdf:load-asd definition)
       (multiple-value-bind (status output errors) (capture-cli name)
         (ok (= 1 status))
         (ok (equal "" errors))
         (ok (= 2 (symbol-value (find-symbol "*RUNS*" package))))
         (ok (search "TOTAL 2 tests: 1 passed, 1 failed" output))
         (read-cli-log output)))))
  (testing "A nested suite result is available to the deftest"
    (call-with-cli-fixture
     (lambda (name package source definition)
       (declare (ignore name definition))
       (write-fixture-source source package
                             "(defvar *inside* nil)
                              (deftest nested
                                (if *inside*
                                    (ok nil)
                                    (let ((*inside* t))
                                      (ok (not (rove:run-suite *package*))))))")
       (multiple-value-bind (status output errors) (capture-cli (namestring source))
         (ok (= 0 status))
         (ok (equal "" errors))
         (ok (uiop:string-prefix-p "TOTAL 1 tests: 1 passed, 0 failed" output))
         (read-cli-log output)))))
  (dolist (reporter '("quiet" "spec" "dot"))
    (testing (format nil "~A reporter preserves output captured by a deftest" reporter)
      (call-with-cli-fixture
       (lambda (name package source definition)
         (declare (ignore name definition))
         (write-fixture-source
          source package
          "(defvar *inside* nil)
           (deftest outer
             (if *inside*
                 (ok t \"inner-marker\")
                 (let ((*inside* t))
                   (ok (search \"inner-marker\"
                               (with-output-to-string (*standard-output*)
                                 (rove:run-suite *package* :style :spec)))))))")
         (multiple-value-bind (status output errors)
             (capture-cli "-r" reporter "--disable-colors" (namestring source))
           (ok (= 0 status))
           (ok (equal "" errors))
           (when (equal "quiet" reporter)
             (ok (uiop:string-prefix-p "TOTAL 1 tests: 1 passed, 0 failed" output))
             (read-cli-log output)))))))
  (testing "A nested system result is available to the deftest"
    (call-with-cli-fixture
     (lambda (name package source definition)
       (write-fixture-source source package "(deftest fails (ok nil))")
       (write-fixture-definition definition name)
       (asdf:load-asd definition)
       (call-with-cli-fixture
        (lambda (outer-name outer-package outer-source outer-definition)
          (declare (ignore outer-name outer-definition))
          (write-fixture-source
           outer-source outer-package
           (format nil "(deftest outer (ok (not (rove:run ~S :style :none))))" name))
          (multiple-value-bind (status output errors) (capture-cli (namestring outer-source))
            (ok (= 0 status))
            (ok (equal "" errors))
            (ok (uiop:string-prefix-p "TOTAL 1 tests: 1 passed, 0 failed" output))
            (read-cli-log output)))))))
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source
      source package
      "(defvar *runs* 0)
       (deftest second-run-passes (ok (= 2 (incf *runs*))))")
     (write-fixture-definition definition name
                               `(rove:run ,name :style :spec) `(rove:run ,name))
     (multiple-value-bind (status output errors) (capture-cli (namestring definition))
       (ok (= 1 status))
       (ok (equal "" errors))
       (ok (search "TOTAL 2 tests: 1 passed, 1 failed" output))
       (ok (read-cli-log output)))))
  (dolist (fixture '(("RUN" (assert (rove:run :fixture)))
                     ("tests failed" (unless (rove:run :fixture) (error "tests failed")))
                     ("OK" (let ((ok (rove:run :fixture))) (assert ok)))
                     ("AND" (assert (and (rove:run :fixture) (rove:run :fixture))))
                     ("SYMBOL-CALL" (assert (uiop:symbol-call :rove :run :fixture)))
                     ("suite failed" (unless (rove:run-suite (find-package :package))
                                       (error "suite failed")))
                     ("database is down\\ntry again" (rove:run :fixture)
                      (error "database is down~%try again"))
                     ("PROBE-FILE" (rove:run :fixture) (assert (probe-file :missing-file)))))
    (destructuring-bind (reason &rest test-op) fixture
      (dolist (reporter '("quiet" "spec" "dot"))
        (testing (format nil "~A reporter after ~A" reporter reason)
          (call-with-cli-fixture
           (lambda (name package source definition)
             (write-fixture-source source package "(deftest fails (ok nil))")
             (let ((missing (make-pathname :type "missing" :defaults source)))
               (apply #'write-fixture-definition definition name
                      (sublis (list (cons :fixture name) (cons :package package)
                                    (cons :missing-file (namestring missing)))
                              test-op)))
             (multiple-value-bind (status output errors)
                 (capture-cli "-r" reporter "--disable-colors" (namestring definition))
               (ok (= 1 status))
               (let ((lines (remove-if-not (lambda (line) (uiop:string-prefix-p "ERROR " line))
                                           (uiop:split-string errors :separator '(#\Newline)))))
                 (ok (and (= 1 (length lines)) (search reason (first lines) :test #'char-equal))
                     "One terminal error line gives the test-op reason"))
               (when (equal "quiet" reporter)
                 (ok (= 1 (count #\Newline errors)))
                 (ok (search "TOTAL 1 tests: 0 passed, 1 failed" output))
                 (read-cli-log output))
               (read-cli-log errors))))))))
  (dolist (phase '(:before-run :after-pass :setup :hook))
    (call-with-cli-fixture
     (lambda (name package source definition)
       (let ((reason (format nil "fixture error in ~A" phase))
             (run `(rove:run ,name)))
         (write-fixture-source
          source package
          (format nil "~A~%(deftest fixture-test (ok ~A))"
                  (case phase
                    (:setup (format nil "(defvar *runs* 0)~%~
                                         (setup (when (= 2 (incf *runs*)) (error ~S)))" reason))
                    (:hook (format nil "(defvar *runs* 0)~%~
                                        (defhook fixture :before~%~
                                          (when (= 2 (incf *runs*)) (error ~S)))" reason))
                    (otherwise ""))
                  (eq phase :after-pass)))
         (apply #'write-fixture-definition definition name
                (case phase
                  (:before-run `((error ,reason) ,run))
                  (:after-pass `(,run (error ,reason)))
                  (otherwise (list run run))))
         (testing reason
           (multiple-value-bind (status output errors) (capture-cli (namestring definition))
             (ok (= (if (member phase '(:setup :hook)) 1 2) status))
             (if (member phase '(:setup :hook))
                 (ok (search "TOTAL " output))
                 (ok (equal "" output)))
             (ok (and (uiop:string-prefix-p "ERROR " errors)
                      (= 1 (count #\Newline errors))
                      (search reason errors)))
             (read-cli-log errors)))))))
  #+(and sbcl unix)
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore definition))
     (write-fixture-source source package "(deftest fails (ok nil))")
     (let ((cache (merge-pathnames (make-pathname :directory `(:relative ,name))
                                   (uiop:pathname-directory-pathname source))))
       (unwind-protect
            (progn
              (multiple-value-bind (output errors status) (capture-cold-cli cache source)
                (ok (= 1 status))
                (ok (equal "" errors))
                (ok (= 2 (count #\Newline output)))
                (ok (uiop:string-prefix-p "ERROR " output))
                (ok (search "TOTAL 1 test" output))
                (read-cli-log output))
              (multiple-value-bind (output errors status)
                  (capture-cold-cli cache source :missing-cli t)
                (ok (= 2 status))
                (ok (equal "" output))
                (ok (= 1 (count #\Newline errors)))
                (ok (search "rove/cli" errors :test #'char-equal))))
         (when (probe-file cache)
           (uiop:delete-directory-tree cache :validate t))))))
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source
      source package
      "(write-line \"load-error marker\" *error-output*)
       (error \"load failed\")")
     (multiple-value-bind (status output errors) (capture-cli (namestring source))
       (ok (= 2 status))
       (ok (equal "" output))
       (ok (= 1 (count #\Newline errors)))
       (let ((log (read-cli-log errors)))
         (ok (and log (search "load-error marker" log))))))))

(deftest standalone-quiet-runs
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source
      source package
      "(defvar *runs* 0)
       (defvar *shared-failure* (make-instance 'rove:failed-assertion :form nil))
       (deftest fails
         (format t \"run-~D-marker~%\" (incf *runs*))
         (rove/core/stats:record rove/core/stats:*stats* *shared-failure*))")
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (asdf:load-system name)
     (let* ((*standard-output* (make-string-output-stream))
            (*error-output* (make-string-output-stream))
            (*report-stream* (make-synonym-stream '*standard-output*))
            (*rove-standard-output* nil)
            (*rove-error-output* nil)
            (first-passed (rove:run name :style :quiet))
            (first-output (get-output-stream-string *standard-output*))
            (second-passed (rove:run name :style :quiet))
            (second-output (get-output-stream-string *standard-output*))
            (first-total (cli-total first-output))
            (second-total (cli-total second-output)))
       (ok (null first-passed))
       (ok (null second-passed))
       (dolist (output (list first-output second-output))
         (ok (= 1 (cli-failure-lines output)))
         (let ((total (cli-total output)))
           (ok (and total (uiop:string-prefix-p "TOTAL 1 tests: 0 passed, 1 failed," total)))))
       (let ((first-log (read-cli-log (or first-total "")))
             (second-log (read-cli-log (or second-total ""))))
         (ok (and first-log (search "run-1-marker" first-log)
                  (not (search "run-2-marker" first-log))))
         (ok (and second-log (search "run-2-marker" second-log)
                  (not (search "run-1-marker" second-log)))))))))
