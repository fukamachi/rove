(defpackage #:rove/tests/cli-junit
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #+(and sbcl unix) #:loaded-source-registry
                #:read-cli-log
                #:write-fixture-definition
                #:write-fixture-source)
  (:import-from #:rove/tests/cli-target
                #:call-with-target-project))
(in-package #:rove/tests/cli-junit)

#+(and sbcl unix)
(deftest junit-on-standard-output-with-interactive-child
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source
      source package
      "(deftest passes
         (uiop:run-program '(\"printf\" \"child output\") :output :interactive)
         (ok t))")
     (multiple-value-bind (output errors status)
         (uiop:run-program
          (list "env"
                (format nil "CL_SOURCE_REGISTRY=~S"
                        `(:source-registry ,@(loaded-source-registry)
                          :ignore-inherited-configuration))
                (namestring (asdf:system-relative-pathname "rove" "bin/rove"))
                "-r" "junit" (namestring source))
          :output :string :error-output :string :ignore-error-status t)
       (ok (= 0 status) errors)
       (ok (uiop:string-prefix-p "<?xml " output))
       (ok (search "tests=\"1\" failures=\"0\"" output))
       (ok (null (search "child output" output)))))))

#+(and sbcl unix)
(deftest junit-with-closed-standard-output
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source source package "(deftest passes (ok t))")
     (multiple-value-bind (output errors status)
         (uiop:run-program
          (list "env"
                (format nil "CL_SOURCE_REGISTRY=~S"
                        `(:source-registry ,@(loaded-source-registry)
                          :ignore-inherited-configuration))
                "sbcl" "--noinform" "--non-interactive" "--no-sysinit" "--no-userinit"
                "--eval" "(require :asdf)"
                "--eval" "(asdf:load-system :rove/cli)"
                "--eval"
                "(let ((mute #'rove/cli::call-with-muted-stdout-descriptor))
                   (setf (symbol-function 'rove/cli::call-with-muted-stdout-descriptor)
                         (lambda (function)
                           (unless (sb-unix:unix-close 1) (sb-ext:exit :code 3))
                           (funcall mute function))))"
                "--eval" "(rove/cli:main)"
                "--end-toplevel-options" "-r" "junit" (namestring source))
          :output :string :error-output :string :ignore-error-status t)
       (declare (ignore output))
       (ok (= 2 status) errors)
       (ok (uiop:string-prefix-p "ERROR dup(1): " errors))
       (read-cli-log errors)))))

(deftest junit-on-standard-output
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source
      source package "(write-line \"load noise\")
(deftest passes (write-line \"test noise\") (ok t))
(deftest fails (diag \"diag noise\") (ok nil))")
     (dolist (option '("-r" "--reporter"))
       (multiple-value-bind (status output errors)
           (capture-cli option "junit" (namestring source))
         (ok (= 1 status))
         (ok (uiop:string-prefix-p "<?xml " output))
         (ok (search "tests=\"2\" failures=\"1\"" output))
         (ok (search "<failure " output))
         (ok (not (search "noise" output)))
         (ok (string= "" errors)))))))

(deftest junit-file-with-other-reporters
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name))
     (write-fixture-source source package "(deftest fails (ok nil))")
     (let ((path (make-pathname :type "xml" :defaults definition)))
       (unwind-protect
            (dolist (reporter '("quiet" "spec" "dot" "jsonl" "junit"))
              (multiple-value-bind (status output errors)
                  (capture-cli
                   "-r" reporter "--junit-file" (namestring path) (namestring source))
                (ok (= 1 status) errors)
                (ok (string= "" errors))
                (ok (probe-file path))
                (when (probe-file path)
                  (let ((xml (uiop:read-file-string path)))
                    (ok (search "tests=\"1\" failures=\"1\"" xml))
                    (when (string= reporter "junit")
                      (ok (string= xml output))))
                  (delete-file path))
                (read-cli-log output)))
         (uiop:delete-file-if-exists path))))))

(deftest junit-for-target-union
  (call-with-target-project
   nil
   (lambda (system foo bar)
     (declare (ignore foo bar))
     (call-with-target-project
      nil
      (lambda (other-system other-foo other-bar)
        (declare (ignore other-system other-bar))
        (let ((one (concatenate 'string other-foo "::one")))
          (multiple-value-bind (status output errors)
              (capture-cli "-r" "junit" system one one)
            (ok (= 0 status) errors)
            (ok (search "tests=\"7\" failures=\"0\"" output))
            (ok (null (search "<?xml " output :start2 (min 1 (length output)))))
            (ok (search (format nil "classname=\"~A\" name=\"one\"" other-foo) output)))))))))

(deftest list-and-errors-do-not-replace-junit-file
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name))
     (write-fixture-source source package "(deftest sample (ok t))")
     (uiop:with-temporary-file (:stream stream :pathname path)
       (write-string "previous report" stream)
       :close-stream
       (let* ((target (namestring source))
              (report (namestring path))
              (arguments (list "-r" "junit" "--junit-file" report)))
         (multiple-value-bind (status output errors)
             (apply #'capture-cli "--list" target arguments)
           (ok (= 0 status) errors)
           (ok (string= output (nth-value 1 (capture-cli "--list" target)))))
         (dolist (bad-arguments (list nil (list "--unknown" target) (list (namestring definition))))
           (multiple-value-bind (status output errors)
               (apply #'capture-cli (append arguments bad-arguments))
             (ok (= 2 status))
             (ok (string= "" output))
             (ok (uiop:string-prefix-p "ERROR " errors))
             (ok (string= "previous report" (uiop:read-file-string path)))
             (read-cli-log errors)))
         (multiple-value-bind (status output errors)
             (capture-cli "--failed-file" report "--unknown" "--junit-file" report target)
           (ok (= 2 status))
           (ok (string= "" output))
           (ok (uiop:string-prefix-p "ERROR " errors))
           (ok (string= "previous report" (uiop:read-file-string path))))
         (multiple-value-bind (status output errors)
             (capture-cli "-r" "junit" "--junit-file"
                          (concatenate 'string report "/report.xml") target)
           (ok (= 2 status))
           (ok (string= "" output))
           (ok (uiop:string-prefix-p "ERROR " errors))
           (ok (string= "previous report" (uiop:read-file-string path)))
           (read-cli-log errors))
         (let ((directory (uiop:ensure-directory-pathname (concatenate 'string report "-new"))))
           (unwind-protect
                (multiple-value-bind (status output errors)
                    (capture-cli "-r" "junit" "--junit-file" (namestring directory) target)
                  (ok (= 2 status))
                  (ok (string= "" output))
                  (ok (uiop:string-prefix-p "ERROR " errors))
                  (ok (null (uiop:directory-exists-p directory)))
                  (read-cli-log errors))
             (when (uiop:directory-exists-p directory)
               (uiop:delete-empty-directory directory))))
         (multiple-value-bind (status output errors)
             (capture-cli "--list" "-r" "quiet" "--failed-file" report
                          "--junit-file" report (namestring definition))
           (ok (= 2 status))
           (ok (string= "" output))
           (ok (uiop:string-prefix-p "ERROR " errors))
           (ok (string= "previous report" (uiop:read-file-string path)))
           (read-cli-log errors))
         (multiple-value-bind (baseline listing)
             (capture-cli "--list" "-r" "quiet" "--failed-file" report target)
           (let ((previous (uiop:read-file-string path)))
             (multiple-value-bind (status output errors)
                 (capture-cli "--list" "-r" "quiet" "--failed-file" report
                              "--junit-file" report target)
               (ok (= 0 baseline status) errors)
               (ok (string= listing output))
               (ok (string= previous (uiop:read-file-string path)))))))))))

(deftest junit-file-for-jsonl-plan-mismatch
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package "(setup (plan 99)) (deftest sample (ok t))")
     (write-fixture-definition definition name)
     (uiop:with-temporary-file (:pathname path)
       (multiple-value-bind (status output errors)
           (capture-cli "-r" "jsonl" "--junit-file" (uiop:native-namestring path)
                        (namestring definition))
         (ok (= 1 status) errors)
         (ok (search "\"type\":\"plan-mismatch\"" output))
         (let ((xml (uiop:read-file-string path)))
           (ok (search "name=\"sample\"" xml))
           (ok (search "failures=\"1\"" xml))
           (ok (search "<failure " xml)))
         (read-cli-log output))))))

(deftest junit-for-hook-failure-and-interrupted-run
  (dolist (body '("(deftest passes (ok t)) (defhook always :after (ok nil))"
                  "(deftest fails (ok nil)) (defhook always :after (error \"after-test error\"))"))
    (call-with-cli-fixture
     (lambda (name package source definition)
       (declare (ignore name definition))
       (write-fixture-source source package body)
       (multiple-value-bind (status output errors)
           (capture-cli "-r" "junit" (namestring source))
         (ok (= 1 status) errors)
         (ok (search "failures=\"1\"" output))
         (cond ((search "after-test error" body)
                (ok (search "name=\"fails\"" output))
                (ok (null (search "after-test error" output)))
                (ok (uiop:string-prefix-p "ERROR " errors))
                (ok (search "after-test error" errors))
                (read-cli-log errors))
               (t (ok (search "Assertions outside a deftest" output)))))))))

(deftest junit-options-in-help
  (multiple-value-bind (status output errors) (capture-cli "--help")
    (ok (= 0 status) errors)
    (ok (search "junit" output :end2 (search "--junit-file" output)))
    (ok (search "--junit-file PATH" output))))
