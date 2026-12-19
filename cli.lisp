(defpackage #:rove/cli
  (:use #:cl)
  (:import-from #:rove)
  (:import-from #:rove/core/suite/package)
  (:import-from #:rove/core/suite/file)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/core/snapshot)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/core/marks)
  (:import-from #:rove/reporter)
  (:import-from #:rove/reporter/quiet)
  (:import-from #:rove/reporter/jsonl)
  (:export #:main))
(in-package #:rove/cli)

(defstruct cli-options
  list-tests marks shard shards timeout durations failed-file rerun bail seed system)

(defun reject-reader-label (stream subchar argument)
  (declare (ignore stream subchar argument))
  (error "Reader labels are invalid in CLI values."))

(defun read-option-value (text)
  (let ((*read-eval* nil)
        (*readtable* (copy-readtable nil))
        (*package* (find-package :rove/cli)))
    (set-dispatch-macro-character #\# #\= #'reject-reader-label)
    (set-dispatch-macro-character #\# #\# #'reject-reader-label)
    (multiple-value-bind (value end) (read-from-string text)
      (unless (every (lambda (char)
                       (find char '(#\Space #\Tab #\Newline #\Return #\Page)))
                     (subseq text end))
        (error "Unexpected text after ~S." value))
      value)))

(defun parse-option-value (options option text directory)
  (unless text
    (error "Missing value after ~A." option))
  (handler-case
      (cond
        ((member option '("--failed-file" "--rerun") :test #'string=)
         (when (zerop (length text))
           (error "Expected a file path."))
         (let ((path (merge-pathnames text directory)))
           (if (string= option "--failed-file")
               (setf (cli-options-failed-file options) path)
               (setf (cli-options-rerun options) path))))
        ((string= option "--system")
         (when (zerop (length text))
           (error "Expected a system name or .asd file."))
         (setf (cli-options-system options) text))
        ((string= option "--marks")
         (setf (cli-options-marks options)
               (rove/core/marks:normalize-mark-expr (read-option-value text))))
        ((string= option "--shard")
         (let ((separator (position #\/ text)))
           (unless (and separator
                        (not (position-if-not #'digit-char-p text :end separator))
                        (not (position-if-not #'digit-char-p text :start (1+ separator))))
             (error "Expected I/N."))
           (let ((shard (parse-integer text :end separator))
                 (shards (parse-integer text :start (1+ separator))))
             (rove/core/suite/package:check-shard shard shards)
             (setf (cli-options-shard options) shard
                   (cli-options-shards options) shards))))
        ((string= option "--timeout")
         (let ((seconds (read-option-value text)))
           (check-type seconds (real (0)))
           (setf (cli-options-timeout options) seconds)))
        ((string= option "--bail")
         (let ((count (parse-integer text)))
           (check-type count (integer 1))
           (setf (cli-options-bail options) count)))
        ((string= option "--seed")
         (let ((seed (parse-integer text)))
           (check-type seed (integer 0))
           (setf (cli-options-seed options) seed)))
        (t
         (let ((count (parse-integer text)))
           (check-type count (integer 0))
           (setf (cli-options-durations options) count))))
    (error (condition)
      (error "Invalid ~A value ~S: ~A" option text condition))))

(defun file-target-p (target)
  (and (not (search "::" target))
       (or (uiop:string-suffix-p target ".asd")
           (uiop:string-suffix-p target ".lisp"))))

(defun option-value-kind (argument)
  (cond ((member argument '("-r" "--reporter") :test #'string=) :reporter)
        ((member argument '("--marks" "--shard" "--timeout" "--durations"
                           "--failed-file" "--rerun" "--bail" "--seed" "--system")
                 :test #'string=)
         :option)))

(defun help-requested-p (arguments)
  (loop for argument = (pop arguments)
        while argument
        when (member argument '("-h" "--help") :test #'string=)
          return t
        when (option-value-kind argument)
          do (pop arguments)))

(defun print-usage ()
  (write-line "Usage: rove [options] TARGET...

Targets: system, package, package::name, .asd file, or .lisp file.

Options:
  -r, --reporter REPORTER    Select quiet, spec, dot, or jsonl.
  --disable-colors           Turn off colors.
  --update-snapshots         Rewrite differing inline snapshots on SBCL.
  --list                     List selected deftests without running them.
  --system SYSTEM|FILE.asd   Use a system to resolve package or file targets.
  --marks EXPR               Filter deftests by mark expression.
  --shard I/N                Run shard I of N, with a zero-based index.
  --timeout SECONDS          Set a positive default timeout per deftest.
  --bail N                   Stop after N failed deftests.
  --randomize                Shuffle suites and deftests and print the replay seed.
  --seed N                   Shuffle with the given non-negative seed.
  --durations N              Show the N slowest deftests.
  --failed-file PATH         Write failed deftest names to PATH.
  --rerun PATH               Run the deftests named in PATH.
  -h, --help                 Print this usage text.

Exit codes: 0 passed, 1 a test failed, 2 a usage or load error.
Example: rove my-app/tests::example-test")
  (when (rove::agent-environment-p)
    (write-line "Guide: https://github.com/fukamachi/rove/blob/master/docs/agent-guide.md")))

(defun parse-arguments (arguments)
  (let ((colors rove:*enable-colors*)
        (options (make-cli-options))
        (directory (uiop:getcwd))
        (targets nil)
        (parse-error nil))
    (loop for argument = (pop arguments)
          while argument
          for value-kind = (option-value-kind argument)
          for value = (when value-kind (pop arguments))
          when (or (null parse-error) (string= argument "--failed-file"))
            do (handler-case
                   (cond
                     ((eq value-kind :reporter)
                      (unless value
                        (error "Missing reporter after ~A." argument))
                      (setf rove:*default-reporter*
                            (or (find value '(:quiet :spec :dot :jsonl) :test #'string-equal)
                                (error "Unknown reporter ~S." value))))
                     ((string= argument "--disable-colors")
                      (setf colors nil))
                     ((string= argument "--update-snapshots")
                      (setf rove:*update-snapshots* t))
                     ((string= argument "--list")
                      (setf (cli-options-list-tests options) t))
                     ((string= argument "--randomize")
                      (unless (cli-options-seed options)
                        (setf (cli-options-seed options) t)))
                     ((eq value-kind :option)
                      (parse-option-value options argument value directory))
                     ((uiop:string-prefix-p "-" argument)
                      (error "Unknown option ~S." argument))
                     (t (push argument targets)))
                 (error (condition)
                   (unless parse-error (setf parse-error condition)))))
    (setf targets (nreverse targets))
    (unless parse-error
      (let ((file (when (cdr targets) (find-if #'file-target-p targets))))
        (cond ((or (null targets) (equal targets '("")))
               (setf parse-error (make-condition 'simple-error
                                                 :format-control
                                                 "Missing test target. Supply a system, package, package::name, .asd file, or .lisp file.")))
              (file
               (setf parse-error (make-condition 'simple-error
                                                 :format-control "Test file ~S must be the only target."
                                                 :format-arguments (list file)))))))
    (values targets colors options parse-error)))

(defun failed-result-p (result)
  (typep result 'rove:failed))

(defun run-asd (path)
  (let ((name (pathname-name path)))
    (rove/core/stats:call-with-report-phase rove/core/stats:*stats* :load name path
                                            (lambda () (asdf:load-asd path)))
    (rove/core/stats:call-with-report-phase rove/core/stats:*stats* :load name nil
                                            (lambda () (rove/core/suite::load-system name :verbose t :prompt nil)))
    (let ((system (asdf:find-system name)))
      (rove/core/run::test-system name)
      (unless (gethash (asdf:component-name system) rove/core/suite::*started-systems*)
        (rove:run system)))))

(defun find-lisp-target-system (option)
  (if (uiop:string-suffix-p option ".asd")
      (rove/core/suite::find-test-system (rove/core/run::load-system-definition option))
      (or (rove/core/suite::find-test-system option nil)
          (let ((definition (make-pathname :name (asdf:primary-system-name (string-downcase option))
                                           :type "asd" :defaults (uiop:getcwd))))
            (when (probe-file definition)
              (rove/core/run::load-system-definition definition))
            (rove/core/suite::find-test-system option)))))

(defun lisp-target-component (path system-option)
  (let* ((system (when system-option (find-lisp-target-system system-option)))
         (definition (if system
                         (asdf:system-source-file system)
                         (rove/core/run::single-system-definition)))
         (path (truename path))
         (component (when system
                      (rove/core/suite/file::system-source-component path system))))
    (cond (component (values component system))
          (definition
           (unless system
             (rove/core/run::load-system-definition definition))
           (let ((component (rove/core/suite/file::project-source-component
                             path (truename definition))))
             (when component
               (values component (asdf:component-system component))))))))

(defun run-lisp-suites (packages &optional system)
  (let ((suites (loop for package in (rove/core/suite:shuffle-for-run packages)
                      for suite = (rove:find-suite package)
                      when (and suite (rove:suite-tests suite))
                        collect suite)))
    (if (some (lambda (suite) (rove/core/suite/system:suite-hook-system suite system)) suites)
        (rove:with-reporter rove:*default-reporter*
          (rove/core/snapshot:begin-snapshot-run rove/core/stats:*stats*)
          (rove/core/suite::call-with-suite
           (lambda () (rove/core/suite::run-package-suites suites system))))
        (dolist (suite suites)
          (rove:run-suite suite :style rove:*default-reporter*)))))

(defun run-system-lisp (component system)
  (rove/core/suite::load-system-tests system)
  (let* ((files (cons (asdf:component-pathname component)
                      (asdf:input-files (asdf:make-operation 'asdf:load-op) component)))
         (packages (rove/core/suite/file::ordered-packages
                    (mapcar #'rove/core/suite/file::file-test-packages files)))
         (rove/core/suite/package::*target-test-filter*
           (lambda (name suite)
             (declare (ignore suite))
             (member (get name 'rove/core/suite/package::test-load-pathname)
                     files :test #'equal))))
    (run-lisp-suites packages system)))

(defun run-lisp (path system-option)
  (multiple-value-bind (component system) (lisp-target-component path system-option)
    (if component
        (run-system-lisp component system)
        (run-lisp-suites
         (rove/core/stats:call-with-report-phase
          rove/core/stats:*stats* :load (namestring path) path
          (lambda ()
            (let ((*package* (find-package :cl-user)))
              (rove/core/suite/package:load-test-file-packages path))))))))

(defun run-target (target system)
  (cond ((file-target-p target)
         (let ((path (or (uiop:file-exists-p (merge-pathnames target (uiop:getcwd)))
                         (error "Test file ~S does not exist." target))))
           (if (uiop:string-suffix-p target ".asd")
               (run-asd path)
               (run-lisp path system))))
        (t (rove/core/run::run-by-name
            target system #'rove:run
            (lambda (suite) (rove:run-suite suite :style rove:*default-reporter*))))))

(defun run-targets-catching-error (targets system invocation)
  (handler-bind ((rove/core/suite::no-tests-found #'muffle-warning)
                 (error (lambda (condition)
                          (return-from run-targets-catching-error
                            (values condition
                                    (when (eq invocation (rove/reporter::enclosing-run-invocation))
                                      rove/core/stats:*stats*))))))
    (if (cdr targets)
        (rove:with-local-envs rove:*default-env*
          (let ((run (rove/core/run::resolve-targets targets system)))
            (rove/ci/github-annotations:call-with-annotation-output
             (lambda (output)
               (multiple-value-bind (passed results)
                   (rove:with-reporter rove:*default-reporter*
                     (rove/core/snapshot:begin-snapshot-run rove/core/stats:*stats*)
                     (funcall run))
                 (declare (ignore passed))
                 (rove/ci/github-annotations:emit-annotations output results))))))
        (run-target (first targets) system)))
  (values nil nil))

(defun finish-invocation (target invocation condition interrupted-reporter
                          options allow-empty-p filtered-p unknown-name bailed-p around-entry-error-p)
  (let* ((target-label (let ((*print-pretty* nil)) (prin1-to-string target)))
         (interrupted-run-p
           (and condition
                (not (eq interrupted-reporter (rove/reporter::invocation-load-stats invocation)))))
         (interrupted-results
           (when (and interrupted-run-p (typep interrupted-reporter 'rove/reporter:reporter))
             (rove/reporter::summary-results interrupted-reporter)))
         (results (append (rove/reporter::invocation-results invocation) interrupted-results))
         (failed (or bailed-p
                     (some #'failed-result-p results)
                     (and (typep invocation 'rove/reporter/jsonl::jsonl-invocation)
                          (rove/reporter/jsonl::invocation-plan-mismatch-p invocation)))))
    (cond ((or around-entry-error-p (typep condition 'rove/core/run::no-target-tests))
           (values 2 condition results))
          ((and unknown-name (or (null condition) failed))
           (values 2 (make-condition 'simple-error
                                     :format-control "Unknown deftest ~S in rerun file for ~A.~@[ ~A~]"
                                     :format-arguments (list unknown-name target-label condition))
                   results))
          ((and condition (not failed))
           (values 2 condition results))
          ((rove/core/run::no-run-results-p results failed allow-empty-p)
           (values 2 (make-condition 'simple-error
                                     :format-control (if filtered-p
                                                         "No tests match the selection for ~A."
                                                         "No tests found for ~A.")
                                     :format-arguments (list target-label))))
          (t
           (unless (or (cli-options-list-tests options)
                       (cli-options-failed-file options)
                       (typep invocation 'rove/reporter/jsonl::jsonl-invocation))
             (rove/reporter::finish-report-invocation invocation results))
           (values (if failed 1 0) condition results)))))

(defun test-label (name &optional suite)
  (cons (if suite
            (rove/core/suite/package:suite-name suite)
            (string-downcase (package-name (or (symbol-package name) *package*))))
        (string-downcase (symbol-name name))))

(defun qualified-label (label)
  (rove/reporter/quiet::escape-field (format nil "~A::~A" (car label) (cdr label))))

(defun emit-test-record (invocation stream label type &optional seconds)
  (cond
    ((typep invocation 'rove/reporter/jsonl::jsonl-invocation)
     (rove/reporter/jsonl::emit
      (rove/reporter::invocation-load-stats invocation)
      (append (list (cons "type" type)
                    (cons "package" (car label))
                    (cons "test" (cdr label)))
              (when seconds (list (cons "seconds" seconds))))))
    (seconds (format stream "~&DURATION ~A ~,3Fs~%" (qualified-label label) seconds))
    (t (write-line (qualified-label label) stream))))

(defun emit-durations (invocation stream durations)
  (dolist (entry durations)
    (emit-test-record invocation stream (car entry) "duration" (cdr entry))))

(defun run-selected-targets (targets invocation options stream)
  (let* ((rove:*default-test-timeout* (or (cli-options-timeout options) rove:*default-test-timeout*))
         (around-entry-error nil)
         (rove/core/suite/package::*note-around-entry-error*
           (lambda (condition) (setf around-entry-error condition))))
    (multiple-value-bind (condition interrupted-reporter info)
        (rove/core/run::call-with-run-options
         (lambda (allow-empty-p)
           (declare (ignore allow-empty-p))
           (rove/core/suite:call-with-run-bail
            (cli-options-bail options)
            (lambda ()
              (rove/core/snapshot:require-snapshot-update-support (lisp-implementation-type))
              (rove/core/suite:call-with-run-seed
               (cli-options-seed options)
               (lambda ()
                 (run-targets-catching-error targets (cli-options-system options) invocation))))))
         :rerun (cli-options-rerun options) :list-tests (cli-options-list-tests options)
         :durations (cli-options-durations options) :marks (cli-options-marks options)
         :shard (cli-options-shard options) :shards (cli-options-shards options)
         :label #'test-label :label-key #'qualified-label)
      (handler-case
          (progn
            (dolist (label (getf info :tests))
              (emit-test-record invocation stream label "test"))
            (emit-durations invocation stream (getf info :durations))
            (multiple-value-bind (status condition results)
                (finish-invocation (if (cdr targets) targets (first targets))
                                   invocation condition interrupted-reporter options
                                   (getf info :allow-empty-p) (getf info :filtered-p)
                                   (getf info :unknown-rerun-name) (getf info :stopped-after)
                                   (and condition (eq condition around-entry-error)))
              (values status condition results info)))
        (error (condition) (values 2 condition nil info))))))

(defun run-invocation (targets invocation parse-error options stream)
  (rove/reporter::call-with-report-invocation
   invocation
   (lambda ()
     (let ((*trace-output* (if (member rove:*default-reporter* '(:quiet :jsonl))
                              *standard-output*
                              *trace-output*)))
       (multiple-value-bind (status condition results run-info)
           (cond (parse-error (values 2 parse-error))
                 (t (handler-case
                        (run-selected-targets targets invocation options stream)
                      (error (condition) (values 2 condition)))))
         (handler-case
             (rove/core/run::write-failed-file (cli-options-failed-file options) status condition results
                                (or (getf run-info :stopped-after) (cli-options-list-tests options)))
           (error (write-error)
             (setf status 2 condition write-error)))
         (handler-case
             (cond ((typep invocation 'rove/reporter/jsonl::jsonl-invocation)
                    (rove/reporter/jsonl::finish-jsonl-invocation invocation results (zerop status) condition))
                   ((and (cli-options-failed-file options) (/= status 2)
                         (not (cli-options-list-tests options)))
                    (rove/reporter::finish-report-invocation invocation results)))
           (error (report-error)
             (setf status 2 condition report-error)))
         (values status condition run-info))))))

(defun report-error (condition invocation)
  (rove/reporter/quiet::finish-bypass-lines)
  (format *error-output* "ERROR ~A~@[  log: ~A~]~%"
          (rove/reporter/quiet::escape-field
           (handler-case (princ-to-string condition)
             (error () (princ-to-string (type-of condition)))))
          (let ((path (rove/reporter/quiet::invocation-log-path invocation)))
            (when path (rove/reporter/quiet::escape-field (namestring path))))))

(defun run-cli-with-reporting (arguments)
  (when (help-requested-p arguments)
    (print-usage)
    (return-from run-cli-with-reporting 0))
  (let ((invocation nil)
        (plain-list-p nil)
        (rove:*default-reporter* (rove::resolve-default-reporter))
        (rove:*last-suite-report* nil)
        (rove:*update-snapshots* rove:*update-snapshots*)
        (rove:*report-stream* (make-synonym-stream '*standard-output*))
        (rove/core/suite::*started-systems* (make-hash-table :test 'equal))
        (rove/core/suite::*verbose-system-load* t))
    (multiple-value-bind (status condition run-info)
        (handler-case
            (multiple-value-bind (targets rove:*enable-colors* options parse-error)
                (parse-arguments arguments)
              (when (and parse-error (not (eq rove:*default-reporter* :jsonl)))
                (rove/core/run::write-failed-file (cli-options-failed-file options) 2 parse-error nil nil)
                (error parse-error))
              (setf plain-list-p (and options (cli-options-list-tests options)
                                      (not (eq rove:*default-reporter* :jsonl))))
              (when plain-list-p
                (setf rove:*default-reporter* :quiet))
              (setf invocation
                    (case rove:*default-reporter*
                      (:quiet (rove/reporter/quiet::make-quiet-invocation
                               (if plain-list-p (make-broadcast-stream) *standard-output*)))
                      (:jsonl (rove/reporter/jsonl::make-jsonl-invocation *standard-output*))
                      (otherwise
                       (make-instance 'rove/reporter::report-invocation
                                      :run-style rove:*default-reporter*
                                      :load-stats (rove/reporter::make-reporter rove:*default-reporter*)))))
              (run-invocation targets invocation parse-error options *standard-output*))
          (error (condition)
            (values 2 condition)))
      (let ((stopped-after (getf run-info :stopped-after))
            (seed (getf run-info :seed)))
        (when stopped-after
          (format *error-output* "Bail after ~D failed deftest~:P. Remaining tests were not run.~%"
                  stopped-after))
        (when seed
          (format *error-output* "Randomized order. Replay with --seed ~D~%" seed)))
      (cond (condition (report-error condition invocation))
            (plain-list-p (delete-file (rove/reporter/quiet::invocation-log-path invocation))))
      status)))

(defun run-cli (arguments)
  (rove/reporter/quiet::call-with-bypass-output
   (lambda () (run-cli-with-reporting arguments))))

(defun main ()
  (uiop:quit (run-cli (uiop:command-line-arguments))))
