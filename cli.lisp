(defpackage #:rove/cli
  (:use #:cl)
  (:import-from #:rove)
  (:import-from #:rove/core/suite/package)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/core/marks)
  (:import-from #:rove/reporter)
  (:import-from #:rove/reporter/quiet)
  (:import-from #:rove/reporter/json)
  (:export #:main))
(in-package #:rove/cli)

(defstruct cli-options
  list-tests matcher marks shard shards timeout durations)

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

(defun parse-option-value (options option text)
  (unless text
    (error "Missing value after ~A." option))
  (handler-case
      (cond
        ((string= option "--match")
         (setf (cli-options-matcher options)
               (rove::compile-wild-card (string-downcase text) :whole-string t)))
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
        (t
         (let ((count (parse-integer text)))
           (check-type count (integer 0))
           (setf (cli-options-durations options) count))))
    (error (condition)
      (error "Invalid ~A value ~S: ~A" option text condition))))

(defun parse-arguments (arguments)
  (let ((colors rove:*enable-colors*)
        (options (make-cli-options))
        (target nil))
    (loop for argument = (pop arguments)
          while argument
          do (cond
               ((member argument '("-r" "--reporter") :test #'string=)
                (let ((name (pop arguments)))
                  (unless name
                    (error "Missing reporter after ~A." argument))
                  (setf rove:*default-reporter*
                        (or (find name '(:quiet :spec :dot :json) :test #'string-equal)
                            (error "Unknown reporter ~S." name)))))
               ((string= argument "--disable-colors")
                (setf colors nil))
               ((string= argument "--list")
                (setf (cli-options-list-tests options) t))
               ((member argument '("--match" "--marks" "--shard" "--timeout" "--durations")
                        :test #'string=)
                (parse-option-value options argument (pop arguments)))
               ((uiop:string-prefix-p "-" argument)
                (error "Unknown option ~S." argument))
               (target
                (error "Unexpected argument ~S. Supply one test target." argument))
               (t (setf target argument))))
    (unless (and target (plusp (length target)))
      (error "Missing test target. Supply a system name, .asd file, or .lisp file."))
    (values target colors options)))

(defun load-system (name)
  #+quicklisp (ql:quickload name :verbose t :prompt nil)
  #-quicklisp (asdf:load-system name))

(defun failed-result-p (result)
  (typep result 'rove:failed))

(defun test-system (name)
  (rove/core/stats:call-with-report-phase rove/core/stats:*stats* :test-op name nil
                                          (lambda () (asdf:test-system name))))

(defun run-asd (path)
  (let ((name (pathname-name path)))
    (rove/core/stats:call-with-report-phase rove/core/stats:*stats* :load name path
                                            (lambda () (asdf:load-asd path)))
    (rove/core/stats:call-with-report-phase rove/core/stats:*stats* :load name nil
                                            (lambda () (load-system name)))
    (let ((system (asdf:find-system name)))
      (test-system name)
      (unless (gethash (asdf:component-name system) rove/core/suite::*started-systems*)
        (rove:run system)))))

(defun run-lisp (path)
  (let ((packages (rove/core/stats:call-with-report-phase
                   rove/core/stats:*stats* :load (namestring path) path
                   (lambda ()
                     (let ((*package* (find-package :cl-user)))
                       (rove/core/suite/package:load-test-file-packages path))))))
    (dolist (package packages)
      (let ((suite (rove:find-suite package)))
        (when (and suite (rove:suite-tests suite))
          (rove:run-suite suite :style rove:*default-reporter*))))))

(defun run-by-name (name)
  (let ((system (rove/core/suite::find-test-system name))
        (empty nil))
    (handler-bind ((rove/core/suite::no-tests-found
                     (lambda (condition)
                       (when (string= (asdf:component-name system)
                                      (rove/core/suite::no-tests-found-system-name condition))
                         (setf empty t)))))
      (rove:run system))
    (when empty
      (test-system name))))

(defun run-target (target)
  (let* ((pathname (pathname target))
         (type (pathname-type pathname)))
    (cond ((member type '("asd" "lisp") :test #'equal)
           (let ((path (or (uiop:file-exists-p (merge-pathnames pathname (uiop:getcwd)))
                           (error "Test file ~S does not exist." target))))
             (cond ((equal type "asd") (run-asd path))
                   (t (run-lisp path)))))
          (t (run-by-name target)))))

(defun run-target-catching-error (target invocation)
  (handler-bind ((rove/core/suite::no-tests-found #'muffle-warning)
                 (error (lambda (condition)
                          (return-from run-target-catching-error
                            (values condition
                                    (when (eq invocation (rove/reporter::enclosing-run-invocation))
                                      rove/core/stats:*stats*))))))
    (run-target target))
  (values nil nil))

(defun finish-invocation (target invocation condition interrupted-reporter list-tests filtered-p)
  (let* ((interrupted-run-p
           (and condition
                (not (eq interrupted-reporter (rove/reporter::invocation-load-stats invocation)))))
         (interrupted-results
           (when (and interrupted-run-p (typep interrupted-reporter 'rove/reporter:reporter))
             (rove/reporter::summary-results interrupted-reporter)))
         (results (append (rove/reporter::invocation-results invocation) interrupted-results))
         (failed (or (some #'failed-result-p results)
                     (and (typep invocation 'rove/reporter/json::json-invocation)
                          (rove/reporter/json::invocation-plan-mismatch-p invocation)))))
    (cond ((and condition (not failed))
           (values 2 condition results))
          ((and (null results) (not failed) (not list-tests))
           (values 2 (make-condition 'simple-error
                                     :format-control (if filtered-p
                                                         "No tests match the selection for ~S."
                                                         "No tests found for ~S.")
                                     :format-arguments (list target))))
          (t (values (if failed 1 0) condition results)))))

(defun matches-selection-p (name options)
  (let ((matcher (cli-options-matcher options))
        (marks (cli-options-marks options))
        (shards (cli-options-shards options)))
    (and (or (null matcher) (funcall matcher (string-downcase (symbol-name name))))
         (or (null marks)
             (rove/core/marks:eval-mark-expr marks (rove/core/marks:test-marks name)))
         (or (null shards)
             (rove/core/suite/package::test-in-shard-p name (cli-options-shard options) shards)))))

(defun test-label (name)
  (cons (string-downcase (package-name (or (symbol-package name) *package*)))
        (string-downcase (symbol-name name))))

(defun qualified-label (label)
  (rove/reporter/quiet::escape-field (format nil "~A::~A" (car label) (cdr label))))

(defun emit-test-record (invocation stream label type &optional seconds)
  (cond
    ((typep invocation 'rove/reporter/json::json-invocation)
     (rove/reporter/json::emit
      (rove/reporter::invocation-load-stats invocation)
      (append (list (cons "type" type)
                    (cons "package" (car label))
                    (cons "test" (cdr label)))
              (when seconds (list (cons "seconds" seconds))))))
    (seconds (format stream "~&DURATION ~A ~,3Fs~%" (qualified-label label) seconds))
    (t (write-line (qualified-label label) stream))))

(defun emit-durations (invocation stream durations limit)
  (when durations
    (let ((entries (loop for entry being the hash-value of durations collect entry)))
      (setf entries (sort entries #'string< :key (lambda (entry) (qualified-label (cdr entry)))))
      (loop for (duration . label) in (stable-sort entries (lambda (left right) (< right left)) :key #'car)
            repeat limit
            do (emit-test-record invocation stream label "duration" (/ duration 1000))))))

(defun run-selected-target (target invocation options stream)
  (let* ((list-tests (cli-options-list-tests options))
         (limit (cli-options-durations options))
         (durations (when (and (not list-tests) limit (plusp limit))
                      (make-hash-table :test 'eq)))
         (listed (when list-tests (make-hash-table :test 'eq)))
         (filtered-p nil)
         (rove/core/suite/package::*test-filter*
           (when (or list-tests (cli-options-matcher options)
                     (cli-options-marks options) (cli-options-shards options))
             (lambda (name)
               (cond ((not (matches-selection-p name options)) (setf filtered-p t) nil)
                     (listed (setf (gethash name listed) (test-label name)) nil)
                     (t t)))))
         (rove:*default-test-timeout* (or (cli-options-timeout options) rove:*default-test-timeout*))
         (rove/core/stats::*deftest-finished-hook*
           (when durations
             (lambda (test)
               (let* ((name (rove:definition-name (rove:test-definition test)))
                      (duration (rove:test-duration test))
                      (previous (gethash name durations)))
                 (when (or (null previous) (< (car previous) duration))
                   (setf (gethash name durations) (cons duration (test-label name)))))))))
    (multiple-value-bind (condition interrupted-reporter)
        (run-target-catching-error target invocation)
      (when listed
        (let ((labels (loop for label being the hash-value of listed collect label)))
          (dolist (label (sort labels #'string< :key #'qualified-label))
            (emit-test-record invocation stream label "test"))))
      (emit-durations invocation stream durations limit)
      (finish-invocation target invocation condition interrupted-reporter list-tests filtered-p))))

(defun run-invocation (target invocation parse-error options stream)
  (rove/reporter::call-with-report-invocation
   invocation
   (lambda ()
     (let ((*trace-output* (if (member rove:*default-reporter* '(:quiet :json))
                              *standard-output*
                              *trace-output*)))
       (multiple-value-bind (status condition results)
           (cond (parse-error (values 2 parse-error))
                 (t (handler-case
                        (run-selected-target target invocation options stream)
                      (error (condition) (values 2 condition)))))
         (cond ((typep invocation 'rove/reporter/json::json-invocation)
                (rove/reporter/json::finish-json-invocation invocation results (zerop status) condition))
               ((and (/= status 2) (not (cli-options-list-tests options)))
                (rove/reporter::finish-report-invocation invocation results)))
         (values status condition))))))

(defun report-error (condition invocation)
  (format *error-output* "ERROR ~A~@[  log: ~A~]~%"
          (rove/reporter/quiet::escape-field
           (handler-case (princ-to-string condition)
             (error () (princ-to-string (type-of condition)))))
          (let ((path (rove/reporter/quiet::invocation-log-path invocation)))
            (when path (rove/reporter/quiet::escape-field (namestring path))))))

(defun run-cli (arguments)
  (let ((invocation nil)
        (plain-list-p nil)
        (rove:*default-reporter* :quiet)
        (rove:*last-suite-report* nil)
        (rove:*report-stream* (make-synonym-stream '*standard-output*))
        (rove/core/suite::*started-systems* (make-hash-table :test 'equal))
        (rove/core/suite::*verbose-system-load* t))
    (multiple-value-bind (status condition)
        (handler-case
            (multiple-value-bind (target rove:*enable-colors* options parse-error)
                (handler-case (parse-arguments arguments)
                  (error (condition) (values nil nil nil condition)))
              (when (and parse-error (not (eq rove:*default-reporter* :json)))
                (error parse-error))
              (setf plain-list-p (and options (cli-options-list-tests options)
                                      (not (eq rove:*default-reporter* :json))))
              (when plain-list-p
                (setf rove:*default-reporter* :quiet))
              (setf invocation
                    (case rove:*default-reporter*
                      (:quiet (rove/reporter/quiet::make-quiet-invocation
                               (if plain-list-p (make-broadcast-stream) *standard-output*)))
                      (:json (rove/reporter/json::make-json-invocation *standard-output*))
                      (t (make-instance 'rove/reporter::report-invocation
                                        :run-style rove:*default-reporter*
                                        :load-stats (rove/reporter::make-reporter rove:*default-reporter*)))))
              (run-invocation target invocation parse-error options *standard-output*))
          (error (condition)
            (values 2 condition)))
      (cond (condition (report-error condition invocation))
            (plain-list-p (delete-file (rove/reporter/quiet::invocation-log-path invocation))))
      status)))

(defun main ()
  (uiop:quit (run-cli (uiop:command-line-arguments))))
