(defpackage #:rove/cli
  (:use #:cl)
  (:import-from #:rove)
  (:import-from #:rove/core/suite/package)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/core/marks)
  (:import-from #:rove/reporter)
  (:import-from #:rove/reporter/quiet)
  (:import-from #:rove/reporter/jsonl)
  (:export #:main))
(in-package #:rove/cli)

(defstruct cli-options
  list-tests marks shard shards timeout durations failed-file rerun bail seed)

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

(defun parse-arguments (arguments)
  (let ((colors rove:*enable-colors*)
        (options (make-cli-options))
        (directory (uiop:getcwd))
        (target nil)
        (parse-error nil))
    (loop for argument = (pop arguments)
          while argument
          for reporter-p = (member argument '("-r" "--reporter") :test #'string=)
          for value-option-p = (member argument '("--marks" "--shard" "--timeout" "--durations"
                                                "--failed-file" "--rerun" "--bail" "--seed")
                                       :test #'string=)
          for value = (when (or reporter-p value-option-p) (pop arguments))
          when (or (null parse-error) (string= argument "--failed-file"))
            do (handler-case
                   (cond
                     (reporter-p
                      (unless value
                        (error "Missing reporter after ~A." argument))
                      (setf rove:*default-reporter*
                            (or (find value '(:quiet :spec :dot :jsonl) :test #'string-equal)
                                (error "Unknown reporter ~S." value))))
                     ((string= argument "--disable-colors")
                      (setf colors nil))
                     ((string= argument "--list")
                      (setf (cli-options-list-tests options) t))
                     ((string= argument "--randomize")
                      (unless (cli-options-seed options)
                        (setf (cli-options-seed options) t)))
                     (value-option-p
                      (parse-option-value options argument value directory))
                     ((uiop:string-prefix-p "-" argument)
                      (error "Unknown option ~S." argument))
                     (target
                      (error "Unexpected argument ~S. Supply one test target." argument))
                     (t (setf target argument)))
                 (error (condition)
                   (unless parse-error (setf parse-error condition)))))
    (unless (or parse-error (and target (plusp (length target))))
      (setf parse-error (make-condition 'simple-error
                                       :format-control
                                       "Missing test target. Supply a system name, .asd file, or .lisp file.")))
    (values target colors options parse-error)))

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
    (dolist (package (rove/core/suite:shuffle-for-run packages))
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

(defun finish-invocation (target invocation condition interrupted-reporter
                          options allow-empty-p filtered-p unknown-name bailed-p)
  (let* ((interrupted-run-p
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
    (cond ((and unknown-name (or (null condition) failed))
           (values 2 (make-condition 'simple-error
                                     :format-control "Unknown deftest ~S in rerun file for ~S.~@[ ~A~]"
                                     :format-arguments (list unknown-name target condition))
                   results))
          ((and condition (not failed))
           (values 2 condition results))
          ((and (null results) (not failed) (not allow-empty-p))
           (values 2 (make-condition 'simple-error
                                     :format-control (if filtered-p
                                                         "No tests match the selection for ~S."
                                                         "No tests found for ~S.")
                                     :format-arguments (list target))))
          (t
           (unless (or (cli-options-list-tests options)
                       (cli-options-failed-file options)
                       (typep invocation 'rove/reporter/jsonl::jsonl-invocation))
             (rove/reporter::finish-report-invocation invocation results))
           (values (if failed 1 0) condition results)))))

(defun matches-selection-p (name options)
  (let ((marks (cli-options-marks options))
        (shards (cli-options-shards options)))
    (and (or (null marks)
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
    ((typep invocation 'rove/reporter/jsonl::jsonl-invocation)
     (rove/reporter/jsonl::emit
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

(defparameter *rerun-all-line* (format nil "~Cfailure outside a deftest or incomplete run" #\Tab))

(defun read-rerun-file (path)
  (when path
    (unless (uiop:file-exists-p path)
      (error "Rerun file ~S does not exist." (namestring path)))
    (let ((names (make-hash-table :test 'equal)))
      (dolist (line (uiop:read-file-lines path :external-format :utf-8) names)
        (when (string= line *rerun-all-line*)
          (return-from read-rerun-file nil))
        (setf (gethash line names) nil)))))

(defun unknown-rerun-name (names)
  (when names
    (loop for name being the hash-key of names using (hash-value seen)
          unless seen return name)))

(defun rerun-selected-p (name names)
  (or (null names)
      (let ((label (rove/reporter/quiet::qualified-name name)))
        (when (nth-value 1 (gethash label names))
          (setf (gethash label names) t)))))

(defun write-failed-file (path status condition results incomplete-p)
  (when path
    (let ((names (make-hash-table :test 'equal))
          (rerun-all-p (or condition (= status 2) incomplete-p)))
      (labels ((collect-failure (result)
                 (when (failed-result-p result)
                   (let ((definition (and (typep result 'rove/core/result:test)
                                          (rove:test-definition result))))
                     (cond (definition
                            (setf (gethash (rove/reporter/quiet::qualified-name
                                            (rove:definition-name definition))
                                           names)
                                  t))
                           ((and (typep result 'rove/core/result:test)
                                 (rove:failed-tests result))
                            (mapc #'collect-failure (rove:failed-tests result)))
                           (t (setf rerun-all-p t)))))))
        (mapc #'collect-failure results))
      (with-open-file (stream path :direction :output :if-exists :supersede
                                   :external-format :utf-8)
        (when (or rerun-all-p (and (= status 1) (zerop (hash-table-count names))))
          (write-line *rerun-all-line* stream))
        (dolist (name (sort (loop for name being the hash-key of names collect name) #'string<))
          (write-line name stream))))))

(defun run-selected-target (target invocation options stream)
  (let* ((rerun-names (read-rerun-file (cli-options-rerun options)))
         (list-tests (cli-options-list-tests options))
         (limit (cli-options-durations options))
         (durations (when (and (not list-tests) limit (plusp limit))
                      (make-hash-table :test 'eq)))
         (listed (when list-tests (make-hash-table :test 'eq)))
         (filtered-p nil)
         (rove/core/suite/package::*test-filter*
           (when (or list-tests rerun-names (cli-options-marks options) (cli-options-shards options))
             (lambda (name)
               (cond ((not (and (rerun-selected-p name rerun-names)
                                (matches-selection-p name options)))
                      (setf filtered-p t) nil)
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
    (multiple-value-bind (condition interrupted-reporter run-info)
        (rove/core/suite:call-with-run-bail
         (cli-options-bail options)
         (lambda ()
           (rove/core/suite:call-with-run-seed
            (cli-options-seed options)
            (lambda () (run-target-catching-error target invocation)))))
      (let ((stop-count (getf run-info :stopped-after)))
        (handler-case
            (multiple-value-bind (status condition results)
                (progn
                  (when listed
                    (let ((labels (loop for label being the hash-value of listed collect label)))
                      (dolist (label (sort labels #'string< :key #'qualified-label))
                        (emit-test-record invocation stream label "test"))))
                  (emit-durations invocation stream durations limit)
                  (finish-invocation target invocation condition interrupted-reporter
                                     options
                                     (or list-tests (and rerun-names (zerop (hash-table-count rerun-names))))
                                     filtered-p
                                     (unknown-rerun-name rerun-names)
                                     stop-count))
              (values status condition results run-info))
          (error (condition) (values 2 condition nil run-info)))))))

(defun run-invocation (target invocation parse-error options stream)
  (rove/reporter::call-with-report-invocation
   invocation
   (lambda ()
     (let ((*trace-output* (if (member rove:*default-reporter* '(:quiet :jsonl))
                              *standard-output*
                              *trace-output*)))
       (multiple-value-bind (status condition results run-info)
           (cond (parse-error (values 2 parse-error))
                 (t (handler-case
                        (run-selected-target target invocation options stream)
                      (error (condition) (values 2 condition)))))
         (handler-case
             (write-failed-file (cli-options-failed-file options) status condition results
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
  (format *error-output* "ERROR ~A~@[  log: ~A~]~%"
          (rove/reporter/quiet::escape-field
           (handler-case (princ-to-string condition)
             (error () (princ-to-string (type-of condition)))))
          (let ((path (rove/reporter/quiet::invocation-log-path invocation)))
            (when path (rove/reporter/quiet::escape-field (namestring path))))))

(defun run-cli (arguments)
  (let ((invocation nil)
        (plain-list-p nil)
        (rove:*default-reporter* (rove::resolve-default-reporter))
        (rove:*last-suite-report* nil)
        (rove:*report-stream* (make-synonym-stream '*standard-output*))
        (rove/core/suite::*started-systems* (make-hash-table :test 'equal))
        (rove/core/suite::*verbose-system-load* t))
    (multiple-value-bind (status condition run-info)
        (handler-case
            (multiple-value-bind (target rove:*enable-colors* options parse-error)
                (parse-arguments arguments)
              (when (and parse-error (not (eq rove:*default-reporter* :jsonl)))
                (write-failed-file (cli-options-failed-file options) 2 parse-error nil nil)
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
              (run-invocation target invocation parse-error options *standard-output*))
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

(defun main ()
  (uiop:quit (run-cli (uiop:command-line-arguments))))
