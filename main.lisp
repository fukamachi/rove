(uiop:define-package #:rove
  (:nicknames #:rove/main)
  (:use #:cl)
  (:use-reexport #:rove/core/assertion)
  (:use-reexport #:rove/core/test)
  (:use-reexport #:rove/core/suite)
  (:use-reexport #:rove/core/result)
  (:use-reexport #:rove/reporter)
  (:import-from #:rove/core/run)
  (:import-from #:rove/core/suite
                #:call-with-run-bail
                #:call-with-run-seed
                #:run-system-tests)
  (:import-from #:rove/core/suite/package
                #:*test-filter*
                #:*shard*
                #:*shard-count*
                #:check-shard)
  (:import-from #:rove/core/marks
                #:*mark-expr*
                #:normalize-mark-expr)
  (:import-from #:rove/core/stats
                #:*stats*
                #:stats-results
                #:summarize
                #:plan)
  (:import-from #:rove/core/snapshot
                #:begin-snapshot-run
                #:finish-snapshots
                #:snapshot-failure-p)
  (:import-from #:rove/misc/color
                #:*enable-colors*)
  (:import-from #:rove/reporter/spec
                #:spec-reporter)
  (:import-from #:rove/reporter/dot)
  (:import-from #:rove/reporter/quiet)
  (:import-from #:rove/reporter/jsonl)
  (:import-from #:rove/reporter/junit
                #:write-junit-file)
  (:import-from #:rove/ci/github-annotations
                #:call-with-annotation-output
                #:emit-annotations)
  (:import-from #:uiop)
  (:export #:run
           #:run*
           #:run-test
           #:run-tests
           #:run-suite
           #:with-local-envs
           #:*default-reporter*
           #:*default-env*

           #:plan
           #:*enable-colors*))
(in-package #:rove/main)

(defvar *default-env* '())
(defvar *default-reporter*
  (or (let ((default-reporter-symbol (intern (string :*rove-default-reporter*) :cl-user)))
        (and (boundp default-reporter-symbol)
             (symbol-value default-reporter-symbol)))
      :auto)
  "Reporter for RUN. :AUTO selects the reporter from the environment at run time.")

(defun resolve-default-reporter ()
  (cond ((not (eq *default-reporter* :auto)) *default-reporter*)
        ((and (not (equal (uiop:getenv "ROVE_AGENT") "0"))
              (or (equal (uiop:getenv "CLAUDECODE") "1")
                  (uiop:getenvp "CODEX_THREAD_ID")
                  (equal (uiop:getenv "AGENT") "1")))
         :quiet)
        (t :spec)))

(defmacro with-local-envs (env &body body)
  (let ((before-env (gensym "BEFORE-ENV"))
        (k (gensym "K"))
        (v (gensym "V")))
    `(let ((,before-env
             (loop for (,k . ,v) in ,env
                   collect (cons ,k (or (uiop:getenv ,k) ""))
                   do (setf (uiop:getenv ,k) ,v))))
       (unwind-protect (progn ,@body)
         (loop for (,k . ,v) in ,before-env
               do (setf (uiop:getenv ,k) ,v))))))

(defgeneric run-test (test-name &key style)
  (:documentation "Run a single test function."))

(defgeneric run (target &key style env marks shard shards bail seed rerun failed-file durations list junit-file)
  (:documentation "Run a test system, returning success and the test results.
BAIL is a positive failed-deftest limit or NIL. When the limit prevents
another deftest from running, the third value is a plist with :STOPPED-AFTER
set to the limit.
SEED is a non-negative integer to replay an order, T to choose a seed, or
NIL for the default order.
The seed shuffles suites and the selected deftests in each suite. For a
randomized run, the third value includes :SEED set to the seed used.
JUNIT-FILE, when given, is a pathname that also receives the results as
JUnit XML, whatever STYLE prints."))

(defun ensure-test (test-name)
  (let ((test (get-test test-name)))
    (unless test
      (error "No test found for ~S" test-name))
    test))

(defmethod run-test (test-name &key (style :spec))
  (let ((test (ensure-test test-name)))
    (when (and *test-filter* (not (funcall *test-filter* test-name)))
      (return-from run-test (values t nil)))
    (with-reporter style
      (begin-snapshot-run *stats*)
      (let ((result (testing nil
                      (let ((*test-filter* nil))
                        (funcall test)))))
        (finish-snapshots *stats*)
        (when (some #'snapshot-failure-p (stats-results *stats*))
          (summarize *stats*))
        (values (passedp *stats*)
                result)))))

(defmethod run-tests (test-names &key (style :spec))
  (let* ((filter *test-filter*)
         (tests (loop for name in test-names
                      for test = (ensure-test name)
                      when (or (null filter) (funcall filter name))
                      collect test)))
    (with-reporter style
      (run-test-functions tests))))

(defgeneric run-suite (suite &key style)
  (:method (suite &key (style :spec))
    (with-reporter style
      (begin-snapshot-run *stats*)
      (run-suite-tests suite))))

(defmethod run (target &key (style nil style-supplied-p) (env *default-env*)
                            marks shard shards bail seed rerun failed-file durations list junit-file)
  (check-type seed (or null (eql t) (integer 0)))
  (check-type bail (or null (integer 1)))
  (check-type rerun (or null string pathname))
  (check-type failed-file (or null string pathname))
  (check-type durations (or null (integer 0)))
  (check-type list boolean)
  (check-type junit-file (or null string pathname))
  (check-shard shard shards)
  (let* ((selecting (or rerun list))
         (marks (and marks (normalize-mark-expr marks)))
         (*mark-expr* (unless selecting marks))
         (*shard* (unless selecting shard))
         (*shard-count* (unless selecting shards)))
    (multiple-value-bind (passed results info)
        (rove/core/run::call-with-failed-file
         failed-file list
         (lambda (remember-reporter)
           (rove/core/run::call-with-run-options
            (lambda (allow-empty-p)
              (call-with-run-bail
               bail
               (lambda ()
                 (call-with-run-seed
                  seed
                  (lambda ()
                    (with-local-envs env
                      (call-with-annotation-output
                       (lambda (output)
                         (multiple-value-bind (passed results)
                             (with-reporter (if style-supplied-p style (resolve-default-reporter))
                               (funcall remember-reporter *stats*)
                               (begin-snapshot-run *stats*)
                               (run-system-tests target (not allow-empty-p)))
                           (emit-annotations output results)
                           (when junit-file
                             (write-junit-file junit-file results))
                           (values passed results))))))))))
            :rerun rerun :list-tests list :durations durations
            :marks (when selecting marks) :shard shard :shards (when selecting shards))))
      (remf info :filtered-p)
      (remf info :allow-empty-p)
      (if info
          (values (and passed (not (getf info :unknown-rerun-name))) results info)
          (values passed results)))))

(defun compile-wild-card (pattern)
  (check-type pattern string)
  (let ((pattern (copy-seq pattern))
        (pattern-length (length pattern)))
    (lambda (value)
      (check-type value string)
      (loop with pattern-index = 0
            with value-index = 0
            with after-star = nil
            with star-end = 0
            with value-length = (length value)
            for token = (when (< pattern-index pattern-length)
                          (char pattern pattern-index))
            for character = (when (< value-index value-length)
                              (char value value-index))
            do (cond
                 ((and (null token)
                       (or (null character)
                           (and (eql character #\Newline)
                                (= (1+ value-index) value-length))))
                  (return t))
                 ((eql token #\*)
                  (setf after-star (incf pattern-index)
                        star-end value-index))
                 ((and token (eql token character))
                  (incf pattern-index)
                  (incf value-index))
                 ((and after-star
                       (< star-end value-length)
                       (char/= (char value star-end) #\Newline))
                  (setf pattern-index after-star
                        value-index (incf star-end)))
                 (t (return nil)))))))

(defun run* (target-pattern &rest args &key style env marks shard shards bail seed rerun failed-file durations list junit-file)
  (declare (ignore style env marks shard shards bail seed rerun failed-file durations list junit-file))
  (let ((target-pattern (etypecase target-pattern
                          (string target-pattern)
                          (symbol (let ((*print-case* :downcase))
                                    (princ-to-string target-pattern))))))
    (let* ((pattern-main-part (subseq target-pattern 0 (position #\* target-pattern)))
           (pattern-/-pos (position #\/ pattern-main-part :from-end t)))
      (or (asdf:find-system pattern-main-part nil)
          (asdf:find-system (subseq target-pattern 0 pattern-/-pos) nil)))
    (let* ((matcher (compile-wild-card target-pattern))
           (system-names
             (remove-if-not matcher (asdf:registered-systems))))
      (when system-names
        (apply #'run system-names args)))))

(unless *stats*
  (use-reporter (if (eq *default-reporter* :auto) :spec *default-reporter*)))
