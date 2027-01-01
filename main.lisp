(uiop:define-package #:rove
  (:nicknames #:rove/main)
  (:use #:cl)
  (:use-reexport #:rove/core/assertion)
  (:use-reexport #:rove/core/test)
  (:use-reexport #:rove/core/parametrize)
  (:use-reexport #:rove/core/suite)
  (:use-reexport #:rove/core/result)
  (:use-reexport #:rove/reporter)
  (:import-from #:rove/core/run #:compile-wild-card)
  (:import-from #:rove/core/suite
                #:call-with-suite
                #:call-with-run-bail
                #:call-with-run-seed
                #:run-system-tests)
  (:import-from #:rove/core/suite/system
                #:system-around
                #:system-setup
                #:system-teardown
                #:suite-hook-system
                #:call-with-system-hooks
                #:map-system-groups)
  (:import-from #:rove/core/suite/package
                #:find-test-suite
                #:call-with-suite-hooks
                #:call-with-suite-test-hooks
                #:*collect-test-suites*
                #:*target-test-filter*
                #:*test-filter*
                #:*mark-match-found-p*
                #:*shard*
                #:*shard-count*
                #:check-shard)
  (:import-from #:rove/core/test #:*running-deftest*)
  (:import-from #:rove/core/marks
                #:*mark-expr*
                #:normalize-mark-expr)
  (:import-from #:rove/core/stats
                #:*stats*
                #:deftest-withheld-p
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
                #:spec-reporter
                #:root-plan-mismatch-p)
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
           #:system-around
           #:system-setup
           #:system-teardown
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

(defun agent-environment-p ()
  (and (not (equal (uiop:getenv "ROVE_AGENT") "0"))
       (or (equal (uiop:getenv "CLAUDECODE") "1")
           (uiop:getenvp "CODEX_THREAD_ID")
           (equal (uiop:getenv "AGENT") "1"))))

(defun resolve-default-reporter ()
  (cond ((not (eq *default-reporter* :auto)) *default-reporter*)
        ((agent-environment-p) :quiet)
        (t :spec)))

(defmacro with-local-envs (env &body body)
  `(rove/core/run::call-with-local-envs ,env (lambda () ,@body)))

(defvar *wildcard-run* nil
  "True while RUN* calls RUN: its pattern also matches systems without tests.")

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
    (when (or *collect-test-suites*
              *target-test-filter*
              (and *test-filter* (not (funcall *test-filter* test-name))))
      (return-from run-test (values t nil)))
    (let ((suite (unless *running-deftest* (find-test-suite test-name)))
          (top-level-p
            (or (null *stats*)
                (and (not *running-deftest*)
                     (null rove/reporter::*worker-bindings*)
                     (null rove/reporter::*report-invocation*)
                     (rove/core/stats::toplevel-stats-p *stats*)))))
      (with-reporter style
        (begin-snapshot-run *stats*)
        (flet ((run-body ()
                 (testing nil
                   (let ((*test-filter* nil))
                     (funcall test)))))
          (let ((result (if (and suite (not (deftest-withheld-p)))
                            (call-with-system-hooks
                             (suite-hook-system suite)
                             (lambda ()
                               (call-with-suite-hooks
                                suite
                                (lambda () (call-with-suite-test-hooks suite #'run-body))
                                :tests (list test-name))))
                            (run-body))))
            (let ((passed (rove/core/stats::finalize-results
                           *stats* (lambda () (finish-snapshots *stats*)))))
              (cond ((typep *stats* '(and rove/reporter/quiet:quiet-reporter
                                         (not rove/reporter/jsonl:jsonl-reporter)))
                     (when (or top-level-p (some #'snapshot-failure-p (stats-results *stats*)))
                       (rove/reporter/quiet::summarize-single-test *stats* passed top-level-p)))
                    ((or (some #'snapshot-failure-p (stats-results *stats*))
                         (and (typep *stats* 'spec-reporter)
                              (root-plan-mismatch-p *stats*)))
                     (summarize *stats*)))
              (values passed result))))))))

(defstruct individual-suite-plan
  tests
  (stats (make-instance 'rove/core/stats:stats))
  (actual 0))

(defun run-test-group (tests plans)
  (loop while tests
     for suite = (caar tests)
     do (cond
          ((null suite)
           (let ((*test-filter* nil))
             (funcall (third (pop tests)))))
          ((deftest-withheld-p)
           (return))
          (t
           (let ((plan (gethash suite plans))
                 (before (rove/core/stats:context-test-count *stats*)))
             (call-with-suite-hooks
              suite
              (lambda ()
                (loop while (and tests (eq suite (caar tests)) (not (deftest-withheld-p)))
                      do (call-with-suite-test-hooks suite (third (pop tests)))))
              :tests (individual-suite-plan-tests plan)
              :plan-context (individual-suite-plan-stats plan))
             (incf (individual-suite-plan-actual plan)
                   (- (rove/core/stats:context-test-count *stats*) before)))))))

(defun individual-suite-plans (tests)
  (let ((plans (make-hash-table :test 'eq)))
    (loop for (suite name) in tests
          when suite
            do (let ((plan (or (gethash suite plans)
                               (setf (gethash suite plans) (make-individual-suite-plan)))))
                 (push name (individual-suite-plan-tests plan))))
    plans))

(defun check-individual-suite-plans (tests plans)
  (dolist (suite (remove-duplicates (mapcar #'car tests) :from-end t))
    (when suite
      (let* ((plan (gethash suite plans))
             (expected (rove/core/stats:stats-plan (individual-suite-plan-stats plan)))
             (actual (individual-suite-plan-actual plan)))
        (when (and expected (/= expected actual))
          (rove/core/stats:record *stats*
                                  (rove/reporter::make-plan-failure expected actual (suite-name suite))))))))

(defmethod run-tests (test-names &key (style :spec))
  (when *collect-test-suites*
    (return-from run-tests (values t nil)))
  (let* ((filter *test-filter*)
         (nested *running-deftest*)
         (tests (loop for name in test-names
                      for test = (ensure-test name)
                      when (and (null *target-test-filter*)
                                (or (null filter) (funcall filter name)))
                      collect (list (unless nested (find-test-suite name)) name test)))
         (plans (individual-suite-plans tests)))
    (with-reporter style
      (call-with-suite
       (lambda ()
         (map-system-groups
          (lambda (system group)
            (cond ((null system) (run-test-group group plans))
                  ((not (deftest-withheld-p))
                   (call-with-system-hooks system (lambda () (run-test-group group plans))))))
          tests (lambda (entry) (suite-hook-system (car entry))))
         (check-individual-suite-plans tests plans))))))

(defgeneric run-suite (suite &key style)
  (:method (suite &key (style :spec))
    (when *collect-test-suites*
      (return-from run-suite (run-suite-tests suite)))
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
         (mark-expr (and marks (normalize-mark-expr marks)))
         (*mark-expr* (unless selecting mark-expr))
         (*mark-match-found-p* nil)
         (*shard* (unless selecting shard))
         (*shard-count* (unless selecting shards))
         (any-tests-p *wildcard-run*)
         (*wildcard-run* nil)
         (empty-p nil))
    (when *collect-test-suites*
      (let* ((collect *collect-test-suites*)
             (*collect-test-suites*
               (lambda (system suite)
                 (funcall collect system suite mark-expr env))))
        (mapc #'run-system (uiop:ensure-list target)))
      (return-from run (values t nil)))
    (multiple-value-bind (passed results info)
        (rove/core/run::call-with-failed-file
         failed-file rerun list
         (lambda (remember-reporter names)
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
                               (multiple-value-bind (passed results empty)
                                   (run-system-tests target (not allow-empty-p) any-tests-p)
                                 (setf empty-p empty)
                                 (values passed results)))
                           (emit-annotations output results)
                           (when junit-file
                             (write-junit-file junit-file results))
                           (values passed results (when empty-p (list :empty-system-p t))))))))))))
            :names names :list-tests list :durations durations
            :marks (when selecting mark-expr) :shard shard :shards (when selecting shards))))
      (when (or (and *mark-expr* (not *mark-match-found-p*))
                (getf info :no-mark-match-p))
        (warn "No tests match :marks ~S." marks))
      (remf info :no-mark-match-p)
      (remf info :filtered-p)
      (remf info :allow-empty-p)
      (remf info :empty-system-p)
      (if info
          (values (and passed (not (getf info :unknown-rerun-name))) results info)
          (values passed results)))))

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
        (let ((*wildcard-run* t))
          (apply #'run system-names args))))))

(unless *stats*
  (use-reporter (if (eq *default-reporter* :auto) :spec *default-reporter*)))
