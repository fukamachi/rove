(in-package #:cl-user)
(defpackage #:rove/core/suite/package
  (:use #:cl)
  (:import-from #:rove/core/suite/file
                #:resolve-file
                #:file-package
                #:record-file-test-package
                #:system-packages)
  (:import-from #:rove/core/stats
                #:*stats*
                #:stats-context
                #:call-with-report-phase
                #:stats-results
                #:with-context
                #:deftest-withheld-p
                #:suite-begin
                #:suite-finish
                #:passedp
                #:initialize
                #:summarize
                #:toplevel-stats-p)
  (:import-from #:rove/core/snapshot
                #:finish-snapshots)
  (:import-from #:rove/core/assertion
                #:quit-early)
  (:import-from #:rove/core/result
                #:set-test-definition)
  (:import-from #:rove/core/marks
                #:*mark-expr*
                #:test-selected-by-marks-p)
  (:export #:all-suites
           #:*shard*
           #:*shard-count*
           #:*mark-match-found-p*
           #:find-suite
           #:system-suites
           #:depleted-suite-p
           #:load-test-file-packages
           #:get-test
           #:set-test
           #:remove-test
           #:suite-name
           #:suite-package
           #:suite-setup
           #:suite-teardown
           #:suite-around-function
           #:suite-each-around-function
           #:suite-each-setup
           #:suite-each-teardown
           #:suite-before-hooks
           #:suite-after-hooks
           #:suite-tests
           #:selected-suite-tests
           #:check-shard
           #:test-shard
           #:package-suite
           #:run-suite-tests
           #:run-selected-suite-tests
           #:call-with-around-hook
           #:call-with-teardown
           #:*teardown-error-stream-redirect*
           #:teardown-error-stream
           #:find-test-suite
           #:call-with-suite-hooks
           #:call-with-suite-test-hooks
           #:*shuffle-state*
           #:make-shuffle-state
           #:shuffle-state-seed
           #:shuffle-for-run
           #:*before-test-hooks*
           #:*after-test-hooks*))
(in-package #:rove/core/suite/package)

(deftype string-designator () '(or character string symbol))
(deftype package-designator () '(or package string-designator))

(defvar *package-suites*
  (make-hash-table :test 'eq))

(defvar *loaded-test-packages* nil)

(defvar *before-test-hooks* nil
  "A list of functions of no arguments, each called before every test in every
suite, in addition to per-suite DEFHOOK :before hooks. Intended for global
per-test setup, e.g. quiescing background threads between tests.")

(defvar *after-test-hooks* nil
  "A list of functions of no arguments, each called after every test in every
suite, in addition to per-suite DEFHOOK :after hooks. Each runs in the per-test
UNWIND-PROTECT cleanup, so they execute even when the test errors. Intended for
global per-test cleanup, e.g. quiescing background threads between tests.")

(defvar *test-filter* nil)

(defvar *target-test-filter* nil)

(defvar *collect-test-suites* nil)

(defvar *shard* nil)
(defvar *shard-count* nil)
(defvar *mark-match-found-p* nil)

(defstruct (shuffle-state (:constructor make-shuffle-state (seed &aux (word seed))))
  seed
  word)

(defvar *shuffle-state* nil)

(defun splitmix64 (state)
  (let* ((word (setf (shuffle-state-word state)
                     (ldb (byte 64 0) (+ (shuffle-state-word state) #x9E3779B97F4A7C15))))
         (mixed (ldb (byte 64 0) (* (logxor word (ash word -30)) #xBF58476D1CE4E5B9)))
         (mixed (ldb (byte 64 0) (* (logxor mixed (ash mixed -27)) #x94D049BB133111EB))))
    (logxor mixed (ash mixed -31))))

(defun shuffle-for-run (items)
  "Shuffle a list using the current run seed, when one is bound."
  (if (and *shuffle-state* (cdr items))
      (let ((items (coerce items 'vector)))
        (loop for index downfrom (1- (length items)) above 0
              for other = (mod (splitmix64 *shuffle-state*) (1+ index))
              do (rotatef (aref items index) (aref items other)))
        (coerce items 'list))
      items))

(defun all-suites ()
  (loop for suite being the hash-value of *package-suites*
        collect suite))

(defclass suite ()
  ((name :type string
         :initarg :name
         :initform (error ":name is required")
         :reader suite-name)
   (package :type package
            :initarg :package
            :initform (error ":package is required")
            :accessor suite-package)
   (setup :type (or function null)
          :initarg :setup
          :initform nil
          :accessor suite-setup)
   (teardown :type (or function null)
             :initarg :teardown
             :initform nil
             :accessor suite-teardown)
   (around :type (or function null)
           :initform nil
           :accessor suite-around-function)
   (each-around :type (or function null)
                :initform nil
                :accessor suite-each-around-function)
   (each-setup :type (or function null)
               :initform nil
               :accessor suite-each-setup)
   (each-teardown :type (or function null)
                  :initform nil
                  :accessor suite-each-teardown)
   (before-hooks :type list
                 :initarg :before-hooks
                 :initform '()
                 :accessor suite-before-hooks)
   (after-hooks :type list
                :initarg :after-hooks
                :initform '()
                :accessor suite-after-hooks)
   (%tests :initform '())))

(defun suite-tests (suite)
  (reverse (remove-if #'null (slot-value suite '%tests) :key #'get-test)))

(defun depleted-suite-p (suite)
  (and suite
       (slot-value suite '%tests)
       (not (or (suite-tests suite)
                (suite-setup suite)
                (suite-teardown suite)
                (suite-around-function suite)
                (suite-each-around-function suite)
                (suite-each-setup suite)
                (suite-each-teardown suite)
                (suite-before-hooks suite)
                (suite-after-hooks suite)))))

(defun system-suites (system)
  (remove-if #'depleted-suite-p
             (mapcar (lambda (package)
                       (gethash package *package-suites*))
                     (system-packages system))))

(defun find-test-suite (name)
  (find-if (lambda (suite) (member name (slot-value suite '%tests))) (all-suites)))

(defun make-new-suite (package)
  (let ((pathname (resolve-file (or *load-pathname* *compile-file-pathname*))))
    (when (and pathname
               (not (file-package pathname nil)))
      (setf (file-package pathname) package)))
  (make-instance 'suite
                 :name (string-downcase (package-name package))
                 :package package))

(defgeneric find-suite (package)
  (:method ((package package))
    (values (gethash package *package-suites*)))
  (:method (package-name)
    (check-type package-name string-designator)
    (let ((package (find-package package-name)))
      (unless package
        (error "No package '~A' found" package-name))
      (find-suite package))))

(defun package-suite (package)
  (check-type package package-designator)
  (or (find-suite package)
      (let ((package (find-package package)))
        (setf (gethash package *package-suites*)
              (make-new-suite package)))))

(defun get-test (name)
  (check-type name symbol)
  (get name 'test))

(defun load-test-file-packages (path)
  (let ((file (truename path))
        (*loaded-test-packages* (make-hash-table :test 'equal)))
    (load file)
    (nreverse (gethash file *loaded-test-packages*))))

(defvar *loading-test-source* nil)
(defvar *loading-test-inputs* nil)

(defun set-test (name test-fn &optional definition)
  (check-type name symbol)
  (pushnew name (slot-value (package-suite *package*) '%tests)
           :test 'eq)
  (setf (get name 'test) test-fn)
  (setf (get name 'test-load-pathname) *load-pathname*)
  (setf (get name 'test-source-file)
        (when (member *load-truename* *loading-test-inputs* :test #'equal)
          *loading-test-source*))
  (set-test-definition definition name)
  (when *load-pathname*
    (record-file-test-package *load-pathname* *package*))
  (when (and *loaded-test-packages* *load-truename*)
    (pushnew *package* (gethash *load-truename* *loaded-test-packages*)))
  name)

(defun remove-test (name)
  (remprop name 'test)
  (remprop name 'test-load-pathname)
  (remprop name 'test-source-file)
  (set-test-definition nil name)
  (values))

(defun call-with-test-file-load (operation component function)
  (let* ((source (asdf:component-pathname component))
         (*loading-test-source* (or (probe-file source) source))
         (*loading-test-inputs* (remove nil (mapcar #'probe-file
                                                    (asdf:input-files operation component))))
         (previous-tests
           (loop for suite in (all-suites)
                 append (loop for name in (suite-tests suite)
                              when (equal *loading-test-source* (get name 'test-source-file))
                                collect (cons name (get-test name))))))
    (multiple-value-prog1 (funcall function)
      (dolist (entry previous-tests)
        (when (eq (get-test (car entry)) (cdr entry))
          (remove-test (car entry)))))))

(defmethod asdf:perform :around ((operation asdf:load-op) (component asdf:cl-source-file))
  (call-with-test-file-load operation component (lambda () (call-next-method))))

(defmethod asdf:perform :around ((operation asdf:load-source-op) (component asdf:cl-source-file))
  (call-with-test-file-load operation component (lambda () (call-next-method))))

(defun run-hook (hook)
  (destructuring-bind (name . fn)
      hook
    (declare (ignore name))
    (funcall fn)))

(defun check-shard (shard shards)
  (when (or shard shards)
    (unless (and (integerp shard) (integerp shards) (<= 0 shard) (< shard shards))
      (error "Invalid shard: :shard ~S :shards ~S (expected integers with 0 <= shard < shards)"
             shard shards))))

(defun test-shard (name shards)
  "FNV-1a of the qualified test name modulo SHARDS, so the split doesn't depend on suite or definition order."
  (let ((hash 2166136261))
    (flet ((mix (string)
             (loop for char across string
                   do (setf hash (logand (* (logxor hash (char-code char)) 16777619)
                                         #xFFFFFFFF)))))
      (let ((package (symbol-package name)))
        (when package
          (mix (package-name package))))
      (mix "::")
      (mix (symbol-name name)))
    (mod hash shards)))

(defun test-in-shard-p (name shard shards)
  (= (test-shard name shards) shard))

(defun selected-suite-tests (suite)
  (let ((tests (suite-tests suite)))
    (when *target-test-filter*
      (setf tests (remove-if-not (lambda (name) (funcall *target-test-filter* name suite)) tests)))
    (when *mark-expr*
      (setf tests (remove-if-not #'test-selected-by-marks-p tests))
      (when tests
        (setf *mark-match-found-p* t)))
    (when *shard-count*
      (check-shard *shard* *shard-count*)
      (setf tests (remove-if-not (lambda (test)
                                   (test-in-shard-p test *shard* *shard-count*))
                                 tests)))
    (if *test-filter*
        (remove-if-not (lambda (name) (funcall *test-filter* name suite)) tests)
        tests)))

(defun around-call-error (scope name form reason)
  (error "~(~A~) in ~(~A~) ~A ~A." form scope name reason))

(defvar *note-around-entry-error* nil)

(defun call-with-around-hook (scope name form around function)
  (unless around
    (return-from call-with-around-hook (funcall function)))
  (let ((state :pending)
        (results nil))
    (flet ((run ()
             (unless (eq state :pending)
               (setf state :repeated)
               (around-call-error scope name form "called run more than once"))
             (setf state :running)
             (setf results (multiple-value-list (funcall function)))
             (when (eq state :running)
               (setf state :finished))
             (values-list results)))
      (handler-bind ((error (lambda (condition)
                              (when (and *note-around-entry-error* (eq state :pending))
                                (funcall *note-around-entry-error* condition)))))
        (funcall around #'run)))
    (ecase state
      (:pending (around-call-error scope name form "returned without calling run"))
      (:running (around-call-error scope name form "returned before run finished"))
      (:repeated (around-call-error scope name form "called run more than once"))
      (:finished (values-list results)))))

(defvar *teardown-error-stream-redirect* nil)

(defun teardown-error-stream (stream)
  (if (eq stream (car *teardown-error-stream-redirect*))
      (cdr *teardown-error-stream-redirect*)
      stream))

(defun report-teardown-error (condition)
  (handler-case
      (format (teardown-error-stream *error-output*) "~&Teardown error: ~A~%"
              (handler-case (princ-to-string condition)
                (error () (type-of condition))))
    (error () nil)))

(defun call-with-teardown (function teardown)
  (let ((completed nil))
    (unwind-protect
         (multiple-value-prog1 (funcall function)
           (setf completed t))
      (if completed
          (funcall teardown)
          (handler-case (funcall teardown)
            (error (condition) (report-teardown-error condition)))))))

(defgeneric note-suite-selection (stats suite tests)
  (:method (stats suite tests)
    (declare (ignore stats suite tests))))

(defun call-with-suite-hooks (suite function &key (run-around-p t) (tests (suite-tests suite))
                                                  (plan-context (stats-context *stats*)))
  (note-suite-selection *stats* suite tests)
  (let ((*package* (suite-package suite))
        (name (suite-name suite))
        (rove/core/stats::*plan-context-override*
          (cons (stats-context *stats*)
                (when (subsetp (suite-tests suite) tests) plan-context))))
    (call-with-around-hook
     :package (package-name *package*) :suite-around (and run-around-p (suite-around-function suite))
     (lambda ()
       (call-with-teardown
        (lambda ()
          (when (suite-setup suite)
            (call-with-report-phase *stats* :setup name nil (suite-setup suite)))
          (funcall function))
        (lambda ()
          (when (suite-teardown suite)
            (call-with-report-phase *stats* :teardown name nil (suite-teardown suite)))))))))

(defvar *note-each-teardown-error* nil)

(defun call-with-suite-test-hooks (suite function)
  (let ((*test-filter* nil)
        (*target-test-filter* nil))
    (call-with-around-hook
     :package (package-name (suite-package suite)) :each-around (suite-each-around-function suite)
     (lambda ()
       (call-with-teardown
        (lambda ()
          (mapc #'funcall (reverse *before-test-hooks*))
          (mapc #'run-hook (reverse (suite-before-hooks suite)))
          (call-with-teardown
           (lambda ()
             (when (suite-each-setup suite)
               (funcall (suite-each-setup suite)))
             (funcall function))
           (lambda ()
             (when (suite-each-teardown suite)
               (handler-bind ((error (lambda (condition)
                                       (when *note-each-teardown-error*
                                         (funcall *note-each-teardown-error* condition)))))
                 (funcall (suite-each-teardown suite)))))))
        (lambda ()
          (mapc #'run-hook (reverse (suite-after-hooks suite)))
          (mapc #'funcall (reverse *after-test-hooks*))))))))

(defgeneric run-suite-tests (suite &key system-hooks)
  (:method (suite &key (system-hooks t))
    (run-suite-tests (package-suite suite) :system-hooks system-hooks)))

(defmethod run-suite-tests ((suite suite) &key system-hooks)
  (declare (ignore system-hooks))
  (when *collect-test-suites*
    (funcall *collect-test-suites* nil suite)
    (return-from run-suite-tests (values t nil)))
  (let ((*package* (suite-package suite)))
    (run-selected-suite-tests suite (selected-suite-tests suite))))

(defun run-selected-suite-tests (suite tests &optional wrap)
  (let ((suite-name (suite-name suite))
        (*package* (suite-package suite))
        (tests (shuffle-for-run tests)))
    (when (toplevel-stats-p *stats*)
      (initialize *stats*))
    (when (null tests)
      (note-suite-selection *stats* suite tests))
    (unless (or (and tests (deftest-withheld-p))
                (and (null tests) (or *target-test-filter* *mark-expr* *shard-count* *test-filter*)))
      (suite-begin *stats* suite-name)
      (handler-case
          (with-context (context :name suite-name :kind :suite)
            (flet ((run-suite ()
                     (call-with-suite-hooks
                      suite
                      (lambda ()
                        (dolist (test tests)
                          (when (deftest-withheld-p)
                            (return))
                          (let ((function (get-test test)))
                            (when function
                              (call-with-suite-test-hooks suite (lambda () (funcall function)))))))
                      :run-around-p (not (null tests))
                      :tests tests)))
              (if wrap
                  (funcall wrap #'run-suite)
                  (run-suite))))
        (quit-early ()))
      (suite-finish *stats* suite-name))
    (if (toplevel-stats-p *stats*)
        (multiple-value-prog1
            (rove/core/stats::finalize-results *stats* (lambda () (finish-snapshots *stats*)))
          (summarize *stats*))
        (values (passedp *stats*) (stats-results *stats*)))))
