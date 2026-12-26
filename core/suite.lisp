(in-package #:cl-user)
(defpackage #:rove/core/suite
  (:use #:cl
        #:rove/core/assertion
        #:rove/core/result
        #:rove/core/test
        #:rove/core/stats)
  (:import-from #:rove/core/suite/package
                #:get-test
                #:remove-test
                #:system-suites
                #:depleted-suite-p
                #:suite-name
                #:suite-tests
                #:run-suite-tests
                #:selected-suite-tests
                #:run-selected-suite-tests
                #:package-suite
                #:all-suites
                #:find-suite
                #:*shuffle-state*
                #:make-shuffle-state
                #:shuffle-state-seed
                #:shuffle-for-run
                #:*collect-test-suites*
                #:*target-test-filter*
                #:*test-filter*
                #:*before-test-hooks*
                #:*after-test-hooks*)
  (:import-from #:rove/core/suite/system
                #:suite-hook-system
                #:hooks-reachable-p
                #:call-with-system-hooks
                #:map-system-groups)
  (:import-from #:rove/core/snapshot
                #:require-snapshot-update-support
                #:finish-snapshots)
  (:import-from #:rove/core/suite/file
                #:*snapshot-compile-outputs*
                #:load-system-for-snapshot-update
                #:inferred-system-packages)
  (:export #:run-suite-tests
           #:call-with-run-bail
           #:call-with-run-seed
           #:shuffle-for-run
           #:run-system
           #:run-test-functions
           #:all-suites
           #:find-suite
           #:suite-name
           #:suite-tests
           #:*last-suite-report*
           #:*rove-standard-output*
           #:*rove-error-output*
           #:*before-test-hooks*
           #:*after-test-hooks*
           #:get-test
           #:remove-test))
(in-package #:rove/core/suite)

(defvar *last-suite-report* nil)

(defvar *rove-standard-output* nil)
(defvar *rove-error-output* nil)

(defvar *verbose-system-load* nil)

(defvar *capture-system-load-output* nil)

(defvar *started-systems* nil)

(define-condition no-tests-found (warning)
  ((system-name :initarg :system-name :reader no-tests-found-system-name))
  (:report (lambda (condition stream)
             (format stream "No tests found for system ~A."
                     (no-tests-found-system-name condition)))))

(defvar *empty-system-flags* '()
  "For each system of the current RUN-SYSTEM-TESTS, whether it had no registered test.")

(defun check-empty-system (system suites)
  (let ((empty (notany (lambda (suite) (and suite (suite-tests suite))) suites)))
    (push empty *empty-system-flags*)
    (when empty
      (warn 'no-tests-found :system-name (asdf:component-name system)))))

(defgeneric call-with-system-load-output (stats function)
  (:method (stats function)
    (declare (ignore stats))
    (funcall function)))

(defgeneric call-with-system-tests (stats function)
  (:method (stats function)
    (declare (ignore stats))
    (funcall function)))

(defun find-test-system (system &optional (error-p t))
  (call-with-report-phase *stats* :load (string-downcase system) nil
                          (lambda () (asdf:find-system system error-p))))

(defun quickload-function ()
  (let ((package (find-package "QUICKLISP")))
    (when package
      (let ((symbol (find-symbol "QUICKLOAD" package)))
        (when (and symbol (fboundp symbol))
          (fdefinition symbol))))))

(defun load-system (name &rest quickload-options)
  (let ((quickload (quickload-function)))
    (if quickload
        (apply quickload name quickload-options)
        (asdf:load-system name))))

(defun load-test-system (system)
  (let ((system-name (asdf:component-name system)))
    (when (or (not *update-snapshots*) (quickload-function))
      (if *verbose-system-load*
          (load-system system-name :verbose t :prompt nil)
          (load-system system-name :silent (not *capture-system-load-output*))))
    (when *update-snapshots*
      (load-system-for-snapshot-update system))))

(defun load-system-tests (system)
  (call-with-system-load-output
   *stats*
   (lambda ()
     (call-with-report-phase *stats* :load (asdf:component-name system) nil
                             (lambda () (load-test-system system))))))

(defun test-system-suites (system &optional strict-prefix-p)
  (typecase system
    (asdf:package-inferred-system
     (let ((named-package (find-package (string-upcase (asdf:component-name system)))))
       (remove-if (lambda (suite)
                    (and (not (eq named-package (rove/core/suite/package:suite-package suite)))
                         (depleted-suite-p suite)))
                  (mapcar #'package-suite (inferred-system-packages system strict-prefix-p)))))
    (otherwise (system-suites system))))

(defun call-with-loaded-system-suites (system suites warn-on-empty function)
  (call-with-system-tests
   *stats*
   (lambda ()
     (system-tests-begin *stats* system)
     (with-context (context :name (asdf:component-name system) :kind :system)
       (funcall function))
     (when warn-on-empty
       (check-empty-system system suites))
     (system-tests-finish *stats* system))))

(defstruct system-target
  designator system suites pending loaded-p shuffled-p suite-seeds seed-end)

(defun loaded-system-target (system suites)
  (make-system-target :system system :suites suites :pending suites :loaded-p t))

(defun load-system-target (target)
  (unless (system-target-loaded-p target)
    (let* ((designator (system-target-designator target))
           (system (etypecase designator
                     (asdf:system designator)
                     ((or string symbol) (find-test-system designator)))))
      (when *started-systems*
        (setf (gethash (asdf:component-name system) *started-systems*) t))
      (load-system-tests system)
      (let ((suites (test-system-suites system (not (null *target-test-filter*)))))
        (setf (system-target-system target) system
              (system-target-suites target) suites
              (system-target-pending target) suites
              (system-target-loaded-p target) t)))))

(defun target-suites-in-run-order (target suites)
  (unless (system-target-shuffled-p target)
    (setf (system-target-suites target) (shuffle-for-run (system-target-suites target))
          (system-target-shuffled-p target) t))
  (remove-if-not (lambda (suite) (member suite suites)) (system-target-suites target)))

(defun target-can-share-hooks-p (target name)
  (or (system-target-loaded-p target)
      (let* ((designator (system-target-designator target))
             (target-name (asdf:coerce-name designator)))
        (or (string= name target-name)
            (uiop:string-prefix-p (concatenate 'string name "/") target-name)
            (uiop:string-prefix-p (concatenate 'string target-name "/") name)
            (hooks-reachable-p name designator)))))

(defun gather-target-suites (targets name)
  (loop for target in targets
        when (target-can-share-hooks-p target name)
          do (load-system-target target)
          and append
          (let ((matching (remove-if-not
                           (lambda (suite)
                             (equal name (suite-hook-system suite (system-target-system target))))
                           (system-target-pending target))))
            (when matching
              (setf (system-target-pending target)
                    (remove-if (lambda (suite) (member suite matching))
                               (system-target-pending target)))
              (list (cons target matching))))))

(defun target-suite-selection (suite)
  (let ((*package* (rove/core/suite/package:suite-package suite)))
    (selected-suite-tests suite)))

(defun reserve-suite-seeds (target suites)
  (setf (system-target-suite-seeds target)
        (loop for suite in suites
              when suite
                collect (cons suite (rove/core/suite/package::copy-shuffle-state *shuffle-state*))
                and do (shuffle-for-run (target-suite-selection suite)))))

(defun reserve-interleaved-seeds (target later batches)
  (when (and *shuffle-state* batches)
    (let ((last-target (caar (last batches)))
          (*shuffle-state* (rove/core/suite/package::copy-shuffle-state
                            (or (system-target-seed-end target) *shuffle-state*))))
      (loop for next in later
            do (unless (system-target-suite-seeds next)
                 (load-system-target next)
                 (reserve-suite-seeds next (target-suites-in-run-order next (system-target-suites next))))
            until (eq next last-target))
      (setf (system-target-seed-end target) *shuffle-state*))))

(defun run-target-suite (target suite &optional (tests nil selected-p))
  (let ((*shuffle-state* (or (cdr (assoc suite (system-target-suite-seeds target)))
                             *shuffle-state*)))
    (if selected-p
        (run-selected-suite-tests suite tests)
        (run-suite-tests suite :system-hooks nil))))

(defun run-suite-group (name suites target later)
  (unless name
    (return-from run-suite-group
      (dolist (suite suites)
        (run-target-suite target suite))))
  (let ((remaining suites)
        (prepared nil))
    (loop while remaining
          for suite = (pop remaining)
          for tests = (target-suite-selection suite)
          do (push (cons suite tests) prepared)
          when tests do (return))
    (let* ((run-hooks-p (and (cdar prepared) (not (deftest-withheld-p))))
           (batches (when run-hooks-p (gather-target-suites later name))))
      (reserve-interleaved-seeds target later batches)
      (flet ((run-suites ()
               (dolist (entry (nreverse prepared))
                 (run-target-suite target (car entry) (cdr entry)))
               (dolist (suite remaining)
                 (run-target-suite target suite))
               (dolist (batch batches)
                 (let ((target (car batch)))
                   (dolist (suite (target-suites-in-run-order target (cdr batch)))
                     (run-target-suite target suite))))))
        (if run-hooks-p
            (call-with-system-hooks name #'run-suites)
            (run-suites))))))

(defun run-package-suites (suites &optional system (target (loaded-system-target system suites)) later)
  (flet ((hook-system (suite) (suite-hook-system suite system)))
    (when (and *shuffle-state* (not (system-target-suite-seeds target))
               (some #'hook-system suites))
      (let ((*shuffle-state* (rove/core/suite/package::copy-shuffle-state *shuffle-state*)))
        (reserve-suite-seeds target suites)
        (setf (system-target-seed-end target) *shuffle-state*)))
    (map-system-groups (lambda (name group) (run-suite-group name group target later))
                       suites #'hook-system #'target-suite-selection))
  (when (system-target-seed-end target)
    (setf (rove/core/suite/package::shuffle-state-word *shuffle-state*)
          (rove/core/suite/package::shuffle-state-word (system-target-seed-end target)))))

(defun run-system-targets (targets &optional warn-on-empty)
  (loop for (target . later) on targets
        do (load-system-target target)
           (let ((system (system-target-system target))
                 (suites (system-target-pending target)))
             (if (or suites (null (system-target-suites target)))
               (flet ((run-suites ()
                        (run-package-suites (target-suites-in-run-order target suites)
                                            system target later)))
                 (if system
                     (call-with-loaded-system-suites system (system-target-suites target)
                                                     warn-on-empty #'run-suites)
                     (run-suites)))
               ;; Every suite already ran within an earlier target's system hooks.
               (when (and system warn-on-empty)
                 (check-empty-system system (system-target-suites target)))))))

(defgeneric run-system (system)
  (:method ((system symbol))
    (run-system (find-test-system system)))
  (:method ((system string))
    (run-system (find-test-system system)))
  (:method ((system asdf:system))
    (when *collect-test-suites*
      (funcall *collect-test-suites* system nil)
      (return-from run-system (values t nil)))
    (run-system-targets (list (make-system-target :designator system)))))

(defun call-with-suite (function)
  (require-snapshot-update-support (lisp-implementation-type))
  (let ((*stats* (or *stats*
                     (make-instance 'stats)))
        (*standard-output* (or *rove-standard-output*
                               *standard-output*))
        (*error-output* (or *rove-error-output*
                            *error-output*)))
    (initialize *stats*)

    (handler-case
        (funcall function)
      (quit-early ()
        (format *error-output* "~&Failed test, with the abort option enabled. ~%")))

    (multiple-value-prog1
        (rove/core/stats::finalize-results *stats* (lambda () (finish-snapshots *stats*)))
      (summarize *stats*)
      (setf *last-suite-report* (stats-results *stats*)))))

(defun call-with-run-bail (limit function)
  (let ((*bail-state* (or (unless (rove/core/stats::deftest-context-p *stats*)
                            *bail-state*)
                          (when limit (make-bail-state limit)))))
    (multiple-value-bind (passed results info) (funcall function)
      (let ((stopped (stopped-after)))
        (if (or stopped info)
            (values passed results (append (when stopped (list :stopped-after stopped)) info))
            (values passed results))))))

(defun call-with-run-seed (seed function)
  (let ((*shuffle-state*
          (or (unless (rove/core/stats::deftest-context-p *stats*)
                *shuffle-state*)
              (when seed
                (make-shuffle-state (if (eq seed t)
                                        (random (ash 1 64) (make-random-state t))
                                        seed))))))
    (multiple-value-bind (passed results info) (funcall function)
      (if (or *shuffle-state* info)
          (values passed results (append (when *shuffle-state*
                                           (list :seed (shuffle-state-seed *shuffle-state*)))
                                         info))
          (values passed results)))))

(defun run-system-tests (system-designators &optional (warn-on-empty-p t) any-tests-p)
  "Run the tests of SYSTEM-DESIGNATORS, warning about each system without tests.
The third value is true when such a system fails the run, and then the first
value is NIL. With ANY-TESTS-P, only a run where no system has a test fails."
  (let ((*empty-system-flags* '())
        (*snapshot-compile-outputs* (when *update-snapshots*
                                      (make-hash-table :test 'equal)))
        (system-designators (if (listp system-designators)
                               system-designators
                               (list system-designators))))
    (multiple-value-bind (passed results)
        (call-with-suite
         (lambda ()
           (run-system-targets
            (mapcar (lambda (designator) (make-system-target :designator designator))
                    system-designators)
            warn-on-empty-p)))
      (let ((empty (if any-tests-p
                       (and *empty-system-flags* (every #'identity *empty-system-flags*))
                       (some #'identity *empty-system-flags*))))
        (values (and passed (not empty)) results empty)))))

(defun run-test-functions (test-functions)
  (call-with-suite
   (lambda ()
     (dolist (test test-functions)
       (let ((*test-filter* nil))
         (funcall test))))))
