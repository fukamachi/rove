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
                #:suite-name
                #:suite-tests
                #:run-suite-tests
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

(defvar *warn-on-empty-system* nil)

(defvar *verbose-system-load* nil)

(defvar *capture-system-load-output* nil)

(defvar *started-systems* nil)

(define-condition no-tests-found (warning)
  ((system-name :initarg :system-name :reader no-tests-found-system-name))
  (:report (lambda (condition stream)
             (format stream "No tests found for system ~A."
                     (no-tests-found-system-name condition)))))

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
     (mapcar #'package-suite (inferred-system-packages system strict-prefix-p)))
    (otherwise (system-suites system))))

(defun run-loaded-system-suites (system suites &optional warn-on-empty)
  (call-with-system-tests
   *stats*
   (lambda ()
     (let ((system-name (asdf:component-name system))
           (test-count 0))
       (system-tests-begin *stats* system)
       (with-context (context :name system-name :kind :system)
         (dolist (suite (shuffle-for-run suites))
           (when (and warn-on-empty suite)
             (incf test-count (length (suite-tests suite))))
           (run-suite-tests suite)))
       (when (and warn-on-empty (zerop test-count))
         (warn 'no-tests-found :system-name system-name))
       (system-tests-finish *stats* system)))))

(defgeneric run-system (system)
  (:method ((system symbol))
    (run-system (find-test-system system)))
  (:method ((system string))
    (run-system (find-test-system system)))
  (:method ((system asdf:system))
    (when *collect-test-suites*
      (funcall *collect-test-suites* system nil)
      (return-from run-system (values t nil)))
    (when *started-systems*
      (setf (gethash (asdf:component-name system) *started-systems*) t))
    (let ((warn-on-empty *warn-on-empty-system*)
          (*warn-on-empty-system* nil))
      (load-system-tests system)
      (run-loaded-system-suites system
                                (test-system-suites system (not (null *target-test-filter*)))
                                warn-on-empty))))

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

    (finish-snapshots *stats*)
    (summarize *stats*)

    (setf *last-suite-report* (stats-results *stats*))
    (values (passedp *stats*)
            (stats-results *stats*))))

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

(defun run-system-tests (system-designators &optional (warn-on-empty-p t))
  (let ((*snapshot-compile-outputs* (when *update-snapshots*
                                      (make-hash-table :test 'equal)))
        (system-designators (if (listp system-designators)
                               system-designators
                               (list system-designators))))
    (call-with-suite
     (lambda ()
       (dolist (system system-designators)
         (let ((*warn-on-empty-system* warn-on-empty-p))
           (run-system system)))))))

(defun run-test-functions (test-functions)
  (call-with-suite
   (lambda ()
     (dolist (test test-functions)
       (let ((*test-filter* nil))
         (funcall test))))))
