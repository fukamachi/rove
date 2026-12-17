(defpackage #:rove/cli
  (:use #:cl)
  (:import-from #:rove)
  (:import-from #:rove/core/suite/package)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/reporter)
  (:import-from #:rove/reporter/quiet)
  (:import-from #:rove/reporter/jsonl)
  (:export #:main))
(in-package #:rove/cli)

(defun parse-arguments (arguments)
  (let ((colors rove:*enable-colors*)
        (target nil))
    (loop for argument = (pop arguments)
          while argument
          do (cond
               ((member argument '("-r" "--reporter") :test #'string=)
                (let ((name (pop arguments)))
                  (unless name
                    (error "Missing reporter after ~A." argument))
                  (setf rove:*default-reporter*
                        (or (find name '(:quiet :spec :dot :jsonl) :test #'string-equal)
                            (error "Unknown reporter ~S." name)))))
               ((string= argument "--disable-colors")
                (setf colors nil))
               ((uiop:string-prefix-p "-" argument)
                (error "Unknown option ~S." argument))
               (target
                (error "Unexpected argument ~S. Supply one test target." argument))
               (t (setf target argument))))
    (unless (and target (plusp (length target)))
      (error "Missing test target. Supply a system name, .asd file, or .lisp file."))
    (values target colors)))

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

(defun finish-invocation (target invocation condition interrupted-reporter)
  (let* ((interrupted-run-p
           (and condition
                (not (eq interrupted-reporter (rove/reporter::invocation-load-stats invocation)))))
         (interrupted-results
           (when (and interrupted-run-p (typep interrupted-reporter 'rove/reporter:reporter))
             (rove/reporter::summary-results interrupted-reporter)))
         (results (append (rove/reporter::invocation-results invocation) interrupted-results))
         (failed (or (some #'failed-result-p results)
                     (and (typep invocation 'rove/reporter/jsonl::jsonl-invocation)
                          (rove/reporter/jsonl::invocation-plan-mismatch-p invocation)))))
    (cond ((and condition (not failed))
           (values 2 condition results))
          ((and (null results) (not failed))
           (values 2 (make-condition 'simple-error :format-control "No tests found for ~S."
                                                   :format-arguments (list target))))
          (t
           (unless (typep invocation 'rove/reporter/jsonl::jsonl-invocation)
             (rove/reporter::finish-report-invocation invocation results))
           (values (if failed 1 0) condition results)))))

(defun run-invocation (target invocation parse-error)
  (rove/reporter::call-with-report-invocation
   invocation
   (lambda ()
     (let ((*trace-output* (if (member rove:*default-reporter* '(:quiet :jsonl))
                              *standard-output*
                              *trace-output*)))
       (multiple-value-bind (status condition results)
           (cond (parse-error (values 2 parse-error))
                 (t (handler-case
                        (multiple-value-bind (condition interrupted-reporter)
                            (run-target-catching-error target invocation)
                          (finish-invocation target invocation condition interrupted-reporter))
                      (error (condition) (values 2 condition)))))
         (when (typep invocation 'rove/reporter/jsonl::jsonl-invocation)
           (rove/reporter/jsonl::finish-jsonl-invocation invocation results (zerop status) condition))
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
        (rove:*default-reporter* :quiet)
        (rove:*last-suite-report* nil)
        (rove:*report-stream* (make-synonym-stream '*standard-output*))
        (rove/core/suite::*started-systems* (make-hash-table :test 'equal))
        (rove/core/suite::*verbose-system-load* t))
    (multiple-value-bind (status condition)
        (handler-case
            (multiple-value-bind (target rove:*enable-colors* parse-error)
                (handler-case (parse-arguments arguments)
                  (error (condition) (values nil nil condition)))
              (when (and parse-error (not (eq rove:*default-reporter* :jsonl)))
                (error parse-error))
              (setf invocation
                    (case rove:*default-reporter*
                      (:quiet (rove/reporter/quiet::make-quiet-invocation *standard-output*))
                      (:jsonl (rove/reporter/jsonl::make-jsonl-invocation *standard-output*))
                      (t (make-instance 'rove/reporter::report-invocation
                                        :run-style rove:*default-reporter*
                                        :load-stats (rove/reporter::make-reporter rove:*default-reporter*)))))
              (run-invocation target invocation parse-error))
          (error (condition)
            (values 2 condition)))
      (when condition
        (report-error condition invocation))
      status)))

(defun main ()
  (uiop:quit (run-cli (uiop:command-line-arguments))))
