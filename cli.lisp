(defpackage #:rove/cli
  (:use #:cl)
  (:import-from #:rove)
  (:import-from #:rove/core/suite/package)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/reporter)
  (:import-from #:rove/reporter/quiet)
  (:export #:main))
(in-package #:rove/cli)

(defun parse-arguments (arguments)
  (let ((reporter :quiet)
        (colors rove:*enable-colors*)
        (target nil))
    (loop for argument = (pop arguments)
          while argument
          do (cond
               ((member argument '("-r" "--reporter") :test #'string=)
                (let ((name (pop arguments)))
                  (unless name
                    (error "Missing reporter after ~A." argument))
                  (setf reporter
                        (or (find name '(:quiet :spec :dot) :test #'string-equal)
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
    (values target reporter colors)))

(defun load-system (name)
  #+quicklisp (ql:quickload name :verbose t :prompt nil)
  #-quicklisp (asdf:load-system name))

(defun failed-result-p (result)
  (typep result 'rove:failed))

(defun run-asd (path)
  (asdf:load-asd path)
  (let ((name (pathname-name path)))
    (load-system name)
    (let ((system (asdf:find-system name)))
      (asdf:test-system name)
      (unless (gethash (asdf:component-name system) rove/core/suite::*started-systems*)
        (rove:run system)))))

(defun run-lisp (path)
  (let ((packages (let ((*package* (find-package :cl-user)))
                    (rove/core/suite/package:load-test-file-packages path))))
    (dolist (package packages)
      (let ((suite (rove:find-suite package)))
        (when (and suite (rove:suite-tests suite))
          (rove:run-suite suite :style rove:*default-reporter*))))))

(defun run-by-name (name)
  (let ((system (asdf:find-system name))
        (empty nil))
    (handler-bind ((rove/core/suite::no-tests-found
                     (lambda (condition)
                       (when (string= (asdf:component-name system)
                                      (rove/core/suite::no-tests-found-system-name condition))
                         (setf empty t)))))
      (rove:run system))
    (when empty
      (asdf:test-system name))))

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
         (failed (some #'failed-result-p results)))
    (cond ((and condition (not failed))
           (values 2 condition))
          (t
           (unless results
             (error "No tests found for ~S." target))
           (rove/reporter::finish-report-invocation invocation results)
           (values (if failed 1 0) condition)))))

(defun run-invocation (target invocation)
  (rove/reporter::call-with-report-invocation
   invocation
   (lambda ()
     (let ((*trace-output* (if (eq rove:*default-reporter* :quiet) *standard-output* *trace-output*)))
       (handler-case
           (multiple-value-bind (condition interrupted-reporter)
               (run-target-catching-error target invocation)
             (finish-invocation target invocation condition interrupted-reporter))
         (error (condition)
           (values 2 condition)))))))

(defun report-error (condition invocation)
  (format *error-output* "ERROR ~A~@[  log: ~A~]~%"
          (rove/reporter/quiet::escape-field
           (handler-case (princ-to-string condition)
             (error () (princ-to-string (type-of condition)))))
          (let ((path (rove/reporter/quiet::invocation-log-path invocation)))
            (when path (rove/reporter/quiet::escape-field (namestring path))))))

(defun run-cli (arguments)
  (let ((invocation nil)
        (rove:*last-suite-report* nil)
        (rove:*report-stream* (make-synonym-stream '*standard-output*))
        (rove/core/suite::*started-systems* (make-hash-table :test 'equal))
        (rove/core/suite::*verbose-system-load* t))
    (multiple-value-bind (status condition)
        (handler-case
            (multiple-value-bind (target rove:*default-reporter* rove:*enable-colors*)
                (parse-arguments arguments)
              (setf invocation
                    (if (eq rove:*default-reporter* :quiet)
                        (rove/reporter/quiet::make-quiet-invocation *standard-output*)
                        (make-instance 'rove/reporter::report-invocation
                                       :run-style rove:*default-reporter*
                                       :load-stats (rove/reporter::make-reporter rove:*default-reporter*))))
              (run-invocation target invocation))
          (error (condition)
            (values 2 condition)))
      (when condition
        (report-error condition invocation))
      status)))

(defun main ()
  (uiop:quit (run-cli (uiop:command-line-arguments))))
