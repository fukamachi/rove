(defpackage #:rove/core/suite/system
  (:use #:cl)
  (:import-from #:rove/core/suite/file
                #:resolve-file
                #:system-hook-components
                #:source-file-packages)
  (:import-from #:rove/core/suite/package
                #:suite-package
                #:run-suite-tests
                #:run-selected-suite-tests
                #:selected-suite-tests
                #:call-with-around-hook
                #:call-with-teardown)
  (:import-from #:rove/core/stats
                #:*stats*
                #:*system-hook-context*
                #:stats-context
                #:call-with-report-phase)
  (:export #:system-around
           #:system-setup
           #:system-teardown
           #:suite-hook-system
           #:call-with-system-hooks
           #:map-system-groups))
(in-package #:rove/core/suite/system)

(defstruct system-hooks
  around setup teardown)

(defvar *system-hooks* (make-hash-table :test 'equal))

(defun register-system-hook (name kind function source)
  (let ((name (asdf:coerce-name name)))
    (when source
      (let ((system (asdf:find-system name nil))
            (path (probe-file source)))
        (unless (and system path
                     (find path (system-hook-components system) :test #'equal
                           :key (lambda (component)
                                  (probe-file (asdf:component-pathname component)))))
          (error "Cannot define ~A for system ~S from ~A." kind name source))))
    (let ((hooks (or (gethash name *system-hooks*)
                     (setf (gethash name *system-hooks*) (make-system-hooks)))))
      (ecase kind
        (:system-around (setf (system-hooks-around hooks) function))
        (:system-setup (setf (system-hooks-setup hooks) function))
        (:system-teardown (setf (system-hooks-teardown hooks) function)))))
  (values))

(defun expand-system-hook (system kind arguments body)
  `(register-system-hook ',system ,kind (lambda ,arguments ,@body)
                         (when *load-pathname*
                           (or ,*compile-file-truename* (resolve-file *load-pathname*)))))

(defmacro system-around (system (run) &body body)
  (expand-system-hook system :system-around (list run) body))

(defmacro system-setup (system &body body)
  (expand-system-hook system :system-setup nil body))

(defmacro system-teardown (system &body body)
  (expand-system-hook system :system-teardown nil body))

(defun suite-hook-system (suite &optional target)
  (when (and suite (plusp (hash-table-count *system-hooks*)))
    (let ((target-name (when target (asdf:component-name target)))
          (package (suite-package suite)))
      (loop with best = nil
            for name being the hash-keys of *system-hooks*
            for system = (asdf:registered-system name)
            when (and system
                      (or (null best)
                          (< (length best) (length name)))
                      (or (equal name target-name)
                          (and (or (null target-name)
                                   (uiop:string-prefix-p (concatenate 'string name "/") target-name)
                                   (and (typep target 'asdf:package-inferred-system)
                                        (uiop:string-prefix-p (concatenate 'string target-name "/") name)))
                               (some (lambda (component)
                                       (member package (source-file-packages component)))
                                     (system-hook-components system)))))
              do (setf best name)
            finally (return best)))))

(defun call-with-system-hooks (name function)
  (let ((hooks (gethash name *system-hooks*)))
    (if hooks
        (let ((*system-hook-context* (cons (stats-context *stats*) name)))
          (call-with-around-hook
           :system name :system-around (system-hooks-around hooks)
           (lambda ()
             (call-with-teardown
              (lambda ()
                (when (system-hooks-setup hooks)
                  (call-with-report-phase *stats* :setup name nil (system-hooks-setup hooks)))
                (let ((*system-hook-context* nil))
                  (funcall function)))
              (lambda ()
                (when (system-hooks-teardown hooks)
                  (call-with-report-phase *stats* :teardown name nil (system-hooks-teardown hooks))))))))
        (funcall function))))

(defun map-system-groups (function items system-key &optional selected-p)
  (let ((by-system (make-hash-table :test 'equal))
        (groups nil)
        (unhooked nil))
    (flet ((new-group (name)
             (let ((group (list name)))
               (push group groups)
               group)))
      (loop for item in items
            for position from 0
            for name = (funcall system-key item)
            for group = (if name
                            (or (gethash name by-system)
                                (setf (gethash name by-system) (new-group name)))
                            (or unhooked (new-group nil)))
            do (setf unhooked (unless name group))
               (push (cons position item) (cdr group))))
    (let ((schedule
            (loop for (name . reversed) in groups
                  for entries = (nreverse reversed)
                  for first-selected = (when (and name selected-p)
                                         (find-if selected-p entries :key #'cdr))
                  collect (list* (car (or first-selected (first entries))) name entries))))
      (loop for (nil name . entries) in (sort schedule #'< :key #'car)
            do (funcall function name (mapcar #'cdr entries))))))

(defmethod run-suite-tests :around ((suite rove/core/suite/package::suite) &key (system-hooks t))
  (let ((name (when (and system-hooks
                         (not rove/core/suite/package::*collect-test-suites*))
                (suite-hook-system suite))))
    (if name
        (let ((*package* (suite-package suite)))
          (let ((tests (selected-suite-tests suite)))
            (run-selected-suite-tests
             suite tests
             (when tests (lambda (run) (call-with-system-hooks name run))))))
        (call-next-method))))
