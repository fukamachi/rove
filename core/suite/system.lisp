(defpackage #:rove/core/suite/system
  (:use #:cl)
  (:import-from #:rove/core/suite/file
                #:resolve-file
                #:system-hook-components
                #:component-source-files
                #:aggregate-system-p
                #:package-inferred-system-component-names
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
           #:hooks-reachable-p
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

(defun subsystem-name-p (parent name)
  (uiop:string-prefix-p (concatenate 'string parent "/") name))

(defun components-include-package-p (components package)
  (some (lambda (component)
          (member package (source-file-packages component)))
        components))

(defun suite-hook-rank (name system package target listed)
  "How closely the hooks of the system NAME apply to the tests of PACKAGE when
TARGET runs them: NIL when they do not. LISTED names the systems an aggregate
TARGET lists."
  (let ((target-name (when target (asdf:component-name target))))
    (flet ((file-system-p (other)
             (components-include-package-p
              (component-source-files (asdf:find-system other)) package)))
      (cond ((equal name target-name) 2)
            ((not (components-include-package-p (system-hook-components system) package))
             nil)
            ((null target)
             ;; Without a target, listing a file in an aggregate does not count.
             (and (components-include-package-p
                   (remove-if-not (lambda (component)
                                    (let ((owner (asdf:component-name
                                                  (asdf:component-system component))))
                                      (or (equal name owner)
                                          (subsystem-name-p name owner))))
                                  (system-hook-components system))
                   package)
                  0))
            ((and (typep target 'asdf:package-inferred-system)
                  (subsystem-name-p target-name name))
             3)
            ((member name listed :test #'equal)
             (if (component-source-files system) 3 1))
            ((or (subsystem-name-p name target-name)
                 ;; NAME owns, by its name, a listed file with these tests.
                 (some (lambda (other)
                         (and (subsystem-name-p name other)
                              (file-system-p other)))
                       listed))
             0)))))

(defun suite-hook-system (suite &optional target)
  (when (and suite (plusp (hash-table-count *system-hooks*)))
    (let ((package (suite-package suite))
          (listed (when (and target (aggregate-system-p target))
                    (package-inferred-system-component-names target))))
      (loop with best = nil
            with best-rank = -1
            for name being the hash-keys of *system-hooks*
            for system = (asdf:registered-system name)
            for rank = (when system
                         (suite-hook-rank name system package target listed))
            when (and rank
                      (or (< best-rank rank)
                          (and (= best-rank rank)
                               (< (length best) (length name)))))
              do (setf best name
                       best-rank rank)
            finally (return best)))))

(defun hooks-reachable-p (name target-designator)
  "True when the files an aggregate target lists can use the hooks of NAME."
  (let ((target (handler-case (asdf:find-system target-designator nil)
                  ;; Failed ASDF lookups cannot establish hook reachability.
                  (error () nil))))
    (and target
         (aggregate-system-p target)
         (some (lambda (listed)
                 (or (equal name listed)
                     (subsystem-name-p name listed)))
               (handler-case (package-inferred-system-component-names target)
                 ;; Incomplete dependency discovery cannot establish hook reachability.
                 (error () nil))))))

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
