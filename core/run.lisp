(defpackage #:rove/core/run
  (:use #:cl)
  (:import-from #:rove/core/assertion
                #:*quit-on-failure*)
  (:import-from #:rove/core/marks)
  (:import-from #:rove/core/result)
  (:import-from #:rove/core/stats)
  (:import-from #:rove/core/suite)
  (:import-from #:rove/core/suite/file)
  (:import-from #:rove/core/snapshot)
  (:import-from #:rove/core/suite/package)
  (:import-from #:rove/reporter)
  (:import-from #:rove/reporter/quiet))
(in-package #:rove/core/run)

(defparameter *rerun-all-line* (format nil "~Cfailure outside a deftest or incomplete run" #\Tab))

(defun read-rerun-file (path)
  (when path
    (unless (uiop:file-exists-p path)
      (error "Rerun file ~S does not exist." (namestring (pathname path))))
    (let ((names (make-hash-table :test 'equal)))
      (dolist (line (uiop:read-file-lines path :external-format :utf-8) names)
        (when (string= line *rerun-all-line*)
          (return-from read-rerun-file nil))
        (setf (gethash line names) nil)))))

(defun unknown-rerun-name (names)
  (when names
    (loop for name being the hash-key of names using (hash-value seen)
          unless seen return name)))

(defun test-label (name &optional suite)
  (cons (if suite
            (rove/core/suite/package:suite-name suite)
            (string-downcase (package-name (or (symbol-package name) *package*))))
        (string-downcase (symbol-name name))))

(defun qualified-label (label)
  (rove/reporter/quiet::escape-field (format nil "~A::~A" (car label) (cdr label))))

(defun rerun-selected-p (name suite names)
  (or (null names)
      (let ((matched-p nil))
        (dolist (label (list (rove/reporter/quiet::qualified-name name)
                             (when suite (qualified-label (test-label name suite))))
                       matched-p)
          (when (and label (nth-value 1 (gethash label names)))
            (setf (gethash label names) t
                  matched-p t))))))

(defun write-failed-file (path status condition results incomplete-p)
  (when path
    (let ((names (make-hash-table :test 'equal))
          (rerun-all-p (or condition (= status 2) incomplete-p
                           (and (= status 1) *quit-on-failure*))))
      (labels ((collect-failure (result)
                 (when (typep result 'rove/core/result:failed)
                   (let ((definition (and (typep result 'rove/core/result:test)
                                          (rove/core/result:test-definition result))))
                     (cond (definition
                            (setf (gethash (rove/reporter/quiet::qualified-name
                                            (rove/core/result:definition-name definition))
                                           names)
                                  t))
                           ((and (typep result 'rove/core/result:test)
                                 (rove/core/result:failed-tests result))
                            (mapc #'collect-failure (rove/core/result:failed-tests result)))
                           (t (setf rerun-all-p t)))))))
        (mapc #'collect-failure results))
      (with-open-file (stream path :direction :output :if-exists :supersede
                                   :external-format :utf-8)
        (when (or rerun-all-p (and (= status 1) (zerop (hash-table-count names))))
          (write-line *rerun-all-line* stream))
        (dolist (name (sort (loop for name being the hash-key of names collect name) #'string<))
          (write-line name stream))))))

(defun ordered-durations (durations limit label-key)
  (let* ((entries (loop for entry being the hash-value of durations collect entry))
         (entries (sort entries #'string< :key (lambda (entry) (funcall label-key (cdr entry))))))
    (loop for (milliseconds . label) in (stable-sort entries #'< :key (lambda (entry) (- (car entry))))
          repeat limit collect (cons label (/ milliseconds 1000)))))

(defun call-with-run-options (function &key names list-tests durations marks shard shards
                                            (label (lambda (name &optional suite) (declare (ignore suite)) name))
                                            (label-key #'rove/reporter/quiet::qualified-name))
  (let* ((empty-rerun-p (and names (zerop (hash-table-count names))))
         (listed (when list-tests (make-hash-table :test 'equal)))
         (timings (when (and (not list-tests) durations (plusp durations))
                    (make-hash-table :test 'eq)))
         (mark-match-found-p nil)
         (filtered-p nil)
         (outer-filter rove/core/suite/package::*test-filter*)
         (outer-hook rove/core/stats::*deftest-finished-hook*)
         (rove/core/suite/package::*test-filter*
           (cond ((or names listed marks shards)
                  (lambda (name &optional suite)
                    (let ((matches-marks-p
                            (or (null marks)
                                (rove/core/marks:eval-mark-expr marks (rove/core/marks:test-marks name)))))
                      (when matches-marks-p
                        (setf mark-match-found-p t))
                      (cond ((not (and (rerun-selected-p name suite names)
                                       matches-marks-p
                                       (or (null shards)
                                           (rove/core/suite/package::test-in-shard-p name shard shards))))
                             (setf filtered-p t) nil)
                            ((and outer-filter (not (funcall outer-filter name suite))) nil)
                            (listed (setf (gethash (funcall label name suite) listed) t) nil)
                            (t t)))))
                 (t outer-filter)))
         (rove/core/stats::*deftest-finished-hook*
           (cond (timings
                  (lambda (test)
                    (when outer-hook (funcall outer-hook test))
                    (let* ((name (rove/core/result:definition-name (rove/core/result:test-definition test)))
                           (duration (rove/core/result:test-duration test))
                           (previous (gethash name timings)))
                      (when (or (null previous) (< (car previous) duration))
                        (setf (gethash name timings) (cons duration (funcall label name)))))))
                 (t outer-hook))))
    (multiple-value-bind (first second info) (funcall function (or list-tests empty-rerun-p))
      (let ((unknown (unknown-rerun-name names)))
        (values first second
                (append (when unknown (list :unknown-rerun-name unknown))
                        (when (and marks (not mark-match-found-p)) (list :no-mark-match-p t))
                        (when filtered-p (list :filtered-p t))
                        (when (or list-tests empty-rerun-p) (list :allow-empty-p t))
                        (when listed
                          (list :tests (sort (loop for label being the hash-key of listed collect label)
                                             #'string< :key label-key)))
                        (when durations
                          (list :durations (when timings (ordered-durations timings durations label-key))))
                        info))))))

(defun no-run-results-p (results failed-p allow-empty-p)
  (and (null results) (not failed-p) (not allow-empty-p)))

(defun call-with-failed-file (path rerun list-tests function)
  (let ((names (read-rerun-file rerun))
        (completed nil)
        (reporter nil))
    (write-failed-file path 2 nil nil nil)
    (unwind-protect
         (multiple-value-bind (passed results info)
             (funcall function (lambda (run-reporter) (setf reporter run-reporter)) names)
           (setf completed t)
           (when path
             (let* ((summary (rove/reporter::summary-results reporter))
                    (bailed-p (getf info :stopped-after))
                    (failed-p (or (not passed) bailed-p))
                    (status (cond ((or (getf info :unknown-rerun-name)
                                       (no-run-results-p summary failed-p (getf info :allow-empty-p)))
                                   2)
                                  (failed-p 1)
                                  (t 0))))
               (write-failed-file path status nil summary
                                  (or list-tests bailed-p (getf info :empty-system-p)))))
           (values passed results info))
      (when (and path (not completed))
        (write-failed-file path 2 nil (when reporter (rove/reporter::summary-results reporter)) nil)))))

(defun compile-wild-card (pattern &key whole-string)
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
                           (and (not whole-string)
                                (eql character #\Newline)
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
                       (or whole-string
                           (char/= (char value star-end) #\Newline)))
                  (setf pattern-index after-star
                        value-index (incf star-end)))
                 (t (return nil)))))))

(defun test-system (name)
  (rove/core/stats:call-with-report-phase rove/core/stats:*stats* :test-op name nil
                                          (lambda () (asdf:test-system name))))

(defun run-named-system (system run-system &optional (test-op #'test-system))
  (let ((empty nil))
    (handler-bind ((rove/core/suite::no-tests-found
                     (lambda (condition)
                       (when (string= (asdf:component-name system)
                                      (rove/core/suite::no-tests-found-system-name condition))
                         (setf empty t)))))
      (funcall run-system system))
    (when empty
      (funcall test-op (asdf:component-name system)))))

(define-condition no-target-tests (error)
  ((target :initarg :target :reader missing-test-target)
   (cause :initarg :cause :initform nil :reader missing-test-target-cause)
   (definition :initarg :definition :initform nil :reader missing-test-target-definition)
   (package-name :initarg :package-name :initform nil :reader missing-test-target-package-name))
  (:report (lambda (condition stream)
             (let ((target (missing-test-target condition))
                   (cause (missing-test-target-cause condition))
                   (definition (missing-test-target-definition condition))
                   (package-name (missing-test-target-package-name condition)))
               (cond (cause
                      (format stream "Cannot resolve test target ~S: ~A" target cause))
                     (definition
                      (format stream "No tests found for ~S. Tried system ~S and package ~S after loading ~S."
                              target package-name package-name (namestring definition)))
                     (t
                      (format stream "No tests found for ~S." target)))))))

(defun load-system-definition (path)
  (let ((path (or (uiop:file-exists-p (merge-pathnames path (uiop:getcwd)))
                  (error "System definition ~S does not exist." path))))
    (let ((name (pathname-name path)))
      (rove/core/stats:call-with-report-phase rove/core/stats:*stats* :load name path
                                              (lambda () (asdf:load-asd path)))
      (values name path))))

(defun single-system-definition ()
  (let ((definitions (directory (merge-pathnames "*.asd" (uiop:getcwd)))))
    (when (and definitions (null (cdr definitions)))
      (first definitions))))

(defun fallback-test-system (system-option)
  (cond ((and system-option (uiop:string-suffix-p system-option ".asd"))
         (multiple-value-bind (name definition) (load-system-definition system-option)
           (values (rove/core/suite::find-test-system name) definition)))
        (system-option
         (rove/core/suite::find-test-system system-option))
        (t
         (let ((definition (single-system-definition)))
           (when definition
             (multiple-value-bind (name path) (load-system-definition definition)
               (values (rove/core/suite::find-test-system (concatenate 'string name "/tests") nil)
                       path)))))))

(defun test-package-system (package-name wildcard-start)
  (loop for end = (position #\/ package-name :end wildcard-start :from-end t)
          then (position #\/ package-name :end end :from-end t)
        while end
        thereis (rove/core/suite::find-test-system (subseq package-name 0 end) nil)))

(defun run-matching-tests (target package-name test-name run-system run-suite &optional definition)
  (let* ((package-pattern (string-downcase package-name))
         (package-matches-p (if test-name
                               (compile-wild-card package-pattern :whole-string t)
                               (lambda (name) (string= name package-pattern))))
         (test-matches-p (and test-name (compile-wild-card test-name :whole-string t)))
         (matched-p nil)
         (rove/core/suite/package::*target-test-filter*
           (lambda (name suite)
             (when (and (funcall package-matches-p (rove/core/suite/package:suite-name suite))
                        (or (null test-matches-p)
                            (funcall test-matches-p (string-downcase (symbol-name name)))))
               (setf matched-p t)))))
    (funcall run-system)
    (when (and (not matched-p)
               (not (and test-name (find #\* package-name))))
      (let* ((package (or (find-package package-name)
                          (find-package (string-upcase package-name))))
             (suite (and package (rove/core/suite/package:find-suite package))))
        (when suite
          (funcall run-suite suite))))
    (unless matched-p
      (error 'no-target-tests :target target :package-name package-name :definition definition))))

(defun run-by-name (target system-option run-system run-suite &optional (test-op #'test-system))
  (let* ((separator (search "::" target))
         (package-name (subseq target 0 separator))
         (test-name (when separator (string-downcase (subseq target (+ separator 2)))))
         (wildcard-start (and separator (position #\* package-name)))
         (exact-system (unless wildcard-start
                         (rove/core/suite::find-test-system package-name nil)))
         (direct-system (or exact-system (test-package-system package-name wildcard-start))))
    (multiple-value-bind (system definition)
        (if direct-system
            direct-system
            (fallback-test-system system-option))
      (let ((named-system (and (null separator)
                               (or exact-system
                                   (and definition
                                        (rove/core/suite::find-test-system package-name nil))))))
        (cond (named-system
               (run-named-system named-system run-system test-op))
              (system
               (run-matching-tests
                target package-name test-name
                (lambda ()
                  (if direct-system
                      (funcall run-system system)
                      (run-named-system system run-system
                                        (lambda (name)
                                          (rove/core/suite/file::call-with-fresh-asdf-cache
                                           (lambda () (funcall test-op name)))))))
                run-suite definition))
              (t
               (error 'no-target-tests :target target :package-name package-name
                                       :definition definition)))))))

(defun ordered-target-suites (groups)
  (let ((seen (make-hash-table :test 'eq))
        (systems (sort (loop for system being the hash-key of groups when system collect system)
                       #'string< :key #'asdf:component-name)))
    (loop for system in (append systems (list nil))
          for selected = (gethash system groups)
          for suites = (if system
                           (rove/core/suite::test-system-suites system)
                           (sort selected #'string< :key #'rove/core/suite/package:suite-name))
          for ordered = (loop for suite in suites
                              when (and (member suite selected) (not (gethash suite seen)))
                                collect suite and do (setf (gethash suite seen) t))
          when ordered collect (cons system ordered))))

(defun call-with-local-envs (env function)
  (let ((before-env nil))
    (unwind-protect
         (progn
           (dolist (entry env)
             (destructuring-bind (key . value) entry
               (let ((before (uiop:getenv key)))
                 (setf (uiop:getenv key) value)
                 (push (cons key before) before-env))))
           (funcall function))
      (dolist (entry before-env)
        (destructuring-bind (key . value) entry
          #+(and sbcl unix)
          (if value
              (setf (uiop:getenv key) value)
              (uiop:symbol-call :sb-posix :unsetenv key))
          #-(and sbcl unix)
          (setf (uiop:getenv key) (or value "")))))))

(defstruct target-selection
  env
  (groups (make-hash-table :test 'eq))
  (tests (make-hash-table :test 'eq)))

(defun ordered-target-selections (selections)
  (stable-sort
   (loop for selection in selections
         append (loop for (system . suites) in (ordered-target-suites (target-selection-groups selection))
                      collect (list selection system suites)))
   (lambda (first second)
     (and first (or (null second)
                    (string< (asdf:component-name first) (asdf:component-name second)))))
   :key #'second))

(defun run-target-selections (ordered)
  (loop with remaining = (rove/core/suite:shuffle-for-run ordered)
        while remaining
        for selection = (caar remaining)
        for targets = (loop while (and remaining (eq selection (caar remaining)))
                            collect (destructuring-bind (selection system suites) (pop remaining)
                                      (declare (ignore selection))
                                      (rove/core/suite::loaded-system-target system suites)))
        do (let ((rove/core/suite/package::*target-test-filter*
                   (lambda (name suite) (member name (gethash suite (target-selection-tests selection))))))
             (call-with-local-envs
              (target-selection-env selection)
              (lambda () (rove/core/suite::run-system-targets targets))))))

(defun resolve-targets (targets system-option default-env)
  (let ((loaded (make-hash-table :test 'eq))
        (delegated (make-hash-table :test 'equal))
        (selections nil)
        (seen-tests (make-hash-table :test 'eq))
        (matched-p nil)
        (compile-outputs (when rove/core/snapshot:*update-snapshots*
                           (make-hash-table :test 'equal))))
    (labels ((selection-for-env (env)
               (or (find env selections :key #'target-selection-env :test #'equal)
                   (let ((selection (make-target-selection :env env)))
                     (push selection selections)
                     selection)))
             (collect-suite (system suite marks env)
               (dolist (name (rove/core/suite/package:suite-tests suite))
                 (when (and (or (null rove/core/suite/package::*target-test-filter*)
                                (funcall rove/core/suite/package::*target-test-filter* name suite))
                            (or (null marks)
                                (rove/core/marks:eval-mark-expr marks (rove/core/marks:test-marks name))))
                   (setf matched-p t)
                   (unless (gethash name seen-tests)
                     (setf (gethash name seen-tests) t)
                     (let ((selection (selection-for-env env)))
                       (pushnew suite (gethash system (target-selection-groups selection)))
                       (push name (gethash suite (target-selection-tests selection))))))))
             (collect-suites (system suite &optional marks (env default-env))
               (cond (system
                      (unless (gethash system loaded)
                        (call-with-local-envs env (lambda () (rove/core/suite::load-system-tests system)))
                        (setf (gethash system loaded) t))
                      (let ((suites (rove/core/suite::test-system-suites
                                     system (not (null rove/core/suite/package::*target-test-filter*)))))
                        (dolist (suite suites)
                          (when suite (collect-suite system suite marks env)))
                        (unless (some (lambda (suite)
                                        (and suite (rove/core/suite/package:suite-tests suite)))
                                      suites)
                          (warn 'rove/core/suite::no-tests-found
                                :system-name (asdf:component-name system)))))
                     (t (collect-suite nil suite marks env))))
             (collect-test-op (name)
               (multiple-value-bind (visits cached-p) (gethash name delegated)
                 (cond (cached-p
                        (dolist (visit visits)
                          (apply #'collect-suites visit)))
                       (t
                        (let ((rove/core/suite/package::*collect-test-suites*
                                (lambda (system suite &optional marks (env default-env))
                                  (push (list system suite marks env) visits)
                                  (collect-suites system suite marks env))))
                          (call-with-local-envs default-env (lambda () (test-system name))))
                        (setf (gethash name delegated) (nreverse visits)))))))
      (let ((rove/core/suite/package::*collect-test-suites* #'collect-suites)
            (rove/core/suite/file::*snapshot-compile-outputs* compile-outputs))
        (dolist (target targets)
          (setf matched-p nil)
          (handler-case
              (run-by-name target system-option #'rove/core/suite:run-system
                           #'rove/core/suite:run-suite-tests #'collect-test-op)
            (no-target-tests (condition) (error condition))
            (error (condition) (error 'no-target-tests :target target :cause condition)))
          (unless matched-p
            (error 'no-target-tests :target target)))))
    (let ((ordered (ordered-target-selections (nreverse selections))))
      (lambda ()
        (let ((rove/core/suite/file::*snapshot-compile-outputs* compile-outputs))
          (rove/core/suite::call-with-suite
           (lambda ()
             (run-target-selections ordered))))))))
