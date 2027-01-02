(in-package #:cl-user)
(defpackage #:rove/core/test
  (:use #:cl
        #:rove/core/stats
        #:rove/core/suite/package)
  (:import-from #:rove/core/assertion
                #:*debug-on-error*
                #:*quit-on-failure*
                #:quit-early)
  (:import-from #:rove/core/result
                #:test-definition
                #:definition-name
                #:definition-timeout
                #:find-test-definition)
  #+sbcl
  (:import-from #:rove/core/backtrace #:capture-stack)
  #-sbcl
  (:import-from #:dissect
                #:stack)
  (:import-from #:rove/core/marks
                #:normalize-marks)
  #-sbcl
  (:import-from #:bordeaux-threads)
  (:export #:deftest
           #:testing
           #:failing
           #:setup
           #:teardown
           #:suite-around
           #:each-around
           #:each-setup
           #:each-teardown
           #:defhook
           #:*default-test-compilation-time*
           #:*default-test-timeout*))
(in-package #:rove/core/test)

(defvar *default-test-compilation-time* :definition-time)

(deftype timeout-seconds () '(or null (real (0))))
(declaim (type timeout-seconds *default-test-timeout*))
(defvar *default-test-timeout* nil
  "Default per-test timeout in seconds. NIL means no timeout.")

(defun make-test-definition (name marks timeout)
  (check-type timeout timeout-seconds)
  (make-instance 'test-definition
                 :name name
                 :marks marks
                 :timeout timeout))

(defun test-timeout (name)
  (let ((definition (find-test-definition name)))
    (or (if definition
            (definition-timeout definition)
            (get name 'rove-timeout))
        *default-test-timeout*)))

(defun call-with-test-timeout (seconds thunk)
  (if seconds
      (handler-case
          (#+sbcl sb-ext:with-timeout #-sbcl bt2:with-timeout
              #+sbcl seconds #-sbcl (seconds)
            (funcall thunk))
        (#+sbcl sb-ext:timeout #-sbcl bt2:timeout ()
          (record *stats*
                  (make-instance 'test-error-assertion
                                 :form `(timeout ,seconds)
                                 :labels (and *stats*
                                              (stats-context-labels *stats*))
                                 :desc (format nil "Test exceeded timeout of ~A second~:P"
                                               seconds)))
          nil))
      (funcall thunk)))

(defvar *running-deftest* nil)

#+sbcl
(defun deftest-thread-function (function)
  (if (rove/core/stats::deftest-context-p *stats*)
      (rove/core/stats::thread-context-function
       (lambda (&rest args)
         (let ((*running-deftest* t))
           (apply function args))))
      function))

#+sbcl
(defun inherit-deftest-thread (make-thread function &rest arguments)
  (apply make-thread (deftest-thread-function function) arguments))

#+sbcl
(defun inherit-deftest-start (start-thread thread function arguments)
  (funcall start-thread thread (deftest-thread-function function) arguments))

#+sbcl
(defun thread-start-symbol ()
  (let ((start (find-symbol "START-THREAD" :sb-thread))
        (arglist (find-symbol "%SIMPLE-FUN-ARGLIST" :sb-kernel)))
    (cond ((and start (fboundp start) (sb-int:encapsulated-p start 'rove-thread-context))
           start)
          ((and start (fboundp start) arglist (fboundp arglist)
                (typep (symbol-function start) (find-symbol "SIMPLE-FUN" :sb-kernel)))
           (let ((arguments (funcall arglist (symbol-function start))))
             (when (and (listp arguments) (every #'symbolp arguments)
                        (equal (mapcar #'symbol-name arguments)
                               '("THREAD" "FUNCTION" "ARGUMENTS")))
               start))))))

#+sbcl
(eval-when (:load-toplevel :execute)
  (let* ((start (thread-start-symbol))
         (target (or start 'sb-thread:make-thread)))
    (unless (sb-int:encapsulated-p target 'rove-thread-context)
      (sb-int:encapsulate target 'rove-thread-context
                          (if start #'inherit-deftest-start #'inherit-deftest-thread)))))

(defun call-with-testing-with-options (desc name function &optional timeout definition)
  (when (and definition (deftest-withheld-p))
    (return-from call-with-testing-with-options nil))
  (test-begin *stats* desc)
  (unwind-protect
       (with-context (context :name (or name desc) :description desc
                              :definition definition :kind (when definition :deftest))
         (let ((*running-deftest* (or *running-deftest* (not (null definition))))
               (*bail-state* (unless definition *bail-state*)))
           (if *debug-on-error*
               (call-with-test-timeout timeout function)
               (block nil
                 (handler-bind ((error
                                  (lambda (e)
                                    (record *stats*
                                            (make-instance 'test-error-assertion
                                                           :form t
                                                           :reason e
                                                           :stacks #+sbcl (capture-stack)
                                                                   #-sbcl (dissect:stack)
                                                           :labels (and *stats*
                                                                        (stats-context-labels *stats*))
                                                           :desc "Raise an error while testing."))
                                    (return nil))))
                   (call-with-test-timeout timeout function))))))
    (test-finish *stats* desc)

    (when (and *quit-on-failure*
               (not (in-expected-failure-p *stats*))
               (not (passedp (stats-context *stats*))))
      (error 'quit-early))))

(defmacro deftest (name-and-options &body body)
  (destructuring-bind (name &key (compile-at *default-test-compilation-time*)
                                 marks
                                 timeout)
      (if (consp name-and-options)
          name-and-options
          (list name-and-options))
    (check-type compile-at (member :run-time :definition-time))
    (when (and (consp marks) (eq (first marks) 'quote))
      (error "DEFTEST :marks must not be quoted."))
    (let ((description (let ((*print-case* :downcase))
                         (princ-to-string name)))
          (definition (gensym "DEFINITION")))
      `(let ((,definition (make-test-definition ',name ',(normalize-marks marks) ,timeout)))
         (set-test ',name
                   (lambda ()
                     (call-with-testing-with-options
                      ,description (definition-name ,definition)
                      ,(if (eq compile-at :run-time)
                           `(compile nil '(lambda () ,@body))
                           `(lambda () ,@body))
                      (test-timeout ',name)
                      ,definition))
                   ,definition)))))

(defmacro testing (desc &body body)
  `(call-with-testing-with-options ,desc nil (lambda () ,@body)))

(defmacro failing (desc &body body)
  "Execute BODY expecting all assertions to fail. If any assertion passes,
   the failing block itself is marked as failed."
  (let ((context (gensym "CONTEXT"))
        (completed (gensym "COMPLETED")))
    `(progn
       (test-begin *stats* ,desc)
       (unwind-protect
            (with-context (,context :name ,desc :description ,desc
                                    :kind :failing :expect-failure t)
              (let ((,completed nil))
                (unwind-protect
                     (progn ,@body (setf ,completed t) nil)
                  (unless ,completed
                    (rove/core/stats::record-incomplete-failing ,context)))))
         (test-finish *stats* ,desc)))))

(defmacro setup (&body body)
  `(progn
     (setf (suite-setup (package-suite *package*))
           (lambda () ,@body))
     (values)))

(defmacro teardown (&body body)
  `(progn
     (setf (suite-teardown (package-suite *package*))
           (lambda () ,@body))
     (values)))

(defmacro suite-around ((run) &body body)
  `(progn
     (setf (suite-around-function (package-suite *package*))
           (lambda (,run) ,@body))
     (values)))

(defmacro each-around ((run) &body body)
  `(progn
     (setf (suite-each-around-function (package-suite *package*))
           (lambda (,run) ,@body))
     (values)))

(defmacro each-setup (&body body)
  `(progn
     (setf (suite-each-setup (package-suite *package*))
           (lambda () ,@body))
     (values)))

(defmacro each-teardown (&body body)
  `(progn
     (setf (suite-each-teardown (package-suite *package*))
           (lambda () ,@body))
     (values)))

(defmacro defhook (name &optional mode &body body)
  (let ((main (gensym "MAIN"))
        (existing-hook (gensym "EXISTING-HOOK"))
        (no-name-hook (member name '(:before :after) :test 'eq)))
    (destructuring-bind (name mode &rest body)
        (if no-name-hook
            (list* nil name mode body)
            (list* name mode body))
      `(flet ((,main ()
                ,@body))
         (let ((,existing-hook (assoc ',name
                                      ,(ecase mode
                                         (:before `(suite-before-hooks (package-suite *package*)))
                                         (:after `(suite-after-hooks (package-suite *package*)))))))
           (if ,existing-hook
               (setf (cdr ,existing-hook) #',main)
               (push (cons ',name #',main)
                     ,(ecase mode
                        (:before `(suite-before-hooks (package-suite *package*)))
                        (:after `(suite-after-hooks (package-suite *package*)))))))
         (values)))))
