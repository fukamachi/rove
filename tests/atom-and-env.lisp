(defpackage #:rove/tests/atom-and-env
  (:use #:cl #:rove)
  (:import-from #:rove/core/stats #:*stats* #:stats #:stats-results)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:write-fixture-definition
                #:write-fixture-source)
  (:import-from #:rove/tests/cli-target #:invoke-cli))
(in-package #:rove/tests/atom-and-env)

(defmacro truth () t)
(defmacro number-atom () 42)
(defmacro falsehood () nil)

(defun assertion-for (operator form)
  (handler-case
      (let ((*stats* (make-instance 'stats)))
        (funcall (compile nil `(lambda () ,(macroexpand (list operator form)))))
        (first (stats-results *stats*)))
    (type-error () nil)))

(deftest atom-expansions
  (dolist (case '(((truth) t) ((number-atom) 42) ((falsehood) nil)
                  (((lambda () t)) ((lambda () t))) ((= 1 1) (= 1 1))))
    (destructuring-bind (form expanded) case
      (dolist (operator '(ok ng))
        (let ((assertion (assertion-for operator form)))
          (ok (typep assertion
                     (if (eq (not (null expanded)) (eq operator 'ok))
                         'passed-assertion
                         'failed-assertion)))
          (when assertion
            (ok (null (assertion-reason assertion)))
            (ok (equal (assertion-steps assertion)
                       (if (equal form expanded)
                           (list form)
                           (list form expanded))))))))))

#+(and sbcl unix)
(defvar *env-error* nil)

#+(and sbcl unix)
(defun invoke-env-cli (definition)
  (rove/core/suite/file::call-with-fresh-asdf-cache
   (lambda () (invoke-cli (namestring definition)))))

#+(and sbcl unix)
(deftest restore-environment
  (call-with-cli-fixture
   (lambda (name package source definition)
     (let* ((key (string-upcase name))
            (env (list (cons key "first") (cons key "last"))))
       (write-fixture-source
        source package
        (format nil "(deftest probe (ok (equal (uiop:getenv ~S) ~S)))
                     (teardown (when rove/tests/atom-and-env::*env-error*
                                 (error ~S)))"
                key "last" "Environment test error."))
       (write-fixture-definition definition name
                                 `(rove:run ,name :env ',env))
       (asdf:load-asd definition)
       (unwind-protect
            (dolist (before '(nil "" "original"))
              (if before
                  (setf (uiop:getenv key) before)
                  (uiop:symbol-call :sb-posix :unsetenv key))
              (ok (equal "last" (with-local-envs env (uiop:getenv key))))
              (ok (equal before (uiop:getenv key)))
              (ok (signals (with-local-envs env (error "Environment test error.")) 'simple-error))
              (ok (equal before (uiop:getenv key)))
              (ok (run name :style :none :env env))
              (ok (equal before (uiop:getenv key)))
              (let ((*env-error* t))
                (ok (signals (run name :style :none :env env) 'simple-error)))
              (ok (equal before (uiop:getenv key)))
              (ok (zerop (invoke-env-cli definition)))
              (ok (equal before (uiop:getenv key)))
              (let ((*env-error* t))
                (ok (= 2 (invoke-env-cli definition))))
              (ok (equal before (uiop:getenv key))))
         (uiop:symbol-call :sb-posix :unsetenv key))))))

#+(and sbcl unix)
(eval-when (:load-toplevel :execute)
  (require :sb-posix))
