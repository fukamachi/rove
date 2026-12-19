(defpackage #:rove/tests/agent-default-reporter
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli-output
                #:cli-failure-lines
                #:cli-total
                #:read-cli-log
                #:write-fixture-definition
                #:write-fixture-source))
(in-package #:rove/tests/agent-default-reporter)

(defparameter *agent-variables* '("CLAUDECODE" "CODEX_THREAD_ID" "AGENT" "ROVE_AGENT"))

(defun call-with-agent-environment (settings function)
  #+sbcl (require "SB-POSIX")
  (let ((environment
          (loop for name in *agent-variables*
                collect (cons name (or (cdr (assoc name settings :test #'string=)) ""))))
        #+sbcl (unset (remove-if #'uiop:getenv *agent-variables*)))
    (unwind-protect (with-local-envs environment (funcall function))
      #+sbcl
      (dolist (name unset)
        (uiop:symbol-call :sb-posix :unsetenv name)))))

(defmacro with-agent-environment (settings &body body)
  `(call-with-agent-environment ,settings (lambda () ,@body)))

(defun call-with-reporter-fixture (function)
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-source source package
                           "(deftest passing-probe (ok t))
(deftest failing-probe (ok nil))")
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (asdf:load-system name)
     (funcall function name definition))))

(defun check-reporter-output (output style)
  (ecase style
    (:quiet
     (ok (= 1 (cli-failure-lines output)))
     (ok (cli-total output))
     (read-cli-log output))
    (:spec
     (ok (search "passing-probe" output :test #'char-equal))
     (ok (null (cli-total output))))
    (:dot
     (ok (find ".." (uiop:split-string output :separator '(#\Newline)) :test #'string=))
     (ok (null (cli-total output))))))

(defun check-run (name style &rest arguments)
  (let ((*report-stream* (make-string-output-stream))
        (*enable-colors* nil))
    (ok (null (apply #'rove:run name arguments)))
    (check-reporter-output (get-output-stream-string *report-stream*) style)))

#+(and sbcl unix)
(defun check-sbcl (style expected-status forms &rest arguments)
  (multiple-value-bind (output errors status)
      (uiop:run-program
       (append (list "env"
                     (format nil "CL_SOURCE_REGISTRY=~S"
                             `(:source-registry ,@(rove/tests/cli-entry::loaded-source-registry)
                               :ignore-inherited-configuration))
                     "sbcl" "--noinform" "--non-interactive" "--no-userinit"
                     "--eval" "(require :asdf)")
               (let* ((package (find-package :ql-setup))
                      (home (and package (find-symbol "*QUICKLISP-HOME*" package))))
                 (when (and home (boundp home))
                   (list "--load" (namestring (merge-pathnames "setup.lisp"
                                                              (symbol-value home))))))
               (list "--eval"
                     (format nil "(push ~S asdf:*central-registry*)"
                             (asdf:system-source-directory "rove")))
               (loop for form in forms append (list "--eval" form))
               (list "--end-toplevel-options") arguments)
       :output :string :error-output :string :ignore-error-status t)
    (ok (= expected-status status) errors)
    (check-reporter-output output style)))

(defun check-cli (definition style &rest arguments)
  (multiple-value-bind (status output errors)
      (apply #'capture-cli-output (append arguments (list (namestring definition))))
    (ok (= 1 status) errors)
    (check-reporter-output output style)))

#+(and sbcl unix)
(defun check-roswell (definition style &rest arguments)
  (apply #'check-sbcl style 1
         (list "(defpackage :ros (:use :cl) (:export :ensure-asdf :getenv))"
               "(setf (fdefinition 'ros:ensure-asdf) (lambda () (require :asdf))
                      (fdefinition 'ros:getenv) (constantly nil))"
               "(unless (find-package :ql)
                  (defpackage :ql (:use :cl) (:export :quickload))
                  (setf (fdefinition (find-symbol \"QUICKLOAD\" :ql))
                        (lambda (systems &key silent)
                          (declare (ignore silent))
                          (mapc #'asdf:load-system systems))))"
               "(setf (uiop:getenv \"COVERAGE\") \"\")"
               (format nil "(with-open-file (script ~S)
                              (read-line script)
                              (load script))"
                       (asdf:system-relative-pathname "rove" "roswell/rove.ros"))
               (format nil "(asdf:load-asd ~S)" definition)
               "(setf rove:*enable-colors* nil)"
               "(apply #'ros.script.roswell/rove.3697685121::main
                       (uiop:command-line-arguments))")
         (append arguments (list (namestring definition)))))

(deftest agent-default-reporter
  (call-with-reporter-fixture
   (lambda (name definition)
     (dolist (scenario '((:spec)
                     (:quiet ("CLAUDECODE" . "1"))
                     (:quiet ("CODEX_THREAD_ID" . "x"))
                     (:quiet ("AGENT" . "1"))
                     (:spec ("CLAUDECODE" . "invalid") ("AGENT" . "invalid"))
                     (:spec ("CLAUDECODE" . "1") ("CODEX_THREAD_ID" . "x")
                            ("AGENT" . "1") ("ROVE_AGENT" . "0"))))
       (destructuring-bind (style &rest settings) scenario
         (with-agent-environment settings
           (check-run name style)
           (check-cli definition style))))
     (with-agent-environment '(("CLAUDECODE" . "1"))
       (check-run name :spec :style :spec)
       (let ((*default-reporter* *default-reporter*))
         (setf *default-reporter* :spec)
         (load (asdf:system-relative-pathname "rove" "main.lisp"))
         (check-run name :spec))
       (let ((*default-reporter* :spec))
         (check-run name :spec))
       (check-run name :quiet)
       (check-cli definition :spec "-r" "spec")
       #+(and sbcl unix)
       (progn
         (check-roswell definition :spec "-r" "spec")
         (check-roswell definition :quiet)
         (check-sbcl :dot 1
                     (list "(defparameter cl-user::*rove-default-reporter* :dot)"
                           "(asdf:load-system :rove)"
                           (format nil "(asdf:load-asd ~S)" definition)
                           (format nil "(asdf:load-system ~S)" name)
                           (format nil "(let ((rove:*enable-colors* nil))
                                          (uiop:quit (if (rove:run ~S) 0 1)))" name)))))
     (with-agent-environment nil
       (check-cli definition :quiet "-r" "quiet"))
     (with-agent-environment '(("CLAUDECODE" . "1") ("CODEX_THREAD_ID" . "x")
                               ("AGENT" . "1") ("ROVE_AGENT" . "0"))
       (check-cli definition :quiet "-r" "quiet")))))
