(defpackage #:rove/tests/suite-around
  (:use #:cl #:rove)
  (:export #:event #:invoke-around #:fixture-error #:*suite-binding* #:*each-binding*
           #:*suite-mode* #:*each-mode* #:*fail-setup* #:*fail-plain* #:*nested*)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:write-fixture-definition
                #:capture-cli
                #:read-cli-log))
(in-package #:rove/tests/suite-around)

(defvar *events* nil)
(defvar *suite-binding* nil)
(defvar *each-binding* nil)
(defvar *suite-mode* nil)
(defvar *each-mode* nil)
(defvar *fail-setup* nil)
(defvar *fail-plain* nil)
(defvar *nested* nil)

(define-condition fixture-error (error) ())

(defun event (name)
  (push (list name *suite-binding* *each-binding*) *events*))

(defun invoke-around (mode run)
  (ecase mode
    ((nil) (funcall run))
    (:skip nil)
    (:twice (funcall run) (handler-case (funcall run) (error () nil)))
    (:swallow (handler-case (funcall run) (fixture-error () nil)))
    (:error (error 'fixture-error))
    (:error-after-plain
     (when (assoc :plain *events*)
       (error 'fixture-error))
     (funcall run)))
  :ignored)

(defun hook-source (name body)
  (multiple-value-bind (symbol status) (find-symbol name :rove)
    (if (and (eq status :external) (macro-function symbol))
        (format nil "(rove:~A ~A)~%" name body)
        "")))

(defun fixture-source ()
  (with-output-to-string (stream)
    (dolist (name '("SUITE-AROUND" "EACH-AROUND" "EACH-SETUP" "EACH-TEARDOWN"))
      (write-string (hook-source name
                                 (if (search "AROUND" name)
                                     "(run) (funcall run) (event :obsolete)"
                                     "(event :obsolete)"))
                    stream))
    (write-string (hook-source "SUITE-AROUND"
                               "(run) (let ((*suite-binding* t))
                                   (event :suite-in)
                                   (invoke-around *suite-mode* run)
                                   (event :suite-out)
                                   nil)")
                  stream)
    (write-string (hook-source "EACH-AROUND"
                               "(run) (let ((*each-binding* t))
                                   (event :each-in)
                                   (invoke-around *each-mode* run)
                                   (event :each-out)
                                   nil)")
                  stream)
    (write-string (hook-source "EACH-SETUP"
                               "(event :each-setup)
                                (when *fail-setup* (error 'fixture-error))")
                  stream)
    (write-string (hook-source "EACH-TEARDOWN" "(event :each-teardown)") stream)
    (write-string "(setup (event :setup))
                   (teardown (event :teardown))
                   (defhook :before (event :before))
                   (defhook :after (event :after))
                   (deftest plain
                     (event :plain)
                     (when *fail-plain* (ok nil))
                     (when *nested*
                       (run-test 'timed :style :none)
                       (run-tests '(timed) :style :none))
                     42)
                   (deftest (timed :timeout 5) (event :timed) 43)" stream)))

(defun each-events (test)
  (mapcar (lambda (name) (list name t t))
          (list :each-in :before :each-setup test :each-teardown :after :each-out)))

(defun suite-events (&rest tests)
  (append '((:suite-in t nil) (:setup t nil))
          (mapcan #'each-events tests)
          '((:teardown t nil) (:suite-out t nil))))

(defun check-events (entry expected function)
  (let ((*events* nil))
    (funcall function)
    (let ((observed (reverse *events*)))
      (assert (equal expected observed) ()
              "~A expected ~S, observed ~S" entry expected observed))))

(defun check-cli (name expected-status &rest options)
  (multiple-value-bind (status output errors) (apply #'capture-cli name options)
    (read-cli-log output)
    (read-cli-log errors)
    (assert (= expected-status status) () "CLI status ~S, errors ~S" status errors)))

(defun check-entry-points (name package plain timed)
  (dolist (entry '(:run :run-suite :run-test :run-tests :cli))
    (check-events
     entry (if (eq entry :run-test) (suite-events :timed) (suite-events :plain :timed))
     (lambda ()
       (ecase entry
         (:run (assert (run name :style :none)))
         (:run-suite (assert (run-suite package :style :none)))
         (:run-test (assert (equal '(t 43) (multiple-value-list
                                            (run-test timed :style :none)))))
         (:run-tests (assert (run-tests (list plain timed) :style :none)))
         (:cli (check-cli name 0)))))))

(defun run-expecting-error (plain)
  (handler-case (progn (run-test plain :style :none) nil)
    (error (condition) condition)))

(defun check-around-errors (package plain)
  (dolist (scope '(:suite-around :each-around))
    (dolist (mode '(:skip :twice :swallow :error))
      (let ((*suite-mode* (and (eq scope :suite-around) mode))
            (*each-mode* (and (eq scope :each-around) mode))
            (*fail-setup* (eq mode :swallow))
            (*events* nil))
        (let ((condition (run-expecting-error plain)))
          (assert condition () "~A returned normally in mode ~A" scope mode)
          (case mode
            (:error
             (assert (typep condition 'fixture-error))
             (assert (equal (reverse *events*)
                            (if *suite-mode*
                                '((:suite-in t nil))
                                '((:suite-in t nil) (:setup t nil)
                                  (:each-in t t) (:teardown t nil))))))
            (otherwise
             (let ((message (princ-to-string condition)))
               (assert (search (symbol-name scope) message :test #'char-equal))
               (assert (search package message :test #'char-equal)))
             (when (eq mode :twice)
               (assert (= 1 (count :plain *events* :key #'first)))))))))))

(defun check-skipped-hooks (name package plain timed)
  (check-events :list nil (lambda () (check-cli name 0 "--list")))
  (let ((rove/core/suite/package::*test-filter* (constantly nil)))
    (check-events :filtered nil
                  (lambda ()
                    (run-suite package :style :none)
                    (run-test plain :style :none)
                    (run-tests (list plain timed) :style :none))))
  (let ((*nested* t))
    (check-events :nested
                  '((:suite-in t nil) (:setup t nil)
                    (:each-in t t) (:before t t) (:each-setup t t)
                    (:plain t t) (:timed t t) (:timed t t)
                    (:each-teardown t t) (:after t t) (:each-out t t)
                    (:teardown t nil) (:suite-out t nil))
                  (lambda () (assert (run-test plain :style :none))))))

(defun write-hook-fixture (source package body)
  (with-open-file (stream source :direction :output)
    (format stream "(defpackage ~S (:use #:cl #:rove #:rove/tests/suite-around))~%
                    (in-package ~S)~%~A" package package body)))

(setup
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-hook-fixture source package (fixture-source))
     (write-fixture-definition definition name)
     (asdf:load-asd definition)
     (asdf:load-system name)
     (let ((plain (find-symbol "PLAIN" package))
           (timed (find-symbol "TIMED" package)))
       (check-entry-points name package plain timed)
       (check-around-errors package plain)
       (let ((*suite-mode* :error))
         (check-events :cli-error '((:suite-in t nil))
                       (lambda () (check-cli name 2))))
       (let ((*fail-plain* t)
             (*each-mode* :error-after-plain))
         (check-events :cli-error-after-failed-test
                       (append '((:suite-in t nil) (:setup t nil))
                               (each-events :plain)
                               '((:each-in t t) (:teardown t nil)))
                       (lambda () (check-cli name 2))))
       (let ((*fail-setup* t))
         (check-events :each-setup-error
                       '((:suite-in t nil) (:setup t nil) (:each-in t t) (:before t t)
                         (:each-setup t t) (:each-teardown t t) (:after t t) (:teardown t nil))
                       (lambda () (assert (typep (run-expecting-error plain) 'fixture-error)))))
       (check-skipped-hooks name package plain timed)))))

(deftest empty-suite
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-hook-fixture
      source package
      (concatenate 'string
                   (hook-source "SUITE-AROUND" "(run) (event :unexpected) (funcall run)")
                   "(setup (event :setup)) (teardown (event :teardown))"))
     (load source)
     (let ((*events* nil))
       (run-suite package :style :none)
       (ok (equal '((:setup nil nil) (:teardown nil nil)) (reverse *events*)))))))
