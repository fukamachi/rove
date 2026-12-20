(defpackage #:rove/tests/junit-outside-sample
  (:use #:cl #:rove)
  (:export #:*fail-suite* #:*fail-system* #:*fail-load*))
(in-package #:rove/tests/junit-outside-sample)

(defvar *fail-suite* nil)
(defvar *fail-system* nil)
(defvar *fail-load* nil)

(ok (not *fail-load*) "load assertion")

(setup
  (ok (not *fail-suite*) "suite setup assertion"))

(teardown
  (ok t "passing teardown assertion")
  (ok (not *fail-suite*) "suite teardown assertion"))

(system-setup "rove/tests/junit-outside-sample"
  (ok (not *fail-system*) "system setup assertion"))

(deftest sample
  (ok t))
