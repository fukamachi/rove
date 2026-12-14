(defpackage #:rove/tests/summary/fixture/fail
  (:use #:cl #:rove))
(in-package #:rove/tests/summary/fixture/fail)

(deftest passing
  (ok t))

(deftest failing
  (ok (= 1 2)))

(deftest bad-plan
  (plan 2)
  (ok t))
