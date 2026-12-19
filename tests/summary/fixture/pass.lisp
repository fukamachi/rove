(defpackage #:rove/tests/summary/fixture/pass
  (:use #:cl #:rove))
(in-package #:rove/tests/summary/fixture/pass)

(deftest one
  (ok t))

(deftest two
  (testing "nested"
    (ok t)
    (ok t)))

(deftest three
  (ok t))
