# Rove

[![Quicklisp dist](http://quickdocs.org/badge/rove.svg)](http://quickdocs.org/rove/)

Rove is a unit testing framework for Common Lisp applications. This is intended to be a successor of [Prove](https://github.com/fukamachi/prove).

## Warning

This software is still BETA quality. The APIs will be likely to change.

## Differences from Prove

* Supports ASDF package-inferred-system
* Fewer dependencies (Only depends on Trivial-Gray-Streams and UIOP)
* Reports details of failure tests
* Thread-support
* Allows setup/teardown and before/after hooks

[Slides at Kansai Lisp #3](https://www.slideshare.net/fukamachi/rove-testing-is-a-pity-in-common-lisp)

## Usage

```common-lisp
(defpackage jsonrpc/tests/request
  (:use :cl
        :rove
        :jsonrpc/request))
(in-package :jsonrpc/tests/request)

(deftest parse-message-test
  (testing "invalid message"
    (ok (signals (parse-message "xxx") 'jsonrpc-parse-error)
        "Parse error")))
```

```
$ rove tests/request.lisp
$ rove -r spec tests/request.lisp
```

## Installation

```common-lisp
(ql:quickload :rove)
```

Optionally, install the binary with [Roswell](https://github.com/roswell/roswell/wiki):

```
$ ros install rove
```

## API Reference

### ok (form &optional description)

```common-lisp
(ok (= a 10))
;-> ✓ Expect (= A 10) to be true.

(ok (= a 0))
;-> × 0) Expect (= A 0) to be true.
```

Failed `ok` assertions on a two-argument `equal` / `equalp` / `string=` / `string-equal` / `eql` / `=` also print the first argument as `left:` and the second as `right:` (multi-line strings as a line diff, `--- left` / `+++ right`, changed lines with 3 lines of context; when too many lines differ, more than `rove/core/diff:*diff-max-cells*` LCS cells, a one-line note instead). Values are printed with `*print-length*` / `*print-level*` limited to `rove/core/diff:*diff-print-length*` / `*diff-print-level*` unless you bind them yourself.

### ng (form &optional description)

```common-lisp
(ng (= a 10))
;-> × 0) Expect (= A 10) to be false.

(ng (= a 0))
;-> ✓ Expect (= A 0) to be false.
```

### signals (form &optional condition)

```common-lisp
(ok (signals (raise-error-form)))
```

### outputs (form content &optional stream)

```common-lisp
(ok (outputs (write-string "a") "a"))
;-> ✓ Expect (OUTPUTS (WRITE-STRING a) a) to be true.
```

### expands (form expanded-form &optional env)

```common-lisp
(defmacro defun-addn (n)
  (let ((m (gensym "m")))
    `(defun ,(intern (format nil "ADD~A" n)) (,m)
       (+ ,m ,n))))

(ok (expands '(defun-addn 10)
             `(defun add10 (#:m)
                (+ #:m 10))))
```

### pass (description)

```common-lisp
(pass "Okay. It's passed")
;-> ✓ Okay. It's passed
```

### fail (description)

```common-lisp
(fail "Oops. It's failed")
;-> × Oops. It's failed
```

### skip (description)

```common-lisp
(skip "Skipped for now.")
;-> - Skipped for now.
```

### deftest (name &body body)

```common-lisp
(deftest testing-length
  (ok (= (length #(1 2 3)) 3)))

;; Optional marks and per-test timeout (seconds):
(deftest (slow-query :marks (:slow :db) :timeout 5)
  (ok (query)))
```

`:marks` is a keyword or list of keywords stored on the test. `run` `:marks` keeps tests whose marks satisfy a keyword, or `(and …)` / `(or …)` / `(not …)`.

`:timeout` records a failed assertion when the test body exceeds that many seconds. `*default-test-timeout*` sets a global default (`nil` = no timeout). It is meant for detecting hangs: the body is interrupted asynchronously, so state after a timeout (e.g. an unfinished `unwind-protect` cleanup) isn't guaranteed to be clean.

### testing (description &body body)

```common-lisp
(deftest testing-length
  (testing "array"
    (ok (= (length #(1 2 3)) 3)))

  (testing "list"
    (ok (= (length (list 1 2 3)) 3))))
```

### failing (description &body body)

Expects all assertions within the body to fail. If any assertion passes, the test fails and reports which assertions unexpectedly passed. This is useful for testing code that is known to be broken or not yet implemented.

```common-lisp
(deftest incomplete-feature
  (failing "TODO: implement addition"
    (ok (= (add 1 2) 3))
    (ok (= (add 5 5) 10))))
;-> ✓ Expect (= (ADD 1 2) 3) to be true.
;-> ✓ Expect (= (ADD 5 5) 10) to be true.
;
; Summary shows:
; 0) INCOMPLETE-FEATURE
;      › TODO: implement addition
;    Expected to fail: Expect (= (ADD 1 2) 3) to be true.
```

### setup (&body body)

Evaluates before testing the package once. This would be useful for initialization of tests, like establishment to the DB or creating a temporary directory.

Use `(defhook :before ...)` instead for running before each test.

```common-lisp
(setup
  (ensure-directories-exist *tmp-directory*))
```

### teardown (&body body)

Evaluates after testing the package once. This is executed even when the test is interrupted with some reason. This would be useful for cleanup of tests, like disconnecting from DB or deleting a temporary directory.

Use `(defhook :after ...)` instead for running after each test.

```common-lisp
(teardown
  (uiop:delete-directory-tree *tmp-directory* validate t :if-does-not-exist :ignore))
```

### defhook (name mode &body body)

Evaluates before/after running a each test in the package.

```common-lisp
(defhook my-db-hook :before
  ...)
```

### run (package &key style env marks shard shards junit-file)

```common-lisp
(run :myapp/tests)                              ; Defaults to spec-style output.
(run :myapp/tests :style :spec)                 ; Detailed test output.
(run :myapp/tests :style :dot)                  ; One-dot-per-test output.
(run :myapp/tests :style :none)                 ; Minimal test output with filenames only.
(run :myapp/tests :style :junit)                ; JUnit XML on standard output.
(run :myapp/tests :junit-file #p"report.xml")   ; Spec output, plus a JUnit XML file.
(run :myapp/tests :marks '(not :slow))
(run :myapp/tests :shard 0 :shards 4)
(run :myapp/tests :env '(("APP_ENV" . "test")))
```

`:junit-file` writes a JUnit XML report (one `<testsuite>` per package, one `<testcase>` per `deftest`, nested `testing` blocks folded into their test) in addition to whatever `:style` prints; `:style :junit` prints that XML instead of the spec output.

With `:style :junit`, `diag` messages go into the XML as `<system-out>` of their test case. What the test code itself writes to `*standard-output*` is not captured and ends up mixed with the XML, so use `:junit-file` when a clean file is needed.

`:shard` / `:shards` split the selected tests across CI jobs. Each test is assigned to a shard by a hash of its name, so the split is stable across runs and balanced across suites. `shard` must be an integer with `0 <= shard < shards` (convert 1-based CI indices yourself). Suites with no selected tests are skipped entirely, including `setup` / `teardown`.

### run* (package-pattern &key style env)

Same as `run` except it takes a pattern for test package names.

```common-lisp
(run* "myapp/tests/*")
```

## Coverage report

Coverage report can be enabled by setting the environment variable COVERAGE other than an empty string.
This feature is an experimental and supported only for SBCL (The option is just ignored for other implementations).

```
$ COVERAGE=1 rove example.asd
```

## FAQ

### Q. How to run tests when loading files?

Add `(rove:run-suite *package*)` at the end of test files.

```common-lisp
(defpackage #:rove-example
  (:use #:cl
        #:rove))
(in-package #:rove-example)

(deftest example-test
  (ok (= 1 1)))

(run-suite *package*)
```

## Examples

* [fukamachi/sanitized-params](https://github.com/fukamachi/sanitized-params)
* [fukamachi/jsonrpc](https://github.com/fukamachi/jsonrpc) (package-inferred-system)

## Portability

Developed for SBCL and tested successfully with:

- ABCL 1.5.0 and 1.6.0-dev
- CLISP 2.49.92
- ClozureCL 1.11.5
- ECL 16.1.3

## Author

* Eitaro Fukamachi (e.arrows@gmail.com)

## Copyright

Copyright (c) 2017 Eitaro Fukamachi

## License

Licensed under the BSD 3-Clause License.
