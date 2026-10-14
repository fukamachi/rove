# Lisp API

## Assertions

An assertion checks an expectation and records the result.

### ok (form &optional description)

```common-lisp
(ok (= a 10))
;-> ✓ Expect (= A 10) to be true.

(ok (= a 0))
;-> × 0) Expect (= A 0) to be true.
```

When a comparison with `equal`, `equalp`, `string=`, `string-equal`, `eql` or
`=` fails, Rove also prints its first argument as `left:` and its second as
`right:`. Multi-line strings are printed as a line diff.

Rove shortens long values. To see more of them, bind `*print-length*` and
`*print-level*`.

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

See [Snapshots](snapshots.md#matches-value-string-literal) for assertions that compare against a saved value.

## Defining tests

### deftest (name &body body)

Use `deftest` to define a named test.

```common-lisp
(deftest testing-length
  (ok (= (length #(1 2 3)) 3)))

;; Optional marks and per-test timeout (seconds):
(deftest (slow-query :marks (:slow :db) :timeout 5)
  (ok (query)))
```

In `deftest`, write `:marks :slow` for one mark or `:marks (:slow :db)` for
several. Use unquoted keywords.

On SBCL, assertions in a thread started by a test count for that test.
Join the thread inside the `deftest`.
If the thread fails after the test ends, Rove reports the failure under that test.
After Rove computes the run result, a failure or an error in an assertion
causes a warning on standard error.
Passing assertions after the test ends do not change the result.
Threads that start outside a `deftest` do not have this behavior.
If a test starts a thread pool, assertions in its threads count for that test.

`:timeout` records a failed assertion when the test body exceeds the limit in
seconds. Set the global default with `*default-test-timeout*`. A default of
`nil` sets no time limit.

Use timeouts to detect hangs. Rove interrupts the test body asynchronously,
so cleanup such as an `unwind-protect` can be left unfinished.

### deftest-parametrize (name bindings &body body)

Define one `deftest` per parameter row. Useful when the same assertions should run against many input vectors.

```common-lisp
(deftest-parametrize add
    ((a b expected)
     (1 2 3)
     (0 0 0)
     (-1 1 0))
  (ok (= (+ a b) expected)))
;; registers ADD/0, ADD/1, ADD/2

(deftest-parametrize doubles
    ((n expected) :ids ("two" "four")
     (1 2)
     (2 4))
  (ok (= (* n 2) expected)))
;; registers DOUBLES/TWO, DOUBLES/FOUR

;; Table from a load-time form:
(defparameter *cases* '((1 2 3) (4 5 9)))
(deftest-parametrize add-dyn
    ((a b expected) :rows *cases*)
  (ok (= (+ a b) expected)))
```

`parametrize-test-name` builds the per-row symbol (`NAME/0` or `NAME/ID`). Ids must be unique after upcasing; a literal `:ids (...)` list is data in both forms, any other `:ids` form is evaluated alongside `:rows`. Malformed tables (arity mismatch, duplicate ids or variables, unknown options) are rejected at macroexpansion. Redefining `NAME` with fewer rows unregisters the rows that disappeared.

### testing (description &body body)

Use `testing` to group assertions under a description.

```common-lisp
(deftest testing-length
  (testing "array"
    (ok (= (length #(1 2 3)) 3)))

  (testing "list"
    (ok (= (length (list 1 2 3)) 3))))
```

### failing (description &body body)

`failing` expects all assertions in its body to fail. If any passes, Rove
fails the test and reports the assertions that passed unexpectedly. Use it
for code with known bugs or incomplete implementations.
The same rule applies to assertions in `testing` blocks in `failing`.
A nested `failing` block must fail for the outer `failing` block to pass.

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

See [Test hooks](hooks.md#package-hooks) for setup and cleanup.

## Running tests

### run (system &key style env marks shard shards junit-file)

`rove:run` takes an ASDF system designator. A package name works only if
ASDF can resolve it as a system name, as it can for a package-inferred
system. If the names differ, pass the ASDF system name to `rove:run`.
To run tests in a package directly, pass a package designator (a
package object, symbol, or string) to `rove:run-suite`.

For a package-inferred system, `run` includes the dependencies named under the
system (`myapp/tests/...`). If the system has no source file of its own, `run`
also includes the dependencies it lists from the same primary system
(`myapp/...`). Such a system can collect test files from the whole project.

```common-lisp
(run :myapp/tests)                              ; Uses the configured or detected reporter.
(run :myapp/tests :style :spec)                 ; Detailed test output.
(run :myapp/tests :style :dot)                  ; One-dot-per-test output.
(run :myapp/tests :style :quiet)                ; Failure lines and a final total.
(run :myapp/tests :style :jsonl)                ; JSON Lines for programs.
(run :myapp/tests :style :none)                 ; Minimal test output with filenames only.
(run :myapp/tests :style :junit)                ; JUnit XML on standard output.
(run :myapp/tests :junit-file #p"report.xml")   ; The usual output, plus a JUnit XML file.
(run :myapp/tests :marks '(not :slow))
(run :myapp/tests :shard 0 :shards 4)
(run :myapp/tests :env '(("APP_ENV" . "test")))
```

The first value of `run` is true when the run succeeds. It is `nil` when a test
fails or when a system has no registered test. In the second case, `run` warns
with the name of that system and still runs the other systems.

A filter does not make a system empty. If `:marks` or `:shard` leaves no test to
run, the run succeeds. The same is true for an empty `:rerun` file. But a
`:rerun` file that names an unknown test makes the first value `nil`. With
`:list t` or an empty `:rerun` file, `run` does not report systems without tests.

See [Reporters](cli.md#reporters) for reporter selection and quiet output.

`run :marks` accepts a keyword or an expression that combines keywords with
`and`, `or`, and `not`. A whole expression of `nil` or `t` selects every test.
If the expression matches no test in the target, `run` warns and shows the
expression, including with `:list` and `:rerun`. Rove checks for matches across
the target before it applies the rerun and shard filters.

`:shard` and `:shards` split the selected tests into groups called shards for
CI jobs. Rove hashes each test name to assign its shard, so the split is stable
across runs and balanced across suites.

Pass an integer `shard` with `0 <= shard < shards`. Convert one-based CI
indices to zero-based indices before passing them. Rove skips suites with no
selected tests, including their setup and teardown.

- `:rerun PATH` runs the deftests named in a failed-test file.
- `:failed-file PATH` writes the failed deftests to a file for a later rerun.
- `:durations N` adds the N slowest deftests and their times in seconds to
  `:durations` in the third return value.
- `:list t` adds the selected deftest names to `:tests` in the third return
  value without running them.

### run* (target-pattern &key style env)

`run*` works like `run` and takes a pattern for system names. A pattern
can also match helper files. Thus a system without tests makes the first value
`nil` only when none of the matched systems has a test.

```common-lisp
(run* "myapp/tests/*")
```

## JUnit XML

`:junit-file` writes a JUnit XML report in addition to the output of `:style`.
Each package is a `<testsuite>` and each `deftest` is a `<testcase>`.
Failed assertions outside a `deftest` share one additional `<testcase>` per
suite or system. Failed assertions recorded outside any suite or system share
a `<testcase>` with the classname `rove`.

`:style :junit` prints the XML on standard output, with `diag` messages in
`<system-out>`. Output that the tests write themselves gets mixed into it, so
use `:junit-file` when another program reads the report.

## Timing

`rove:test-duration` returns the test duration in milliseconds.
`rove:definition-timeout` returns the test definition timeout in seconds.

## JSON Lines records

With `:jsonl`, each line on standard output is one JSON object. The last object
has `type` equal to `"total"`. The CLI writes one total per invocation, including
when an error stops it before any tests run.

Standard output and standard error
from compilation, loading, and tests go to the file named by `log`.

| Record `type` | Fields |
| --- | --- |
| `fail`, `error`, `timeout` | `package`, `test`, `descriptions` (an array of enclosing testing descriptions), `file`, `line`, and `form`. Assertion records also include `description` and `values`. Errors include `condition`, and errors signalled by suite setup or teardown include `phase`. |
| `plan-mismatch` | The same location and test fields, plus `planned` and `actual` counts. |
| `load-error` | `system` (the requested system or file), `condition`, and `file`. |
| `total` | `tests` (passed plus failed), `passed`, `failed`, `skipped`, elapsed `seconds`, boolean `ok`, and the `log` path. |

Package and test names are lowercase. The `test` field holds the name without
a package prefix, or `null` outside a deftest. Unavailable package, form, file, and line fields are
also `null`.

Forms are Lisp text. The `values` array holds objects with `form` and `value`
keys. Rove preserves string values as recorded and prints other Lisp values
in full. Conditions are objects with `type` and a `message` printed with
`princ`.

The number of failure lines can differ from `failed`, which counts failed
deftests. For `rove:run`, `ok` reflects the return value and is false if the
run exits with an error. For the CLI, `ok` reflects exit status zero.

With `-r jsonl`, `--list` emits one `"type":"test"` record per selected deftest
with `package` and `test` fields, then the usual `total` with zero tests run.

`--durations` emits `"type":"duration"` records with `package`, `test`, and
numeric `seconds` before the `total`. A timeout uses the usual `timeout`
record with the limit in `form`. Marks and shard add no record types
of their own.

## FAQ

### How do I run tests when loading files?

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
