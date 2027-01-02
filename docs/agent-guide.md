# Using Rove

This guide is for coding agents and others who write and run Rove tests.
`rove --help` lists the options. [hooks.md](hooks.md) has the exact rules for hooks.
The `rove` command here is the [installed command](../README.markdown#installation); run it
from the directory that holds the project's `.asd` file.

## Running tests

```sh
rove my-app/tests                                    # a whole system
rove my-app/tests/users                              # one test package
rove 'my-app/tests/users::add-user-test'             # one deftest
rove tests/users.lisp                                # one file
rove my-app/tests --failed-file failed-tests.txt     # record failures
rove my-app/tests --rerun failed-tests.txt           # run only those
```

Exit status `0` means passed, `1` a test failed, and `2` the run could not complete:
for example a load error, a hook that signaled, or a target that matched no tests.

When an agent environment is detected, the output is one `ERROR` line per failure and a
`TOTAL` line. Load warnings and what the tests print are in the file named after `log:`.
Read that file before rerunning with `-r spec`.

## Writing tests

One package per test file. Each test system lists its files; **a file that no system loads
never runs, and the run still passes**. After adding a file, check that `--list` shows its tests.

```lisp
;; my-app.asd
(defsystem "my-app/tests"
  :depends-on ("my-app" "rove")
  :pathname "tests/"
  :serial t
  :components ((:file "db")
               (:file "users"))
  :perform (test-op (op c) (symbol-call :rove :run c)))
```

In a package-inferred project, give the test system `:class :package-inferred-system` too and
list the test packages in its `:depends-on`; without the class, Rove finds no tests in them.
Name each package after its file (`tests/users.lisp` is `my-app/tests/users`).

```lisp
;; tests/users.lisp
(defpackage #:my-app/tests/users
  (:use #:cl #:rove #:my-app))
(in-package #:my-app/tests/users)

(deftest add-user-test
  (testing "one user"
    (add-user "alice")
    (ok (= (user-count) 1) "counted")
    (ng (= (user-count) 0))))

(deftest conditions-and-output
  (ok (signals (parse-id "x") 'parse-error))
  (ok (outputs (greet "Bob") "Hello, Bob"))
  (ok (expands '(double-of two 1) '(defun two () (* 2 1))))
  (ok (matches (list :id 1) "(:ID 1)")))

(deftest (slow-query :marks (:slow :db) :timeout 5)
  (ok (run-slow-query)))

(deftest search-test
  (skip "needs a search server")
  (failing "ranking is not implemented yet"
    (ok (rank "alice"))))
```

- Only `ok` and `ng` check anything. `(signals …)`, `(equal …)` and the like on their own never fail a test, and a deftest without `ok` or `ng` passes.
- Do not rely on data an earlier deftest left: the test then fails when run alone, with `--rerun` or with `--shard`.
- `failing` expects its assertions to fail. An escaped error or test timeout fails the test.
- `--marks '(not :slow)'` selects by mark. `:timeout` is in seconds.
- `matches` compares the printed value with a string literal. For a new one, write `""` and
  run with `--update-snapshots` (SBCL).
- `--update-snapshots` also rewrites a failing `equal`, `=`, `string=` or similar comparison
  that has a literal on one side, except inside `failing`, so a real bug can become the
  expected value. Run it on one deftest and read `git diff`.
- Pass the comparison itself to `ok`, as in `(ok (= (user-count) 1))`. A failure then shows the values.
- For many cases of the same shape, loop over a table of inputs and expected values in one `deftest`, and name each case with `testing`.

## Setup and teardown

| Level | Forms | Use for | Runs |
|---|---|---|---|
| System | `system-around`, `system-setup`, `system-teardown` | what all packages share: the test database connection, a server | once per test system |
| Package | `suite-around`, `setup`, `teardown` | data that one file's tests read and do not change | once per package |
| Deftest | `each-around`, `each-setup`, `each-teardown` | state a test changes: transaction rollback, a temporary directory | for each deftest |

Outer levels enter first and leave last. Use an `-around` form to bind a special variable or
for anything that is a `with-…` macro. It receives a function to call exactly once.

A database: connect once for the system, and roll back after every deftest.

```lisp
;; tests/db.lisp
(defpackage #:my-app/tests/db
  (:use #:cl #:rove #:my-app)
  (:export #:*test-db*))
(in-package #:my-app/tests/db)

(defvar *test-db* nil)

(system-around "my-app/tests" (run)
  (let ((*test-db* (connect-test-database)))
    (unwind-protect
         (let ((my-app:*db* *test-db*))
           (funcall run))
      (disconnect *test-db*))))
```

```lisp
;; in each test file that uses the database
(each-around (run)
  (with-rollback (my-app:*db*)
    (funcall run)))
```

**A hook works only when its file is loaded.** If it is not, the tests run without it and use
whatever `my-app:*db*` holds by default, often the development database, with no error. So:

- In a package-inferred project, have every test file that needs the database import from the
  hook file: `(:import-from #:my-app/tests/db #:*test-db*)`.
- With `:components`, keep the hook file in the test system and run tests through the system.
- To find out whether a hook ran, assert on what it sets:
  `(ok (and *test-db* (eq my-app:*db* *test-db*)))`.

A thread that a test starts does not see these `let` bindings. Pass the connection to the
thread, or bind the variable again inside it.

## Working fast

At a REPL, with the test system loaded:

```lisp
(in-package :my-app/tests/users)
(rove:run-test 'add-user-test)     ; one deftest, with its hooks
(rove:run-suite *package*)         ; this package
(rove:run :my-app/tests)           ; the system
```

Load the changed file again before running it. A deleted or renamed deftest stays in the image
until you restart it.

From the command line, `--bail 1` stops at the first failed deftest, `--shard 0/4` runs one
quarter of the deftests (indexes start at 0), and `--durations 10` shows the slowest ten.
