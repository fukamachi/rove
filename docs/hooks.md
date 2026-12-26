# Test hooks

## System hooks

Use `system-around`, `system-setup`, and `system-teardown` to share a
fixture (test resources such as a database connection) across the packages
selected from an ASDF system.

```lisp
(defvar *test-database* nil)

(rove:system-around "myapp/tests" (run)
  (let ((*test-database* (connect-to-test-database)))
    (funcall run)))

(rove:system-setup "myapp/tests"
  (seed-test-database *test-database*))

(rove:system-teardown "myapp/tests"
  (disconnect-from-database *test-database*))
```

`system-around` wraps setup, the selected package suites, and teardown.
These hooks run once per system through the CLI and through `rove:run`,
`rove:run-suite`, `rove:run-test`, and `rove:run-tests`, including runs that
select packages or deftests across several targets. A system finishes
teardown and exits its around hook before the next system enters. If the
target order or a seed would split a hooked system's suites across other
systems, Rove runs them together. It places them where that system's first
suite with a selected deftest would run and keeps the shuffled deftest order
within each suite.

In a package-inferred project, if both a parent and a subsystem define
hooks, Rove uses the more specific hooks for the subsystem.

Call the zero-argument `run` function exactly once. Rove signals an error
naming the system if the around hook skips `run`, calls it twice, or returns
after an error prevented `run` from finishing. If setup or a later step inside
`run` exits early, teardown still runs. A later definition of the same form
replaces the earlier one for that system.

The same teardown error rules apply to system and package hooks. If setup
or the tests leave by an error or another non-local exit, Rove prints any
teardown error to `*error-output*`. The original exit continues. After normal completion of setup and the
tests, a teardown error leaves the run.

Define the hooks in a file belonging to the named system. For a
package-inferred system such as `myapp/tests`, this includes dependencies
under `myapp/tests/`, and for a system without a source file of its own, the
dependencies it lists from the same primary system. Loading a hook from a file
outside the named system signals an error. You can also define hooks at the REPL.

Rove uses the hook definitions already in memory. A package-inferred
test file loaded alone runs without the hooks if it does not import the hook
file. A dynamic `let` binding is visible to tests and package hooks in the
same thread. It does not reach a thread a test creates itself.

`--list` and selections with no deftests in a system skip its hooks. Calls
to `rove:run-test` or `rove:run-tests` from a running deftest also skip
system hooks.

## Package hooks

### setup (&body body)

Rove runs `setup` once before testing the package. Use it to open a database
connection or create a temporary directory. For setup before each test, see
[defhook](#defhook-name-mode-body-body).

Rove checks a plan in `setup` only if the selection includes all tests in the suite.

```common-lisp
(setup
  (ensure-directories-exist *tmp-directory*))
```

### teardown (&body body)

Rove runs `teardown` once after testing the package, even if the run is
interrupted. Use it to close a database connection or delete a temporary
directory. For cleanup after each test, see [defhook](#defhook-name-mode-body-body).

```common-lisp
(teardown
  (uiop:delete-directory-tree *tmp-directory* validate t :if-does-not-exist :ignore))
```

### defhook (name mode &body body)

Use `defhook` with mode `:before` or `:after` to run code before or after each
test in the package.

```common-lisp
(defhook my-db-hook :before
  ...)
```

### Per-test setup and teardown

Use `each-setup` to prepare a fixture before each selected `deftest` in the
current package and `each-teardown` to clean it up afterward.

```lisp
(each-setup
  (reset-fixture))

(each-teardown
  (release-fixture))
```

If `each-setup` signals an error, Rove skips the test body, runs
`each-teardown`, `defhook :after`, and suite `teardown`, then lets the error
leave the run.

If `each-teardown` or `defhook :after` signals an error while an earlier exit
is in progress, Rove preserves that exit and prints the cleanup error to
`*error-output*`. A cleanup error with no earlier exit leaves the run. An
error in a `defhook :after` hook skips the remaining `:after` hooks.

### Around hooks

Use `suite-around` to wrap the whole package run, including suite `setup` and
`teardown`. Use `each-around` to wrap each selected `deftest` and its hooks.
Both forms receive a zero-argument function. Call it exactly once within the
dynamic scope of the wrapper.

```lisp
(defvar *test-environment* nil)
(defvar *test-fixture* nil)

(suite-around (run)
  (let ((*test-environment* :test))
    (funcall run)))

(each-around (run)
  (let ((*test-fixture* (make-fixture)))
    (funcall run)))
```

On SBCL these dynamic bindings are visible to tests with `:timeout` as well.
A `let` binding made in an around form does not reach a thread that a test
creates itself.

Rove ignores the wrapper's return value. It signals an error naming the form
and package if the wrapper returns without calling `run` or calls it more
than once. The same error applies if the wrapper handles an error that
prevents `run` from finishing and then returns.
An error signaled before calling `run` leaves the run without entering the
wrapped scope. The CLI exits with status 2 in this case.

### Hook order

The hooks run in this order.

1. `suite-around` enters.
2. `setup` runs once.
3. For each selected `deftest`, `each-around` wraps `defhook :before`,
   `each-setup`, the test body, `each-teardown`, and `defhook :after`, in order.
4. `teardown` runs before `suite-around` exits.

A later `each-setup`, `each-teardown`, `suite-around`, or `each-around`
definition replaces the earlier definition of that form in the package.
Rove skips those four forms for `--list` and for packages with no selected tests.

### Running individual tests

Top-level `rove:run-test` and `rove:run-tests` use the suite that contains each
deftest, even when another package imports the test name. They run suite
setup, teardown, and the same per-test hooks as `rove:run-suite`.

`rove:run-tests` keeps the requested order within each system. Consecutive
selected tests in the same suite share one setup and teardown. Tests excluded
by a filter do not open a suite.

Calls from inside a running deftest skip `suite-around`, setup, teardown, and
per-test hooks.
