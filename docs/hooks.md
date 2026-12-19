# Test hooks

## System hooks

Use `system-around`, `system-setup`, and `system-teardown` to share a
fixture across the packages selected from an ASDF system.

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
systems, Rove runs that system's suites together where its first suite with
a selected deftest would run, preserving the shuffled deftest order within
each suite.
In a package-inferred project, if both a parent and a subsystem define
hooks, Rove uses the more specific hooks for the subsystem.

Call the zero-argument `run` function exactly once. Rove signals an error
naming the system if the around hook skips `run`, calls it twice, or returns
after an error prevented `run` from finishing. If setup or a later step inside
`run` exits early, teardown still runs. A later definition of the same form
replaces the earlier one for that system.

For both system and package hooks, if setup or the tests leave by an error
or another non-local exit, Rove prints any teardown error to `*error-output*`
and the original exit continues. After normal completion of setup and the
tests, a teardown error leaves the run.

Define the hooks in a file belonging to the named system. For a
package-inferred system such as `myapp/tests`, this includes dependencies
under `myapp/tests/`. Loading a hook from a file outside the named system
signals an error. You can also define hooks at the REPL.

Rove uses hooks whose definitions have already been loaded. A package-inferred
test file loaded alone runs without the hooks if it does not import the hook
file. A dynamic `let` binding is visible to tests and package hooks in the
same thread. It does not reach a thread a test creates itself.

`--list` and selections with no deftests in a system skip its hooks. Calls
to `rove:run-test` or `rove:run-tests` from a running deftest also skip
system hooks.

## Package hooks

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
and package if the wrapper returns without calling `run`, calls it more than
once, or returns after handling an error that prevented `run` from finishing.
An error signaled before calling `run` leaves the run without entering the
wrapped scope. The CLI exits with status 2 in this case.

The hooks run in this order.

1. `suite-around` enters.
2. `setup` runs once.
3. For each selected `deftest`, `each-around` wraps `defhook :before`,
   `each-setup`, the test body, `each-teardown`, and `defhook :after`, in order.
4. `teardown` runs before `suite-around` exits.

A later definition of any of the four forms replaces the earlier definition in
that package. Listing tests with `--list` or selecting no tests in a package
runs none of the four forms.

Top-level `rove:run-test` and `rove:run-tests` use the suite that contains each deftest, including when its name is imported from another package. They run suite setup, teardown, and the same per-test hooks as `rove:run-suite`. `rove:run-tests` keeps the requested order within each system and shares one setup and teardown across consecutive selected tests in the same suite. Filtered tests do not open a suite. Calls from inside a running deftest skip setup, teardown, and per-test hooks.

Those nested calls also skip `suite-around`.
