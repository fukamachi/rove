# Package hooks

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

Top-level `rove:run-test` and `rove:run-tests` use the suite that contains each deftest, including when its name is imported from another package. They run suite setup, teardown, and the same per-test hooks as `rove:run-suite`. `rove:run-tests` keeps the requested order and shares one setup and teardown across consecutive selected tests in the same suite. Filtered tests do not open a suite. Calls from inside a running deftest skip setup, teardown, and per-test hooks.

Those nested calls also skip `suite-around`.
