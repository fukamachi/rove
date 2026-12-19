# Rove

[![Quicklisp dist](http://quickdocs.org/badge/rove.svg)](http://quickdocs.org/rove/)

Rove is a unit testing framework for Common Lisp applications. This is intended to be a successor of [Prove](https://github.com/fukamachi/prove).

## Warning

This software is still BETA quality. The APIs will be likely to change.

## Differences from Prove

* Supports ASDF package-inferred-system
* Depends on UIOP and, on implementations other than SBCL, Trivial-Gray-Streams.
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

### Running from SBCL

From an environment where ASDF can find Rove and your test system, run:

```sh
sbcl --noinform --non-interactive --eval '(require :asdf)' \
  --eval '(handler-case
              (let* ((*standard-output* (make-broadcast-stream))
                     (*error-output* *standard-output*)
                     (*trace-output* *standard-output*))
                (asdf:load-system :rove/cli))
            (error (condition)
              (let ((reason (princ-to-string condition)))
                (format *error-output* "ERROR loading rove/cli: ~A~%"
                        (substitute #\Space #\Return
                                    (substitute #\Space #\Newline reason))))
              (uiop:quit 2)))' \
  --eval '(rove/cli:main)' --end-toplevel-options my-app/tests
```

The target can be an ASDF system name, an `.asd` or `.lisp` file, a test
package such as `my-app/tests/foo`, or a deftest such as
`my-app/tests/foo::parse-int`. A bare name shared by a system and a package
runs the system. Use `my-app/tests/foo::*` to select the package's deftests
in that case.

Pass several system, package, or deftest targets to run their union with one
report and one exit code. For example, `my-app/tests/bar my-app/tests/foo::one`
selects the whole bar package and the `one` deftest from foo. Each selected
deftest runs once, even if several targets match it. By default, systems run
in alphabetical order by ASDF system name, and each system keeps its usual
suite order. Directly selected packages outside those systems run afterward,
in alphabetical order by package name. Use `--seed` or `--randomize` to
shuffle the run.

Rove resolves every target before running any deftest, suite setup, or hook.
If any target cannot be resolved or matches no deftests, Rove names it and
exits with code `2`. An `.asd` or `.lisp` file path must be the only target.

Rove looks for a system with the package's name, then for the longest system
name found by removing slash-delimited suffixes. If neither exists, it uses
`--system` or, when the current directory contains one `.asd` file, that
file's `<name>/tests` system. An `.asd` passed to `--system` names its primary
system. If the fallback system has no deftests, Rove follows its test-op
delegation. System and `.asd` targets use their usual loaders regardless of
`--system`.

For a `.lisp` target, Rove looks for the file in the project identified by
`--system` or by the only `.asd` file in the current directory. If it finds
the file in a system, it loads that system and runs the deftests defined in
the selected file. Otherwise, Rove loads the file directly.

In `package::name`, `*` matches any sequence of characters. Quote wildcard
targets in the shell. For example, `--system my-app/tests '*::parse-*'`
selects matching deftests across that system's packages, and
`'my-app/tests/foo::parse-*'` selects them in one package. A deftest that
relies on another package's setup, an earlier deftest, or a test-op
`:perform` can fail when run alone.

A package or deftest target that matches no deftests exits with code `2`,
including with `--list`. When the target matches deftests and other options
filter all of them out, `--list` succeeds with an empty list.


The CLI and `rove:run` default to `spec`. They default to `quiet` when
`CLAUDECODE=1`, `CODEX_THREAD_ID` is nonempty, or `AGENT=1` at the time of the
run. Set `ROVE_AGENT=0` to disable detection.

Use `-r` or `--reporter` in the CLI or Roswell, or pass `:style` to
`rove:run`, to choose a reporter. Lisp callers can also set or bind
`rove:*default-reporter*`, or set `cl-user::*rove-default-reporter*` before
loading Rove. These choices override detection.

The `quiet` reporter prints `ERROR` lines for failures and a `TOTAL` line
with the log path. The log captures output from loading, compiling, and running
the tests. The `spec` and `dot` reporters show progress and load output on the
terminal. Use `-r jsonl` for JSON Lines on standard output and
`--disable-colors` to turn off colors.
If an error stops the invocation after Rove has reported a failure, an
`ERROR <reason>` line follows the quiet `TOTAL` line and the exit code is `1`.
This includes failures reported during loading, in an earlier run, or in the
interrupted run.

- `0` means all tests passed.
- `1` means a test or assertion failed.
- `2` means an error stopped the invocation before any failure was reported.
  Examples include invalid arguments, a load error, a setup or hook error, or
  an empty test suite.

| Option | Behavior |
| --- | --- |
| `-h`, `--help` | Print usage and exit successfully. |
| `--update-snapshots` | Rewrite differing inline snapshot literals on SBCL. |
| `--list` | List the selected deftests as lowercase `package::name` lines. Rove loads the targets to discover tests and skips suite hooks and test bodies. An empty list succeeds. |
| `--system SYSTEM\|FILE.asd` | Load a fallback system for every package or wildcard target whose name does not identify a system. |
| `--marks EXPR` | Filter with the same mark expression as `rove:run :marks`, for example `--marks '(and :db (not :slow))'`. |
| `--shard I/N` | Run shard `I` of `N` with the same assignment as `rove:run :shard I :shards N`. The index is zero-based and must satisfy `0 <= I < N`. |
| `--timeout SECONDS` | Set a positive default timeout per deftest, for example `--timeout 0.5`. A deftest's own `:timeout` takes precedence. Quiet timeout failures show the limit in the `ERROR` line. |
| `--bail N` | Stop after N failed deftests. N must be a positive integer. |
| `--randomize` | Shuffle suites and deftests and print the replay seed on stderr. |
| `--seed N` | Shuffle using seed N, a non-negative integer. Implies `--randomize`. |
| `--durations N` | Show up to `N` deftests with their elapsed seconds, slowest first. Each deftest appears once per CLI invocation, using its longest elapsed time if it ran more than once. Use `0` for no duration lines. Quiet output uses `DURATION package::name SECONDSs` lines before `TOTAL`. Spec and dot append those lines after their normal output. |
| `--failed-file PATH` | Write each failed deftest's name once, one per line. A passing run leaves an empty file. |
| `--rerun PATH` | Run the deftests named in the file with their usual suite setup, teardown and hooks. An empty file selects no deftests. A missing file or unknown name exits with code `2`. |

Save the failures from one run, then rerun them in a new process:

```sh
sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(asdf:load-system :rove/cli)' \
  --eval '(rove/cli:main)' --end-toplevel-options my-app/tests --failed-file failed-tests.txt
sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(asdf:load-system :rove/cli)' \
  --eval '(rove/cli:main)' --end-toplevel-options my-app/tests --rerun failed-tests.txt
```

Use both options with the same file to replace the previous list with the
failures from the rerun. If the run is incomplete, runs in `--list` mode, or
reports a failure outside a deftest, the file includes a marker that makes
`--rerun` use the full target. A `testing` block inside a deftest is rerun as
part of its enclosing deftest.

Selection options combine. When running tests, a selection that leaves no
deftests exits with code `2` if Rove has reported no failure. Use `--list`
to inspect a selection before running it. Invalid option values exit with
code `2`.

`--list` runs no deftest. If Rove runs the target's test-op (an `.asd` target,
or a system name whose system has no deftests of its own), code in the test-op
outside a deftest still runs. A passing `(ok ...)` there adds no output and
the exit code is `0`. A failing one makes the exit code `1`; the default
output is the same names with no failure line, and `-r jsonl` adds a
`"type":"fail"` record.

With `-r jsonl`, `--list` emits one `"type":"test"` record per selected deftest
with `package` and `test` fields, then the usual `total` with zero tests run.
`--durations` emits `"type":"duration"` records with `package`, `test`, and
numeric `seconds` before the `total`. A timeout uses the usual `timeout`
record with the limit in `form`. Marks and shard add no record types
of their own.

## Installation

```common-lisp
(ql:quickload :rove)
```

On Linux and macOS with SBCL on `PATH`, install the standalone command:

```sh
curl -fsSL https://raw.githubusercontent.com/fukamachi/rove/master/scripts/rove-installer.sh | sh
```

The installer puts Rove under `${XDG_DATA_HOME:-$HOME/.local/share}/rove`
and prints the executable directory to add to `PATH`. Set `ROVE_HOME` to
change the installation directory. On a first install, the executable directory
is chosen from `ROVE_BIN_DIR`, then `XDG_BIN_HOME`, then the installation's
`bin/` directory.
Rerun the installer to update Rove. An update uses the existing executable
directory unless you set `ROVE_BIN_DIR` or `XDG_BIN_HOME`. Set `ROVE_ARCHIVE`
to download a different source archive. A failed update leaves the installed
command and source in place.

To run from an existing checkout, use `bin/rove` directly or run
`scripts/install.sh` to link it into `ROVE_BIN_DIR`, `XDG_BIN_HOME`, or
`$HOME/.local/bin`, in that order. You can rerun the script from the same
checkout. Both installers report an error if the command path is occupied by
a file, directory, or link to a different target.

Run `rove t.asd` from your project directory. Rove loads the project's
`.qlot/setup.lisp` when present, otherwise it loads `$QUICKLISP_HOME/setup.lisp`
when `QUICKLISP_HOME` is set. SBCL can run tests with no downloaded
dependencies when the test system only needs Rove.

Remove an archive installation with:

```sh
curl -fsSL https://raw.githubusercontent.com/fukamachi/rove/master/scripts/rove-uninstaller.sh | sh
```

Use the same `ROVE_HOME` or `XDG_DATA_HOME` setting you used for installation.
Uninstall works even if you have already removed `source/`. It removes the
installation directory when empty, so files you add alongside `source/` stay
in place. The standalone command does not support `COVERAGE`.

Optionally, install the binary with [Roswell](https://github.com/roswell/roswell/wiki):

```
$ ros install rove
```

## API Reference

`rove:test-duration` returns the test duration in milliseconds.
`rove:definition-timeout` returns the test definition timeout in seconds.

### ok (form &optional description)

```common-lisp
(ok (= a 10))
;-> ✓ Expect (= A 10) to be true.

(ok (= a 0))
;-> × 0) Expect (= A 0) to be true.
```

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

### matches (value string-literal)

```common-lisp
(deftest response-snapshot
  (ok (matches (list :status 200) "(:STATUS 200)")))
```

`matches` compares a value with a literal. A string is compared as written. Any other value is
compared as its printed text. A mismatch shows the expected and actual text. Start with an empty
literal (`""`) to record a new snapshot. To change a literal later, see
[Updating snapshots](#updating-snapshots).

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

Top-level `rove:run-test` and `rove:run-tests` use the suite that contains
each deftest, including when its name is imported from another package. They
run suite setup, teardown, and the same per-test hooks as `rove:run-suite`.
`rove:run-tests` keeps the requested order and shares one setup and teardown
across consecutive selected tests in the same suite. Filtered tests do not
open a suite. Calls from inside a running deftest skip setup, teardown, and
per-test hooks.

### run (package &key style env marks shard shards)

```common-lisp
(run :myapp/tests)                              ; Uses the configured or detected reporter.
(run :myapp/tests :style :spec)                 ; Detailed test output.
(run :myapp/tests :style :dot)                  ; One-dot-per-test output.
(run :myapp/tests :style :quiet)                ; Failure lines and a final total.
(run :myapp/tests :style :jsonl)                ; JSON Lines for programs.
(run :myapp/tests :style :none)                 ; Minimal test output with filenames only.
(run :myapp/tests :marks '(not :slow))
(run :myapp/tests :shard 0 :shards 4)
(run :myapp/tests :env '(("APP_ENV" . "test")))
```

`:quiet` prints one `ERROR` line per failure and ends with a `TOTAL` line.
The `log:` path on that line contains standard output and standard error from the tests.

With `:jsonl`, each line on standard output is one JSON object. The last object
has `type` equal to `"total"`. The CLI writes one total per invocation, including
when an error stops it before any tests run. Standard output and standard error
from compilation, loading, and tests go to the file named by `log`.

| Record `type` | Fields |
| --- | --- |
| `fail`, `error`, `timeout` | `package`, `test`, `descriptions` (an array of enclosing testing descriptions), `file`, `line`, and `form`. Assertion records also include `description` and `values`. Errors include `condition`, and errors signalled by suite setup or teardown include `phase`. |
| `plan-mismatch` | The same location and test fields, plus `planned` and `actual` counts. |
| `load-error` | `system` (the requested system or file), `condition`, and `file`. |
| `total` | `tests` (passed plus failed), `passed`, `failed`, `skipped`, elapsed `seconds`, boolean `ok`, and the `log` path. |

Package and test names are lowercase. The test name is unqualified and is
`null` outside a deftest. Unavailable package, form, file, and line fields are
also `null`. Forms are Lisp text. The `values` array holds objects with `form`
and `value` keys. String values are preserved as recorded, other Lisp values
are printed in full, and conditions are objects with `type` and a `message`
printed with `princ`. The number of failure lines can differ from `failed`,
which counts failed deftests. For `rove:run`, `ok` reflects its return value
and is false if the run exits with an error. For the CLI, `ok` reflects exit
status zero.

`:shard` / `:shards` split the selected tests across CI jobs. Each test is assigned to a shard by a hash of its name, so the split is stable across runs and balanced across suites. `shard` must be an integer with `0 <= shard < shards` (convert 1-based CI indices yourself). Suites with no selected tests are skipped entirely, including `setup` / `teardown`.

`:rerun PATH` runs the deftests named in a failed-test file.
`:failed-file PATH` writes the failed deftests to a file for a later rerun.
`:durations N` adds the N slowest deftests and their times in seconds to `:durations` in the third return value.
`:list t` adds the selected deftest names to `:tests` in the third return value without running them.

### run* (package-pattern &key style env)

Same as `run` except it takes a pattern for test package names.

```common-lisp
(run* "myapp/tests/*")
```

## Updating snapshots

When the expected value changes on purpose, Rove can rewrite the literal in the test source for
you. It works on SBCL.

Run the tests with `--update-snapshots`, or bind `rove:*update-snapshots*` to true around
`rove:run`, `rove:run-suite` or `rove:run-test`:

```
$ rove --update-snapshots tests.asd
```

```common-lisp
;; before: the values changed, so both assertions fail
(ok (matches (list :status 201) "(:STATUS 200)"))
(ok (equal (+ 1 1) 3))

;; after the update run
(ok (matches (list :status 201) "(:STATUS 201)"))
(ok (equal (+ 1 1) 2))
```

It rewrites a failing `matches`, and a failing `equal`, `equalp`, `string=`, `=`, `eql` or `eq`
that compares a value with one literal. Recompile the file to use the new literal.

Snapshot rewriting needs source locations from SBCL’s `compile-file`. When Rove cannot
rewrite a literal, the assertion stays failed and the file does not change.

## Coverage report

The Roswell command can generate an experimental coverage report on SBCL. Set `COVERAGE` to a nonempty value.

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
