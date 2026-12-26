# Command line

## Invocation

### Running from SBCL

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

Run the command where ASDF can find Rove and your test system.

## Targets

A target selects tests. Pass an ASDF system name, an `.asd` or `.lisp` file,
a test package such as `my-app/tests/foo`, or a named test (deftest) such as
`my-app/tests/foo::parse-int`.

If a system and a package share a bare name, Rove runs the system. Use
`my-app/tests/foo::*` to select the package's deftests.

Pass several system, package, or deftest targets to run their union with one
report and one exit code. For example, `my-app/tests/bar my-app/tests/foo::one`
selects the whole bar package and the `one` deftest from foo. Each selected
deftest runs once, even if several targets match it.

When a test-op calls `rove:run`, Rove uses its `:marks` and `:env` options
for the tests that the call selects. The first call or target that selects a
deftest sets its environment. Other options of the call have no effect in a
run with several targets.

By default, Rove runs systems alphabetically by ASDF system name and keeps
each system's usual order of suites (groups of tests). Directly selected packages outside those systems run afterward,
in alphabetical order by package name.

Use `--seed` or `--randomize` to shuffle the run.

Rove resolves every target before running any deftest, suite setup, or hook.
If any target cannot be resolved or matches no deftests, Rove names it and
exits with code `2`. An `.asd` or `.lisp` file path must be the only target.

For package and deftest targets, Rove looks for a system with the package's name, then
for the longest system name found by removing slash-delimited suffixes.

If neither exists, Rove uses `--system` or, when the current directory
contains one `.asd` file, that file's `<name>/tests` system. An `.asd` passed to
`--system` names its primary system. If the fallback system has no deftests,
Rove follows its ASDF test operation (test-op) delegation.

System and `.asd` targets use their usual loaders regardless of `--system`.

For a `.lisp` target, Rove looks for the file in the project identified by
`--system` or by the only `.asd` file in the current directory. If it finds
the file in a system, it loads that system and runs the deftests defined in
the selected file. Otherwise, Rove loads the file directly.

In `package::name`, `*` matches any sequence of characters. Quote wildcard
targets in the shell. For example, `--system my-app/tests '*::parse-*'`
selects matching deftests across that system's packages, and
`'my-app/tests/foo::parse-*'` selects them in one package.

A deftest that
relies on another package's setup, an earlier deftest, or a test-op
`:perform` can fail when run alone.

## Reporters

Reporters control how Rove presents test results. The CLI and `rove:run` default to `spec`. They default to `quiet` when
`CLAUDECODE=1`, `CODEX_THREAD_ID` is nonempty, or `AGENT=1` at the time of the
run. Set `ROVE_AGENT=0` to disable detection.

Use `-r` or `--reporter` in the CLI or Roswell, or pass `:style` to
`rove:run`, to choose a reporter. Lisp callers can also set or bind
`rove:*default-reporter*`, or set `cl-user::*rove-default-reporter*` before
loading Rove. These choices override detection.

The `quiet` reporter prints one `ERROR` line per failure and a final `TOTAL`
line with the `log:` path. The log captures output from loading and
compilation, and standard output and standard error from the tests.

The `spec` and `dot` reporters show progress and load output on the terminal.
Use `-r jsonl` for JSON Lines on standard output. Use `--disable-colors` to turn
off colors.

Use `-r junit` or `--reporter junit` to print one JUnit XML document on
standard output, even with several targets. Use `--junit-file PATH` with any
reporter to also write the XML to a file. Rove resolves relative paths from
the current directory and creates missing directories.
Exit code `2` leaves `PATH` untouched.
The CLI's JUnit document omits text from `diag`.
With `-r junit`, `--durations` writes its timing lines to standard error.

## Exit status

The CLI returns one exit code per invocation.

- `0` means all tests passed.
- `1` means a test or assertion failed, or the test count did not match the plan.
- `2` means an error stopped the invocation before Rove reported any failure.
  Examples include invalid arguments, a load error, a setup or hook error, or
  an empty test suite. The CLI also returns `2` if it cannot write the JUnit file.

If an error stops the invocation after Rove reports a failure, an
`ERROR <reason>` line follows the quiet `TOTAL` line and the exit code is `1`.
This includes failures reported during loading, in an earlier run, or in the
interrupted run.

## Options

| Option | Behavior |
| --- | --- |
| `-h`, `--help` | Print usage and exit successfully. |
| `--update-snapshots` | [Update inline snapshots](snapshots.md#updating-snapshots) (SBCL only). |
| `--list` | [List the selected deftests](#listing-tests). |
| `--system SYSTEM\|FILE.asd` | Load a fallback system for every package or wildcard target whose name does not identify a system. |
| `--marks EXPR` | Filter with the same mark expression as `rove:run :marks`, for example `--marks '(and :db (not :slow))'`. |
| `--shard I/N` | Run shard `I` of `N` with the same assignment as `rove:run :shard I :shards N`. The index is zero-based and must satisfy `0 <= I < N`. |
| `--timeout SECONDS` | Set a positive default timeout per deftest, for example `--timeout 0.5`. A deftest's own `:timeout` takes precedence. Quiet timeout failures show the limit in the `ERROR` line. |
| `--bail N` | Stop after N failed deftests. N must be a positive integer. |
| `--randomize` | Shuffle suites and deftests and print the replay seed on stderr. |
| `--seed N` | Shuffle using seed N, a non-negative integer. Implies `--randomize`. |
| `--durations N` | Show up to `N` deftests with their elapsed seconds, slowest first. Each deftest appears once per CLI invocation, using its longest elapsed time if it ran more than once. Use `0` for no duration lines. Quiet output uses `DURATION package::name SECONDSs` lines before `TOTAL`. Spec and dot append those lines after their normal output. |
| `--failed-file PATH` | Write each failed deftest's name once, one per line. A passing run leaves an empty file. |
| `--junit-file PATH` | Write a JUnit XML report to PATH. |
| `--rerun PATH` | Run the deftests named in the file with their usual suite setup, teardown and hooks. An empty file selects no deftests. A missing file or unknown name exits with code `2`. |

Selection options combine. When running tests, a selection that leaves no
deftests exits with code `2` if Rove reports no failure. Use `--list`
to inspect a selection before running it. Invalid option values exit with
code `2`.

## Rerunning failures

Save the failures from one run, then rerun them in a new process.

```sh
sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(asdf:load-system :rove/cli)' \
  --eval '(rove/cli:main)' --end-toplevel-options my-app/tests --failed-file failed-tests.txt
sbcl --noinform --non-interactive --eval '(require :asdf)' --eval '(asdf:load-system :rove/cli)' \
  --eval '(rove/cli:main)' --end-toplevel-options my-app/tests --rerun failed-tests.txt
```

Use both options with the same file to replace the previous list with the
failures from the rerun.

Before a test run, Rove writes a marker to the file. If the run is incomplete,
uses `--list`, or reports a failure outside a deftest, the marker makes
`--rerun` use the full target. This also applies to a failed run with
`rove:*quit-on-failure*` set to true at the end of the run.

Rove reruns a `testing` block as part of its enclosing deftest.

## Listing tests

`--list` lists the selected deftests as lowercase `package::name` lines. Rove
loads the targets to discover tests and skips suite hooks and test bodies.
`--list` skips writing the JUnit report.

A package or deftest target that matches no deftests exits with code `2`.
When the target matches deftests and other options filter all of them out,
`--list` succeeds with an empty list.

Rove runs code outside deftests in the test-op of an `.asd` target or a system
with no deftests of its own. A passing `(ok ...)` there adds no output and
the exit code is `0`. A failing assertion there makes the exit code `1`.
The default output lists the same names with no failure line. With `-r jsonl`,
Rove adds a `"type":"fail"` record.

For JSON Lines output, see [JSON Lines records](api.md#json-lines-records).

## Coverage report

The Roswell command can generate an experimental coverage report on SBCL.
Set `COVERAGE` to a nonempty value.

```
$ COVERAGE=1 rove example.asd
```

The standalone command does not support `COVERAGE`.
