# Rove

[![Quicklisp dist](http://quickdocs.org/badge/rove.svg)](http://quickdocs.org/rove/)

Rove is a unit testing framework for Common Lisp applications. Rove is intended to succeed [Prove](https://github.com/fukamachi/prove).

**BETA.** The APIs are likely to change.

## Differences from Prove

* Supports ASDF package-inferred-system
* Depends on UIOP and, on implementations other than SBCL, Trivial-Gray-Streams.
* Reports details of test failures
* Supports threads
* Supports setup and teardown, and before and after hooks

[Slides at Kansai Lisp #3](https://www.slideshare.net/fukamachi/rove-testing-is-a-pity-in-common-lisp)

## Installation

```common-lisp
(ql:quickload :rove)
```

On Linux and macOS with SBCL on `PATH`, install the standalone command with the installer below.

```sh
curl -fsSL https://raw.githubusercontent.com/fukamachi/rove/master/scripts/rove-installer.sh | sh
```

You can also install the command with Roswell. [Roswell documentation](https://github.com/roswell/roswell/wiki)

```
$ ros install rove
```

## Example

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

## Running

```
$ rove tests/request.lisp
$ rove -r spec tests/request.lisp
```

```common-lisp
(rove:run :my-app/tests)
```

## Documentation

- [Installation](docs/installation.md) covers install locations, updates, and removal.
- [Command line](docs/cli.md) covers SBCL, targets, options, and coverage.
- [Lisp API](docs/api.md) covers assertions, test definitions, runners, and JSON Lines.
- [Snapshots](docs/snapshots.md) covers comparing and updating expected values.
- [Test hooks](docs/hooks.md) covers setup and cleanup for systems and packages.
- [Using Rove](docs/agent-guide.md) is the guide for coding agents.

## Projects using Rove

* [fukamachi/sanitized-params](https://github.com/fukamachi/sanitized-params)
* [fukamachi/jsonrpc](https://github.com/fukamachi/jsonrpc) (package-inferred-system)

## Portability

Rove is developed for SBCL. It has also passed tests on ABCL 1.5.0 and
1.6.0-dev, CLISP 2.49.92, ClozureCL 1.11.5, and ECL 16.1.3.

## Author and copyright

Eitaro Fukamachi (e.arrows@gmail.com)

Copyright (c) 2017 Eitaro Fukamachi

## License

Licensed under the BSD 3-Clause License.
