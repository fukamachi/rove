#!/bin/sh
set -eu

if [ "$#" -lt 1 ] || [ "$#" -gt 2 ]; then
    printf 'Usage: %s ASDF.lisp [LISP-SETUP.lisp]\n' "$0" >&2
    exit 2
fi

ROVE_TEST_ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
ROVE_TEST_SETUP=${2-}
export ROVE_TEST_ROOT ROVE_TEST_SETUP

exec sbcl --noinform --non-interactive --no-sysinit --no-userinit \
    --load "$1" \
    --eval '
      (let ((version (asdf:asdf-version))
            (version-function (fdefinition (quote asdf:asdf-version)))
            (setup (uiop:getenv "ROVE_TEST_SETUP")))
        (flet ((check-asdf ()
                 (let* ((current-function (symbol-function (find-symbol "ASDF-VERSION" "ASDF")))
                        (current-version (funcall current-function)))
                   (unless (and (eq version-function current-function)
                                (string= version current-version))
                     (error "ASDF changed after loading the supplied file (expected ~A, found ~A)."
                            version current-version)))))
          (unless (zerop (length setup))
            (load setup))
          (check-asdf)
          (format t "~&Testing Rove with ASDF ~A~%" version)
          (pushnew (uiop:ensure-directory-pathname (uiop:getenv "ROVE_TEST_ROOT"))
                   asdf:*central-registry* :test (function equal))
          (asdf:test-system "rove")
          (check-asdf)))'
