#!/bin/sh
set -eu

if ! command -v sbcl >/dev/null 2>&1; then
  echo "ERROR: sbcl is required to run rove." >&2
  exit 2
fi

ROVE_SOURCE_DIR=$(cd "$(dirname "$0")/.." && pwd -P)
export ROVE_SOURCE_DIR

exec sbcl --noinform --no-sysinit --no-userinit --non-interactive \
  --eval '(require :asdf)' \
  --eval '(handler-case
              (let* ((*standard-output* (make-broadcast-stream))
                     (*error-output* *standard-output*)
                     (*trace-output* *standard-output*)
                     (*load-verbose* nil)
                     (*compile-verbose* nil)
                     (directory (uiop:ensure-directory-pathname (uiop:getenv "ROVE_SOURCE_DIR")))
                     (project-setup (probe-file (merge-pathnames ".qlot/setup.lisp" (uiop:getcwd))))
                     (quicklisp-home (uiop:getenvp "QUICKLISP_HOME")))
                (cond (project-setup (load project-setup))
                      (quicklisp-home
                       (load (merge-pathnames "setup.lisp"
                                              (uiop:ensure-directory-pathname quicklisp-home)))))
                (push directory asdf:*central-registry*)
                (asdf:load-asd (merge-pathnames "rove.asd" directory))
                (asdf:load-system "rove/cli"))
            (error (condition)
              (format *error-output* "ERROR loading rove/cli: ~A~%"
                      (substitute #\Space #\Return
                                  (substitute #\Space #\Newline (princ-to-string condition))))
              (uiop:quit 2)))' \
  --eval '(rove/cli:main)' --end-toplevel-options "$@"
