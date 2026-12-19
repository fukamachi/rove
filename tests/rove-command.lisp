(defpackage #:rove/tests/rove-command
  (:use #:cl #:rove))
(in-package #:rove/tests/rove-command)

(defun write-fixture (path text)
  (with-open-file (stream path :direction :output :if-exists :supersede)
    (write-line text stream)))

(defun check-command (invoke command expected &rest arguments)
  (multiple-value-bind (output errors status)
      (apply invoke command "--disable-colors" arguments)
    (declare (ignore errors))
    (ok (= expected status) output)))

(defun check-sbcl-only-runs (invoke command project definition)
  (loop for assertion in '(t nil)
        for expected in '(0 1)
        for filename in '("passing" "failing")
        do (write-fixture definition
                          (format nil "(asdf:defsystem \"t\" :depends-on (\"rove\") :components ((:file ~S)))" filename))
           (write-fixture (merge-pathnames (make-pathname :name filename :type "lisp") project)
                          (format nil "(defpackage :rove-command-fixture (:use :cl :rove))~%
(in-package :rove-command-fixture)~%
(deftest sample
  (assert (every (lambda (name)
                   (or (member name '(\"asdf\" \"uiop\" \"asdf-package-system\" \"t\") :test #'string=)
                       (uiop:string-prefix-p \"rove/\" name)
                       (string= name \"rove\")))
                 (asdf:already-loaded-systems)))
  (ok (typep rove/core/stats:*stats* 'rove/reporter/spec:spec-reporter))
  (ok ~S))" assertion))
           (check-command invoke command expected "t.asd")))

(defun check-snapshot-update (invoke command project definition)
  (let ((test-file (merge-pathnames "snapshot.lisp" project)))
    (write-fixture definition
                   "(asdf:defsystem \"t\" :depends-on (\"rove\") :components ((:file \"snapshot\"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation))
             (rove:run component)))")
    (write-fixture test-file
                   "(defpackage :rove-command-fixture (:use :cl :rove))
(in-package :rove-command-fixture)
(deftest sample (ok (matches \"actual\" \"old\")))")
    (check-command invoke command 1 "t.asd")
    (check-command invoke command 0 "--update-snapshots" "t.asd")
    (ok (search "(matches \"actual\" \"actual\")" (uiop:read-file-string test-file)))
    (check-command invoke command 0 "t.asd")))

#+sbcl
(deftest installed-command-runs-with-sbcl-alone
  (uiop:with-temporary-file (:pathname marker :prefix "rove-command-")
    (let* ((root (uiop:ensure-directory-pathname
                  (make-pathname :type "fixture" :defaults marker)))
           (home (merge-pathnames "home/" root))
           (bin (merge-pathnames "bin/" root))
           (tools (merge-pathnames "tools/" root))
           (project (merge-pathnames "project/" root))
           (source (asdf:system-source-directory "rove"))
           (environment (list "env" "-i"
                              (format nil "HOME=~A" home)
                              (format nil "PATH=~A" tools)
                              (format nil "TMPDIR=~A" root)
                              (format nil "ROVE_BIN_DIR=~A" bin)))
           (definition (merge-pathnames "t.asd" project)))
      (unwind-protect
           (progn
             (dolist (directory (list home bin tools project))
               (ensure-directories-exist directory))
             (dolist (tool '("sbcl" "dirname" "readlink" "mkdir" "ln"))
               (let ((path (uiop:run-program (list "sh" "-c" "command -v \"$1\"" "sh" tool)
                                             :output '(:string :stripped t))))
                 (uiop:run-program (list "ln" "-s" path (namestring (merge-pathnames tool tools))))))
             (flet ((invoke (&rest arguments)
                      (uiop:run-program (append environment arguments)
                                        :directory project :output :string :error-output :output
                                        :ignore-error-status t)))
               (let ((command (namestring (merge-pathnames "rove" bin))))
                 (multiple-value-bind (output errors status)
                     (invoke "/bin/sh" (namestring (merge-pathnames "scripts/install.sh" source)))
                   (declare (ignore errors))
                   (ok (zerop status) output)
                   (when (zerop status)
                     (check-sbcl-only-runs #'invoke command project definition)
                     (check-snapshot-update #'invoke command project definition))))))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))
