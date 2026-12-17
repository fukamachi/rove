(defpackage #:rove/tests/drop-dissect
  (:use #:cl #:rove)
  (:import-from #:cl-ppcre)
  (:import-from #:rove/reporter #:*report-stream*)
  (:import-from #:rove/misc/color #:*enable-colors*)
  (:import-from #:rove/tests/quiet-reporter #:call-with-fixture))
(in-package #:rove/tests/drop-dissect)

#+sbcl
(defun load-rove-in-fresh-sbcl ()
  (let ((directories
          (remove-duplicates
           (loop for name in (cons "dissect" (asdf:already-loaded-systems))
                 for system = (asdf:find-system name nil)
                 for directory = (and system (asdf:system-source-directory system))
                 when directory collect (list :directory directory))
           :test #'equal)))
    (uiop:with-temporary-file (:pathname marker :prefix "rove-cold-load-")
      (let ((cache (uiop:ensure-directory-pathname
                    (make-pathname :type "fasls" :defaults marker))))
        (unwind-protect
             (uiop:run-program
              (list (first sb-ext:*posix-argv*) "--noinform" "--non-interactive"
                    "--no-sysinit" "--no-userinit"
                    "--eval" "(require :asdf)"
                    "--eval" (format nil "~S" `(asdf:initialize-source-registry
                                                '(:source-registry ,@directories
                                                  :ignore-inherited-configuration)))
                    "--eval" (format nil "~S" `(asdf:initialize-output-translations
                                                '(:output-translations
                                                  (t ,cache) :ignore-inherited-configuration)))
                    "--eval" "(unless (asdf:find-system \"dissect\" nil) (asdf:defsystem \"dissect\"))"
                    "--eval" "(asdf:load-system \"rove\")"
                    "--eval" "(assert (not (asdf:component-loaded-p \"dissect\")))")
              :error-output *error-output*)
          (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore))))
    t))

#+sbcl
(deftest rove-loads-without-dissect
  (ok (load-rove-in-fresh-sbcl)))

(defun frame-position (name output)
  (cl-ppcre:scan (format nil "(?m)^ +[0-9]+: \\((?:[^(): ]+::)?~A " name) output))

(deftest spec-reports-error-frames-in-call-order
  (call-with-fixture
   "(declaim (notinline inner outer))
    (defun inner (value)
      (error \"Unexpected value ~D\" value))
    (defun outer (value)
      (declare (optimize (debug 3)))
      (inner value))
    (deftest error-in-ok
      (ok (outer 1)))
    (deftest error-in-body
      (outer 1))"
   (lambda (system)
     (let ((package (string-upcase system)))
       (dolist (name '("ERROR-IN-OK" "ERROR-IN-BODY"))
         (testing name
           (let* ((*enable-colors* nil)
                  (output (with-output-to-string (*standard-output*)
                            (let ((*report-stream* *standard-output*))
                              (run-tests (list (find-symbol name package)) :style :spec))))
                  (inner (frame-position "INNER" output))
                  (outer (frame-position "OUTER" output)))
             (ok (and inner outer (< inner outer))))))))))
