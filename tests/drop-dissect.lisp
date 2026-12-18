(defpackage #:rove/tests/drop-dissect
  (:use #:cl #:rove)
  (:import-from #:cl-ppcre)
  (:import-from #:rove/reporter #:*report-stream*)
  (:import-from #:rove/misc/color #:*enable-colors*)
  (:import-from #:rove/tests/quiet-reporter #:call-with-fixture)
  (:export #:fresh-sbcl))
(in-package #:rove/tests/drop-dissect)

#+sbcl
(defun fresh-sbcl (&key extra-directories before-load after-load)
  (let ((directories
          (remove-duplicates
           (append extra-directories
                   (loop for name in (asdf:already-loaded-systems)
                         for directory = (asdf:system-source-directory name)
                         when directory collect directory))
           :test #'equal)))
    (uiop:with-temporary-file (:pathname marker :prefix "rove-fresh-sbcl-")
      (let* ((cache (uiop:ensure-directory-pathname
                     (make-pathname :type "fasls" :defaults marker)))
             (registry `(:source-registry ,@(loop for directory in directories collect (list :directory directory))
                         :ignore-inherited-configuration))
             (translations `(:output-translations (t (,cache :**/ :*.*.*))
                              :ignore-inherited-configuration)))
        (unwind-protect
             (uiop:run-program
              (append (list (first sb-ext:*posix-argv*) "--noinform" "--non-interactive"
                            "--no-sysinit" "--no-userinit" "--eval" "(require :asdf)"
                            "--eval" (format nil "(asdf:initialize-source-registry '~S)" registry)
                            "--eval" (format nil "(asdf:initialize-output-translations '~S)" translations)
                            "--eval" "(setf *compile-verbose* nil *load-verbose* nil)")
                      (loop for form in before-load append (list "--eval" form))
                      (list "--eval" "(asdf:load-system \"rove\")")
                      (loop for form in after-load append (list "--eval" form)))
              :output :string :error-output :string :ignore-error-status t)
          (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore))))))

#+sbcl
(deftest rove-loads-without-dissect
  (let ((dissect (asdf:find-system "dissect" nil)))
    (multiple-value-bind (output errors status)
        (fresh-sbcl
         :extra-directories (when dissect (list (asdf:system-source-directory dissect)))
         :before-load (list "(unless (asdf:find-system \"dissect\" nil) (asdf:defsystem \"dissect\"))")
         :after-load (list "(assert (not (asdf:component-loaded-p \"dissect\")))"))
      (unless (zerop status) (format *error-output* "~A~%~A~%" output errors))
      (ok (zerop status)))))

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
