(defpackage #:rove/tests/quiet-reporter
  (:use #:cl #:rove)
  (:import-from #:bordeaux-threads)
  (:import-from #:rove/cli)
  (:import-from #:rove/core/stats #:*stats*))
(in-package #:rove/tests/quiet-reporter)

(defun call-with-fixture (body function &key (preload t) (depends-on '("rove")))
  (uiop:with-temporary-file (:pathname marker :prefix "rove-quiet-test-")
    (let* ((name (string-downcase (pathname-name marker)))
           (package-name (string-upcase name))
           (definition (make-pathname :name name :type "asd" :defaults marker))
           (source (make-pathname :name name :type "lisp" :defaults marker))
           (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
           (rove/core/suite/package::*package-suites* (make-hash-table :test 'eq)))
      (unwind-protect
           (progn
             (with-open-file (stream definition :direction :output)
               (format stream "(asdf:defsystem ~S :depends-on ~S :components ((:file ~S)))~%"
                       name depends-on name))
             (with-open-file (stream source :direction :output)
               (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%"
                       package-name package-name)
               (write-string body stream))
             (asdf:load-asd definition)
             (when preload (asdf:load-system name))
             (funcall function name))
        (asdf:clear-system name)
        (when (find-package package-name)
          (delete-package package-name))
        (when (probe-file source)
          (delete-file source))
        (when (probe-file definition)
          (delete-file definition))))))

(defun capture-run (function &key (colors t) explicit-report)
  (let* ((*standard-output* (make-string-output-stream))
         (*error-output* (make-string-output-stream))
         (*rove-standard-output* nil)
         (*rove-error-output* nil)
         (*report-stream* (if explicit-report
                              (make-string-output-stream)
                              (make-synonym-stream '*standard-output*)))
         (*enable-colors* colors)
         (passed (let ((*stats* nil))
                   (handler-case (funcall function)
                     (error (condition) condition))))
         (screen (get-output-stream-string *standard-output*)))
    (values passed screen (get-output-stream-string *error-output*)
            (when explicit-report (get-output-stream-string *report-stream*)))))

(defun output-lines (output)
  (with-input-from-string (stream output)
    (loop for line = (read-line stream nil)
          while line collect line)))

(defun read-run-log (total)
  (let ((start (search "  log: " total)))
    (when start
      (let ((path (subseq total (+ start 7))))
        (unwind-protect (uiop:read-file-string path)
          (delete-file path))))))

(deftest quiet-reporter
  (call-with-fixture
   "(deftest good (write-line \"stdout-marker\") (write-line \"stderr-marker\" *error-output*) (ok t))"
   (lambda (system)
     (multiple-value-bind (passed screen errors)
         (capture-run (lambda () (run system :style :quiet)))
       (let* ((lines (output-lines screen))
              (total (car (last lines)))
              (log (and total (read-run-log total))))
         (ok (eq t passed))
         (ok (equal errors ""))
         (ok (= 1 (length lines)))
         (ok (and total (eql 0 (search "TOTAL 1 tests: 1 passed, 0 failed, 0 skipped (" total))))
         (ok (not (find (code-char 27) screen)))
         (ok (and log (search "stdout-marker" log) (search "stderr-marker" log))))))))

(deftest quiet-failure-lines
  (call-with-fixture
   "(defun add (a b) (+ a b))
    (setup (ok nil))
    (deftest arithmetic
      (testing \"outer\"
        (testing (format nil \"inner~%group\")
          (let ((x 10) (value (format nil \"line~%break~A\" (make-string 500 :initial-element #\\x))))
            (ok (equal (add x 1) 12))
            (ok (equal value \"other\") (format nil \"assertion~%description\"))))))
    (deftest raised (error \"broken~%condition\"))
    (define-condition broken-report (error) ()
      (:report (lambda (condition stream)
                 (declare (ignore condition stream))
                 (error \"printing failed\"))))
    (deftest unprintable (error 'broken-report))
    (deftest (slow :timeout 0.01d0)
      (bt2:wait-on-semaphore (bt2:make-semaphore)))
    (deftest plan-mismatch (plan 2) (ok t))"
   (lambda (system)
     (multiple-value-bind (passed screen errors report)
         (capture-run (lambda () (run system :style :quiet)) :explicit-report t)
       (let* ((lines (output-lines report))
              (total (car (last lines)))
              (failures (butlast lines))
              (arithmetic (remove-if-not (lambda (line) (search "::arithmetic" line)) failures)))
         (when total (read-run-log total))
         (ok (null passed))
         (ok (and (equal screen "") (equal errors "")))
         (ok (= 7 (length failures)))
         (ok (every (lambda (line) (eql 0 (search "ERROR " line))) failures))
         (ok (and total (eql 0 (search "TOTAL 6 tests: 0 passed, 6 failed, 0 skipped (" total))))
         (ok (and (= 2 (length arithmetic))
                  (search (format nil "~A::arithmetic > \"outer\" > \"inner\\ngroup\"" system)
                          (first arithmetic))
                  #+sbcl (search ".lisp:" (first arithmetic))
                  (search "(EQUAL (ADD X 1) 12)  X=10  (ADD X 1)=11" (first arithmetic))
                  (search "line\\nbreak" (second arithmetic))
                  (search "..." (second arithmetic))
                  (search "assertion\\ndescription" (second arithmetic))))
         (ok (some (lambda (line) (search "SIMPLE-ERROR: broken\\ncondition" line)) failures))
         (ok (some (lambda (line) (search "BROKEN-REPORT: <could not be printed>" line)) failures))
         (ok (some (lambda (line) (search "::slow: timeout 0.01s" line)) failures))
         (ok (some (lambda (line) (search "::plan-mismatch: planned 2 tests, ran 1" line)) failures)))))))

(deftest quiet-preserves-reporter-on-reload
  (call-with-fixture
   "(load (asdf:system-relative-pathname \"rove\" \"main.lisp\"))
    (deftest reload-failure (ok nil \"failure after reload\"))"
   (lambda (system)
     (multiple-value-bind (passed screen)
         (capture-run (lambda () (run system :style :quiet)))
       (let* ((lines (output-lines screen))
              (failure (first lines))
              (total (second lines)))
         (when total (read-run-log total))
         (ok (null passed))
         (ok (= 2 (length lines)) (format nil "Expected ERROR and TOTAL, got ~S" screen))
         (ok (and failure
                  (eql 0 (search (format nil "ERROR ~A::reload-failure" system) failure))
                  (search "failure after reload" failure)))
         (ok (and total (eql 0 (search "TOTAL 1 tests: 0 passed, 1 failed, 0 skipped (" total)))))))
   :preload nil))

(deftest quiet-expected-failure
  (call-with-fixture
   "(setup (skip \"later\"))
    (deftest expected (failing \"expected failure\" (ok nil)))
    (deftest good (ok t))"
   (lambda (system)
     (multiple-value-bind (spec-result spec)
         (capture-run (lambda () (run system :style :spec)) :colors nil)
       (multiple-value-bind (quiet-result quiet)
           (capture-run (lambda () (run system :style :quiet)))
         (let* ((lines (output-lines quiet))
                (total (car (last lines))))
           (when total (read-run-log total))
           (ok (and (eq t spec-result) (eq spec-result quiet-result)))
           (ok (search "All 2 tests passed." spec))
           (ok (search "1 test skipped" spec))
           (ok (= 1 (length lines)))
           (ok (and total (eql 0 (search "TOTAL 2 tests: 2 passed, 0 failed, 1 skipped (" total))))))))))

(deftest quiet-total-with-failure-and-skip
  (call-with-fixture
   "(setup (ok nil) (skip \"later\"))
    (deftest expected (failing \"expected failure\" (ok nil)))
    (deftest good-1 (ok t))
    (deftest good-2 (ok t))
    (deftest good-3 (ok t))
    (deftest good-4 (ok t))"
   (lambda (system)
     (multiple-value-bind (spec-result spec)
         (capture-run (lambda () (run system :style :spec)) :colors nil)
       (multiple-value-bind (quiet-result quiet)
           (capture-run (lambda () (run system :style :quiet)))
         (let* ((lines (output-lines quiet))
                (total (car (last lines))))
           (when total (read-run-log total))
           (ok (null spec-result))
           (ok (null quiet-result))
           (ok (search "1 of 7 tests failed" spec))
           (ok (search "1 test skipped" spec))
           (ok (= 2 (length lines)))
           (ok (eql 0 (search "ERROR setup " (first lines))))
           (ok (and total (eql 0 (search "TOTAL 7 tests: 5 passed, 1 failed, 1 skipped (" total)))
               total)))))))

(deftest quiet-snapshot-failure
  (call-with-fixture
   "(deftest snapshot-check (ok (matches \"actual\" \"old\")))"
   (lambda (system)
     (let ((name (find-symbol "SNAPSHOT-CHECK" (string-upcase system))))
       (multiple-value-bind (passed screen)
           (capture-run (lambda () (run-test name :style :quiet)))
         (let* ((lines (output-lines screen))
                (total (car (last lines))))
           (when total (read-run-log total))
           (ok (null passed))
           (ok (= 2 (length lines)))
           (ok (and total (eql 0 (search "TOTAL 1 tests: 0 passed, 1 failed, 0 skipped (" total))))))))))

#+(and sbcl unix)
(deftest quiet-log-mode
  (require "SB-POSIX")
  (call-with-fixture
   "(deftest good
      (let ((mode (uiop:symbol-call :sb-posix :stat-mode
                   (uiop:symbol-call :sb-posix :fstat
                    (sb-sys:fd-stream-fd *standard-output*)))))
        (format t \"mode=~O~%\" (logand mode #o777))
        (ok t)))"
   (lambda (system)
     (dolist (posix-p '(t nil))
       (let ((expected-mode (if posix-p #o600 #o666)))
         (dolist (style '(:quiet :jsonl))
           (dolist (cli-p '(nil t))
             (let ((mask (uiop:symbol-call :sb-posix :umask 0)))
               (unwind-protect
                    (multiple-value-bind (passed screen)
                        (capture-run
                         (lambda ()
                           (let ((*modules* (if posix-p
                                                *modules*
                                                (remove "SB-POSIX" *modules* :test #'string-equal)))
                                 (sb-ext:*module-provider-functions*
                                   (when posix-p sb-ext:*module-provider-functions*)))
                             (unless posix-p
                               (assert (handler-case (progn (require "SB-POSIX") nil)
                                         (error () t))))
                             (if cli-p
                                 (rove/cli::run-cli (list "-r" (string-downcase style) system))
                                 (run system :style style)))))
                      (ok (eql passed (if cli-p 0 t)))
                      (let* ((marker (if (eq style :quiet) "  log: " "\"log\":\""))
                             (start (search marker screen :from-end t))
                             (path (when start
                                     (let ((start (+ start (length marker))))
                                       (subseq screen start
                                               (position (if (eq style :quiet) #\Newline #\") screen :start start))))))
                        (ok (and path (probe-file path)))
                        (when (and path (probe-file path))
                          (unwind-protect
                               (progn
                                 (ok (= expected-mode (logand #o777
                                                             (uiop:symbol-call :sb-posix :stat-mode
                                                              (uiop:symbol-call :sb-posix :stat path)))))
                                 (ok (search (format nil "mode=~O" expected-mode)
                                             (uiop:read-file-string path))))
                            (delete-file path)))))
                 (uiop:symbol-call :sb-posix :umask mask))))))))))
