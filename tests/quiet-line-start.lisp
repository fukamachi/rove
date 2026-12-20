(defpackage #:rove/tests/quiet-line-start
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture #:write-fixture-source #:write-fixture-definition
                #:read-cli-log))
(in-package #:rove/tests/quiet-line-start)

(defun stable-report (output)
  (with-output-to-string (stream)
    (loop for start = 0 then (1+ end)
          for end = (position #\Newline output :start start)
          for log = (search "  log: " output :start2 start :end2 end)
          for seconds = (and log (search " skipped (" output :start2 start :end2 log))
          do (write-string output stream :start start
                                         :end (if seconds (+ seconds (length " skipped")) (or log end)))
             (when end (terpri stream))
          while end)))

(defun fixture-body (outcome)
  (if (eq outcome :pass)
      "(ok t)"
      "(rove/core/stats:record rove/core/stats:*stats* (make-instance 'failed-assertion :form nil))"))

(defun check-report (output package outcome &key fixture-line unfinished-line)
  (let* ((lines (uiop:split-string output :separator '(#\Newline)))
         (records (ecase outcome
                    (:pass '("TOTAL 1 tests: 1 passed, 0 failed, 0 skipped"))
                    (:fail (list (format nil "ERROR ~A::example" (string-downcase package))
                                 "TOTAL 1 tests: 0 passed, 1 failed, 0 skipped"))
                    (:load-error '("ERROR "))
                    (:none nil)))
         (expected (append (when fixture-line (list fixture-line))
                           (when (and fixture-line unfinished-line
                                      (cddr lines) (string= (second lines) ""))
                             '(""))
                           records
                           (when (or fixture-line records) '("")))))
    (ok (= (length lines) (length expected)))
    (loop for line in lines
          for record in expected
          do (ok (if (uiop:string-prefix-p "ERROR " record)
                     (uiop:string-prefix-p record line)
                     (string= record line)))))
  (let ((fixture-prefix (when fixture-line (format nil "~A~%" fixture-line))))
    (if (and fixture-prefix (uiop:string-prefix-p fixture-prefix output))
        (subseq output (length fixture-prefix))
        output)))

#+(and sbcl unix)
(defun check-redirection (target phase outcome redirect package source output-path error-path
                          &key complete-line)
  (let ((write (when target
                 (format nil "(~A \"fixture output\" ~S)"
                         (if complete-line "write-line" "write-string") target)))
        (registry (rove/tests/cli-entry::loaded-source-registry)))
    (when (probe-file source) (delete-file source))
    (write-fixture-source
     source package
     (format nil "~@[~A~]~%~A" (and (eq phase :load) write)
             (if (eq outcome :load-error)
                 "(error \"quiet load error\")"
                 (format nil "(deftest example ~@[~A~] ~A)"
                         (and (eq phase :test) write) (fixture-body outcome)))))
    (multiple-value-bind (output errors status)
        (uiop:run-program
         (list "env" "ROVE_AGENT=1" "CLAUDECODE=1"
               (format nil "CL_SOURCE_REGISTRY=~S"
                       `(:source-registry ,@registry :ignore-inherited-configuration))
               "sh" "-c"
               (format nil "sbcl --noinform --non-interactive --eval '(require :asdf)' ~
                            --eval '(let* ((*standard-output* (make-broadcast-stream)) ~
                                          (*error-output* *standard-output*) ~
                                          (*trace-output* *standard-output*)) ~
                                      (asdf:load-system :rove/cli))' ~
                            --eval '(rove/cli:main)' --end-toplevel-options \"$1\"~A"
                       redirect)
               "quiet-lines" (namestring source) (namestring output-path) (namestring error-path))
         :output :string :error-output :string :ignore-error-status t)
      (when (probe-file output-path) (setf output (uiop:read-file-string output-path)))
      (when (probe-file error-path) (setf errors (uiop:read-file-string error-path)))
      (read-cli-log output)
      (read-cli-log errors)
      (ok (= status (ecase outcome (:pass 0) (:fail 1) (:load-error 2))))
      (let* ((split (probe-file error-path))
             (to-stderr (and split (eq target 'sb-sys:*stderr*)))
             (load-error-on-stderr (and split (eq outcome :load-error)))
             (output (stable-report output))
             (errors (stable-report errors))
             (marker (when target "fixture output"))
             (unfinished-line (and target (not complete-line))))
        (list (check-report output package (if load-error-on-stderr :none outcome)
                            :fixture-line (unless to-stderr marker)
                            :unfinished-line unfinished-line)
              (check-report errors package (if load-error-on-stderr outcome :none)
                            :fixture-line (when to-stderr marker)
                            :unfinished-line unfinished-line))))))

#+(and sbcl unix)
(deftest redirected-quiet-lines
  (call-with-cli-fixture
   (lambda (name package source output)
     (declare (ignore name))
     (let ((errors (make-pathname :type "err" :defaults source)))
       (unwind-protect
            (dolist (cases '((" 2>&1" (*terminal-io* :pass)
                              (*terminal-io* :test :fail)
                              (sb-sys:*stdout* :load :pass)
                              (sb-sys:*stderr* :test :pass))
                             (" >\"$2\" 2>&1" (sb-sys:*stdout* :fail)
                              (*terminal-io* :load :load-error)
                              (sb-sys:*stdout* :test :fail)
                              (sb-sys:*stderr* :load :fail))
                             (" >\"$2\" 2>\"$3\"" (sb-sys:*stderr* :pass)
                              (*terminal-io* :test :pass)
                              (sb-sys:*stdout* :load :load-error)
                              (sb-sys:*stderr* :test :fail))))
              (destructuring-bind (redirect (target outcome) &rest unfinished-cases) cases
                (let ((baseline
                        (testing (format nil "No bypass output ~A ~A ~A~A" nil :load outcome redirect)
                          (check-redirection nil :load outcome redirect package source output errors))))
                  (testing (format nil "Complete line on ~A ~A ~A~A" target :test outcome redirect)
                    (ok (equal (check-redirection target :test outcome redirect package
                                                   source output errors :complete-line t)
                               baseline))))
                (dolist (case unfinished-cases)
                  (destructuring-bind (target phase outcome) case
                    (testing (format nil "~A ~A ~A~A" target phase outcome redirect)
                      (check-redirection target phase outcome redirect package source output errors))))))
         (when (probe-file errors) (delete-file errors)))))))

(defvar *repl-fixture-line* nil)

(deftest quiet-lines-with-repl-prompt
  (dolist (outcome '(:pass :fail))
    (call-with-cli-fixture
     (lambda (name package source definition)
       (write-fixture-source
        source package
        (format nil "(deftest example
                       (let ((line rove/tests/quiet-line-start::*repl-fixture-line*))
                         (when line (write-line line *terminal-io*)))
                       ~A)"
                (fixture-body outcome)))
       (write-fixture-definition definition name)
       (asdf:load-asd definition)
       (asdf:load-system name)
       (let ((baseline nil))
         (dolist (scenario '(:clean :complete-line :prompt))
           (let ((fixture-line (when (eq scenario :complete-line) "fixture output"))
                 (prompt (if (eq scenario :prompt) "CL-USER> " "")))
             (multiple-value-bind (result output errors terminal)
                 (let* ((*standard-output* (make-string-output-stream))
                        (*error-output* (make-string-output-stream))
                        (*report-stream* (make-synonym-stream '*standard-output*))
                        (*rove-standard-output* nil)
                        (*rove-error-output* nil)
                        (terminal-output (make-string-output-stream))
                        (*terminal-io* (make-two-way-stream (make-string-input-stream "") terminal-output))
                        (*repl-fixture-line* fixture-line))
                   (write-string prompt *terminal-io*)
                   (let ((result (rove:run name :style :quiet)))
                     (values result
                             (get-output-stream-string *standard-output*)
                             (get-output-stream-string *error-output*)
                             (get-output-stream-string terminal-output))))
               (ok (eq (eq outcome :pass) result))
               (read-cli-log output)
               (setf output (stable-report output))
               (check-report output package outcome)
               (ok (string= errors ""))
               (ok (string= terminal (if fixture-line (format nil "~A~%" fixture-line) prompt)))
               (let ((report (list output errors)))
                 (if baseline
                     (ok (equal report baseline))
                     (setf baseline report)))))))))))
