(defpackage #:rove/tests/cli-target-lisp
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-target
                #:call-with-target-project
                #:invoke-cli
                #:*events*
                #:*pass*))
(in-package #:rove/tests/cli-target-lisp)

(defvar *file-loads* 0)

(deftest system-lisp-target
  (dolist (inferred-p '(nil t))
    (loop for *pass* in '(t nil)
          for explicit-p in '(nil t)
          do (call-with-target-project
              inferred-p
              (lambda (system foo bar)
                (declare (ignore bar))
                (let ((root (asdf:system-source-directory system))
                      (*file-loads* 0)
                      (*events* nil))
                  (with-open-file (stream (merge-pathnames "tests/foo.lisp" root)
                                          :direction :output :if-exists :append)
                    (format stream "~%(incf rove/tests/cli-target-lisp::*file-loads*)~%"))
                  (with-open-file (stream (merge-pathnames "tests/bar.lisp" root)
                                          :direction :output :if-exists :append)
                    (format stream "~%(in-package ~S)~%(deftest other-file (ok nil))~%"
                            (string-upcase foo)))
                  (uiop:with-current-directory (root)
                    (multiple-value-bind (status output errors)
                        (apply #'invoke-cli "tests/foo.lisp"
                               (when explicit-p (list "--system" system)))
                      (declare (ignore output))
                      (ok (= (if *pass* 0 1) status) errors)))
                  (ok (equal '(:setup :before :one :after :before :foo :after
                               :before :add :after :before :after :teardown)
                             (reverse *events*)))
                  (ok (= 1 *file-loads*))))))))

(deftest system-lisp-target-load-error
  (dolist (failed-assertion-p '(nil t))
    (call-with-target-project
     nil
     (lambda (system foo bar)
       (declare (ignore foo bar))
       (let* ((root (asdf:system-source-directory system))
              (source (merge-pathnames "tests/foo.lisp" root))
              (reason "project fixture cannot be loaded"))
         (with-open-file (stream source :direction :output :if-exists :append)
           (when failed-assertion-p
             (format stream "~%(ok nil)~%"))
           (format stream "~%(error ~S)~%" reason))
         (uiop:with-current-directory (root)
           (multiple-value-bind (status output errors)
               (invoke-cli "tests/foo.lisp")
             (declare (ignore output))
             (ok (= (if failed-assertion-p 1 2) status) errors)
             (ok (search reason errors)))))))))

(deftest explicit-local-system-lisp-target
  (call-with-target-project
   nil
   (lambda (system foo bar)
     (declare (ignore foo bar))
     (let ((root (asdf:system-source-directory system))
           (primary (asdf:primary-system-name system))
           (*events* nil)
           (*pass* t))
       (asdf:clear-system system)
       (asdf:clear-system primary)
       (uiop:with-current-directory (root)
         (multiple-value-bind (status output errors)
             (invoke-cli "tests/foo.lisp" "--system" system)
           (declare (ignore output))
           (ok (= 0 status) errors))
         (ok (= 1 (count :one *events*))))))))

(deftest top-level-plan
  (dolist (input '((5 1) (1 1) (nil 1) (0 1) (1 2) (2 2)))
    (destructuring-bind (plan count) input
      (dolist (kind '(:file :owned-file :system :asd :list :list-system))
        (dolist (reporter (if (member kind '(:file :owned-file :list :list-system))
                              '("quiet" "spec" "dot" "jsonl")
                              '("quiet" "spec" "dot" "jsonl" "junit")))
          (rove/tests/cli-entry::call-with-cli-fixture
           (lambda (name package source definition)
             (rove/tests/cli-entry::write-fixture-source
              source package
              (with-output-to-string (stream)
                (when plan (format stream "(plan ~D)~%" plan))
                (dotimes (index count)
                  (format stream "(deftest good-~D (ok t))~%" index))))
             (unless (member kind '(:file :list))
               (rove/tests/cli-entry::write-fixture-definition definition name)
               (asdf:load-asd definition))
             (let* ((target (case kind
                              ((:system :list-system) name)
                              (:asd (namestring definition))
                              (otherwise (namestring source))))
                    (actual (if (member kind '(:system :asd)) 1 count))
                    (mismatch-p (and plan (/= plan actual) (not (member kind '(:list :list-system))))))
               (multiple-value-bind (status output errors)
                   (apply #'invoke-cli target "-r" reporter "--disable-colors"
                          (case kind
                            (:owned-file (list "--system" name))
                            ((:list :list-system) (list "--list"))))
                 (ok (= (if mismatch-p 1 0) status)
                     (format nil "~A ~A plan ~A: ~A ~A" kind reporter plan output errors))
                 (when mismatch-p
                   (if (string= reporter "jsonl")
                       (let ((records (rove/tests/cli-json::read-json-output output)))
                         (ok (equal '("plan-mismatch" "total")
                                    (rove/tests/cli-json::record-types records)))
                         (ok (eql plan (rove/tests/cli-json::field (first records) "planned")))
                         (ok (eql actual (rove/tests/cli-json::field (first records) "actual")))
                         (ok (eq :false (rove/tests/cli-json::field (second records) "ok"))))
                       (ok (search (format nil "planned ~D tests, ran ~D" plan actual)
                                   (concatenate 'string output errors) :test #'char-equal)))))))))))))

(deftest delegated-top-level-plan
  (dolist (plan '(1 5))
    (dolist (by-file '(nil t))
      (dolist (reporter '("quiet" "spec" "dot" "jsonl" "junit"))
        (rove/tests/cli-entry::call-with-cli-fixture
         (lambda (name package source definition)
           (rove/tests/cli-entry::write-fixture-source
            source package (format nil "(plan ~D) (deftest good (ok t))" plan))
           (rove/tests/cli-entry::write-delegating-fixture-definition
            definition name (concatenate 'string name "/tests") nil)
           (asdf:load-asd definition)
           (multiple-value-bind (status output errors)
               (invoke-cli (if by-file (namestring definition) name)
                           "-r" reporter "--disable-colors")
             (ok (= (if (= plan 1) 0 1) status) (concatenate 'string output errors))
             (when (= plan 5)
               (if (string= reporter "jsonl")
                   (let ((records (rove/tests/cli-json::read-json-output output)))
                     (ok (eql 1 (rove/tests/cli-json::field (first records) "actual"))))
                   (ok (search "planned 5 tests, ran 1" output :test #'char-equal)))))))))))

(deftest sibling-top-level-plan
  (dolist (plan '(nil 1 5))
    (dolist (explicit-p '(nil t))
      (dolist (reporter '("quiet" "spec" "dot" "jsonl"))
        (call-with-target-project
         nil
         (lambda (system foo bar)
           (let ((root (asdf:system-source-directory system)))
             (with-open-file (stream (merge-pathnames "tests/foo.lisp" root)
                                     :direction :output :if-exists :supersede)
               (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%"
                       (string-upcase foo) (string-upcase foo))
               (when plan (format stream "(plan ~D)~%" plan))
               (write-line "(deftest good (ok t))" stream)
               (unless plan (write-line "(deftest other (ok t))" stream)))
             (with-open-file (stream (merge-pathnames "tests/bar.lisp" root)
                                     :direction :output :if-exists :supersede)
               (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%"
                       (string-upcase bar) (string-upcase bar))
               (format stream "(plan ~D) (deftest good (ok t))~%"
                       (if (eql plan 1) 5 1)))
             (uiop:with-current-directory (root)
               (multiple-value-bind (status output errors)
                   (apply #'invoke-cli "tests/foo.lisp" "-r" reporter "--disable-colors"
                          (when explicit-p (list "--system" system)))
                 (ok (= (if (eql plan 5) 1 0) status) (concatenate 'string output errors))
                 (when (eql plan 5)
                   (if (string= reporter "jsonl")
                       (let ((records (rove/tests/cli-json::read-json-output output)))
                         (ok (eql 5 (rove/tests/cli-json::field (first records) "planned")))
                         (ok (eql 1 (rove/tests/cli-json::field (first records) "actual"))))
                       (ok (search "planned 5 tests, ran 1" output :test #'char-equal)))))))))))))
