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
