(defpackage #:rove/tests/cli-randomize
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:read-cli-log
                #:write-fixture-source))
(in-package #:rove/tests/cli-randomize)

(defun fixture-test-names (suite)
  (loop for index from 1 to 5 collect (format nil "suite-~D-test-~D" suite index)))

(defun write-recording-suite (path package suite log)
  (write-fixture-source
   path package
   (with-output-to-string (source)
     (dolist (name (fixture-test-names suite))
       (format source "(deftest ~A
  (with-open-file (log ~S :direction :output :if-exists :append :if-does-not-exist :create)
    (write-line ~S log))
  (ok t))~%" name (namestring log) name)))))

(defun call-with-randomize-fixture (function)
  (call-with-cli-fixture
   (lambda (name package source definition)
     (let* ((directory (merge-pathnames (make-pathname :directory (list :relative name))
                                        (uiop:pathname-directory-pathname source)))
            (log (merge-pathnames "order.log" directory))
            (dependencies (loop for index from 1 to 3
                                collect (format nil "~A/suite-~D" name index))))
       (ensure-directories-exist log)
       (unwind-protect
            (progn
              (loop for dependency in dependencies
                    for index from 1
                    do (write-recording-suite (merge-pathnames (format nil "suite-~D.lisp" index)
                                                              directory)
                                              (string-upcase dependency) index log))
              (write-recording-suite (merge-pathnames (file-namestring source) directory)
                                     package 4 log)
              (with-open-file (stream definition :direction :output)
                (format stream "(asdf:defsystem ~S :class :package-inferred-system
 :pathname ~S :depends-on (~{~S ~}) :components ((:file ~S))
 :perform (test-op (op system)
            (declare (ignore op))
            (uiop:symbol-call :rove :run system)))~%"
                        name (namestring directory) dependencies name))
              (asdf:load-asd definition)
              (funcall function name (namestring definition) log))
         (dolist (dependency dependencies)
           (asdf:clear-system dependency)
           (let ((package (find-package (string-upcase dependency))))
             (when package
               (delete-package package))))
         (uiop:delete-directory-tree directory :validate t))))))

(defun recorded-order (log)
  (when (probe-file log)
    (unwind-protect (uiop:read-file-lines log)
      (delete-file log))))

(defun randomize-cli (target log &rest arguments)
  (multiple-value-bind (status output errors) (apply #'capture-cli target arguments)
    (or (read-cli-log output) (read-cli-log errors))
    (values (recorded-order log) status errors)))

(defun randomize-api (system log &rest arguments)
  (multiple-value-bind (passed results info)
      (apply #'rove:run system :style :none arguments)
    (declare (ignore results))
    (ok passed)
    (values (recorded-order log) info)))

(defun suite-blocks (order)
  (loop for tail = order then (nthcdr 5 tail)
        while tail
        collect (subseq tail 0 (min 5 (length tail)))))

(deftest cli-randomize
  (call-with-randomize-fixture
   (lambda (system target log)
     (let* ((expected-blocks (loop for suite from 1 to 4 collect (fixture-test-names suite)))
            (expected-order (apply #'append expected-blocks))
            (suite-orders nil)
            (within-suite-change nil))
       (multiple-value-bind (order status errors) (randomize-cli target log)
         (ok (= 0 status) errors)
         (ok (equal expected-order order))
         (ok (equal "" errors)))
       (ok (equal expected-order (randomize-api system log)))
       (loop for seed from 1 to 10
             do (multiple-value-bind (order status errors)
                    (randomize-cli target log "--seed" (princ-to-string seed))
                  (ok (= 0 status) errors)
                  (multiple-value-bind (api-order info) (randomize-api system log :seed seed)
                    (ok (eql seed (getf info :seed)))
                    (ok (equal order api-order)))
                  (ok (equal expected-order (sort (copy-list order) #'string<)))
                  (let* ((blocks (suite-blocks order))
                         (sorted-blocks (mapcar (lambda (block) (sort (copy-list block) #'string<))
                                                blocks)))
                    (ok (every (lambda (block) (member block expected-blocks :test #'equal))
                               sorted-blocks))
                    (push sorted-blocks suite-orders)
                    (unless (equal blocks sorted-blocks)
                      (setf within-suite-change t)))))
       (ok (< 1 (length (remove-duplicates suite-orders :test #'equal))))
       (ok within-suite-change))
     (multiple-value-bind (order info) (randomize-api system log :seed t)
       (let ((seed (getf info :seed)))
         (ok (typep seed '(integer 0)))
         (when seed
           (ok (equal order (randomize-api system log :seed seed))))))
     (multiple-value-bind (order info) (randomize-api system log :seed nil)
       (ok (equal (randomize-api system log) order))
       (ok (null (getf info :seed))))
     (ok (signals (rove:run system :seed -1) 'type-error))
     (ok (null (recorded-order log)))
     (multiple-value-bind (order status errors) (randomize-cli target log "--seed" "7")
       (ok (= 0 status) errors)
       (ok (equal order (randomize-api system log :seed 7)))
       (ok (equal order
                  '("suite-2-test-2" "suite-2-test-5" "suite-2-test-1" "suite-2-test-3"
                    "suite-2-test-4" "suite-3-test-1" "suite-3-test-4" "suite-3-test-5"
                    "suite-3-test-2" "suite-3-test-3" "suite-1-test-4" "suite-1-test-1"
                    "suite-1-test-5" "suite-1-test-3" "suite-1-test-2" "suite-4-test-5"
                    "suite-4-test-2" "suite-4-test-3" "suite-4-test-4" "suite-4-test-1"))))
     (multiple-value-bind (order status errors) (randomize-cli target log "--randomize")
       (ok (= 0 status))
       (let* ((prefix "Randomized order. Replay with --seed ")
              (lines (remove "" (uiop:split-string errors :separator '(#\Newline))
                             :test #'string=))
              (line (first lines))
              (seed (when (and line (uiop:string-prefix-p prefix line))
                      (subseq line (length prefix)))))
         (ok (= 1 (length lines)))
         (ok (and seed (typep (parse-integer seed :junk-allowed t) '(integer 0))))
         (when seed
           (multiple-value-bind (replay replay-status replay-errors)
               (randomize-cli target log "--seed" seed)
             (ok (= 0 replay-status) replay-errors)
             (ok (equal order replay))))))
     (dolist (arguments '(("--seed" "x") ("--seed" "-1") ("--seed")))
       (multiple-value-bind (order status errors) (apply #'randomize-cli target log arguments)
         (ok (= 2 status))
         (ok (null order))
         (ok (search "--seed" errors))
         (ok (not (search "Replay with --seed" errors))))))))
