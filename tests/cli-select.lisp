(defpackage #:rove/tests/cli-select
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:read-cli-log
                #:write-fixture-definition
                #:write-fixture-source)
  (:import-from #:rove/tests/cli-json
                #:field
                #:json-cli
                #:read-json-output
                #:record-types))
(in-package #:rove/tests/cli-select)

(defvar *visited* nil)

(defun select-cli (&rest arguments)
  (multiple-value-bind (status output errors) (apply #'capture-cli arguments)
    (or (read-cli-log output) (read-cli-log errors))
    (values status output errors)))

(deftest selection-is-local-to-cli-dispatch
  (call-with-cli-fixture
   (lambda (inner-name inner-package inner-source inner-definition)
     (write-fixture-definition inner-definition inner-name)
     (write-fixture-source inner-source inner-package
                           "(deftest inner
                              (push :inner rove/tests/cli-select::*visited*)
                              (ok t))")
     (asdf:load-asd inner-definition)
     (call-with-cli-fixture
      (lambda (name package source definition)
        (asdf:load-system inner-name)
        (write-fixture-source
         source package
         (format nil "(deftest skipped (ok nil))
                      (deftest (outer :marks :selected)
                        (let ((inner (find-symbol \"INNER\" ~S)))
                          (ok (rove:run ~S :style :none))
                          (ok (rove:run-test inner :style :none))
                          (ok (rove:run-tests (list inner) :style :none))))"
                 inner-package inner-name))
        (write-fixture-definition
         definition name
         `(let ((outer (find-symbol "OUTER" ,package))
                (skipped (find-symbol "SKIPPED" ,package)))
            (rove:run ,name)
            (rove:run-test skipped)
            (rove:run-test outer)
            (rove:run-tests (list skipped outer))))
        (let ((*visited* nil))
          (ok (= 0 (select-cli (namestring definition) "--marks" ":selected")))
          (ok (equal (make-list 9 :initial-element :inner) *visited*))))))))

(deftest cli-select
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-definition definition name `(assert (rove:run ,name)))
     (write-fixture-source
      source package
      "(write-line \"load marker\")
       (deftest (first-test :marks :fast)
         (push :first rove/tests/cli-select::*visited*) (ok t))
       (deftest (second-test :marks :slow)
         (push :second rove/tests/cli-select::*visited*) (ok t))")
     (asdf:load-asd definition)
     (dolist (target (list name (namestring source) (namestring definition)))
       (let ((*visited* nil))
         (multiple-value-bind (status output errors)
             (select-cli target "--list" "--marks" ":fast")
           (ok (= 0 status))
           (ok (equal output (format nil "~A::first-test~%" name)))
           (ok (equal "" errors))
           (ok (null *visited*)))
         (ok (= 0 (select-cli target "--marks" ":slow")))
         (ok (equal '(:second) *visited*))
         (ok (= 2 (select-cli target "--marks" ":missing")))
         (ok (equal '(:second) *visited*))))
     (dotimes (shard 2)
       (let* ((*visited* nil)
              (expected
                (progn
                  (let ((*report-stream* (make-broadcast-stream)))
                    (rove:run name :marks '(or :fast :slow) :shard shard :shards 2))
                  *visited*)))
         (setf *visited* nil)
         (ok (= (if expected 0 2)
                (select-cli name "--marks" "(or :fast :slow)"
                                 "--shard" (format nil "~D/2" shard))))
         (ok (equal expected *visited*))))
     (dolist (expression '("nil" "t"))
       (let ((*visited* nil))
         (ok (= 0 (select-cli name "--marks" expression)))
         (ok (equal '(:second :first) *visited*))))
     (multiple-value-bind (status records) (json-cli name "--list" "--shard" "0/1")
       (ok (= 0 status))
       (ok (equal '("test" "test" "total") (record-types records))))))
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore definition))
     (write-fixture-source
      source package
      "(deftest blocked (bt2:wait-on-semaphore (bt2:make-semaphore)))
       (deftest (override :timeout 0.04)
         (bt2:wait-on-semaphore (bt2:make-semaphore)))")
     (let ((rove:*default-test-timeout* 1)
           (arguments (list (namestring source) "--timeout" "0.02" "--durations" "1")))
       (multiple-value-bind (status output) (apply #'select-cli arguments)
         (ok (= 1 status))
         (let ((lines (uiop:split-string output :separator '(#\Newline)))
               (duration (search "DURATION " output))
               (total (search "TOTAL " output)))
           (ok (member (format nil "ERROR ~A::blocked: timeout 0.02s" name) lines :test #'equal))
           (ok (member (format nil "ERROR ~A::override: timeout 0.04s" name) lines :test #'equal))
           (ok (search "TOTAL 2 tests: 0 passed, 2 failed" output))
           (ok (= 1 (count-if (lambda (line) (uiop:string-prefix-p "DURATION " line)) lines)))
           (ok (and duration total (< duration total)))))
       (multiple-value-bind (status records) (apply #'json-cli arguments)
         (ok (= 1 status))
         (ok (equal '("timeout" "timeout" "duration" "total") (record-types records)))
         (dolist (expected '(("blocked" . " 0.02)") ("override" . " 0.04)")))
           (let ((record (find (car expected) (subseq records 0 2)
                               :key (lambda (record) (field record "test")) :test #'equal)))
             (ok (and record (search (cdr expected) (field record "form"))))))
         (ok (realp (field (third records) "seconds")))
         (ok (eql 0 (field (fourth records) "passed")))
         (ok (eql 2 (field (fourth records) "failed")))))))
  (call-with-cli-fixture
   (lambda (name package source definition)
     (write-fixture-definition definition name `(rove:run ,name) `(rove:run ,name))
     (write-fixture-source source package "(deftest repeated (testing \"nested\" (ok t)))")
     (multiple-value-bind (status records)
         (json-cli (namestring definition) "--durations" "9")
       (ok (= 0 status))
       (ok (equal '("duration" "total") (record-types records)))
       (ok (equal "repeated" (field (first records) "test"))))
     (multiple-value-bind (status records)
         (json-cli (namestring source) "--durations" "0")
       (ok (= 0 status))
       (ok (equal '("total") (record-types records))))))
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source source package "(deftest #:uninterned (ok t))")
     (multiple-value-bind (status records)
         (json-cli (namestring source) "--list")
       (ok (= 0 status))
       (ok (equal '("test" "total") (record-types records)))
       (ok (equal (string-downcase package) (field (first records) "package"))))))

  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore name definition))
     (write-fixture-source source package "(deftest (passes :marks :fast) (ok t))")
     (let ((*visited* nil))
       (dolist (arguments '(("--marks") ("--marks" "") ("--marks" "(not)")
                            ("--marks" "#.(push :fast rove/tests/cli-select::*visited*)")
                            ("--marks" ":fast extra")
                            ("--marks" "fast") ("--marks" "\"fast\"")
                            ("--marks" "(or :fast \"slow\")")
                            ("--shard" "1") ("--shard" "0/2/3") ("--shard" "0 /1") ("--shard" "1/1")
                            ("--timeout" "0") ("--timeout" "x") ("--timeout" "1 2")
                            ("--durations" "-1") ("--durations" "1x")))
         (multiple-value-bind (status output errors)
             (apply #'select-cli (namestring source) arguments)
           (ok (= 2 status))
           (ok (equal "" output))
           (ok (and (uiop:string-prefix-p "ERROR " errors)
                    (= 1 (count #\Newline errors))))))
       (ok (null *visited*))))))

(deftest durations-limit-and-order
  (let ((durations (make-hash-table :test 'eq)))
    (setf (gethash :first durations) '(1000 "fixture" . "first")
          (gethash :second durations) '(2000 "fixture" . "second")
          (gethash :third durations) '(3000 "fixture" . "third"))
    (let ((ordered (rove/core/run::ordered-durations durations 2 #'rove/cli::qualified-label)))
      (ok (equal (format nil "DURATION fixture::third 3.000s~%DURATION fixture::second 2.000s~%")
                 (with-output-to-string (stream)
                   (rove/cli::emit-durations nil stream ordered))))
      (let ((records
              (read-json-output
               (with-output-to-string (stream)
                 (rove/cli::emit-durations (rove/reporter/jsonl::make-jsonl-invocation stream)
                                           stream ordered)))))
        (ok (equal '("duration" "duration") (record-types records)))
        (ok (equal '("third" "second") (mapcar (lambda (record) (field record "test")) records)))
        (ok (equal '(3 2) (mapcar (lambda (record) (field record "seconds")) records)))))))
