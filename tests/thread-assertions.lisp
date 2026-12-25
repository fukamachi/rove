(defpackage #:rove/tests/thread-assertions
  (:use #:cl #:rove)
  (:import-from #:bordeaux-threads)
  (:import-from #:rove/tests/quiet-reporter #:call-with-fixture #:capture-run)
  (:import-from #:rove/tests/cli-entry)
  (:import-from #:rove/tests/cli-json))
(in-package #:rove/tests/thread-assertions)

#+sbcl
(defparameter *thread-apis*
  '((sb-thread:make-thread sb-thread:join-thread)
    (bt:make-thread bt:join-thread)
    (bt2:make-thread bt2:join-thread)))

#+sbcl
(defun fixture-tests (results)
  (loop for result in results
        when (typep result 'rove/core/result:test)
          append (if (rove/core/result:test-definition result)
                     (list result)
                     (fixture-tests (rove:test-results result)))))

#+sbcl
(deftest joined-worker
  (call-with-fixture
   "(deftest worker
      (sb-thread:join-thread
       (sb-thread:make-thread (lambda () (ok nil)))))"
   (lambda (system)
     (dolist (style '(:spec :dot :quiet :jsonl))
       (ok (null (capture-run (lambda () (run system :style style)))))
       (multiple-value-bind (status output errors)
           (rove/tests/cli-entry::capture-cli "-r" (string-downcase style) system)
         (declare (ignore errors))
         (ok (= 1 status))
         (case style
           (:quiet (rove/tests/cli-entry::read-cli-log output))
           (:jsonl
            (multiple-value-bind (records log)
                (rove/tests/cli-json::read-json-output output)
              (declare (ignore log))
              (ok (= 1 (rove/tests/cli-json::field (car (last records)) "failed")))))))))))

#+sbcl
(deftest failing-descendants
  (dolist (api *thread-apis*)
    (call-with-fixture
     (format nil "(deftest worker
       (~S
        (~S (lambda ()
              (~S
               (~S (lambda () (testing \"child\" (ok nil)))))))))"
             (second api) (first api) (second api) (first api))
     (lambda (system)
       (multiple-value-bind (passed results) (run system :style :none)
         (ok (null passed))
         (let* ((test (first (fixture-tests results)))
                (child (first (rove:test-results test))))
           (ok (typep test 'rove/core/result:failed-test))
           (ok (typep child 'rove/core/result:failed-test))
           (ok (= 1 (length (rove:failed-tests child))))))))))

#+sbcl
(deftest inherited-worker-context
  (call-with-fixture
   "(deftest worker
      (failing \"expected\"
        (sb-thread:join-thread
         (sb-thread:make-thread (lambda () (ok nil)))))
      (sb-thread:join-thread
       (sb-thread:make-thread
        (lambda ()
          (testing \"nested\"
            (ok (signals (error \"x\")))
            (sb-thread:join-thread
             (sb-thread:make-thread (lambda () (ok t))))))))
      (dolist (api '((bt:make-thread bt:join-thread)
                     (bt2:make-thread bt2:join-thread)))
        (funcall (second api) (funcall (first api) (lambda () (ok t))))))"
   (lambda (system)
     (ok (run system :style :none)))))

#+sbcl
(deftest worker-after-failing-block
  (dolist (api *thread-apis*)
    (call-with-fixture
     (format nil "(defvar *initial* nil)
       (defvar *late* nil)
       (deftest owner
         (let ((gate (sb-thread:make-semaphore)) (worker nil))
           (failing \"expected\"
             (ok *initial*)
             (setf worker (~S (lambda ()
                                (sb-thread:wait-on-semaphore gate)
                                (ok *late*)
                                (ok nil)))))
           (sb-thread:signal-semaphore gate)
           (~S worker)))" (first api) (second api))
     (lambda (system)
       (let* ((package (find-package (string-upcase system)))
              (initial (find-symbol "*INITIAL*" package))
              (late (find-symbol "*LATE*" package)))
         (dolist (values '((nil nil) (nil t) (t nil) (t t)))
           (setf (symbol-value initial) (first values)
                 (symbol-value late) (second values))
           (multiple-value-bind (passed results) (run system :style :none)
             (ok (eq passed (notany #'identity values)))
             (let* ((owner (first (fixture-tests results)))
                    (block (first (rove:test-results owner)))
                    (failures (rove:failed-tests block)))
               (ok (= (count t values) (length failures)))
               (ok (every (lambda (assertion)
                            (search "Expected to fail:" (rove/core/result:assertion-description assertion)))
                          failures))))))))))

#+sbcl
(deftest concurrent-workers
  (call-with-fixture
   "(defvar *fail-worker* t)
    (deftest workers
      (let ((ready (sb-thread:make-semaphore))
            (start (sb-thread:make-semaphore))
            (threads nil))
        (dotimes (i 16)
          (let ((index i))
            (push (sb-thread:make-thread
                   (lambda ()
                     (sb-thread:signal-semaphore ready)
                     (sb-thread:wait-on-semaphore start)
                     (testing (format nil \"worker ~D\" index)
                       (dotimes (j 200)
                         (ok (not (and *fail-worker* (= index 0) (= j 0))))))))
                  threads)))
        (dotimes (i 16)
          (sb-thread:wait-on-semaphore ready))
        (testing \"main\"
          (sb-thread:signal-semaphore start 16)
          (mapc #'sb-thread:join-thread threads))))
    (deftest clean (ok t))"
   (lambda (system)
     (dotimes (iteration 21)
       (let ((fail-p (< iteration 20)))
         (setf (symbol-value (find-symbol "*FAIL-WORKER*" (string-upcase system))) fail-p)
         (multiple-value-bind (passed results) (run system :style :none)
           (ok (eq passed (not fail-p)))
           (let* ((tests (fixture-tests results))
                  (workers (find "WORKERS" tests :key (lambda (test)
                                                        (symbol-name (rove:test-name test)))
                                               :test #'string=))
                  (blocks (remove-if (lambda (test)
                                       (equal "main" (rove:test-name test)))
                                     (rove:test-results workers)))
                  (assertions (mapcan (lambda (block) (copy-list (rove:test-results block))) blocks)))
             (ok (= 3200 (length assertions)))
             (ok (= (if fail-p 1 0) (count-if (lambda (assertion)
                                                (typep assertion 'rove/core/result:failed))
                                              assertions)))
             (ok (every (lambda (block)
                          (every (lambda (assertion)
                                   (equal (rove:test-name block)
                                          (car (last (rove/core/result:assertion-labels assertion)))))
                                 (rove:test-results block)))
                        blocks))
             (ok (= (if fail-p 1 0) (count-if (lambda (test)
                                                (typep test 'rove/core/result:failed))
                                              tests))))))))))

#+sbcl
(deftest late-workers
  (dolist (api *thread-apis*)
    (call-with-fixture
     (format nil "
(defvar *gate* (sb-thread:make-semaphore))
(defvar *worker*)
(defvar *join* t)
(defvar *outcome* :fail)
(deftest owner
  (setf *gate* (sb-thread:make-semaphore)
        *worker* (~S (lambda ()
                      (sb-thread:wait-on-semaphore *gate*)
                      (ecase *outcome*
                        (:fail (ok nil))
                        (:pass (ok t))
                        (:error (ok (error \"x\"))))
                      :done))))
(deftest other
  (when *join*
    (sb-thread:signal-semaphore *gate*)
    (~S *worker*))
  (ok t))" (first api) (second api))
     (lambda (system)
       (multiple-value-bind (passed results) (run system :style :none)
         (ok (null passed))
         (let ((failed (remove-if-not (lambda (test) (typep test 'rove/core/result:failed))
                                      (fixture-tests results))))
           (ok (equal '("OWNER") (mapcar (lambda (test) (symbol-name (rove:test-name test))) failed)))))
       (multiple-value-bind (status output errors)
           (rove/tests/cli-entry::capture-cli "-r" "quiet" system)
         (declare (ignore errors))
         (ok (= 1 status))
         (ok (search "::owner" output))
         (rove/tests/cli-entry::read-cli-log output))
       (let* ((package (find-package (string-upcase system)))
              (join (find-symbol "*JOIN*" package))
              (gate (find-symbol "*GATE*" package))
              (worker (find-symbol "*WORKER*" package))
              (outcome (find-symbol "*OUTCOME*" package)))
         (setf (symbol-value outcome) :pass)
         (multiple-value-bind (passed results) (run system :style :none)
           (ok passed)
           (let ((owner (find "OWNER" (fixture-tests results)
                              :key (lambda (test) (symbol-name (rove:test-name test)))
                              :test #'string=)))
             (ok (null (rove:test-results owner)))))
         (setf (symbol-value join) nil)
         (dolist (case '(:pass :fail :error))
           (setf (symbol-value outcome) case)
           (multiple-value-bind (passed results) (run system :style :none)
             (ok passed)
             (let ((stderr (make-string-output-stream))
                   (previous (sb-ext:symbol-global-value '*error-output*)))
               (unwind-protect
                    (progn
                      (setf (sb-ext:symbol-global-value '*error-output*) stderr)
                      (sb-thread:signal-semaphore (symbol-value gate))
                      (ok (eq :done (funcall (second api) (symbol-value worker)))))
                 (setf (sb-ext:symbol-global-value '*error-output*) previous))
               (let ((warning (get-output-stream-string stderr)))
                 (ok (if (eq case :pass)
                         (zerop (length warning))
                         (search "OWNER" warning)))))
             (let ((tests (fixture-tests results)))
               (ok (every #'rove/core/result:passedp tests))
               (ok (equal '(0 1) (mapcar (lambda (test) (length (rove:test-results test)))
                                         tests)))))))))))

#+sbcl
(deftest nested-worker-run
  (call-with-fixture
   "(deftest inner
      (sb-thread:join-thread (sb-thread:make-thread (lambda () (ok nil)))))
    (deftest outer
      (ok (null (run-test 'inner :style :none)))
      (ok (null (run-tests '(inner) :style :none)))
      (let ((rove/core/suite/package::*test-filter*
              (lambda (name &optional suite)
                (declare (ignore suite))
                (eq name 'inner))))
        (ok (null (run-suite (symbol-package 'inner) :style :none))))
      (failing \"nested failure\"
        (ok (run-test 'inner :style :none))))"
   (lambda (system)
     (ok (run-test (find-symbol "OUTER" (string-upcase system)) :style :none)))))

#+sbcl
(deftest independent-reporters
  (call-with-fixture
   "(defvar *ready* (sb-thread:make-semaphore))
    (defvar *start* (sb-thread:make-semaphore))
    (defun worker (value)
      (sb-thread:join-thread
       (sb-thread:make-thread
        (lambda ()
          (sb-thread:signal-semaphore *ready*)
          (sb-thread:wait-on-semaphore *start*)
          (ok value)))))
    (deftest good (worker t))
    (deftest bad (worker nil))
    (deftest own-reporter
      (let ((reporter (rove/reporter::make-reporter :none)))
        (sb-thread:join-thread
         (sb-thread:make-thread
          (lambda ()
            (let ((rove/core/stats:*stats* reporter))
              (ok nil)))))
        (ok (not (rove/core/stats:passedp reporter)))))"
   (lambda (system)
     (let* ((package (find-package (string-upcase system)))
            (good (find-symbol "GOOD" package))
            (bad (find-symbol "BAD" package))
            (ready (symbol-value (find-symbol "*READY*" package)))
            (start (symbol-value (find-symbol "*START*" package)))
            (first (sb-thread:make-thread (lambda () (run-test good :style :none))))
            (second (sb-thread:make-thread (lambda () (run-test bad :style :none)))))
       (sb-thread:wait-on-semaphore ready)
       (sb-thread:wait-on-semaphore ready)
       (sb-thread:signal-semaphore start 2)
       (ok (sb-thread:join-thread first))
       (ok (null (sb-thread:join-thread second)))
       (ok (run-test (find-symbol "OWN-REPORTER" package) :style :none))))))

#+sbcl
(deftest unfinished-worker-block
  (call-with-fixture
   "(defvar *recorded* (sb-thread:make-semaphore))
    (defvar *finish* (sb-thread:make-semaphore))
    (defvar *worker*)
    (deftest owner
      (setf *worker*
            (sb-thread:make-thread
             (lambda ()
               (testing \"worker block\"
                 (ok nil)
                 (sb-thread:signal-semaphore *recorded*)
                 (sb-thread:wait-on-semaphore *finish*)))))
      (sb-thread:wait-on-semaphore *recorded*))"
   (lambda (system)
     (let ((package (find-package (string-upcase system))))
       (unwind-protect
            (ok (null (run system :style :none)))
         (sb-thread:signal-semaphore (symbol-value (find-symbol "*FINISH*" package)))
         (sb-thread:join-thread (symbol-value (find-symbol "*WORKER*" package))))))))

#+sbcl
(deftest late-failure-after-owner-failed
  (call-with-fixture
   "(defvar *start* (sb-thread:make-semaphore))
    (defvar *thread*)
    (deftest owner
      (ok nil)
      (setf *start* (sb-thread:make-semaphore)
            *thread* (sb-thread:make-thread
                      (lambda () (sb-thread:wait-on-semaphore *start*) (ok nil)))))
    (deftest other
      (sb-thread:signal-semaphore *start*)
      (sb-thread:join-thread *thread*)
      (ok t))"
   (lambda (system)
     (multiple-value-bind (status output errors)
         (rove/tests/cli-entry::capture-cli "-r" "quiet" system)
       (declare (ignore errors))
       (ok (= 1 status))
       (ok (= 2 (rove/tests/cli-entry::cli-failure-lines output)))
       (rove/tests/cli-entry::read-cli-log output))
     (multiple-value-bind (status output errors)
         (rove/tests/cli-entry::capture-cli "-r" "jsonl" system)
       (declare (ignore errors))
       (ok (= 1 status))
       (multiple-value-bind (records log)
           (rove/tests/cli-json::read-json-output output)
         (declare (ignore log))
         (ok (equal '("fail" "fail" "total") (rove/tests/cli-json::record-types records)))
         (ok (every (lambda (record)
                      (equal "owner" (rove/tests/cli-json::field record "test")))
                    (butlast records))))))))
