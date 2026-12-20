(defpackage #:rove/tests/system-hooks
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:read-cli-log))
(in-package #:rove/tests/system-hooks)

(defvar *events* nil)
(defvar *binding* nil)
(defvar *around-mode* nil)
(defvar *fail-setup* nil)
(defvar *fail-package-setup* nil)
(defvar *nested* nil)
(defvar *fail-teardown* nil)
(defvar *exit-test* nil)
(defvar *failing-test-hooks* nil)

(define-condition fixture-error (error) ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "Fixture setup failed" stream))))

(defun around-body (run)
  (ecase *around-mode*
    ((nil) (funcall run))
    (:skip nil)
    (:twice (funcall run) (handler-case (funcall run) (error () nil)))
    (:swallow (handler-case (funcall run) (fixture-error () nil)))))

(defun setup-body ()
  (record-event :system-setup)
  (when *fail-setup* (error 'fixture-error)))

(defun teardown-body (scope)
  (when (eq scope :system)
    (record-event :system-teardown))
  (when (eq *fail-teardown* scope)
    (record-event :failing-teardown)
    (error "Fixture ~A teardown failed" scope)))

(defun record-event (name)
  (push (list name *binding*) *events*))

(defun test-hook-body (hook)
  (when *failing-test-hooks*
    (record-event hook)
    (when (member hook *failing-test-hooks*)
      (error "Fixture ~A failed" hook))))

(defun hook-form (stream form system body)
  (format stream "(rove:~A ~S ~A)~%" form system body))

(defun write-hooks (stream system binding)
  (hook-form stream "SYSTEM-AROUND" system "(run) (declare (ignore run)) (error \"Obsolete around\")")
  (hook-form stream "SYSTEM-SETUP" system "(error \"Obsolete setup\")")
  (hook-form stream "SYSTEM-TEARDOWN" system "(error \"Obsolete teardown\")")
  (hook-form stream "SYSTEM-AROUND" system
             (format nil "(run) (rove/tests/system-hooks::record-event :enter)
                          (let ((rove/tests/system-hooks::*binding* ~S))
                            (unwind-protect (rove/tests/system-hooks::around-body run)
                              (rove/tests/system-hooks::record-event :leave)))"
                     binding))
  (hook-form stream "SYSTEM-SETUP" system "(rove/tests/system-hooks::setup-body)")
  (hook-form stream "SYSTEM-TEARDOWN" system "(rove/tests/system-hooks::teardown-body :system)"))

(defun write-test-package (stream package test &optional hook-package)
  (format stream "(defpackage ~S (:use #:cl #:rove)~@[ (:import-from ~S)~])~%(in-package ~S)~%"
          package hook-package package)
  (write-string "(setup
                   (rove/tests/system-hooks::record-event :setup)
                   (when rove/tests/system-hooks::*fail-package-setup*
                     (error 'rove/tests/system-hooks::fixture-error)))" stream)
  (write-string "
                 (teardown
                   (when rove/tests/system-hooks::*fail-teardown*
                     (rove/tests/system-hooks::teardown-body :package)))" stream)
  (format stream "~%(deftest ~A (rove/tests/system-hooks::record-event ~S)" (symbol-name test) test)
  (when (eq test :sample)
    (write-string "
                   (when rove/tests/system-hooks::*exit-test*
                     (throw 'rove/tests/system-hooks::fixture-exit :from-test))
                   (when rove/tests/system-hooks::*nested*
                     (run-test 'nested :style :none)
                     (run-tests '(nested) :style :none)) (ok t))
                 (deftest nested (rove/tests/system-hooks::record-event :nested)" stream))
  (write-string " (ok t))" stream)
  (when (eq test :sample)
    (write-string "
                 (each-setup (rove/tests/system-hooks::test-hook-body :each-setup))
                 (each-teardown (rove/tests/system-hooks::test-hook-body :each-teardown))
                 (defhook :after (rove/tests/system-hooks::test-hook-body :after))" stream)))

(defun call-with-hook-project (inferred-p function &key subsystem-p (hooks-p t))
  (call-with-cli-fixture
   (lambda (name package source definition)
     (declare (ignore package source))
     (let* ((root (uiop:ensure-directory-pathname (make-pathname :type nil :defaults definition)))
            (definition (make-pathname :directory (pathname-directory root) :defaults definition))
            (system (concatenate 'string name "/tests"))
            (hooks (concatenate 'string system "/hooks"))
            (first (concatenate 'string system "/first"))
            (second (concatenate 'string system "/second"))
            (delegated (concatenate 'string name "/delegated"))
            (independent (concatenate 'string name "/independent")))
       (unwind-protect
            (progn
              (with-open-file (stream (ensure-directories-exist definition) :direction :output)
                (if inferred-p
                    (format stream "(asdf:defsystem ~S :class :package-inferred-system :depends-on (~S ~S))~%"
                            system first second)
                    (format stream "(asdf:defsystem ~S :depends-on (~S) :serial t
                                     :components ((:file ~S) (:file ~S) (:file ~S)))~%"
                            system "rove" "tests/hooks" "tests/first" "tests/second"))
                (format stream "(asdf:defsystem ~S~A :in-order-to ((asdf:test-op (asdf:test-op ~S))))~%
                                (asdf:defsystem ~S :perform (asdf:test-op (op component)
                                  (declare (ignore op component)) (uiop:symbol-call :rove :run ~S)))~%"
                        name (if inferred-p " :class :package-inferred-system" "")
                        delegated delegated system)
                (format stream "(asdf:defsystem ~S :components ((:file ~S)))~%" independent "independent"))
              (with-open-file (stream (ensure-directories-exist (merge-pathnames "tests/hooks.lisp" root))
                                      :direction :output)
                (format stream "(defpackage ~S (:use #:cl #:rove))~%(in-package ~S)~%"
                        (string-upcase hooks) (string-upcase hooks))
                (when hooks-p (write-hooks stream system :parent)))
              (with-open-file (stream (merge-pathnames "tests/first.lisp" root) :direction :output)
                (write-test-package stream (string-upcase first) :sample
                                    (when inferred-p (string-upcase hooks)))
                (when subsystem-p (write-hooks stream first :subsystem)))
              (with-open-file (stream (merge-pathnames "tests/second.lisp" root) :direction :output)
                (write-test-package stream (string-upcase second) :second
                                    (when inferred-p (string-upcase hooks))))
              (asdf:load-asd definition)
              (funcall function system first second root name))
         (dolist (system (list first second hooks independent delegated system))
           (asdf:clear-system system)
           (when (find-package (string-upcase system))
             (delete-package (find-package (string-upcase system)))))
         (uiop:delete-directory-tree root :validate t))))))

(defun cli-status (&rest arguments)
  (multiple-value-bind (status output errors) (apply #'capture-cli arguments)
    (or (read-cli-log output) (read-cli-log errors))
    (values status errors)))

(defun system-events (binding &rest events)
  (append '((:enter nil))
          (mapcar (lambda (name) (list name binding))
                  (append '(:system-setup) events '(:system-teardown :leave)))))

(defun assert-events (expected function)
  (let ((*events* nil))
    (funcall function)
    (assert (equal expected (reverse *events*)) ()
            "Expected ~S, received ~S" expected (reverse *events*))))

(defun check-cli-events (expected &rest args)
  (assert-events expected
                 (lambda ()
                   (multiple-value-bind (status errors) (apply #'cli-status args)
                     (assert (= 0 status) () "~S: ~A" args errors)))))

(setup
  (dolist (inferred-p '(nil t))
    (call-with-hook-project
     inferred-p
     (lambda (system first second root delegated)
       (uiop:with-current-directory (root)
         (let ((all (system-events :parent :setup :sample :nested :setup :second))
               (first-tests (system-events :parent :setup :sample :nested))
               (one (system-events :parent :setup :sample))
               (target (concatenate 'string first "::sample")))
           (check-cli-events all system)
           (check-cli-events all delegated)
           (check-cli-events first-tests first "--system" system)
           (check-cli-events first-tests "tests/first.lisp" "--system" system)
           (check-cli-events one target "--system" system)
           (check-cli-events nil system "--list")
           (when inferred-p
             (assert-events all (lambda () (assert (run system :style :none)))))
           (assert-events first-tests
                          (lambda () (assert (run-suite (string-upcase first) :style :none))))
           (let ((sample (find-symbol "SAMPLE" (string-upcase first)))
                 (other (find-symbol "SECOND" (string-upcase second))))
             (assert-events one (lambda () (assert (run-test sample :style :none))))
             (assert-events one (lambda () (assert (run-tests (list sample) :style :none))))
             (assert-events (system-events :parent :setup :sample :setup :second)
                            (lambda () (assert (run-tests (list sample other) :style :none))))
             (let ((*nested* t))
               (assert-events (system-events :parent :setup :sample :nested :nested)
                              (lambda () (assert (run-test sample :style :none))))))))))))

(deftest multiple-package-targets-share-system-hooks
  (call-with-hook-project
   t
   (lambda (system first second root delegated)
     (declare (ignore delegated))
     (uiop:with-current-directory (root)
       (let ((*events* nil))
         (ok (= 0 (cli-status (concatenate 'string first "::sample")
                              (concatenate 'string second "::second"))))
         (ok (equal (system-events :parent :setup :sample :setup :second)
                    (reverse *events*))))
       (let ((*events* nil))
         (ok (run (list first second) :style :none))
         (ok (equal (system-events :parent :setup :sample :nested :setup :second)
                    (reverse *events*))))
       (let ((*events* nil))
         (ok (run (list system second) :style :none))
         (ok (equal (system-events :parent :setup :sample :nested :setup :second :setup :second)
                    (reverse *events*))))))))

(defun run-error (function)
  (handler-case (progn (funcall function) nil)
    (error (condition) condition)))

(deftest teardown-errors
  (call-with-hook-project
   t
   (lambda (system first second root delegated)
     (declare (ignore first second delegated))
     (uiop:with-current-directory (root)
       (dolist (*fail-teardown* '(:system :package))
         (let ((message (format nil "Fixture ~A teardown failed" *fail-teardown*)))
           (dolist (setup-fails '(nil t))
             (let ((*fail-setup* (and setup-fails (eq *fail-teardown* :system)))
                   (*fail-package-setup* (and setup-fails (eq *fail-teardown* :package)))
                   (rove/core/suite:*rove-error-output* nil)
                   (*error-output* (make-string-output-stream))
                   (*events* nil))
               (let ((condition (run-error (lambda () (run system :style :none)))))
                 (ok (if setup-fails
                         (typep condition 'fixture-error)
                         (string= message (princ-to-string condition)))))
               (ok (= 1 (count :failing-teardown *events* :key #'first)))
               (ok (eq setup-fails
                       (not (null (search message (get-output-stream-string *error-output*))))))
               (setf *events* nil)
               (multiple-value-bind (status errors) (cli-status system)
                 (ok (= 2 status))
                 (let ((error-record (find-if (lambda (line) (uiop:string-prefix-p "ERROR " line))
                                              (uiop:split-string errors :separator '(#\Newline)))))
                   (ok (and error-record
                            (search (if setup-fails "Fixture setup failed" message) error-record))))
                 (ok (search message errors))
                 (ok (= 1 (count :failing-teardown *events* :key #'first))))))
           (let ((*exit-test* t)
                 (rove/core/suite:*rove-error-output* nil)
                 (*error-output* (make-string-output-stream))
                 (*events* nil))
             (ok (eq :from-test
                     (catch 'fixture-exit
                       (run-error (lambda () (run system :style :none))))))
             (ok (= 1 (count :failing-teardown *events* :key #'first)))
             (ok (search message (get-output-stream-string *error-output*))))))))))

(defun fixture-message-count (output)
  (loop with marker = "Fixture "
        for start = 0 then (+ position (length marker))
        for position = (search marker output :start2 start)
        while position
        count position))

(deftest per-test-cleanup-errors
  (call-with-hook-project
   t
   (lambda (system first second root delegated)
     (declare (ignore first second delegated))
     (uiop:with-current-directory (root)
       (dolist (*failing-test-hooks* '((:each-setup :each-teardown)
                                      (:each-setup :after)
                                      (:each-teardown :after)
                                      (:each-teardown)
                                      (:after)))
         (destructuring-bind (primary &optional secondary) *failing-test-hooks*
           (let ((message (format nil "Fixture ~A failed" primary))
                 (secondary-message (when secondary
                                      (format nil "Fixture ~A failed" secondary)))
                 (events (apply #'system-events :parent
                                :setup :each-setup
                                (append (unless (eq primary :each-setup) '(:sample))
                                        '(:each-teardown :after))))
                 (rove/core/suite:*rove-error-output* nil)
                 (*error-output* (make-string-output-stream)))
             (assert-events events
                            (lambda ()
                              (let ((condition (run-error (lambda () (run system :style :none)))))
                                (ok (string= message (princ-to-string condition))))))
             (let ((errors (get-output-stream-string *error-output*)))
               (ok (= (if secondary 1 0) (fixture-message-count errors)))
               (when secondary-message
                 (ok (search secondary-message errors))))
             (assert-events events
                            (lambda ()
                              (multiple-value-bind (status errors) (cli-status system)
                                (ok (= 2 status))
                                (let* ((lines (uiop:split-string errors :separator '(#\Newline)))
                                       (error-record (find-if (lambda (line)
                                                                (uiop:string-prefix-p "ERROR " line))
                                                              lines)))
                                  (ok (and error-record (search message error-record)))
                                  (ok (= (if secondary 2 1) (fixture-message-count errors)))
                                  (when secondary-message
                                    (ok (some (lambda (line)
                                                (and (not (uiop:string-prefix-p "ERROR " line))
                                                     (search secondary-message line)))
                                              lines))))))))))))))

(deftest system-around-errors-and-cleanup
  (call-with-hook-project
   nil
   (lambda (system first second root delegated)
     (declare (ignore first second root delegated))
     (dolist (*around-mode* '(:skip :twice :swallow))
       (let ((*events* nil)
             (*fail-setup* (eq *around-mode* :swallow)))
         (let ((condition (run-error (lambda () (run system :style :none)))))
           (ok (and condition (search system (princ-to-string condition)))))
         (ok (= (if (eq *around-mode* :twice) 1 0)
                (count :sample *events* :key #'first)))
         (ok (= (if (eq *around-mode* :skip) 0 1)
                (count :system-teardown *events* :key #'first)))))
     (loop for (*fail-setup* *fail-package-setup*) in '((t nil) (nil t))
           do (assert-events
               (if *fail-setup* (system-events :parent) (system-events :parent :setup))
               (lambda ()
                 (ok (typep (run-error (lambda () (run system :style :none)))
                            'fixture-error))))))))

(deftest hook-file-membership
  (call-with-hook-project
   t
   (lambda (system first second root delegated)
     (declare (ignore second delegated))
     (let ((foreign (merge-pathnames "foreign.lisp" root))
           (typo (concatenate 'string system "/wrong")))
       (dolist (name (list system typo))
         (with-open-file (stream foreign :direction :output :if-exists :supersede)
           (hook-form stream "SYSTEM-SETUP" name "(error \"Foreign setup\")"))
         (let ((condition (run-error (lambda () (load foreign)))))
           (ok (and condition (search name (princ-to-string condition))))))
       (asdf:load-system first)
       (eval `(system-setup ,system (record-event :replaced)))
       (assert-events '((:enter nil) (:replaced :parent) (:setup :parent)
                        (:sample :parent) (:nested :parent)
                        (:system-teardown :parent) (:leave :parent))
                      (lambda () (assert (run first :style :none))))))))

(deftest package-inferred-parent-and-subsystem
  (call-with-hook-project
   t
   (lambda (system first second root delegated)
     (declare (ignore first second root delegated))
     (check-cli-events (append (system-events :subsystem :setup :sample :nested)
                               (system-events :parent :setup :second))
                       system))
   :subsystem-p t))

(defun test-order (events)
  (loop for (event) in (reverse events)
        when (member event '(:sample :nested :second)) collect event))

(deftest seeded-and-sharded-system-hooks
  (dolist (inferred-p '(nil t))
    (let ((without-hooks
            (call-with-hook-project
             inferred-p
             (lambda (system first second root delegated)
               (declare (ignore first second root delegated))
               (let ((*events* nil))
                 (assert (= 0 (cli-status system "--seed" "7")))
                 (ok (not (assoc :enter *events*)))
                 (test-order *events*)))
             :hooks-p nil)))
      (call-with-hook-project
       inferred-p
       (lambda (system first second root delegated)
         (declare (ignore first second root delegated))
         (let ((*events* nil))
           (assert (= 0 (cli-status system "--seed" "7")))
           (let ((with-hooks (test-order *events*)))
             (ok (= 3 (length with-hooks)))
             (ok (equal with-hooks without-hooks))))
         (let ((tests nil)
               (empty-shards 0))
           (dotimes (shard 5)
             (let ((*events* nil))
               (let ((status (cli-status system "--shard" (format nil "~D/5" shard))))
                 (cond ((test-order *events*)
                        (ok (= 0 status))
                        (ok (= 1 (count :system-setup *events* :key #'first)))
                        (ok (= 1 (count :system-teardown *events* :key #'first)))
                        (setf tests (append tests (test-order *events*))))
                       (t
                        (incf empty-shards)
                        (ok (= 2 status))
                        (ok (null *events*)))))))
           (ok (plusp empty-shards))
           (ok (equal '(:nested :sample :second) (sort tests #'string<)))))))))

(defun seeded-interleaved-order (hooks-p)
  (call-with-hook-project
   t
   (lambda (system first second root delegated)
     (declare (ignore system))
     (let ((other (concatenate 'string delegated "/independent"))
           (source (merge-pathnames "independent.lisp" root))
           (*events* nil))
       (with-open-file (stream source :direction :output)
         (write-test-package stream (string-upcase other) :independent)
         (write-line "(deftest another (rove/tests/system-hooks::record-event :another) (ok t))"
                     stream))
       (assert (zerop (cli-status first other second "--seed" "0")))
       (loop for (event) in (reverse *events*)
             when (member event '(:sample :nested :second :independent :another))
               collect event)))
   :hooks-p hooks-p))

(deftest seeded-interleaved-targets-keep-deftest-order
  (let ((baseline (seeded-interleaved-order nil))
        (hooked (seeded-interleaved-order t))
        (other-tests '(:independent :another)))
    (let ((first-other (position-if (lambda (test) (member test other-tests)) baseline))
          (last-other (position-if (lambda (test) (member test other-tests)) baseline
                                   :from-end t)))
      (ok (and first-other last-other (< 0 first-other)
               (< last-other (1- (length baseline))))))
    (ok (equal (append (remove-if (lambda (test) (member test other-tests)) baseline)
                       (remove-if-not (lambda (test) (member test other-tests)) baseline))
               hooked))))

(defun call-with-subsystem-project (hooks-p function)
  (call-with-cli-fixture
   (lambda (parent package source definition)
     (declare (ignore package source))
     (let* ((root (uiop:ensure-directory-pathname (make-pathname :type nil :defaults definition)))
            (definition (merge-pathnames (file-namestring definition) root))
            (child (format nil "~A/child" parent))
            (names '("child/a" "child/b" "outside"))
            (suites (mapcar (lambda (name) (format nil "~A/~A" parent name)) names))
            (paths (mapcar (lambda (name) (merge-pathnames (format nil "~A.lisp" name) root))
                           names)))
       (unwind-protect
            (progn
              (with-open-file (stream (ensure-directories-exist definition) :direction :output)
                (format stream "(asdf:defsystem ~S :class :package-inferred-system :depends-on (~S ~S))~%"
                        parent child (third suites)))
              (with-open-file (stream (merge-pathnames "child.lisp" root) :direction :output)
                (format stream "(defpackage ~S (:use #:cl #:rove) (:import-from ~S) (:import-from ~S))~%"
                        (string-upcase child) (string-upcase (first suites)) (string-upcase (second suites)))
                (when hooks-p
                  (hook-form stream "SYSTEM-AROUND" child
                             "(run) (let ((rove/tests/system-hooks::*binding* :child)) (funcall run))")))
              (loop for suite in suites
                    for path in paths
                    for tests in '((:child-a1 :child-a2 :child-a3)
                                   (:child-b1 :child-b2 :child-b3)
                                   (:outside-a :outside-b :outside-c))
                    do (with-open-file (stream (ensure-directories-exist path) :direction :output)
                         (write-test-package stream (string-upcase suite) (first tests))
                         (dolist (test (rest tests))
                           (format stream "~%(deftest (~A :marks ~S) (rove/tests/system-hooks::record-event ~S) (ok t))"
                                   (symbol-name test)
                                   (if (equal suite (first suites)) :excluded :selected)
                                   test))))
              (asdf:load-asd definition)
              (asdf:load-system parent)
              (uiop:with-current-directory (root)
                (funcall function parent)))
         (dolist (system (cons child suites))
           (asdf:clear-system system)
           (when (find-package (string-upcase system))
             (delete-package (string-upcase system))))
         (uiop:delete-directory-tree root :validate t))))))

(defun seeded-subsystem-orders (hooks-p)
  (call-with-subsystem-project
   hooks-p
   (lambda (parent)
     (flet ((order (&rest options)
              (let ((*events* nil))
                (multiple-value-bind (status errors) (apply #'cli-status parent options)
                  (assert (zerop status) () "~A" errors))
                (remove :setup (reverse *events*) :key #'first))))
       (values (loop for seed in '("7" "8" "19" "23")
                     collect (order "--seed" seed))
               (mapcar #'first (order "--seed" "8" "--marks" ":selected")))))))

(deftest seeded-subsystem-group-keeps-deftest-order
  (multiple-value-bind (baselines filtered-baseline) (seeded-subsystem-orders nil)
    (multiple-value-bind (hooked-orders filtered-hooked) (seeded-subsystem-orders t)
      (loop with outside = '(:outside-a :outside-b :outside-c)
            for baseline in baselines
            for hooked in hooked-orders
            for child-tests = (remove-if (lambda (event) (member (first event) outside))
                                         baseline)
            for outside-tests = (remove-if-not (lambda (event) (member (first event) outside))
                                               baseline)
            do (ok (= 9 (length baseline)))
               (ok (equal outside-tests (subseq baseline 3 6)))
               (ok (equal (append (mapcar (lambda (event) (list (first event) :child))
                                          child-tests)
                                  outside-tests)
                          hooked)))
      (ok (equal '(:outside-b :outside-c) (sort (subseq filtered-baseline 0 2) #'string<)))
      (ok (equal '(:child-b2 :child-b3) (sort (subseq filtered-baseline 2) #'string<)))
      (ok (equal filtered-baseline filtered-hooked)))))

(deftest consecutive-independent-systems
  (call-with-hook-project
   nil
   (lambda (system first second root delegated)
     (declare (ignore first second))
     (let ((other (concatenate 'string delegated "/independent"))
           (source (merge-pathnames "independent.lisp" root)))
       (with-open-file (stream source :direction :output)
         (write-test-package stream (string-upcase other) :independent)
         (write-hooks stream other :independent))
       (let ((parent (system-events :parent :setup :sample :nested :setup :second))
             (independent (system-events :independent :setup :independent)))
         (check-cli-events (append independent parent) system other)
         (assert-events (append parent independent)
                        (lambda () (assert (run (list system other) :style :none)))))))))

(deftest system-hook-order
  (call-with-hook-project
   nil
   (lambda (system first second root delegated)
     (declare (ignore first second root delegated))
     (let ((*events* nil))
       (ok (run system :style :none))
       (ok (equal (system-events :parent :setup :sample :nested :setup :second)
                  (reverse *events*)))))))
