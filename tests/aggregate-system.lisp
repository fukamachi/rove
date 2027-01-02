(defpackage #:rove/tests/aggregate-system
  (:use #:cl #:rove)
  (:import-from #:rove/tests/cli-entry
                #:call-with-cli-fixture
                #:capture-cli
                #:read-cli-log))
(in-package #:rove/tests/aggregate-system)

(defvar *events* nil)

(defun record (event)
  (push event *events*))

(defun write-test-file (root app path &key imports (tests (list path)) body)
  (let ((package (string-upcase (format nil "~A/~A" app path))))
    (with-open-file (stream (ensure-directories-exist
                             (merge-pathnames (format nil "~A.lisp" path) root))
                            :direction :output)
      (format stream "(defpackage ~S (:use #:cl #:rove)~{ (:import-from ~S)~})~%(in-package ~S)~%"
              package
              (mapcar (lambda (import) (string-upcase (format nil "~A/~A" app import)))
                      imports)
              package)
      (dolist (test tests)
        (format stream "(deftest ~A-test (rove/tests/aggregate-system::record ~S) (ok t))~%"
                (substitute #\- #\/ test) test))
      (when body
        (write-line body stream)))))

(defun call-with-aggregate-project (function &key tests-hook patched-hook own-hooks failing load-env-test)
  (call-with-cli-fixture
   (lambda (app package source definition)
     (declare (ignore package source))
     (let* ((root (uiop:ensure-directory-pathname
                   (make-pathname :type nil :defaults definition)))
            (definition (merge-pathnames (file-namestring definition) root))
            (lib (concatenate 'string app "-lib"))
            (lib-definition (merge-pathnames (format nil "~A.asd" lib) root))
            (systems '("tests" "tests/foo" "tests/bar" "tests/helper" "tests/hooks"
                       "other" "patched" "patched-hooks" "p" "outer" "out" "out/inner"
                       "all" "plain" "mixed" "root" "own" "own-extra")))
       (flet ((name (path) (format nil "~A/~A" app path)))
         (unwind-protect
              (progn
                (with-open-file (stream (ensure-directories-exist definition) :direction :output)
                  (flet ((system (path &rest dependencies)
                           (format stream "(asdf:defsystem ~S :class :package-inferred-system :depends-on ~S)~%"
                                   (name path)
                                   (mapcar (lambda (dependency)
                                             (if (uiop:string-prefix-p "=" dependency)
                                                 (subseq dependency 1)
                                                 (name dependency)))
                                           dependencies))))
                    (format stream "(asdf:defsystem ~S :class :package-inferred-system :components ((:file \"root\")))~%" app)
                    (system "tests" "tests/foo" "tests/bar")
                    (apply #'system "patched" "tests/foo" "tests/bar"
                           (when patched-hook '("patched-hooks")))
                    (apply #'system "p" "tests/foo"
                           (when patched-hook '("patched-hooks")))
                    (system "outer" "patched")
                    (system "out" "out/inner")
                    (system "out/inner" "tests/foo" "tests/bar")
                    (system "all" "plain")
                    (system "mixed" "tests/bar" (format nil "=~A/main" lib)
                            (format nil "=~A" app))
                    (format stream "(asdf:defsystem ~S :depends-on (\"rove\" (:feature :common-lisp \"rove\")) :components ((:file \"plain/a\") (:file \"plain/b\")))~%"
                            (name "plain"))
                    (format stream "(asdf:defsystem ~S :perform (asdf:test-op (o c) ~@[ (asdf:load-system ~S)~] (uiop:symbol-call :rove :run ~S)))~%"
                            (concatenate 'string app "-op") (when load-env-test (name "patched")) (name "patched"))))
                (with-open-file (stream lib-definition :direction :output)
                  (format stream "(asdf:defsystem ~S :class :package-inferred-system)~%" lib))
                (write-test-file root lib "main")
                (write-test-file root app "root")
                (loop for (path . imports) in '(("own" "own-extra") ("own-extra"))
                      do (write-test-file
                          root app path
                          :imports imports
                          :body (when own-hooks
                                  (format nil "(system-setup ~S (rove/tests/aggregate-system::record ~S))"
                                          (name path) (format nil "~A-setup" path)))))
                (write-test-file root app "tests/helper" :tests nil)
                (write-test-file root app "other")
                (write-test-file root app "tests/hooks" :tests nil
                                 :body (when tests-hook
                                         (format nil "(system-setup ~S (rove/tests/aggregate-system::record :tests-setup))"
                                                 (name "tests"))))
                (write-test-file root app "patched-hooks" :tests nil
                                 :body (when patched-hook
                                         (format nil "~{(system-setup ~S (rove/tests/aggregate-system::record :patched-setup))~%~}"
                                                 (list (name "patched") (name "p")))))
                (write-test-file root app "tests/foo"
                                 :imports '("tests/helper" "tests/hooks" "other")
                                 :body (when load-env-test
                                         "(when (equal (uiop:getenv \"ROVE_AGGREGATE_ENV\") \"default\")
                                            (deftest env-test
                                              (rove/tests/aggregate-system::record :env-test)
                                              (ok t)))"))
                (write-test-file root app "tests/bar"
                                 :body (when failing "(deftest failing (ok nil))"))
                (write-test-file root app "plain/a")
                (write-test-file root app "plain/b")
                (asdf:load-asd definition)
                (asdf:load-asd lib-definition)
                (uiop:with-current-directory (root)
                  (funcall function #'name app root)))
           (dolist (system (append (mapcar #'name (append systems '("plain/a" "plain/b")))
                                   (list (concatenate 'string app "-op")
                                         (concatenate 'string lib "/main")
                                         lib app)))
             (asdf:clear-system system)
             (when (find-package (string-upcase system))
               (delete-package (string-upcase system))))
           (uiop:delete-directory-tree root :validate t)))))))

(defun events-of (function)
  (let ((*events* nil))
    (funcall function)
    (reverse *events*)))

(defun sorted-events-of (function)
  (sort (mapcar #'string (events-of function)) #'string<))

(defun run-passes-p (system)
  (values (run system :style :none)))

(defun cli-run (&rest arguments)
  (multiple-value-bind (status output errors) (apply #'capture-cli arguments)
    (read-cli-log output)
    (read-cli-log errors)
    (values status errors)))

(defparameter *foo-bar* '("tests/bar" "tests/foo"))

(deftest runs-listed-test-files
  (call-with-aggregate-project
   (lambda (name app root)
     (declare (ignore root))
     (testing "rove:run"
       (ok (equal *foo-bar*
                  (sorted-events-of (lambda () (ok (run-passes-p (funcall name "patched"))))))))
     (testing "asdf:test-system"
       (ok (equal *foo-bar*
                  (sorted-events-of
                   (lambda () (asdf:test-system (concatenate 'string app "-op")))))))
     (testing "rove/cli"
       (ok (equal *foo-bar*
                  (sorted-events-of
                   (lambda () (ok (eql 0 (cli-run (funcall name "patched")))))))))
     (testing "nested aggregates"
       (dolist (system '("outer" "out"))
         (ok (equal *foo-bar*
                    (sorted-events-of (lambda () (run-passes-p (funcall name system))))))))
     (testing "a plain system with several files"
       (ok (equal '("plain/a" "plain/b")
                  (sorted-events-of (lambda () (run-passes-p (funcall name "all")))))))))
  (call-with-aggregate-project
   (lambda (name app root)
     (declare (ignore app root))
     (ok (not (run-passes-p (funcall name "patched")))))
   :failing t))

(deftest leaves-other-dependencies-alone
  (call-with-aggregate-project
   (lambda (name app root)
     (declare (ignore app root))
     (ok (equal '("tests/foo")
                (sorted-events-of (lambda () (run-passes-p (funcall name "tests/foo"))))))
     (ok (equal *foo-bar*
                (sorted-events-of (lambda () (run-passes-p (funcall name "tests"))))))
     (ok (equal '("tests/bar")
                (sorted-events-of (lambda () (run-passes-p (funcall name "mixed")))))))))

(deftest filters-a-name-prefix-out-of-a-system-with-a-source-file
  (call-with-aggregate-project
   (lambda (name app root)
     (declare (ignore app root))
     (ok (equal '("own")
                (sorted-events-of
                 (lambda ()
                   (ok (eql 0 (cli-run "--system" (funcall name "own") "*::*-test"))))))))))

(deftest keeps-the-hooks-of-a-system-with-a-source-file
  (call-with-aggregate-project
   (lambda (name app root)
     (declare (ignore app root))
     (ok (equal '("own-setup" "own-extra" "own")
                (events-of (lambda () (run-passes-p (funcall name "own")))))))
   :own-hooks t))

(deftest applies-system-hooks
  (call-with-aggregate-project
   (lambda (name app root)
     (declare (ignore app root))
     (ok (equal '(:tests-setup "tests/foo")
                (events-of (lambda () (run-passes-p (funcall name "p"))))))
     (testing "targets share one setup in either order"
       (dolist (targets (list (list "p" "tests/bar") (list "tests/bar" "p")))
         (ok (= 1 (count :tests-setup
                         (events-of (lambda ()
                                      (run (mapcar name targets) :style :none))))))))
     (testing "a file run by itself"
       (ok (equal '(:tests-setup "tests/foo")
                  (events-of (lambda () (run-passes-p (funcall name "tests/foo"))))))))
   :tests-hook t)
  (call-with-aggregate-project
   (lambda (name app root)
     (declare (ignore app root))
     (dolist (system '("p" "patched"))
       (let ((events (events-of (lambda () (run-passes-p (funcall name system))))))
         (ok (equal :patched-setup (first events)))
         (ok (not (member :tests-setup events)))))
     (ok (equal :patched-setup
                (first (events-of (lambda () (run-passes-p (funcall name "outer")))))))
     ;; Without a target, listing a file in an aggregate does not count.
     (ok (equal (funcall name "tests")
                (rove/core/suite/system:suite-hook-system
                 (find-suite (string-upcase (funcall name "tests/foo"))))))
     (ok (equal (funcall name "patched")
                (rove/core/suite/system:suite-hook-system
                 (find-suite (string-upcase (funcall name "tests/foo")))
                 (asdf:find-system (funcall name "patched"))))))
   :tests-hook t
   :patched-hook t))

#+sbcl
(deftest rewrites-snapshots-of-listed-files
  (call-with-aggregate-project
   (lambda (name app root)
     (declare (ignore app))
     (let ((source (merge-pathnames "tests/foo.lisp" root)))
       (with-open-file (stream source :direction :output :if-exists :append)
         (write-line "(deftest snapshot (ok (matches \"actual\" \"old\")))" stream))
       (ok (eql 1 (cli-run (funcall name "patched"))))
       (ok (eql 0 (cli-run "--update-snapshots" (funcall name "patched"))))
       (ok (search "(matches \"actual\" \"actual\")" (uiop:read-file-string source)))))))

(deftest test-op-loads-with-default-env
  (rove/core/run::call-with-local-envs
   '(("ROVE_AGGREGATE_ENV" . "before"))
   (lambda ()
     (call-with-aggregate-project
      (lambda (name app root)
        (declare (ignore root))
        (let ((*default-env* '(("ROVE_AGGREGATE_ENV" . "default"))))
          (ok (equal '("ENV-TEST" "other" "tests/bar" "tests/foo")
                     (sorted-events-of
                      (lambda ()
                        (ok (eql 0 (cli-run (concatenate 'string app "-op")
                                            (funcall name "other"))))))))
          (ok (equal "before" (uiop:getenv "ROVE_AGGREGATE_ENV")))))
      :load-env-test t))))
