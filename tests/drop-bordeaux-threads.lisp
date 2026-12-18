(defpackage #:rove/tests/drop-bordeaux-threads
  (:use #:cl #:rove)
  (:import-from #:bordeaux-threads)
  (:import-from #:rove/tests/quiet-reporter #:call-with-fixture #:capture-run)
  (:import-from #:rove/tests/cli-json #:read-json-output #:record-types #:field))
(in-package #:rove/tests/drop-bordeaux-threads)

#+sbcl
(defun fresh-sbcl (&rest after-load)
  (let ((directories
          (remove-duplicates
           (loop for name in (asdf:already-loaded-systems)
                 for directory = (asdf:system-source-directory name)
                 when directory collect directory)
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
                            "--eval" "(setf *compile-verbose* nil *load-verbose* nil)"
                            "--eval" "(asdf:load-system \"rove\")")
                      (loop for form in after-load append (list "--eval" form)))
              :output :string :error-output :string :ignore-error-status t)
          (uiop:delete-directory-tree cache :validate t :if-does-not-exist :ignore))))))

#+sbcl
(defun worker-test-source ()
  (with-output-to-string (stream)
    (dolist (api '("bt" "bt2"))
      (format stream "
(deftest ~A-worker
  (~A:join-thread
   (~A:make-thread
    (lambda ()
      (write-line \"~A worker stdout\")
      (~A:join-thread
       (~A:make-thread (lambda () (write-line \"~A nested stdout\"))))
      (ok nil)))))~%"
              api api api api api api api))))

#+sbcl
(deftest jsonl-captures-workers-when-bordeaux-threads-loads-during-the-run
  (call-with-fixture
   (worker-test-source)
   (lambda (system)
     (multiple-value-bind (output errors status)
         (fresh-sbcl
          (format nil "(asdf:load-asd ~S)" (asdf:system-source-file system))
          "(assert (not (or (find-package \"BT\") (find-package \"BT2\"))))"
          (format nil "(assert (null (rove:run ~S :style :jsonl)))" system))
       (unless (zerop status) (format *error-output* "~A~%~A~%" output errors))
       (ok (zerop status))
       (when (zerop status)
         (multiple-value-bind (records log) (read-json-output output)
           (ok (equal '("fail" "fail" "total") (record-types records)))
           (ok (eq :false (field (car (last records)) "ok")))
           (dolist (api '("bt" "bt2"))
             (ok (find (format nil "~A-worker" api) records
                       :key (lambda (record) (field record "test")) :test #'equal))
             (dolist (level '("worker" "nested"))
               (let ((marker (format nil "~A ~A stdout" api level)))
                 (ok (and log (search marker log)) marker))))))))
   :preload nil :depends-on '("rove" "bordeaux-threads")))

(deftest preserves-user-worker-bindings
  (call-with-fixture
   "(defvar *worker-value* nil)
    (deftest worker-values
      (dolist (api '((bt:make-thread bt:join-thread :bt-user)
                     (bt2:make-thread bt2:join-thread :bt2-user)))
        (destructuring-bind (spawn join expected) api
          (flet ((in-worker (function)
                   (funcall join (funcall spawn function))))
            (let ((values (in-worker (lambda ()
                                      (list *worker-value*
                                            (in-worker (lambda () *worker-value*)))))))
              (ok (equal (list expected expected) values)))))))"
   (lambda (system)
     (let* ((value (find-symbol "*WORKER-VALUE*" (string-upcase system)))
            (bt-bindings (acons value :bt-user bt:*default-special-bindings*))
            (bt2-bindings (acons value :bt2-user bt2:*default-special-bindings*))
            (bt-before (copy-tree bt-bindings))
            (bt2-before (copy-tree bt2-bindings))
            (bt:*default-special-bindings* bt-bindings)
            (bt2:*default-special-bindings* bt2-bindings))
       (multiple-value-bind (passed screen)
           (capture-run (lambda () (run system :style :spec)))
         (ok (eq t passed) screen))
       (ok (and (eq bt-bindings bt:*default-special-bindings*)
                (equal bt-before bt:*default-special-bindings*)))
       (ok (and (eq bt2-bindings bt2:*default-special-bindings*)
                (equal bt2-before bt2:*default-special-bindings*)))))))
