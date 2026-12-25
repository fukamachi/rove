(defpackage #:rove/tests/thread-output
  (:use #:cl #:rove)
  #+sbcl
  (:import-from #:rove/tests/drop-bordeaux-threads #:fresh-sbcl)
  (:import-from #:rove/tests/quiet-reporter #:call-with-fixture #:output-lines #:read-run-log)
  (:import-from #:rove/tests/cli-json #:read-json-output))
(in-package #:rove/tests/thread-output)

#+sbcl
(defun thread-source ()
  "(defun worker-output (name)
     (format t \"~A stdout~%\" name)
     (format *error-output* \"~A stderr~%\" name))
   (bt:join-thread (bt:make-thread (lambda () (worker-output \"load\"))))
   (deftest workers
     (sb-thread:join-thread (sb-thread:make-thread (lambda () (worker-output \"native\"))))
     (bt:join-thread (bt:make-thread (lambda () (worker-output \"bt\"))))
     (bt2:join-thread (bt2:make-thread (lambda () (worker-output \"bt2\"))))
     (ok t))")

#+sbcl
(deftest thread-output
  (dolist (style '(:quiet :jsonl :spec :dot))
    (call-with-fixture
     (thread-source)
     (lambda (system)
       (multiple-value-bind (screen errors status)
           (fresh-sbcl
            (format nil "(asdf:load-asd ~S)" (asdf:system-source-file system))
            "(assert (not (find-package \"BT\")))"
            (format nil "(let ((out (sb-ext:symbol-global-value '*standard-output*))
                               (err (sb-ext:symbol-global-value '*error-output*)))
                           (assert (rove:run ~S :style ~S))
                           (assert (eq out (sb-ext:symbol-global-value '*standard-output*)))
                           (assert (eq err (sb-ext:symbol-global-value '*error-output*)))
                           (sb-thread:join-thread
                            (sb-thread:make-thread (lambda () (write-line \"after run\")))))"
                    system style))
         (ok (zerop status) errors)
         (let ((lines (output-lines screen)))
           (ok (equal "after run" (car (last lines))))
           (setf screen (format nil "~{~A~%~}" (butlast lines))))
         (let ((quiet-p (member style '(:quiet :jsonl)))
               (log (case style
                      (:quiet (read-run-log (car (last (output-lines screen)))))
                      (:jsonl (nth-value 1 (read-json-output screen))))))
           (dolist (name '("load" "native" "bt" "bt2"))
             (let ((out (format nil "~A stdout" name))
                   (err (format nil "~A stderr" name)))
               (cond (quiet-p
                      (ok (not (or (search out screen) (search out errors))) out)
                      (ok (not (or (search err screen) (search err errors))) err)
                      (ok (and log (search out log)) out)
                      (ok (and log (search err log)) err))
                     (t
                      (ok (search out screen) out)
                      (ok (search err errors) err))))))))
     :preload nil :depends-on '("rove" "bordeaux-threads"))))

#+sbcl
(deftest streams-restored-after-load-error
  (dolist (style '(:quiet :jsonl))
    (call-with-fixture
     "(error \"load failure\")"
     (lambda (system)
       (multiple-value-bind (screen errors status)
           (fresh-sbcl
            (format nil "(asdf:load-asd ~S)" (asdf:system-source-file system))
            (format nil "(let ((out (sb-ext:symbol-global-value '*standard-output*))
                               (err (sb-ext:symbol-global-value '*error-output*)))
                           (assert (handler-case (progn (rove:run ~S :style ~S) nil)
                                     (error () t)))
                           (assert (eq out (sb-ext:symbol-global-value '*standard-output*)))
                           (assert (eq err (sb-ext:symbol-global-value '*error-output*)))
                           (sb-thread:join-thread
                            (sb-thread:make-thread (lambda () (write-line \"after run\")))))"
                    system style))
         (ok (zerop status) errors)
         (ok (equal "after run" (car (last (output-lines screen)))))))
     :preload nil)))
