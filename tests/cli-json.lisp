(defpackage #:rove/tests/cli-json
  (:use #:cl #:rove)
  (:import-from #:rove/tests/quiet-reporter)
  (:import-from #:rove/tests/cli-entry))
(in-package #:rove/tests/cli-json)

(defun parse-json (line)
  (let ((index 0))
    (labels ((peek () (when (< index (length line)) (char line index)))
             (take () (prog1 (peek) (incf index)))
             (accept (char)
               (when (eql (peek) char)
                 (incf index)))
             (expect (char)
               (assert (accept char)))
             (space ()
               (loop while (member (peek) '(#\Space #\Tab #\Return #\Newline))
                     do (take)))
             (literal (word value)
               (map nil #'expect word)
               value)
             (hex-character ()
               (let ((code 0))
                 (dotimes (i 4)
                   (setf code (+ (* code 16) (digit-char-p (take) 16))))
                 (code-char code)))
             (json-string ()
               (expect #\")
               (with-output-to-string (stream)
                 (loop for char = (take)
                       until (eql char #\")
                       do (assert (and char (<= 32 (char-code char))))
                          (write-char
                           (if (eql char #\\)
                               (ecase (take)
                                 ((#\" #\\ #\/) (char line (1- index)))
                                 (#\b #\Backspace)
                                 (#\f #\Page)
                                 (#\n #\Newline)
                                 (#\r #\Return)
                                 (#\t #\Tab)
                                 (#\u (hex-character)))
                               char)
                           stream))))
             (digits ()
               (let ((start index))
                 (loop while (and (peek) (digit-char-p (peek))) do (take))
                 (assert (< start index))))
             (number-value ()
               (let ((start index))
                 (accept #\-)
                 (unless (accept #\0) (digits))
                 (when (accept #\.) (digits))
                 (when (or (accept #\e) (accept #\E))
                   (or (accept #\+) (accept #\-))
                   (digits))
                 (let ((*read-eval* nil))
                   (read-from-string line t nil :start start :end index))))
             (items (end reader)
               (space)
               (unless (accept end)
                 (loop collect (funcall reader)
                       do (space)
                       until (accept end)
                       do (expect #\,) (space))))
             (field ()
               (let ((key (json-string)))
                 (space)
                 (expect #\:)
                 (cons key (value))))
             (value ()
               (space)
               (case (peek)
                 (#\{ (take) (items #\} #'field))
                 (#\[ (take) (coerce (items #\] #'value) 'vector))
                 (#\" (json-string))
                 (#\t (literal "true" t))
                 (#\f (literal "false" :false))
                 (#\n (literal "null" nil))
                 (t (number-value)))))
      (space)
      (assert (eql (peek) #\{))
      (prog1 (value)
        (space)
        (assert (= index (length line)))))))

(defun field (object key)
  (cdr (assoc key object :test #'string=)))

(defun read-json-output (output)
  (let* ((records (mapcar #'parse-json (rove/tests/quiet-reporter::output-lines output)))
         (log-path (field (car (last records)) "log")))
    (values records
            (when log-path
              (unwind-protect (uiop:read-file-string log-path)
                (delete-file log-path))))))

(defun json-run (system)
  (multiple-value-bind (result screen errors)
      (rove/tests/quiet-reporter::capture-run (lambda () (run system :style :jsonl)))
    (multiple-value-bind (records log) (read-json-output screen)
      (values result records errors log))))

(defun record-types (records)
  (mapcar (lambda (record) (field record "type")) records))

(deftest cli-json
  (rove/tests/quiet-reporter::call-with-fixture
   "(eval-when (:compile-toplevel :load-toplevel) (write-line \"load marker\"))
    (deftest good (write-line \"stdout marker\") (write-line \"stderr marker\" *error-output*) (ok t))
    (deftest bad (testing \"outer\" (testing \"inner\" (ok nil))))
    (deftest raised (error \"broken condition\"))
    (deftest (slow :timeout 0.01d0) (bt2:wait-on-semaphore (bt2:make-semaphore)))"
   (lambda (system)
     (multiple-value-bind (result records errors log) (json-run system)
       (ok (= 4 (length records)) "stdout contains three failures and one total")
       (when (= 4 (length records))
         (destructuring-bind (failure raised timeout total) records
           (ok (null result))
           (ok (equal (record-types records) '("fail" "error" "timeout" "total")))
           (dolist (record (list failure raised timeout))
             (ok (equal (field record "package") system))
             (ok (every (lambda (key) (assoc key record :test #'string=))
                        '("test" "descriptions" "file" "line" "form"))))
           (ok (equalp (field failure "descriptions") #("outer" "inner")))
           (ok (equal (field (field raised "condition") "message") "broken condition"))
           (ok (= 4 (field total "tests")))
           (ok (= 1 (field total "passed")))
           (ok (= 3 (field total "failed")))
           (ok (= 0 (field total "skipped")))
           (ok (and (realp (field total "seconds")) (eq :false (field total "ok"))))
           (ok (equal errors ""))
           (dolist (marker '("load marker" "stdout marker" "stderr marker"))
             (ok (search marker log) marker))))))
   :preload nil))

(deftest json-captures-values-at-assertion-time
  (rove/tests/quiet-reporter::call-with-fixture
   "(deftest values-test
      (let ((value (format nil \"日本~%~C~C~A\" (code-char 34) (code-char 1)
                           (make-string 300 :initial-element #\\x)))
            (reason (make-condition 'simple-error :format-control \"condition message\")))
        (ok (equal value \"other\"))
        (setf (char value 0) #\\z)
        (ok (eq reason nil))))"
   (lambda (system)
     (dotimes (i 2)
       (multiple-value-bind (result records) (json-run system)
         (ok (null result))
         (ok (equal (record-types records) '("fail" "fail" "total")))
         (let* ((value (field (aref (field (first records) "values") 0) "value"))
                (condition (field (aref (field (second records) "values") 0) "value")))
           (ok (equal value (format nil "日本~%~C~C~A" #\" (code-char 1)
                                    (make-string 300 :initial-element #\x))))
           (ok (equal (field condition "type") "SIMPLE-ERROR"))
           (ok (equal (field condition "message") "condition message")))
         (ok (= 1 (field (third records) "failed"))))))))

(deftest json-load-errors
  (rove/tests/quiet-reporter::call-with-fixture
   "(defun truncated ("
   (lambda (system)
     (multiple-value-bind (result records) (json-run system)
       (ok (typep result 'error))
       (ok (equal (record-types records) '("load-error" "total")))
       (let ((failure (first records)))
         (ok (equal (field failure "system") system))
         (ok (search system (field failure "file") :test #'char-equal))
         (ok (plusp (length (field (field failure "condition") "type"))))
         (ok (plusp (length (field (field failure "condition") "message")))))
       (ok (eq :false (field (second records) "ok")))))
   :preload nil))

(deftest json-hooks-and-plans
  (dolist (hook '("setup" "teardown"))
    (rove/tests/quiet-reporter::call-with-fixture
     (format nil "(~A (ok nil) (error \"hook failure\")) (deftest good (ok t))" hook)
     (lambda (system)
       (multiple-value-bind (result records) (json-run system)
         (ok (typep result 'simple-error))
         (ok (equal (sort (record-types records) #'string<) '("error" "fail" "total")))
         (dolist (record (butlast records))
           (ok (equal (field record "package") system)))
         (ok (eq :false (field (car (last records)) "ok")))))))
  (rove/tests/quiet-reporter::call-with-fixture
   "(deftest wrong (plan 2) (ok t))"
   (lambda (system)
     (multiple-value-bind (result records) (json-run system)
       (ok (null result))
       (ok (equal (record-types records) '("plan-mismatch" "total")))
       (ok (eq :false (field (second records) "ok")))))))

(defun json-cli (&rest arguments)
  (multiple-value-bind (status screen errors)
      (apply #'rove/tests/cli-entry::capture-cli "-r" "jsonl" arguments)
    (multiple-value-bind (records log) (read-json-output screen)
      (values status records errors log))))

(deftest json-captures-joined-worker-output
  (rove/tests/cli-entry::call-with-cli-fixture
   (lambda (name package source definition)
     (rove/tests/cli-entry::write-fixture-definition definition name)
     (rove/tests/cli-entry::write-fixture-source
      source package
      "(deftest workers
         (flet ((write-markers (api)
                  (format t \"~A worker stdout~%\" api)
                  (format *error-output* \"~A worker stderr~%\" api)))
           (bt:join-thread (bt:make-thread (lambda () (write-markers \"BT\"))))
           (bt2:join-thread (bt2:make-thread (lambda () (write-markers \"BT2\"))))
           (bt:join-thread
            (bt:make-thread
             (lambda ()
               (bt:join-thread (bt:make-thread (lambda () (write-markers \"BT-nested\")))))))
           (bt2:join-thread
            (bt2:make-thread
             (lambda ()
               (bt2:join-thread (bt2:make-thread (lambda () (write-markers \"BT2-nested\"))))))))
         (ok t))")
     (asdf:load-asd definition)
     (flet ((check-output (records errors log)
              (ok (equal (record-types records) '("total")))
              (ok (equal errors ""))
              (dolist (marker '("BT worker stdout" "BT worker stderr"
                                "BT2 worker stdout" "BT2 worker stderr"))
                (ok (and log (search marker log)) marker))
              (dolist (marker '("BT-nested worker stdout" "BT-nested worker stderr"
                                "BT2-nested worker stdout" "BT2-nested worker stderr"))
                (ok (and log (search marker log)) marker))))
       (multiple-value-bind (result records errors log) (json-run name)
         (ok (eq result t))
         (check-output records errors log))
       (multiple-value-bind (status records errors log) (json-cli (namestring source))
         (ok (= 0 status))
         (check-output records errors log))))))

(deftest json-cli-invocations
  (dolist (arguments '(() ("--invalid") ("no-such-rove-json-system")))
    (multiple-value-bind (status records) (apply #'json-cli arguments)
      (ok (= 2 status))
      (ok (= 1 (count "total" (record-types records) :test #'equal)))
      (ok (eq :false (field (car (last records)) "ok")))))
  (rove/tests/cli-entry::call-with-cli-fixture
   (lambda (name package source definition)
     (rove/tests/cli-entry::write-fixture-definition
      definition name `(rove:run ,name :style :spec) `(rove:run ,name))
     (rove/tests/cli-entry::write-fixture-source
      source package
      (format nil "(defvar *inside* nil)
                   (deftest nested
                     (if *inside*
                         (progn
                           (format t \"nested ~~A marker~~%\"
                                   (ecase *inside* (:jsonl \"JSON\") (:quiet \"QUIET\")))
                           (ok nil))
                         (dolist (style '(:jsonl :quiet))
                           (let ((*inside* style))
                             (ok (null (rove:run ~S :style style)))))))" name))
     (multiple-value-bind (status records errors log) (json-cli (namestring definition))
       (ok (= 0 status))
       (ok (equal (record-types records) '("total")))
       (ok (eq t (field (first records) "ok")))
       (ok (= 2 (field (first records) "passed")))
       (ok (equal errors ""))
       (ok (search "nested JSON marker" log))
       (ok (search "nested QUIET marker" log))))))

(deftest json-load-error-during-test-op
  (dolist (by-file '(nil t))
    (rove/tests/cli-entry::call-with-cli-fixture
     (lambda (name package source definition)
       (declare (ignore package))
       (let ((dependency (format nil "~A/tests" name)))
         (with-open-file (stream definition :direction :output)
           (format stream "(asdf:defsystem ~S :in-order-to ((asdf:test-op (asdf:test-op ~S))))~%"
                   name dependency)
           (format stream "(asdf:defsystem ~S :components ((:file ~S)))~%" dependency name))
         (with-open-file (stream source :direction :output)
           (write-string "(defun broken (" stream))
         (unless by-file (asdf:load-asd definition))
         (multiple-value-bind (status records) (json-cli (if by-file (namestring definition) name))
           (ok (= 2 status))
           (ok (equal (record-types records) '("load-error" "total")))
           (ok (equal (field (first records) "file") (namestring source)))
           (ok (eq :false (field (second records) "ok")))))))))

(deftest json-run-level-plan
  (rove/tests/quiet-reporter::call-with-fixture
   "(plan 99) (deftest good (ok t))"
   (lambda (system)
     (multiple-value-bind (result records) (json-run system)
       (ok (null result))
       (ok (equal (record-types records) '("plan-mismatch" "total")))
       (ok (eq :false (field (car (last records)) "ok")))
       (ok (= 0 (field (car (last records)) "failed")))))
   :preload nil))

(deftest user-json-reporter
  (let ((existing-package (find-package "ROVE/REPORTER/JSON")))
    (ok (null existing-package))
    (unless existing-package
      (let* ((package (make-package "ROVE/REPORTER/JSON" :use '()))
             (class-name (intern "JSON-REPORTER" package))
             (summary-method nil))
        (unwind-protect
             (progn
               (eval `(defclass ,class-name (rove/reporter:reporter) ()))
               (setf summary-method
                     (eval `(defmethod rove/core/stats:summarize ((reporter ,class-name))
                              (write-line "User JSON summary"
                                          (rove/reporter:reporter-stream reporter)))))
               (rove/tests/quiet-reporter::call-with-fixture
                "(deftest good (ok t))"
                (lambda (system)
                  (multiple-value-bind (result screen)
                      (rove/tests/quiet-reporter::capture-run (lambda () (run system :style :json)))
                    (ok (eq t result))
                    (ok (equal screen (format nil "User JSON summary~%")))))))
          (when summary-method
            (remove-method #'rove/core/stats:summarize summary-method))
          (setf (find-class class-name) nil)
          (delete-package package))))))
