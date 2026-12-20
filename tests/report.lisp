(defpackage #:rove/tests/report
  (:use #:cl #:rove)
  (:import-from #:rove/core/diff
                #:format-value-diff
                #:maybe-value-diff)
  (:import-from #:rove/reporter/junit
                #:write-junit-report)
  (:import-from #:rove/core/stats
                #:*stats*
                #:stats
                #:with-context)
  (:import-from #:rove/core/result
                #:assertion-diff
                #:failed-tests))
(in-package #:rove/tests/report)

(defun record-under-fresh-stats (thunk)
  "Run THUNK with its own stats so deliberate failures do not fail this suite.
Returns the failed assertions it recorded."
  (let ((*stats* (make-instance 'stats))
        (failed nil))
    (with-context (context :name "probe")
      (funcall thunk)
      (setf failed (failed-tests context)))
    failed))

(defmacro failed-diff (form)
  "Diff recorded for FORM when asserted with OK and failing."
  `(let ((failed (record-under-fresh-stats (lambda () (ok ,form)))))
     (and failed (assertion-diff (first failed)))))

(deftest value-diff-text
  (let ((diff (format-value-diff "a" "b")))
    (ok (search "left:  \"a\"" diff))
    (ok (search "right: \"b\"" diff)))
  (ok (search "left:" (maybe-value-diff '(equal x y) '("aa" "bb"))))
  (ng (maybe-value-diff '(plusp n) '(1)))
  (ng (maybe-value-diff '(equal x y) '("aa" "bb" "cc"))))

(deftest line-diff-text
  (let ((diff (format-value-diff (format nil "a~%b~%c") (format nil "a~%c~%d"))))
    (ok (search "--- left" diff))
    (ok (search (format nil "~%     a") diff) "common line kept")
    (ok (search (format nil "~%    -b") diff) "removed line marked")
    (ok (search (format nil "~%     c") diff) "line shifted by the removal still matches")
    (ok (search (format nil "~%    +d") diff) "added line marked")))

(deftest line-diff-hunks
  (let* ((left (format nil "~{~D~^~%~}" (loop for i from 1 to 20 collect i)))
         (right (substitute #\x #\9 left :count 1))
         (diff (format-value-diff left right)))
    (ok (search (format nil "~%    @@ -6,7 +6,7 @@") diff) "hunk header")
    (ok (search (format nil "~%    -9~%    +x") diff))
    (ok (search (format nil "~%     6~%") diff) "three lines of context")
    (ng (search (format nil "~%     5~%") diff) "lines outside the context are left out")
    (ng (search "left:" diff) "multi-line values are not printed whole")))

(deftest line-diff-large-input
  ;; 50001 lines each, one differs: must not build a 50001^2 table.
  (let* ((s (make-string 50000 :initial-element #\Newline))
         (diff (failed-diff (string= s (concatenate 'string s "x")))))
    (ok (search (format nil "~%    +x") diff))
    (ok (< (count #\Newline diff) 20) "only the changed hunk is printed")))

(deftest line-diff-over-cap
  (let* ((rove/core/diff:*diff-max-cells* 10)
         (diff (format-value-diff (format nil "a~%b~%c") (format nil "x~%y~%z"))))
    (ok (search "line diff skipped: 3 and 3 lines" diff))
    (ng (search "+x" diff)))
  (let ((rove/core/diff:*diff-max-cells* 10))
    (ok (search "-b" (format-value-diff (format nil "a~%a~%a~%b~%a") (format nil "a~%a~%a~%c~%a")))
        "common head and tail do not count against the cap")))

(deftest diff-print-limits
  (let ((diff (format-value-diff (make-list 1000 :initial-element 0) nil)))
    (ok (search "..." diff)))
  (let ((*print-length* nil)
        (rove/core/diff:*diff-print-length* nil))
    (ng (search "..." (format-value-diff (make-list 1000 :initial-element 0) nil)))))

(defstruct node parent children)

(deftest diff-of-values-with-back-references
  (let ((root (make-node)))
    (setf (node-children root)
          (list (make-node :parent root) (make-node :parent root)))
    (ok (search "#1=" (format-value-diff root nil))
        "a reference back to the parent does not print the parent again")))

(deftest diff-recorded-on-failed-comparisons
  (let ((left "a") (right "b"))
    (ok (search "left:  \"a\"" (failed-diff (equal left right)))))
  (let ((list '(1 2)))
    (ok (search "left:  (2 1)" (failed-diff (equal (reverse list) '(1 2))))
        "nested call operands get a diff")
    (ok (search "right: 3" (failed-diff (= (length list) 3))))
    (ok (search "left:  (1 2)" (failed-diff (equal (list 1 2) (list 1 3))))
        "both operands nested")))

(deftest diff-not-recorded-when-meaningless
  (ng (failed-diff (plusp -1)) "not a comparison")
  (let ((failed (record-under-fresh-stats (lambda () (ng (equal "same" "same"))))))
    (ng (assertion-diff (first failed)) "negative assertions carry no left/right"))
  (let ((failed (record-under-fresh-stats
                 (lambda () (let ((*debug-on-error* nil)) (ok (equal (error "boom") 1)))))))
    (ng (assertion-diff (first failed)) "errors carry no left/right")))

(defun call-as-top-level-run (function)
  "Run FUNCTION as its own top-level run, not under the run of this suite,
which may have chosen another reporter."
  (let ((*stats* nil)
        (rove/reporter::*report-invocation* nil))
    (funcall function)))

(defun run-sample-junit ()
  (let ((path (merge-pathnames (format nil "rove-junit-~D.xml" (get-universal-time))
                               (uiop:temporary-directory))))
    (unwind-protect
         (progn
           (call-as-top-level-run
            (lambda ()
              (let ((*report-stream* (make-broadcast-stream)))
                (run :rove/tests/report-sample :style :none :junit-file path))))
           (uiop:read-file-string path))
      (uiop:delete-file-if-exists path))))

(deftest junit-file-written-for-any-style
  (let ((xml (run-sample-junit)))
    (ok (search "<?xml" xml))
    (ok (search "<testsuites name=\"rove\" tests=\"6\" failures=\"4\" skipped=\"1\"" xml))
    (ok (search "<testsuite name=\"rove/tests/report-sample\" tests=\"6\" failures=\"4\" skipped=\"1\"" xml))
    (ok (search "<testcase classname=\"rove/tests/report-sample\" name=\"sample-pass\"" xml))
    (ok (search "name=\"sample-fail\"" xml))
    (ok (search "name=\"sample-nested\"" xml) "nested testing is folded into its deftest")
    (ng (search "name=\"inner\"" xml))
    (ng (search "name=\"rove/tests/report-sample\" time" xml) "suite is not reported as a testcase")
    (ok (search "<skipped/>" xml))
    (ok (search "<failure message=\"Expect (EQUAL (LIST 1 2) (LIST 1 3)) to be true.\">" xml))
    (ok (search "left:  (1 2)" xml) "diff is included in the failure body")
    (ok (search "right: (1 3)" xml))
    (ok (search "Expect (= (LENGTH (LIST 1 2)) 3) to be true." xml))
    (ok (search "<failure message=\"Looks like you planned 2 tests but ran 1.\">" xml)
        "plan mismatch is a failure")
    (ok (search "<failure message=\"Looks like you planned 3 tests but ran 1.\">" xml)
        "plan mismatch in nested testing is a failure")))

(deftest junit-style-prints-xml
  (let ((xml (with-output-to-string (*report-stream*)
               (call-as-top-level-run
                (lambda () (run :rove/tests/report-sample :style :junit))))))
    (ok (eql 0 (search "<?xml" xml)) "diag is not printed before the XML")
    (ok (search "name=\"sample-fail\"" xml))
    (ok (search (format nil "<system-out>note &lt;1&gt;~%</system-out>") xml)
        "diag goes into <system-out>, escaped")
    (ok (< (search "name=\"sample-pass\"" xml)
           (search "<system-out>" xml)
           (search "name=\"sample-fail\"" xml))
        "in its own testcase")))

(deftest junit-xml-escaping
  (let* ((test (make-instance 'rove/core/result:passed-test
                              :name (format nil "a<b>&\"c\"~C~C" (code-char 27) (code-char 0))
                              :description nil))
         (xml (with-output-to-string (s) (write-junit-report s (list test)))))
    (ok (search "name=\"a&lt;b&gt;&amp;&quot;c&quot;\"" xml) "escaped, control characters dropped")
    (ng (find (code-char 27) xml))
    (ng (find (code-char 0) xml))))
