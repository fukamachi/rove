(defpackage #:rove/core/snapshot
  (:use #:cl)
  (:import-from #:bordeaux-threads)
  (:import-from #:rove/core/snapshot-source
                #:compiled-snapshot-source
                #:rewrite-snapshot-file)
  (:import-from #:rove/core/stats
                #:stats-snapshot-run
                #:reclassify-results
                #:report-resolved-snapshot)
  (:import-from #:rove/core/result
                #:assertion-form
                #:test
                #:test-results
                #:passed-assertion
                #:failed-assertion)
  (:export #:matches
           #:*update-snapshots*
           #:snapshot-text
           #:snapshot-diagnostic
           #:compiled-snapshot-source
           #:make-snapshot-check
           #:require-snapshot-update-support
           #:begin-snapshot-run
           #:remember-snapshot
           #:finish-snapshots
           #:snapshot-failure-p))
(in-package #:rove/core/snapshot)

(defvar *update-snapshots* nil
  "Rewrite differing inline snapshot literals at the end of a Rove run.")

(defun unstable-print-reason (text)
  (loop with delimiter = nil
        for index below (length text)
        for char = (char text index)
        do (cond
             ((eql char #\\) (incf index))
             (delimiter
              (when (eql char delimiter)
                (setf delimiter nil)))
             ((find char "\"|") (setf delimiter char))
             ((and (eql char #\#) (< (1+ index) (length text)))
              (case (char text (1+ index))
                (#\: (return "Snapshot value prints with a gensym."))
                (#\< (return "Snapshot value prints with an unreadable object.")))))))

(defun snapshot-text (value package)
  (if (stringp value)
      (copy-seq value)
      (with-standard-io-syntax
        (let ((*print-readably* nil)
              (*print-pretty* t)
              (*print-right-margin* 80)
              (*package* package))
          (let ((text (write-to-string value)))
            (values text (unstable-print-reason text)))))))

(defmacro matches (value literal)
  (check-type literal string)
  (let ((text (gensym "TEXT"))
        (problem (gensym "PROBLEM")))
    `(multiple-value-bind (,text ,problem)
         (snapshot-text ,value (find-package ,(package-name *package*)))
       (and (null ,problem) (string= ,text ,literal)))))

(defun snapshot-diagnostic (expected actual positive problem desc)
  (let ((different (mismatch expected actual))
        (headline (cond (problem problem)
                        (positive "Snapshot mismatch.")
                        (t "Expected the value to differ from its snapshot."))))
    (format nil "~@[~A~%~]~A~@[ First differing line: ~D.~]~%Expected:~%~A~%Actual:~%~A"
            desc headline
            (when different
              (1+ (count #\Newline expected :end different)))
            expected actual)))

(defstruct snapshot-check
  source location package expected actual problem desc assertion)

(defstruct snapshot-run
  (lock (bt2:make-lock :name "snapshot observations") :read-only t)
  checks)

(defun require-snapshot-update-support (implementation)
  (when *update-snapshots*
    (check-type implementation string)
    (unless (string= implementation "SBCL")
      (error "Snapshot updates require SBCL. The current implementation is ~A."
             implementation))))

(defun begin-snapshot-run (stats)
  (require-snapshot-update-support (lisp-implementation-type))
  (when *update-snapshots*
    (setf (stats-snapshot-run stats) (make-snapshot-run))))

(defun remember-snapshot (stats check assertion)
  (let ((run (stats-snapshot-run stats)))
    (setf (snapshot-check-assertion check) assertion)
    (bt2:with-lock-held ((snapshot-run-lock run))
      (push check (snapshot-run-checks run)))))

(defun same-snapshot-value-p (first second)
  (and (string= (snapshot-check-actual first) (snapshot-check-actual second))
       (equal (snapshot-check-problem first) (snapshot-check-problem second))))

(defun snapshot-request (check)
  (list (snapshot-check-source check)
        (rest (snapshot-check-location check))
        (snapshot-check-package check)
        (snapshot-check-expected check)
        (snapshot-check-actual check)))

(defun resolve-snapshot (check problem changed)
  (let ((assertion (snapshot-check-assertion check))
        (problem (or problem (snapshot-check-problem check))))
    (cond
      (problem
       (change-class assertion 'failed-assertion
                     :desc (snapshot-diagnostic (snapshot-check-expected check)
                                                (snapshot-check-actual check)
                                                t problem (snapshot-check-desc check)))
       (setf (gethash assertion changed) t))
      (t (change-class assertion 'passed-assertion)))))

(defun collect-snapshot-requests (checks changed)
  (let ((locations (make-hash-table :test 'equal))
        (files (make-hash-table :test 'equal)))
    (dolist (check checks)
      (push check (gethash (cons (first (snapshot-check-source check))
                                 (rest (snapshot-check-location check)))
                           locations)))
    (maphash
     (lambda (key group)
       (let ((check (first group)))
         (cond
           ((not (every (lambda (other)
                          (and (same-snapshot-value-p check other)
                               (string= (snapshot-check-expected check)
                                        (snapshot-check-expected other))
                               (equalp (snapshot-check-source check)
                                       (snapshot-check-source other))))
                        (rest group)))
            (dolist (item group)
              (resolve-snapshot item "Snapshot location received conflicting values or compiled literals."
                                changed)))
           ((or (snapshot-check-problem check)
                (string= (snapshot-check-expected check) (snapshot-check-actual check)))
            (dolist (item group)
              (resolve-snapshot item nil changed)))
           (t
            (push (cons (snapshot-request check) group) (gethash (first key) files))))))
     locations)
    files))

(defun finish-snapshots (stats)
  (let ((run (stats-snapshot-run stats)))
    (when run
      (setf (stats-snapshot-run stats) nil)
      (let* ((checks (reverse (snapshot-run-checks run)))
             (changed (make-hash-table :test 'eq))
             (files (collect-snapshot-requests checks changed)))
        (maphash
         (lambda (file requests)
           (dolist (result (rewrite-snapshot-file file (mapcar #'car requests)
                                                  (find-symbol "OK" :rove/core/assertion)
                                                  'matches))
             (dolist (check (cdr (assoc (car result) requests)))
               (resolve-snapshot check (cdr result) changed))))
         files)
        (reclassify-results stats changed)
        (dolist (check checks)
          (report-resolved-snapshot stats (snapshot-check-assertion check)))))))

(defun snapshot-failure-p (object)
  (typecase object
    (failed-assertion
     (let ((form (assertion-form object)))
       (and (consp form) (eq (first form) 'matches))))
    (test (some #'snapshot-failure-p (test-results object)))))
