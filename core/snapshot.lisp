(defpackage #:rove/core/snapshot
  (:use #:cl)
  #-sbcl
  (:import-from #:bordeaux-threads)
  (:import-from #:rove/core/snapshot-source
                #:compiled-snapshot-source
                #:rewrite-snapshot-file
                #:snapshot-form-text)
  (:import-from #:rove/core/stats
                #:stats-snapshot-run
                #:in-expected-failure-p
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
           #:literal-expectation-index
           #:snapshot-form-text
           #:literal-replacement
           #:literal-snapshot-failure
           #:require-snapshot-update-support
           #:begin-snapshot-run
           #:remember-snapshot
           #:protect-snapshot-location
           #:finish-snapshots
           #:snapshot-failure-p))
(in-package #:rove/core/snapshot)

(defvar *update-snapshots* nil
  "Rewrite differing inline snapshot literals at the end of a Rove run.")

(defun unstable-print-reason (text literalp)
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
                (#\< (return "Snapshot value prints with an unreadable object."))
                ((#\S #\s)
                 (when (and literalp (< (+ index 2) (length text))
                            (eql (char text (+ index 2)) #\())
                   (return "Snapshot value prints with a structure literal that requires a load form."))))))))

(defun snapshot-text (value package &key literalp print-circle)
  (if (stringp value)
      (copy-seq value)
      (with-standard-io-syntax
        (let ((*print-readably* nil)
              (*print-pretty* t)
              (*print-circle* print-circle)
              (*print-right-margin* 80)
              (*package* package))
          (let ((text (write-to-string value)))
            (values text (unstable-print-reason text literalp)))))))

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

(defun self-evaluating-literal-p (form)
  (or (stringp form) (numberp form) (characterp form) (keywordp form)))

(defun expectation-literal-p (form)
  (or (self-evaluating-literal-p form)
      (and (consp form) (eq (first form) 'quote)
           (consp (rest form)) (null (cddr form)))))

(defun literal-expectation-index (form)
  (when (and (consp form)
             (member (first form) '(equal equalp string= = eql eq))
             (consp (rest form)) (consp (cddr form)) (null (cdddr form)))
    (let ((left (expectation-literal-p (second form)))
          (right (expectation-literal-p (third form))))
      (cond ((and left (not right)) 0)
            ((and right (not left)) 1)))))

(defun literal-read-back-p (text value predicate package)
  (with-standard-io-syntax
    (let ((*package* package)
          (*read-eval* nil)
          (eof (gensym)))
      (handler-case
          (with-input-from-string (stream text)
            (let ((read-back (read stream nil eof)))
              (and (not (eq read-back eof))
                   (eq (read stream nil eof) eof)
                   (funcall predicate value read-back))))
        ((or reader-error package-error end-of-file type-error) () nil)))))

(defun literal-object-problem (value)
  (let ((visited (make-hash-table :test 'eq)))
    (labels ((walk (object)
               (typecase object
                 (structure-object
                  (return-from literal-object-problem
                    "Snapshot value contains a structure object that requires a load form."))
                 (standard-object
                  (return-from literal-object-problem
                    "Snapshot value contains a standard object that requires a load form."))
                 (string nil)
                 ((or cons vector)
                  (case (gethash object visited)
                    (:visiting
                     (return-from literal-object-problem "Snapshot value contains a circular reference."))
                    ((nil)
                     (setf (gethash object visited) :visiting)
                     (cond ((consp object)
                            (walk (car object))
                            (walk (cdr object)))
                           (t (map nil #'walk object)))
                     (setf (gethash object visited) :visited)))))))
      (walk value)
      nil)))

(defun literal-replacement (value predicate package passedp)
  (let ((object-problem (literal-object-problem value)))
    (multiple-value-bind (text problem)
        (if (stringp value)
            (snapshot-form-text value package)
            (snapshot-text value package :literalp t :print-circle (not (null object-problem))))
      (values (if (self-evaluating-literal-p value)
                  text
                  (concatenate 'string "'" text))
              (unless passedp
                (or problem object-problem
                    (unless (literal-read-back-p text value predicate package)
                      "Snapshot value does not read back equal under the assertion predicate.")))))))

(defclass literal-snapshot-failure (failed-assertion) ())

(defstruct snapshot-check
  source location package expected actual problem desc assertion original-class
  predicate (index 1) passedp)

(defstruct snapshot-run
  (lock (#+sbcl sb-thread:make-mutex #-sbcl bt2:make-lock :name "snapshot observations")
        :read-only t)
  (protected-locations (make-hash-table :test 'equal) :read-only t)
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

(defun snapshot-location-key (source location)
  (cons (first source) (rest location)))

(defun protect-snapshot-location (stats source location)
  (let ((run (and stats (stats-snapshot-run stats))))
    (when (and run location (plusp (second location)) (<= 0 (third location))
               (in-expected-failure-p stats))
      (#+sbcl sb-thread:with-mutex #-sbcl bt2:with-lock-held ((snapshot-run-lock run))
        (setf (gethash (snapshot-location-key source location)
                       (snapshot-run-protected-locations run))
              t)))))

(defun remember-snapshot (stats check assertion original-class)
  (let ((run (stats-snapshot-run stats)))
    (setf (snapshot-check-assertion check) assertion
          (snapshot-check-original-class check) original-class)
    (#+sbcl sb-thread:with-mutex #-sbcl bt2:with-lock-held ((snapshot-run-lock run))
      (push check (snapshot-run-checks run)))))

(defun same-snapshot-value-p (first second)
  (and (string= (snapshot-check-actual first) (snapshot-check-actual second))
       (equal (snapshot-check-problem first) (snapshot-check-problem second))))

(defun snapshot-request (check)
  (list (snapshot-check-source check)
        (rest (snapshot-check-location check))
        (snapshot-check-package check)
        (snapshot-check-expected check)
        (snapshot-check-actual check)
        (snapshot-check-predicate check)
        (snapshot-check-index check)))

(defun resolve-snapshot (check problem changed)
  (let ((assertion (snapshot-check-assertion check))
        (problem (or problem (snapshot-check-problem check))))
    (cond
      (problem
       (change-class assertion (if (snapshot-check-predicate check)
                                   'literal-snapshot-failure
                                   'failed-assertion)
                     :desc (snapshot-diagnostic (snapshot-check-expected check)
                                                (snapshot-check-actual check)
                                                t problem (snapshot-check-desc check)))
       (setf (gethash assertion changed) t))
      (t (change-class assertion 'passed-assertion)))))

(defun resolve-protected-snapshot (check changed)
  (let ((assertion (snapshot-check-assertion check))
        (class (snapshot-check-original-class check)))
    (change-class assertion class)
    (unless (typep assertion 'passed-assertion)
      (setf (gethash assertion changed) t))
    (when (and (null (snapshot-check-predicate check))
               (or (snapshot-check-problem check)
                   (string/= (snapshot-check-expected check) (snapshot-check-actual check))))
      (setf (slot-value assertion 'rove/core/result::desc)
            (snapshot-diagnostic (snapshot-check-expected check)
                                 (snapshot-check-actual check)
                                 t (snapshot-check-problem check)
                                 (snapshot-check-desc check))))))

(defun collect-snapshot-requests (checks protected-locations changed)
  (let ((locations (make-hash-table :test 'equal))
        (files (make-hash-table :test 'equal)))
    (dolist (check checks)
      (push check (gethash (snapshot-location-key (snapshot-check-source check)
                                                  (snapshot-check-location check))
                           locations)))
    (maphash
     (lambda (key group)
       (let ((check (first group)))
         (cond
           ((gethash key protected-locations)
            (dolist (item group)
              (resolve-protected-snapshot item changed)))
           ((and (snapshot-check-predicate check) (every #'snapshot-check-passedp group))
            (dolist (item group)
              (resolve-snapshot item nil changed)))
           ((not (every (lambda (other)
                          (and (same-snapshot-value-p check other)
                               (string= (snapshot-check-expected check)
                                        (snapshot-check-expected other))
                               (eq (snapshot-check-predicate check)
                                   (snapshot-check-predicate other))
                               (= (snapshot-check-index check) (snapshot-check-index other))
                               (equalp (snapshot-check-source check)
                                       (snapshot-check-source other))))
                        (rest group)))
            (dolist (item group)
              (resolve-snapshot item "Snapshot location received conflicting values or compiled literals."
                                changed)))
           ((or (snapshot-check-problem check)
                (and (not (snapshot-check-predicate check))
                     (string= (snapshot-check-expected check) (snapshot-check-actual check))))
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
             (files (collect-snapshot-requests checks (snapshot-run-protected-locations run) changed)))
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
    (literal-snapshot-failure t)
    (failed-assertion
     (let ((form (assertion-form object)))
       (and (consp form) (eq (first form) 'matches))))
    (test (some #'snapshot-failure-p (test-results object)))))
