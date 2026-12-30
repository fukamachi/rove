(in-package #:cl-user)
(defpackage #:rove/core/assertion
  (:use #:cl
        #:rove/core/stats
        #:rove/core/result)
  (:shadow #:continue)
  (:import-from #:rove/core/diff
                #:comparison-form-p
                #:maybe-value-diff)
  (:import-from #:rove/core/snapshot
                #:matches
                #:*update-snapshots*
                #:snapshot-text
                #:snapshot-diagnostic
                #:compiled-snapshot-source
                #:make-snapshot-check
                #:remember-snapshot
                #:protect-snapshot-location
                #:literal-expectation-index
                #:snapshot-form-text
                #:literal-replacement
                #:literal-snapshot-failure)
  #+sbcl
  (:import-from #:rove/core/backtrace #:capture-stack)
  #-sbcl
  (:import-from #:dissect
                #:stack)
  (:export #:*debug-on-error*
           #:*quit-on-failure*
           #:ok
           #:ng
           #:assert-ok
           #:assert-ng
           #:signals
           #:outputs
           #:matches
           #:*update-snapshots*
           #:expands
           #:pass
           #:fail
           #:skip
           #:quit-early))
(in-package #:rove/core/assertion)

(defvar *debug-on-error*
  (let ((debug-on-error-symbol (intern (string :*rove-debug-on-error*) :cl-user)))
    (and (boundp debug-on-error-symbol)
         (symbol-value debug-on-error-symbol))))

(defvar *quit-on-failure*
  (let ((quit-on-failure-symbol (intern (string :*rove-quit-on-failure*) :cl-user)))
    (and (boundp quit-on-failure-symbol)
         (symbol-value quit-on-failure-symbol))))

(define-condition quit-early () ())

(defun form-steps (form)
  (if (consp form)
      (let ((steps '()))
        (do ((step-form form (macroexpand-1 step-form)))
            ((or (atom step-form)
                 (not (symbolp (first step-form)))
                 (eq (symbol-package (first step-form)) (find-package :cl))
                 (special-operator-p (first step-form))
                 (not (macro-function (first step-form)))
                 (get (first step-form) 'assertion))
             (cons step-form steps))
          (push step-form steps)))
      (list form)))

(defparameter *fail* '#:interrupt-with-error)
(defstruct inspection
  arguments
  operands)

(defun capture-argument (inspection form value)
  (push (cons form value) (inspection-arguments inspection))
  value)

(defun failed-operand-p (operands)
  (find *fail* operands :test #'eq))

(defmacro form-inspect (form inspection &optional save-operands &environment env)
  (if (and (consp form)
           (symbolp (first form))
           (not (special-operator-p (first form)))
           (not (macro-function (first form) env)))
      (let ((operands (gensym "OPERANDS")))
        `(let ((,operands
                 (list ,@(loop for arg in (rest form)
                               collect `(capture-argument ,inspection ',arg
                                                           (form-inspect ,arg ,inspection))))))
           ,@(when save-operands
               `((setf (inspection-operands ,inspection) ,operands)))
           (if (failed-operand-p ,operands)
               *fail*
               (apply #',(first form) ,operands))))
      form))

(setf (get 'matches 'assertion) t)

(defmethod form-description ((function (eql 'matches)) args values &key negative)
  (declare (ignore values))
  (format nil "Expect ~W~:[~; not~] to match its snapshot." (first args) negative))

(defun %okng-record (form result arguments steps stacks reason duration desc class-fn positive source-location
                     &optional forced-class snapshot operands)
  (let* ((class (or forced-class
                    (funcall class-fn
                             (if (eq result *fail*)
                                 (not positive)
                                 (not (null result)))
                             reason)))
         (assertion
           (make-instance (if snapshot 'rove/core/result::provisional-assertion class)
                          :form form
                          :steps steps
                          :args (unless reason (mapcar #'car arguments))
                          :values (unless reason (mapcar #'cdr arguments))
                          :captures (when (and *stats*
                                               (rove/core/stats::capture-assertion-p class (stats-context *stats*)))
                                      (rove/core/stats::capture-arguments arguments))
                          :reason reason
                          :desc desc
                          :duration duration
                          :stacks stacks
                          :labels (and *stats*
                                       (stats-context-labels *stats*))
                          :negative (not positive)
                          :source-location source-location
                          :diff
                          (when (and positive operands (null forced-class)
                                     (subtypep class 'failed)
                                     (not (eq result *fail*))
                                     (not (failed-operand-p operands)))
                            (maybe-value-diff form operands)))))
    (when snapshot
      (remember-snapshot *stats* snapshot assertion class))
    (let ((*suppress-assertion-printing* (or snapshot *suppress-assertion-printing*)))
      (record *stats* assertion))
    result))

(defun debug-on-error-p ()
  (and (not (rove/core/stats::closed-worker-p *stats*))
       (or *debug-on-error*
           (toplevel-stats-p *stats*))))

(defun source-filename ()
  #-sbcl nil
  #+sbcl
  (let ((sb-source (sb-c::make-definition-source-location)))
    (and sb-source
         (sb-c:definition-source-location-namestring sb-source))))

(defun record-snapshot (form value expected package steps start desc class-fn positive location source)
  (multiple-value-bind (actual problem) (snapshot-text value package)
    (let* ((matches-p (and (null problem) (string= expected actual)))
           (updating (and positive (snapshot-updating-p *stats*)))
           (snapshot (when (and updating source location
                                (plusp (second location)) (<= 0 (third location)))
                       (make-snapshot-check :source source :location location :package package
                                            :actual actual :expected expected :problem problem
                                            :desc desc)))
           (problem (or problem
                        (when (and updating (not matches-p) (null snapshot))
                          "Snapshot updates require a source location from SBCL compile-file.")))
           (diagnostic (when (and (null snapshot)
                                  (or problem (if positive (not matches-p) matches-p)))
                         (snapshot-diagnostic expected actual positive problem desc))))
      (%okng-record form matches-p nil steps nil nil
                    (rove/core/stats::calc-duration start)
                    (or diagnostic desc)
                    class-fn positive location
                    (when problem 'failed-assertion)
                    snapshot))))

(defun record-literal-expectation (form result arguments steps start desc class-fn location
                                   operands index package source)
  (let ((duration (rove/core/stats::calc-duration start))
        snapshot diagnostic)
    (when (and (snapshot-updating-p *stats*) (not (eq result *fail*)))
      (let ((located (and source location (plusp (second location)) (<= 0 (third location)))))
        (when (or located (not result))
          (let ((predicate (first form))
                (expected (snapshot-form-text (nth (1+ index) form) package)))
            (multiple-value-bind (actual problem)
                (literal-replacement (nth (- 1 index) operands) predicate package result)
              (cond (located
                     (setf snapshot (make-snapshot-check
                                     :source source :location location :package package
                                     :expected expected :actual actual :problem problem :desc desc
                                     :predicate predicate :index index :passedp result)))
                    (t
                     (setf diagnostic
                           (snapshot-diagnostic
                            expected actual t
                            (or problem "Snapshot updates require a source location from SBCL compile-file.")
                            desc)))))))))
    (%okng-record form result arguments steps nil nil duration (or diagnostic desc)
                  class-fn t location
                  (cond (snapshot 'rove/core/result::provisional-assertion)
                        (diagnostic 'literal-snapshot-failure))
                  snapshot
                  operands)))

(defun call-with-assertion (evaluate recording-options form steps positive location
                            &optional snapshot-expected literal-index package-name source)
  (let ((start (get-internal-real-time))
        (inspection (make-inspection)))
    (when source
      (protect-snapshot-location *stats* source location))
    (handler-bind
        ((error (lambda (condition)
                  (let ((result *fail*)
                        (arguments (reverse (inspection-arguments inspection)))
                        (stacks #+sbcl (capture-stack)
                                #-sbcl (dissect:stack))
                        (duration (rove/core/stats::calc-duration start)))
                    (multiple-value-bind (desc class-fn) (funcall recording-options)
                      (%okng-record form result arguments steps stacks condition duration
                                    desc class-fn positive location)))
                  (unless (debug-on-error-p)
                    (return-from call-with-assertion *fail*)))))
      (let ((result (funcall evaluate inspection)))
        (cond
          (snapshot-expected
           (let ((package (find-package package-name)))
             (multiple-value-bind (desc class-fn) (funcall recording-options)
               (record-snapshot form result snapshot-expected package steps start
                                desc class-fn positive location source))))
          (literal-index
           (let ((arguments (reverse (inspection-arguments inspection))))
             (multiple-value-bind (desc class-fn) (funcall recording-options)
               (record-literal-expectation
                form result arguments steps start desc class-fn location
                (inspection-operands inspection) literal-index (find-package package-name) source))))
          (t
           (let ((arguments (reverse (inspection-arguments inspection)))
                 (duration (rove/core/stats::calc-duration start)))
             (multiple-value-bind (desc class-fn) (funcall recording-options)
               (%okng-record form result arguments steps nil nil duration
                             desc class-fn positive location
                             nil nil (inspection-operands inspection))))))))))

(defmacro %okng (form desc class-fn positive &optional literal-updates)
  (let* ((literal-index (when literal-updates (literal-expectation-index form)))
         (steps (form-steps form))
         (expanded-form (first steps))
         (inspection (gensym "INSPECTION"))
         (file (source-filename))
         (snapshot-p (and (consp expanded-form) (eq (first expanded-form) 'matches))))
    (when snapshot-p
      (destructuring-bind (value literal) (rest expanded-form)
        (declare (ignore value))
        (check-type literal string)))
    `(call-with-assertion
      (lambda (,inspection)
        (declare (ignorable ,inspection))
        ,(if snapshot-p
             (second expanded-form)
             `(form-inspect ,expanded-form ,inspection
                            ,(or literal-index (comparison-form-p expanded-form)))))
      (lambda () (values ,desc ,class-fn))
      ',expanded-form
      ',(reverse steps)
      ,positive
      #-sbcl nil
      #+sbcl ,(when file `(cons ,file (multiple-value-list (sb-c::compile-file-line))))
      ,@(when (or snapshot-p literal-index)
          `(,(when snapshot-p (third expanded-form))
            ,literal-index
            ,(package-name *package*)
            ',(when (or (and snapshot-p positive) literal-index)
                (compiled-snapshot-source)))))))

(defun ok-assertion-class (result error)
  (declare (ignore error))
  (if result
      'passed-assertion
      'failed-assertion))

(defun ng-assertion-class (result error)
  (cond
    (error 'failed-assertion)
    (result 'failed-assertion)
    (t 'passed-assertion)))

(defmacro assert-ok (form &optional desc class-fn)
  `(%okng ,form ,desc ,(or class-fn '#'ok-assertion-class) t))

(defmacro assert-ng (form &optional desc class-fn)
  `(%okng ,form ,desc ,(or class-fn '#'ng-assertion-class) nil))

(defmacro ok (form &optional desc)
  `(%okng ,form ,desc #'ok-assertion-class t t))

(defmacro ng (form &optional desc)
  `(assert-ng ,form ,desc))

(defmacro signals (form &optional (condition ''error))
  "Returns t if given form raise condition of given type,
   and nil otherwise.

   Warning:
   Use only in conjunction with `ok' macro to build an assertion."
  (let ((c (gensym))
        (condition-type (gensym)))
    `(let ((,condition-type ,condition))
       (typep (block nil
                (handler-bind ((condition
                                 (lambda (,c)
                                   (when (typep ,c ,condition-type)
                                     (return ,c)))))
                  ,form
                  nil))
              ,condition-type))))
(setf (get 'signals 'assertion) t)

(defun unwrap-quoted (value)
  (if (and (consp value)
           (eq (first value) 'quote))
      (second value)
      value))

(defmethod form-description ((function (eql 'signals)) args values &key negative)
  (format nil "Expect ~W~:[~; not~] to signal ~A."
          (first args)
          negative
          (or (unwrap-quoted (second args)) 'cl:error)))

(defmacro output-of (form &optional (stream '*standard-output*))
  `(with-output-to-string (,stream)
     ,form))

(defmacro outputs (form content &optional (stream '*standard-output*))
  `(equal (output-of ,form ,stream) ,content))
(setf (get 'outputs 'assertion) nil)

(defmethod form-description ((function (eql 'outputs)) args values &key negative)
  (format nil "Expect ~W~:[~; not~] to output ~S."
          (first args)
          negative
          (second args)))

(defun equal* (x y)
  (flet ((equal-or-both-uninterned-symbol-p (x1 y1)
           (or (equal x1 y1)
               (and (symbolp x1) (symbolp y1)
                    (null (symbol-package x1))
                    (null (symbol-package y1))))))
    (tree-equal x y :test #'equal-or-both-uninterned-symbol-p)))

(defmacro expands (form expanded-form &optional env)
  `(equal* (macroexpand-1 ,form ,env) ,expanded-form))
(setf (get 'expands 'assertion) nil)

(defmethod form-description ((function (eql 'expands)) args values &key negative)
  (declare (ignore values))
  (format nil "Expect ~W~:[~; not~] to be expanded to ~W."
          (first args)
          negative
          (second args)))

(defun pass (desc)
  (record *stats*
          (make-instance 'passed-assertion
                         :form t
                         :desc desc))
  t)

(defun fail (desc)
  (record *stats*
          (make-instance 'failed-assertion
                         :form t
                         :desc desc))
  nil)

(defun skip (desc)
  (record *stats*
          (make-instance 'pending-assertion
                         :form t
                         :desc desc))
  t)
