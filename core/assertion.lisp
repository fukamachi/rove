(in-package #:cl-user)
(defpackage #:rove/core/assertion
  (:use #:cl
        #:rove/core/stats
        #:rove/core/result)
  (:shadow #:continue)
  (:import-from #:rove/core/snapshot
                #:matches
                #:*update-snapshots*
                #:snapshot-text
                #:snapshot-diagnostic
                #:compiled-snapshot-source
                #:make-snapshot-check
                #:remember-snapshot)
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
            ((or (eq (symbol-package (first step-form)) (find-package :cl))
                 (special-operator-p (first step-form))
                 (not (macro-function (first step-form)))
                 (get (first step-form) 'assertion))
             (cons step-form steps))
          (push step-form steps)))
      (list form)))

(defparameter *fail* '#:interrupt-with-error)
(defmacro form-inspect (form arguments &environment env)
  (if (and (consp form)
           (symbolp (first form))
           (not (special-operator-p (first form)))
           (not (macro-function (first form) env)))
      (let ((result (gensym "RESULT")))
        `(let ((,result
                 (list ,@(loop for arg in (rest form)
                               collect `(let ((value (form-inspect ,arg ,arguments)))
                                          (push (cons ',arg value) ,arguments)
                                          value)))))
           (if (find *fail* ,result :test 'eq)
               *fail*
               (apply #',(first form) ,result))))
      form))

(setf (get 'matches 'assertion) t)

(defmethod form-description ((function (eql 'matches)) args values &key negative)
  (declare (ignore values))
  (format nil "Expect ~W~:[~; not~] to match its snapshot." (first args) negative))

(defun %okng-record (form result arguments steps stacks reason duration desc class-fn positive source-location
                     &optional forced-class snapshot)
  (let* ((class (or forced-class
                    (funcall class-fn
                             (if (eq result *fail*)
                                 (not positive)
                                 (not (null result)))
                             reason)))
         (assertion
           (make-instance class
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
                          :source-location source-location)))
    (when snapshot
      (remember-snapshot *stats* snapshot assertion))
    (let ((*suppress-assertion-printing* (or snapshot *suppress-assertion-printing*)))
      (record *stats* assertion))
    result))

(defun debug-on-error-p ()
  (or *debug-on-error*
      (toplevel-stats-p *stats*)))

(defun source-filename ()
  #-sbcl nil
  #+sbcl
  (let ((sb-source (sb-c::make-definition-source-location)))
    (and sb-source
         (sb-c:definition-source-location-namestring sb-source))))

(defun record-snapshot (form value expected package steps start desc class-fn positive location source)
  (multiple-value-bind (actual problem) (snapshot-text value package)
    (let* ((matches-p (and (null problem) (string= expected actual)))
           (updating (and positive *stats* (stats-snapshot-run *stats*)))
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
                    (cond (snapshot 'rove/core/result::provisional-assertion)
                          (problem 'failed-assertion))
                    snapshot))))

(defmacro %okng (form desc class-fn positive)
  (let* ((form-steps (form-steps form))
         (form (gensym "FORM"))
         (expanded-form (first form-steps))
         (result (gensym "RESULT"))
         (arguments (gensym "ARGUMENTS"))
         (steps (gensym "STEPS"))
         (e (gensym "E"))
         (start (gensym "START"))
         (block-label (gensym "BLOCK"))
         (source-location (gensym "SOURCE-LOCATION"))
         (file (source-filename)))
    `(let* ((,start (get-internal-real-time))
            (,form ',expanded-form)
            (,arguments nil)
            (,steps ',(reverse form-steps))
            (,source-location
              #-sbcl nil
              #+sbcl
              ,(if file
                   `(cons ,file (multiple-value-list (sb-c::compile-file-line)))
                   nil)))
       (block ,block-label
         (handler-bind
             ((error (lambda (,e)
                       (%okng-record ,form *fail* (reverse ,arguments) ,steps
                                     (dissect:stack) ,e (rove/core/stats::calc-duration ,start)
                                     ,desc ,class-fn ,positive ,source-location)
                       (unless (debug-on-error-p)
                         (return-from ,block-label *fail*)))))
           ,(if (and (consp expanded-form) (eq (first expanded-form) 'matches))
                (destructuring-bind (value literal) (rest expanded-form)
                  (check-type literal string)
                  `(record-snapshot ,form ,value ,literal
                                    (find-package ,(package-name *package*))
                                    ,steps ,start ,desc ,class-fn ,positive ,source-location
                                    ',(when positive (compiled-snapshot-source))))
                `(let ((,result (form-inspect ,expanded-form ,arguments)))
                   (%okng-record ,form
                                 ,result (reverse ,arguments)
                                 ,steps
                                 nil
                                 nil
                                 (rove/core/stats::calc-duration ,start)
                                 ,desc
                                 ,class-fn
                                 ,positive
                                 ,source-location))))))))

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
  `(assert-ok ,form ,desc))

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
