(defpackage #:rove/tests/print-case
  (:use #:cl #:rove)
  (:import-from #:rove/tests/quiet-reporter
                #:call-with-fixture
                #:capture-run))
(in-package #:rove/tests/print-case)

(deftest reporter-selection-with-print-case
  (call-with-fixture
   "(deftest passing (ok t))"
   (lambda (system)
     (uiop:with-temporary-file (:pathname marker :prefix "rove-print-case-")
       (let ((uiop:*temporary-directory*
               (merge-pathnames (make-pathname :directory (list :relative (pathname-name marker)))
                                (uiop:pathname-directory-pathname marker))))
         (ensure-directories-exist uiop:*temporary-directory*)
         (unwind-protect
              (dolist (print-case '(:downcase :capitalize))
                (dolist (style '(:spec :dot :quiet :none))
                  (let ((passed (capture-run (lambda ()
                                               (let ((*print-case* print-case))
                                                 (run system :style style))))))
                    (ok (eq t passed)
                        (format nil "~S with *print-case* ~S returned ~A"
                                style print-case passed)))))
           (uiop:delete-directory-tree uiop:*temporary-directory* :validate t)))))))
