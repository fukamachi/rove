(in-package #:cl-user)
(defpackage #:rove/core/diff
  (:use #:cl)
  (:export #:*diff-print-length*
           #:*diff-print-level*
           #:*diff-max-cells*
           #:comparison-form-p
           #:format-value-diff
           #:maybe-value-diff))
(in-package #:rove/core/diff)

(defvar *diff-print-length* 100
  "*PRINT-LENGTH* used while printing left/right values, unless already bound.")
(defvar *diff-print-level* 10
  "*PRINT-LEVEL* used while printing left/right values, unless already bound.")

(defvar *diff-max-cells* 1000000
  "Largest LCS table (lines x lines, common head and tail excluded) a line
diff may build. Bigger inputs get a one-line note instead of a diff.")

(defparameter *diff-context-lines* 3
  "Unchanged lines shown around each change in a line diff.")

(defparameter *comparison-ops*
  '(equal equalp string= string-equal eql =))

(defun comparison-form-p (form)
  (and (consp form)
       (symbolp (first form))
       (member (first form) *comparison-ops* :test #'eq)
       (= (length (rest form)) 2)))

(defun split-lines (string)
  (let ((lines '())
        (start 0))
    (loop for i from 0 below (length string)
          when (char= (char string i) #\Newline)
            do (push (subseq string start i) lines)
               (setf start (1+ i)))
    (push (subseq string start) lines)
    (nreverse lines)))

(defun line-diff (left right)
  "Longest-common-subsequence diff of two line lists.
Returns a list of (:same line), (:delete line) and (:insert line), or NIL
when the lines that differ need a table over *DIFF-MAX-CELLS*."
  (let* ((l (coerce left 'vector))
         (r (coerce right 'vector))
         (n (length l))
         (m (length r))
         ;; Common head and tail need no table.
         (head (loop for k from 0
                     while (and (< k n) (< k m) (string= (aref l k) (aref r k)))
                     finally (return k)))
         (tail (loop for k from 0
                     while (and (< k (- n head)) (< k (- m head))
                                (string= (aref l (- n k 1)) (aref r (- m k 1))))
                     finally (return k)))
         (n2 (- n head tail))
         (m2 (- m head tail)))
    (when (> (* (1+ n2) (1+ m2)) *diff-max-cells*)
      (return-from line-diff nil))
    ;; lcs[i][j] = LCS length of l[head+i..] and r[head+j..] within the middle
    (let ((lcs (make-array (list (1+ n2) (1+ m2)) :element-type 'fixnum :initial-element 0))
          (ops '()))
      (flet ((same-p (i j)
               (string= (aref l (+ head i)) (aref r (+ head j)))))
        (loop for i from (1- n2) downto 0
              do (loop for j from (1- m2) downto 0
                       do (setf (aref lcs i j)
                                (if (same-p i j)
                                    (1+ (aref lcs (1+ i) (1+ j)))
                                    (max (aref lcs (1+ i) j)
                                         (aref lcs i (1+ j)))))))
        (loop for k from 0 below head
              do (push (list :same (aref l k)) ops))
        (let ((i 0) (j 0))
          (loop while (or (< i n2) (< j m2))
                do (cond
                     ((and (< i n2) (< j m2) (same-p i j))
                      (push (list :same (aref l (+ head i))) ops)
                      (incf i) (incf j))
                     ((and (< i n2)
                           (or (= j m2) (>= (aref lcs (1+ i) j) (aref lcs i (1+ j)))))
                      (push (list :delete (aref l (+ head i))) ops)
                      (incf i))
                     (t
                      (push (list :insert (aref r (+ head j))) ops)
                      (incf j)))))
        (loop for k from (- n tail) below n
              do (push (list :same (aref l k)) ops)))
      (nreverse ops))))

(defun diff-hunks (ops context)
  "Group OPS into hunks: changed lines with up to CONTEXT unchanged lines
around them. Returns a list of (left-start left-count right-start right-count ops),
starts counted from 1."
  (let* ((ops (coerce ops 'vector))
         (count (length ops))
         (keep (make-array count :element-type 'bit :initial-element 0))
         (left 1)
         (right 1)
         (i 0)
         (hunks '()))
    (loop for k from 0 below count
          unless (eq (first (aref ops k)) :same)
            do (loop for c from (max 0 (- k context)) to (min (1- count) (+ k context))
                     do (setf (sbit keep c) 1)))
    (loop while (< i count)
          do (if (zerop (sbit keep i))
                 (progn (incf left) (incf right) (incf i))
                 (let ((left-start left)
                       (right-start right)
                       (hunk '()))
                   (loop while (and (< i count) (= 1 (sbit keep i)))
                         do (let ((op (aref ops i)))
                              (push op hunk)
                              (ecase (first op)
                                (:same (incf left) (incf right))
                                (:delete (incf left))
                                (:insert (incf right))))
                            (incf i))
                   (push (list left-start (- left left-start)
                               right-start (- right right-start)
                               (nreverse hunk))
                         hunks))))
    (nreverse hunks)))

(defun format-value-diff (left right)
  (let ((*print-circle* t)
        (*print-length* (or *print-length* *diff-print-length*))
        (*print-level* (or *print-level* *diff-print-level*)))
    (with-output-to-string (out)
      (if (and (stringp left) (stringp right)
               (find #\Newline left) (find #\Newline right))
          ;; Multi-line strings: only the changed lines, not the whole values.
          (let* ((left-lines (split-lines left))
                 (right-lines (split-lines right))
                 (ops (line-diff left-lines right-lines))
                 (hunks (and ops (diff-hunks ops *diff-context-lines*))))
            (format out "~%    --- left~%    +++ right")
            (cond
              ((null ops)
               (format out "~%    (line diff skipped: ~D and ~D lines, too many differ)"
                       (length left-lines) (length right-lines)))
              ((null hunks)
               (format out "~%    (no line differs)"))
              (t
               (loop for (ls ln rs rn lines) in hunks
                     do (format out "~%    @@ -~D,~D +~D,~D @@"
                                (if (zerop ln) (1- ls) ls) ln
                                (if (zerop rn) (1- rs) rs) rn)
                        (loop for (kind line) in lines
                              do (format out "~%    ~A~A"
                                         (ecase kind (:same " ") (:delete "-") (:insert "+"))
                                         line))))))
          (format out "~%    left:  ~S~%    right: ~S" left right)))))

(defun maybe-value-diff (form values)
  "Return a diff string when FORM is a two-argument comparison and VALUES
are its two argument values, otherwise NIL."
  (when (and (comparison-form-p form)
             (listp values)
             (= (length values) 2))
    (format-value-diff (first values) (second values))))
