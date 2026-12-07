(in-package :aoc2026)

(defparameter test-input "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")

(defun halfway (c1 c2)
  (let ((half-diff (/ (- c2 c1) 2)))
    (+ half-diff c1)))

#+or(defgeneric compute-location (x)
  (:method ((x string))
    ))

(defun parse-location-instructions (lines)
  (flet ((parse-coords (s)
           (destructuring-bind (r i) (uiop:split-string s :separator '(#\,))
             (complex (parse-integer r) (parse-integer i)))))
    (loop with ht = (make-hash-table :test #'equal)
          for line in lines for fields = (uiop:split-string line) do
            (cond ((str:contains? "is at" line)
                   (setf (gethash (first fields) ht) (parse-coords (fourth fields))))
                  ((str:contains? "between" line)
                   (setf (gethash (first fields) ht) (list :between (fourth fields) (sixth fields))))
                  ((str:contains? "from" line)
                   (setf (gethash (first fields) ht) (list :delta (parse-coords (third fields)) (fifth fields)))))
          finally (return ht))))

(defun compute-location (k v ht)
  (declare (optimize debug))
  (unless (typep v 'complex)
    (flet ((known? (key) (ax:when-let ((val (gethash key ht)))
                           (and (typep val 'complex) val))))
      (ecase (first v)
        (:between (when (and (known? (second v)) (known? (third v)))
                    (setf (gethash k ht) (halfway (known? (second v)) (known? (third v))))))
        (:delta (when (known? (third v))
                  (setf (gethash k ht) (+ (second v) (known? (third v))))))))))

(defun find-shovel (ht &optional (key "SHOVEL"))
  (declare (optimize debug))
  (if (typep (gethash key ht) 'complex)
      (gethash key ht)
      (progn (loop for k in (ax:hash-table-keys ht) for v in (ax:hash-table-values ht) do
        (compute-location k v ht))
             (find-shovel ht))))

(defun day-07-part-1 (input-file)
  (find-shovel (parse-location-instructions (uiop:read-file-lines input-file))))

(defun day-07-part-2 (input-file)
  (find-shovel (parse-location-instructions (uiop:read-file-lines input-file)) "X"))

(defun day-07 ()
  (let ((f (fetch-day-input-file 2026 7)))
    (values (day-07-part-1 f)
            (day-07-part-2 f))))
