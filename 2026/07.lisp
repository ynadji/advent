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

(defun parse-location-instructions-lp (lines)
  (flet ((parse-coords (s)
           (mapcar #'parse-integer (uiop:split-string s :separator '(#\,)))))
    (let ((vars '()))
      (values (loop for line in lines for fields = (uiop:split-string line)
                    collect
                    (cond ((str:contains? "is at" line)
                           (pushnew (symb (first fields) "." "X") vars :test #'eq)
                           (pushnew (symb (first fields) "." "Y") vars :test #'eq)
                           `((= ,(symb (first fields) "." "X") ,(first (parse-coords (fourth fields))))
                             (= ,(symb (first fields) "." "Y") ,(second (parse-coords (fourth fields))))))
                          ((str:contains? "between" line)
                           ;; m = (a + b)/2
                           ;; 2m = (a + b)
                           ;; 2m.x = a.x + b.x, and
                           ;; 2m.y = a.y + b.y
                           (let ((m.x (symb (first fields) "." "X"))
                                 (m.y (symb (first fields) "." "Y"))
                                 (a.x (symb (fourth fields) "." "X"))
                                 (a.y (symb (fourth fields) "." "Y"))
                                 (b.x (symb (sixth fields) "." "X"))
                                 (b.y (symb (sixth fields) "." "Y")))
                             (pushnew m.x vars :test #'eq)
                             (pushnew m.y vars :test #'eq)
                             (pushnew a.x vars :test #'eq)
                             (pushnew a.y vars :test #'eq)
                             (pushnew b.x vars :test #'eq)
                             (pushnew b.y vars :test #'eq)
                             `((= (* 2 ,m.x) (+ ,a.x ,b.x))
                               (= (* 2 ,m.y) (+ ,a.y ,b.y)))))
                          ((str:contains? "from" line)
                           (let ((x.x (symb (first fields) "." "X"))
                                 (x.y (symb (first fields) "." "Y"))
                                 (y.x (symb (fifth fields) "." "X"))
                                 (y.y (symb (fifth fields) "." "Y")))
                             (pushnew x.x vars :test #'eq)
                             (pushnew x.y vars :test #'eq)
                             (pushnew y.x vars :test #'eq)
                             (pushnew y.y vars :test #'eq)
                             (destructuring-bind (d.x d.y) (parse-coords (third fields))
                               `((= ,x.x (+ ,y.x ,d.x))
                                 (= ,x.y (+ ,y.y ,d.y))))))))
              vars))))

(defun generate-linear-problem (input-file)
  (multiple-value-bind (constraints vars)
      (parse-location-instructions-lp (uiop:read-file-lines input-file))
    (values '(min (+ shovel.x shovel.y))
            (flatten-once constraints))))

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
             (find-shovel ht)))) ;; putting KEY here causes a stack overflow

(defun day-07-part-1 (input-file)
  (find-shovel (parse-location-instructions (uiop:read-file-lines input-file))))

(setf linear-programming:*solver* linear-programming-glpk:glpk-solver)

(defun day-07% (input-file)
  #+sbcl (sb-int:set-floating-point-modes :traps nil)
  (let ((*package* (find-package :aoc2026)))
   (multiple-value-bind (objective constraints) (generate-linear-problem input-file)
     (let ((solved (linear-programming:solve-problem (linear-programming:parse-linear-problem objective constraints))))
       (values (format nil "~a,~a"
                       (truncate (linear-programming:solution-variable solved 'shovel.x))
                       (truncate (linear-programming:solution-variable solved 'shovel.y)))
               (format nil "~a,~a"
                       (truncate (linear-programming:solution-variable solved 'x.x))
                       (truncate (linear-programming:solution-variable solved 'x.y))))))))

(defun day-07-part-2 (input-file)
  (find-shovel (parse-location-instructions (uiop:read-file-lines input-file)) "X"))

(defun day-07 ()
  (let ((f (fetch-day-input-file 2026 7)))
    (day-07% f)))
