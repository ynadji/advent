(in-package :aoc2026)

(defparameter test-input "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")

(defun parse-location-instructions (lines)
  (flet ((parse-coords (s)
           (mapcar #'parse-integer (uiop:split-string s :separator '(#\,))))
         (symbolicate (x) (values (symb x ".X") (symb x ".Y"))))
    (loop for line in lines for fields = (uiop:split-string line)
          collect
          (cond ((str:contains? "is at" line)
                 (multiple-value-bind (x.x x.y) (symbolicate (first fields))
                   (destructuring-bind (y.x y.y) (parse-coords (fourth fields))
                     `((= ,x.x ,y.x)
                       (= ,x.y ,y.y)))))
                ((str:contains? "between" line)
                 ;; m = (a + b)/2
                 ;; 2m = (a + b)
                 ;; 2m.x = a.x + b.x, and
                 ;; 2m.y = a.y + b.y
                 (multiple-value-bind (m.x m.y) (symbolicate (first fields))
                   (multiple-value-bind (a.x a.y) (symbolicate (fourth fields))
                     (multiple-value-bind (b.x b.y) (symbolicate (sixth fields))
                       `((= (* 2 ,m.x) (+ ,a.x ,b.x))
                         (= (* 2 ,m.y) (+ ,a.y ,b.y)))))))
                ((str:contains? "from" line)
                 (multiple-value-bind (x.x x.y) (symbolicate (first fields))
                   (multiple-value-bind (y.x y.y) (symbolicate (fifth fields))
                     (destructuring-bind (d.x d.y) (parse-coords (third fields))
                       `((= ,x.x (+ ,y.x ,d.x))
                         (= ,x.y (+ ,y.y ,d.y)))))))))))

(defun generate-linear-problem (input-file)
  (values '(min (+ shovel.x shovel.y))
          (flatten-once (parse-location-instructions (uiop:read-file-lines input-file)))))

(setf linear-programming:*solver* linear-programming-glpk:glpk-solver)

(defun day-07% (input-file)
  #+sbcl (sb-int:set-floating-point-modes :traps nil)
  (let ((*package* (find-package :aoc2026))) ; so tests properly intern symbols to :AOC2026
   (multiple-value-bind (objective constraints) (generate-linear-problem input-file)
     (let ((solved (linear-programming:solve-problem (linear-programming:parse-linear-problem objective constraints))))
       (values (format nil "~a,~a"
                       (truncate (linear-programming:solution-variable solved 'shovel.x))
                       (truncate (linear-programming:solution-variable solved 'shovel.y)))
               (format nil "~a,~a"
                       (truncate (linear-programming:solution-variable solved 'x.x))
                       (truncate (linear-programming:solution-variable solved 'x.y))))))))

(defun day-07 ()
  (let ((f (fetch-day-input-file 2026 7)))
    (day-07% f)))
