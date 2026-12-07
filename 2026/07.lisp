(in-package :aoc2026)

(defparameter test-input "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B")

;; TODO: handroll gaussian elimination on complex numbers for practice.
;; see https://topaz.github.io/paste/#XQAAAQCVAgAAAAAAAAAhiAOiE3Xy2HzFN05OCwmeNOqwdmmZliwvIMsgISUWG+O7kZ+tRq0gPgJ6dN/Eqoi6vFxSjli43RlWsN+tefYdFW+XIGT7PxPYcaP5FSYG1l0ZDZCl39eFRIxQyGlu21w3/WLzy8n5s2hXyn9RNDCDfaxbMAeiA5AwlEj/n9jNjmzhtdPFl3nXfhLEwuggNmlX5gbhggVKeza9RXs932Xq7A9BWVCYE/Zz6dttP0WnGDTx/Nw2xXrIpIaKuA3ymokmD+Yy4JdkZDob9qD/MSa88Wj58uRI8T/a+H+659JPkbvyiHI2aHr5UKusy/B2LjopoM9TYoTgvDjdnplrpryhtZRWevKPSYwoG49DO7LQ4R8zBuHVCQ1k6RHCh1I94n+RedMB4q8UJd6dIYfc6FQ1t4ehAE/jrvehgbezFrV4xWdW3nzngsbWLK5z0S4UZvjpa00ksoq32Cir/59tMVQ=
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

(setf lp:*solver* lp-glpk:glpk-solver)

(defun day-07% (input-file)
  #+sbcl (sb-int:set-floating-point-modes :traps nil)
  (let ((*package* (find-package :aoc2026))) ; so tests properly intern symbols to :AOC2026
    (multiple-value-bind (objective constraints) (generate-linear-problem input-file)
      (let ((soln (lp:solve-problem (lp:parse-linear-problem objective constraints))))
        (flet ((solved-var (var) (truncate (lp:solution-variable soln var))))
         (values (format nil "~a,~a" (solved-var 'shovel.x) (solved-var 'shovel.y))
                 (format nil "~a,~a" (solved-var 'x.x) (solved-var 'x.y))))))))

(defun day-07 ()
  (let ((f (fetch-day-input-file 2026 7)))
    (day-07% f)))
