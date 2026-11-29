(in-package :aoc2017)

(defparameter test-input "0 <-> 2
1 <-> 1
2 <-> 0, 3, 4
3 <-> 2, 4
4 <-> 2, 3, 6
5 <-> 6
6 <-> 4, 5")

(defun count-sets (ds n)
  (length (remove-duplicates
           (loop for i below n collect (disjoint-sets:disjoint-sets-find ds i)))))

(defun day-12% (input-file)
  (let* ((mappings (mapcar (lambda (line) (string-to-num-list (remove #\- line)))
                           (uiop:read-file-lines input-file)))
         (arity (1+ (apply #'max (ax:flatten mappings))))
         (dj (disjoint-sets:make-disjoint-sets arity)))
    (loop for mapping in mappings
          for x = (first mapping) do
            (loop for y in (rest mapping) do
              (disjoint-sets:disjoint-sets-join dj x y)))
    (values (loop for x across dj count (disjoint-sets:disjoint-sets-same-set-p dj (aref dj 0) x))
            (count-sets dj arity))))

(defun day-12 ()
  (let ((f (fetch-day-input-file 2017 12)))
    (day-12% f)))
