(in-package :aoc2026)

(defparameter test-input "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........")

(defun print-cost (grid)
  (flet ((print-cost% (c i j)
           (let ((pf (+ 1 i (* 1000 j))))
             (* pf
                (ecase c (#\| 2) (#\- 3) (#\F 5) (#\7 7) (#\L 11) (#\J 13) ((#\# #\.) 0))))))
    (let ((cost 0))
      (aops:each-index (i j)
        (incf cost (print-cost% (aref grid i j) i j)))
      cost)))

(defun connects? (c dir)
  (ecase dir
    (:north (find c ".|F7"))
    (:east  (find c ".-J7"))
    (:south (find c ".|LJ"))
    (:west  (find c ".-FL"))))

(defun connects-direct? (c dir)
  (ecase dir
    (:north (find c "|F7"))
    (:east  (find c "-J7"))
    (:south (find c "|LJ"))
    (:west  (find c "-FL"))))

(defun origin-of (pos dir)
  (pos- pos (cdr (assoc dir *cardinals/deltas*))))

(defun 09-reachable? (grid pos dir)
  (and (char/= #\# (paref grid pos))
       (connects? (paref grid pos) dir)
       (connects? (paref grid (origin-of pos dir)) (opposite-direction dir))))

(defun 09-reachable-direct? (grid pos dir)
  (and (char/= #\# (paref grid pos))
       (connects-direct? (paref grid pos) dir)
       (connects? (paref grid (origin-of pos dir)) (opposite-direction dir))))

(defun infer-trace! (grid pos)
  (labels ((set-equals (s1 s2)
             (ax:length= s1 s2 (intersection s1 s2)))
           (infer! (accepted-directions)
             (when (ax:length= 2 accepted-directions)
               (setf (paref grid pos)
                     (cond ((set-equals '(:north :east)  accepted-directions) #\L)
                           ((set-equals '(:north :south) accepted-directions) #\|)
                           ((set-equals '(:north :west)  accepted-directions) #\J)
                           ((set-equals '(:east :south)  accepted-directions) #\F)
                           ((set-equals '(:east :west)   accepted-directions) #\-)
                           ((set-equals '(:south :west)  accepted-directions) #\7))))))
    (when (char= #\. (paref grid pos))
      (let ((accepted-directions (nth-value 1 (2d-neighbors grid pos :reachable? #'09-reachable?)))
            (accepted-direct-directions (nth-value 1 (2d-neighbors grid pos :reachable? #'09-reachable-direct?))))
        (or (infer! accepted-directions)
            (infer! accepted-direct-directions))))))

(defun infer-traces! (grid)
  (aops:each-index (i j)
    (aref grid i j)
    (infer-trace! grid (cons i j)))
  grid)

(defun day-09-part-1 (input-file)
  (let ((grid (read-grid input-file))
        (cost 0))
    (loop for new-cost = (print-cost (infer-traces! grid))
          until (= new-cost cost)
          do (setf cost new-cost))
    (values cost
            grid)))

(defun day-09-part-2 (input-file) (progn input-file -1))

(defun day-09 ()
  (let ((f (fetch-day-input-file 2026 9)))
    (values (day-09-part-1 f)
            (day-09-part-2 f))))
