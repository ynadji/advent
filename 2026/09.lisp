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

(defun dirs->piece (dirs)
  (flet ((set-equals (s1 s2)
           (ax:length= s1 s2 (intersection s1 s2))))
    (cond ((set-equals '(:north :east)  dirs) #\L)
          ((set-equals '(:north :south) dirs) #\|)
          ((set-equals '(:north :west)  dirs) #\J)
          ((set-equals '(:east :south)  dirs) #\F)
          ((set-equals '(:east :west)   dirs) #\-)
          ((set-equals '(:south :west)  dirs) #\7))))

(defun infer-trace! (grid pos)
  (flet ((infer! (accepted-directions)
           (when (ax:length= 2 accepted-directions)
             (setf (paref grid pos) (dirs->piece accepted-directions)))))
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

;;; Part 2: every non-# cell must end up on one loop. Part 1's inference does
;;; the forced moves; when it stalls we guess a piece for a "." and recurse.

(defun infer-all-traces! (grid)
  "Run INFER-TRACES! until the grid stops changing."
  (let ((cost 0))
    (loop for new-cost = (print-cost (infer-traces! grid))
          until (= new-cost cost)
          do (setf cost new-cost))
    grid))

(defun valid-traces? (grid)
  "No cell is stuck, and no closed loop exists unless it is the whole board."
  (let ((stuck? nil))
    (aops:each-index (i j)
      (let ((c (aref grid i j)))
        (unless (or stuck? (char= c #\#))
          (let ((n (length (2d-neighbors grid (cons i j) :reachable? #'09-reachable?))))
            (when (if (char= c #\.) (< n 2) (/= n 2))
              (setf stuck? t))))))
    (and (not stuck?)
         (let ((regions (flood-fill grid
                                    :include? (lambda (c) (char/= c #\#))
                                    :connected? (constantly t)
                                    :reachable? #'09-reachable-direct?)))
           (or (= 1 (hash-table-count regions))
               (loop for members being the hash-values of regions
                     never (loop for pos in members
                                 always (and (char/= #\. (paref grid pos))
                                             (= 2 (length (2d-neighbors grid pos :reachable? #'09-reachable-direct?)))))))))))

(defun first-dot (grid)
  (dotimes (i (array-dimension grid 0))
    (dotimes (j (array-dimension grid 1))
      (when (char= #\. (aref grid i j))
        (return-from first-dot (cons i j))))))

(defun repair-traces (grid)
  "Returns a repaired copy of GRID or NIL if it cannot be repaired."
  (let ((grid (infer-all-traces! (ax:copy-array grid))))
    (when (valid-traces? grid)
      (let ((pos (first-dot grid)))
        (if (null pos)
            grid
            (let ((pairs nil))
              (ax:map-combinations (lambda (p) (push p pairs))
                                   (nth-value 1 (2d-neighbors grid pos :reachable? #'09-reachable?))
                                   :length 2)
              (loop for dirs in pairs
                    for guess = (ax:copy-array grid)
                    do (setf (paref guess pos) (dirs->piece dirs))
                    thereis (repair-traces guess))))))))

(defun day-09-part-2 (input-file)
  (print-cost (repair-traces (read-grid input-file))))

(defun day-09 ()
  (let ((f (fetch-day-input-file 2026 9)))
    (values (day-09-part-1 f)
            (day-09-part-2 f))))
