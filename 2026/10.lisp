(in-package :aoc2026)

(defparameter test-input "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################")

(defun parse-region (region)
  (flet ((find-shelters (grid)
           (loop for i below (array-dimension grid 0)
                 append (loop for j below (array-dimension grid 1)
                              when (char= (aref grid i j) #\S)
                                collect (cons i j)))))
    (multiple-value-bind (grid starts) (parse-grid region :starts? (lambda (c) (char= #\@ c)))
      (values grid starts (find-shelters grid)))))

(defun 10-reachable? (M pos dir)
  (declare (ignore dir))
  (let ((c (paref M pos)))
    (or (char= c #\S)
        (char= c #\.))))

(defun cost-to-pos (dist pos)
  (loop for dir in *cardinals* minimize (gethash (make-instance 'state :dir dir :pos pos) dist)))

(defstruct robot pos shelters costs dist)

(defun solve-robot (grid robot-pos shelters)
  (flet ((make-starts (pos)
           (loop for dir in *cardinals* collect (make-instance 'state :dir dir :pos pos))))
    (let* ((dist (dijkstra (make-starts robot-pos) grid :reachable? #'10-reachable?))
           (ordered-solns (sort (loop for shelter in shelters
                                      for cost = (cost-to-pos dist shelter)
                                      when (< cost most-positive-fixnum)
                                        collect (cons (cost-to-pos dist shelter) shelter)) #'< :key #'first)))
      (make-robot :pos robot-pos
                  :shelters (mapcar #'cdr ordered-solns)
                  :costs (mapcar #'car ordered-solns)
                  :dist dist))))

(defun minimize-robot-distances (robots)
  (when (every (lambda (r) (ax:length= 1 (robot-costs r))) robots)
    (apply #'+ (mapcar (ax:compose #'first #'robot-costs) robots))))

(defun solve-region (region)
  (multiple-value-bind (grid starts shelters) (parse-region region)
    (loop for start in starts collect (solve-robot grid start shelters))))

(defun day-10-part-1 (input-file)
  (let ((regions (str:split (format nil "~%~%") (uiop:stripln (uiop:read-file-string input-file)))))
    (apply #'*
           (loop for region in regions
                 for robots = (solve-region region)
                 for min-cost = (minimize-robot-distances robots)
                 collect min-cost))))

(defun move-all (grid state)
  (flet ((move (pos)
           (loop for dir in *cardinals*
                 if (find (peek dir pos grid) ".@S")
                   collect (advance dir pos)
                 else
                   collect pos)))
    (let ((new-states (transpose (mapcar #'move state))))
      (loop for dir in *cardinals*
            for new-state in new-states
            unless (equal state new-state)
              collect new-state into moved and
            collect dir into dirs
            finally (return (values moved dirs))))))


;; hmm this didn't work. just crashed lol.
(defun max-min-taxi-distance (state shelters)
  (loop for pos in state
        for shelter in shelters
        for delta = (pos- shelter pos)
        maximize (+ (abs (car delta)) (abs (cdr delta)))))

;;            Self        Total        Cumul
;;   Nr  Count     %  Count     %  Count     %    Calls  Function
;; ------------------------------------------------------------------------
;;    1    268  21.5    281  22.6    268  21.5        -  (LABELS SB-IMPL::EQUAL-NOT-INLINE :IN EQUAL)
;;    2    245  19.7    262  21.0    513  41.2        -  (FLET SB-IMPL::INSERT-AT :IN "SYS:SRC;CODE;TARGET-HASH-TABLE.LISP")
;;    3     97   7.8    355  28.5    610  49.0        -  MOVE-ALL
;;    4     95   7.6     95   7.6    705  56.6        -  POS+
;;    5     67   5.4    127  10.2    772  62.0        -  (LABELS SB-IMPL::SXHASH-RECURSE :IN SB-IMPL::PERHAPS-TRUNCATED-EQUAL-HASH)
;;    6     49   3.9     49   3.9    821  65.9        -  foreign function __select
;;    7     46   3.7     46   3.7    867  69.6        -  LIST
;;    8     44   3.5    364  29.2    911  73.1        -  SB-IMPL::GETHASH/EQUAL
;;    9     34   2.7     50   4.0    945  75.8        -  SB-KERNEL:%ASSOC
;;   10     32   2.6     32   2.6    977  78.4        -  (SB-VM::OPTIMIZED-DATA-VECTOR-SET T)
;;   11     24   1.9     30   2.4   1001  80.3        -  MAX-MIN-TAXI-DISTANCE
;;   12     18   1.4   1163  93.3   1019  81.8        -  A*-SEARCH-FAST
;;
;; SXHASH only considers the first 5 entries of a list
(defun broadcast-solve (region)
  (multiple-value-bind (grid starts) (parse-region region)
    (let ((final-shelters (mapcar (ax:compose #'first #'robot-shelters) (solve-region region))))
      (flet ((goal-p (state)
               (every (lambda (p) (char= #\S (paref grid p))) state))
             (successors (state)
               (move-all grid state))
             (cost-left-fn (state)
               (max-min-taxi-distance state final-shelters)))
        (a*-search-fast (list (make-path :state starts)) #'goal-p #'successors (constantly 1) #'cost-left-fn :test #'equal)))))

(defun day-10-part-2 (input-file)
  (let ((regions (str:split (format nil "~%~%") (uiop:stripln (uiop:read-file-string input-file)))))
    (flet ((getit (region)
             (path-total-cost (broadcast-solve region))))
     (apply #'* (mapcar #'getit regions)))))

(defun day-10 ()
  (let ((f (fetch-day-input-file 2026 10)))
    (values (day-10-part-1 f)
            (day-10-part-2 f))))
