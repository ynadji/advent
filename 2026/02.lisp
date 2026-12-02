(in-package :aoc2026)

(defun waypoint-distance (w1 w2)
  (1+ (mod (- (position w2 "roygbv") (position w1 "roygbv") 1) 6)))

(defun travel-distance (program)
  (loop for prev = #\r then w
        for w across program
        sum (waypoint-distance prev w)))

(defun sort-furthest (w1 w2)
  (< (position w1 "rvbgyo") (position w2 "rvbgyo")))

(defun day-02% (input-file)
  (let ((waypoint-program (uiop:stripln (uiop:read-file-string input-file))))
    (values (travel-distance waypoint-program)
            (travel-distance (sort waypoint-program #'sort-furthest)))))

(defun day-02 ()
  (let ((f (fetch-day-input-file 2026 2)))
    (day-02% f)))
