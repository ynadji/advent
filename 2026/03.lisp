(in-package :aoc2026)

(defparameter test-inputs
  '(
"#...#
.....
.....
.....
#...#"

    "#.###
.##.#
##.##
.#.#.
.##.#"

    "#...#..
.......
..#...#
.......
#...#..
.......
..#...#"

    "#.#.#
.....
#.#.#
.....
#.#.#"

    "#####
#####
#####
#####
#####"
    ))

(defparameter test-inputs-2
  '(
".#...
....#
.....
#....
...#."

"....#..
.......
#......
.......
......#
.......
..#...."

"#..#..#
.......
.......
#..#..#
.......
.......
#..#..#"

"#.###
.##.#
##.##
.#.#.
.##.#"

"#######
#######
#######
#######
#######
#######
#######"
    ))

(defun count-squares (grid)
  (let ((row-matches '())
        (num-squares 0))
    (flet ((corner? (pos)
             (and (array-in-bounds-p grid (car pos) (cdr pos))
                  (char= #\# (paref grid pos)))))
      (loop for i below (array-dimension grid 0) do
        (loop for j below (array-dimension grid 1)
              when (char= #\# (aref grid i j))
                do (push (cons i j) row-matches))
        (let ((row-matches (coerce (reverse row-matches) 'vector)))
          (loop for x below (array-dimension row-matches 0) do
            (loop for y from (1+ x) below (array-dimension row-matches 0)
                  for pos1 = (aref row-matches x)
                  for pos2 = (aref row-matches y)
                  for delta = (cons (cdr (pos- pos2 pos1)) 0)
                  when (and (corner? (pos+ pos1 delta))
                            (corner? (pos+ pos2 delta)))
                    do (incf num-squares))))
        (setf row-matches '()))
      num-squares)))

(defun day-03-part-1 (input-file)
  (count-squares (read-grid input-file)))

(defun complete-square (p1 p2)
  (flet ((next-delta (pos)
           (cons (cdr pos) (* -1 (car pos)))))
    (let* ((delta (pos- p2 p1))
           (p3 (pos+ p2 (next-delta delta)))
           (p4 (pos+ p3 (next-delta (next-delta delta)))))
     (list p1 p2 p3 p4))))

(defun square? (p1 p2 trees)
  (let ((square-points (complete-square p1 p2)))
    (every (lambda (p) (gethash p trees)) square-points)))

(defun count-rotated-squares (input-file)
  (multiple-value-bind (grid trees) (if (pathnamep input-file)
                                        (read-grid input-file :starts? (lambda (c) (char= c #\#)))
                                        (parse-grid input-file :starts? (lambda (c) (char= c #\#))))
    (declare (ignore grid))
    (let ((ht (make-hash-table :test #'equal)))
      (loop for pos in trees do (setf (gethash pos ht) t))
      (/ (loop for p1 in trees
             sum (loop for p2 in trees
                       unless (equal p1 p2)
                         count (square? p1 p2 ht)))
         4))))

(defun day-03-part-2 (input-file)
  (count-rotated-squares input-file))

(defun day-03 ()
  (let ((f (fetch-day-input-file 2026 3)))
    (values (day-03-part-1 f)
            (day-03-part-2 f))))
