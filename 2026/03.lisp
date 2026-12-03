(in-package :aoc2026)

(defun complete-square (p1 p2)
  (flet ((next-delta (pos)
           (cons (cdr pos) (* -1 (car pos)))))
    (let* ((delta (pos- p2 p1))
           (p3 (pos+ p2 (next-delta delta)))
           (p4 (pos+ p3 (next-delta (next-delta delta)))))
      (list p1 p2 p3 p4))))

(defun square? (p1 p2 grid)
  (let ((square-points (complete-square p1 p2)))
    (every (lambda (p) (and (array-in-bounds-p grid (car p) (cdr p))
                       (char= #\# (paref grid p)))) square-points)))

(defun flat? (p1 p2)
  (let ((delta (pos- p2 p1)))
    (or (zerop (car delta))
        (zerop (cdr delta)))))

(defun count-squares (input-file)
  (multiple-value-bind (grid trees) (read-grid input-file :starts? (lambda (c) (char= c #\#)))
    (let ((trees (coerce trees 'vector))
          (normal 0) (all 0))
      (loop for i below (length trees)
            for p1 = (aref trees i) do
              (loop for j from (1+ i) below (length trees)
                    for p2 = (aref trees j) do
                      (unless (equal p1 p2)
                        (when (square? p1 p2 grid)
                          (incf all)
                          (when (flat? p1 p2)
                            (incf normal))))))
      (values (the fixnum (/ normal 2)) (the fixnum (/ all 2))))))

(defun day-03% (input-file)
  (count-squares input-file))

(defun day-03 ()
  (let ((f (fetch-day-input-file 2026 3)))
    (day-03% f)))
