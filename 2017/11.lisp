(in-package :aoc2017)

(defparameter dir-delta-alist
  '(("n" -1 . 0) ("ne" -1/2 . 1/2) ("e" 0 . 1) ("se" 1/2 . 1/2) ("s" 1 . 0) ("sw" 1/2 . -1/2)
    ("w" 0 . -1) ("nw" -1/2 . -1/2)))

(defun delta+ (p1 p2)
  (cons (+ (car p1) (car p2))
        (+ (cdr p1) (cdr p2))))

(defun dir->delta (dir)
  (ax:assoc-value dir-delta-alist dir :test #'equal))

(defun hex-walk (path-string)
  (declare (optimize (debug 3)))
  (flet ((distance-from-origin (pos)
           (+ (abs (cdr pos)) (max (abs (car pos)) (abs (cdr pos))))))
    (let ((directions (uiop:split-string path-string :separator '(#\,)))
          (pos (cons 0 0))
          (max-distance 0))
      (loop for dir in directions
            do (setf pos (delta+ pos (dir->delta dir)))
               (let ((current-distance (distance-from-origin pos)))
                 (when (> current-distance max-distance)
                   (setf max-distance current-distance))))
      (values (distance-from-origin pos)
              max-distance))))

(defun day-11% (input-file)
  (hex-walk (string-trim '(#\Newline) (uiop:read-file-string input-file))))

(defun day-11 ()
  (let ((f (fetch-day-input-file 2017 11)))
    (day-11% f)))
