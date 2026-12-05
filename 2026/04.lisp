(in-package :aoc2026)

(defun valid-subsequence? (s n)
  (let ((match (make-string n :initial-element #\.)))
    (loop for i from 0 below (length s) for c = (char s i)
          for index = (mod i n)
          do (cond ((char= #\? c))
                   ((char= #\. (char match index)) (setf (char match index) c))
                   ((char/= (char match index) c) (return-from valid-subsequence? nil))))
    n))

(defun shortest-subsequence (s)
  (loop for i from 1 upto (length s)
        when (valid-subsequence? s i)
          do (return i)))

(defun day-04-part-1 (input-file)
  (apply #'+ (mapcar #'shortest-subsequence (uiop:read-file-lines input-file))))

(defun day-04-part-2 (input-file)
  (shortest-subsequence (remove #\Newline (uiop:read-file-string input-file))))

(defun day-04 ()
  (let ((f (fetch-day-input-file 2026 4)))
    (values (day-04-part-1 f)
            (day-04-part-2 f))))
