(in-package :aoc2026)

(defparameter colors "roygbv")

(defun repeat-string (s n)
  (coerce (loop for i below n collect (char s (mod i (length s)))) 'string))

(defun *string= (s1 s2)
  (and (ax:length= s1 s2)
       (loop for c1 across s1 for c2 across s2
             always (or (char= c1 c2)
                        (or (char= c1 #\?) (char= c2 #\?))))))

(defun check-subsequence (s n)
  (let ((match (make-string n :initial-element #\.)))
    (loop for i from 0 below (length s)
          do (cond ((char= #\? (char s i)))
                   ((char= #\. (char match (mod i n))) (setf (char match (mod i n)) (char s i)))
                   ((char/= (char match (mod i n)) (char s i)) (return-from check-subsequence (values nil nil)))))
    (values (length match) match)))

(defun shortest-subsequence (s)
  (loop for i from 1 upto (length s)
        for (length string) = (multiple-value-list (check-subsequence s i))
        when length do (return (values length string))))

(defun day-04-part-1 (input-file)
  (apply #'+ (mapcar #'shortest-subsequence (uiop:read-file-lines input-file))))

(defun day-04-part-2 (input-file)
  (shortest-subsequence (remove #\Newline (uiop:read-file-string input-file))))

(defun day-04 ()
  (let ((f (fetch-day-input-file 2026 4)))
    (values (day-04-part-1 f)
            (day-04-part-2 f))))
