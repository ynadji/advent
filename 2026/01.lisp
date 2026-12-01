(in-package :aoc2026)

(defun day-01% (input-file)
  (let ((freqs (frequencies (mapcar #'parse-integer (uiop:read-file-lines input-file)))))
    (values (apply #'* (mapcar #'car (subseq (sort freqs #'> :key #'cdr) 0 3)))
            (apply #'* (mapcar #'car (subseq (sort freqs #'< :key #'cdr) 0 3))))))

(defun day-01 ()
  (let ((f (fetch-day-input-file 2026 1)))
    (day-01% f)))
