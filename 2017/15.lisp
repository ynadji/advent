(in-package :aoc2017)

(defun generate-next-value (prev generator)
  (declare (optimize speed)
           (type fixnum prev))
  (let ((factor (if (eq generator 'a) 16807 48271)))
    (rem (the fixnum (* prev factor)) 2147483647)))

(defun generator-match? (v1 v2)
  (declare (optimize speed)
           (type fixnum v1 v2))
  (= (logand #x0000ffff v1)
     (logand #x0000ffff v2)))

(defun count-generator-matches (n v1 v2 &optional (fun #'generate-next-value))
  (loop repeat n
        for new-v1 = (funcall fun v1 'a)
        for new-v2 = (funcall fun v2 'b)
        do (setf v1 new-v1 v2 new-v2)
        count (generator-match? v1 v2)))

(defun day-15-part-1 (input-file)
  (destructuring-bind (v1 v2) (string-to-num-list (uiop:read-file-string input-file))
    (count-generator-matches 40000000 v1 v2)))

(defun generate-next-value-until-divisible (prev generator)
  (declare (optimize speed)
           (type fixnum prev))
  (let ((factor (if (eq generator 'a) 16807 48271))
        (divisor (if (eq generator 'a) 4 8)))
    (loop for next = (rem (the fixnum (* prev factor)) 2147483647)
          until (zerop (mod next divisor))
          finally (return next)
          do (setf prev next))))

(defun day-15-part-2 (input-file)
  (destructuring-bind (v1 v2) (string-to-num-list (uiop:read-file-string input-file))
    (count-generator-matches 5000000 v1 v2 #'generate-next-value-until-divisible)))

(defun day-15 ()
  (let ((f (fetch-day-input-file 2017 15)))
    (values (day-15-part-1 f)
            (day-15-part-2 f))))
