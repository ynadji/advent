(in-package :aoc2026)

(defparameter test-input "Seed: abcde
Password start: 60
Password length: 8")

(defun parse-pass-params (input-file)
  (let ((fields (mapcar #'uiop:split-string (uiop:read-file-lines input-file))))
    (values (second (first fields))
            (parse-integer (third (second fields)))
            (parse-integer (third (third fields))))))

(defun letter (i &optional (seed "abcde"))
  (if (< i (length seed))
      (char seed i)
      (progn (decf i (length seed))
             (let* ((root (truncate (1- (isqrt (1+ (* 8 i)))) 2))
                    (start (truncate (* root (1+ root)) 2)))
               (letter (- (* 2 root) (- i start)) seed)))))

(defun generate-password (seed start length)
  (coerce (loop repeat length for i from (1- start) collect (letter i seed)) 'string))

(defun day-08% (input-file)
  (multiple-value-bind (seed start length) (parse-pass-params input-file)
    (values (generate-password seed start length)
            (generate-password seed (+ start 100000000000000) length))))

(defun day-08 ()
  (let ((f (fetch-day-input-file 2026 8)))
    (day-08% f)))
