(in-package :aoc2017)

(defparameter test-input "0: 3
1: 2
4: 4
6: 4")

(defun parse-firewall (lines)
  (let ((firewall (make-hash-table)))
    (loop for line in lines for nums = (string-to-num-list line)
          do (setf (gethash (first nums) firewall) (second nums)))
    firewall))

(defun scanner-at-top? (i range &optional (waited 0))
  (zerop (mod (+ i waited) (+ range (max 0 (- range 2))))))

(defun caught? (i firewall &optional (waited 0))
  (ax:when-let ((range (gethash i firewall)))
    (scanner-at-top? i range waited)))

(defun check-severity (firewall &optional (waited 0))
  (loop for i from 0 upto (apply #'max (ax:hash-table-keys firewall))
        when (caught? i firewall waited)
          sum (* i (gethash i firewall))))

(defun day-13-part-1 (input-file)
  (check-severity (parse-firewall (uiop:read-file-lines input-file))))

(defun day-13-part-2 (input-file)
  (let ((firewall (parse-firewall (uiop:read-file-lines input-file))))
    (loop for i from 0
          until (and (zerop (check-severity firewall i))
                     (not (caught? 0 firewall i)))
          finally (return i))))

(defun day-13 ()
  (let ((f (fetch-day-input-file 2017 13)))
    (values (day-13-part-1 f)
            (day-13-part-2 f))))
