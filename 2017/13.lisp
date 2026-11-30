(in-package :aoc2017)

(defparameter test-input "0: 3
1: 2
4: 4
6: 4")

(declaim (inline caught? check-severity scanner-at-top?))

(defun parse-firewall (lines)
  (let* ((raw-firewall (mapcar #'string-to-num-list lines))
         (vec (make-array (1+ (apply #'max (mapcar #'first raw-firewall))) :initial-element nil)))
    (loop for (depth range) in raw-firewall do
      (setf (aref vec depth) range))
    vec))

(defun scanner-at-top? (i range &optional (waited 0))
  (declare (optimize speed)
           (type fixnum i range waited))
  (zerop (mod (+ i waited) (the fixnum (+ range (max 0 (- range 2)))))))

(defun caught? (i firewall &optional (waited 0))
  (declare (optimize speed))
  (ax:when-let ((range (svref firewall i)))
    (scanner-at-top? i range waited)))

(defun check-severity (firewall &optional (waited 0))
  (declare (optimize speed))
  (loop for i from 0 upto (the fixnum (1- (the fixnum (array-dimension firewall 0))))
        when (caught? i firewall waited)
          sum (the fixnum (* i (svref firewall i))) fixnum))

(defun day-13-part-1 (input-file)
  (check-severity (parse-firewall (uiop:read-file-lines input-file))))

(defun day-13-part-2 (input-file)
  (let ((firewall (parse-firewall (uiop:read-file-lines input-file))))
    (loop for i from 0
          until (and (not (caught? 0 firewall i))
                     (zerop (check-severity firewall i)))
          finally (return i))))

(defun day-13 ()
  (let ((f (fetch-day-input-file 2017 13)))
    (values (day-13-part-1 f)
            (day-13-part-2 f))))
