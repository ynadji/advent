(in-package :aoc2017)

(defparameter test-input "3, 4, 1, 5")

(defun reverse-subseq! (seq start end)
  (if (and (array-in-bounds-p seq start) (array-in-bounds-p seq end))
      (setf (subseq seq start end) (reverse (subseq seq start end)))
      (let* ((front (subseq seq start))
             (back (subseq seq 0 (mod end (length seq))))
             (combined (reverse (concatenate 'vector front back))))
        (setf (subseq seq 0 (mod end (length seq))) (subseq combined (length front))
              (subseq seq start) (subseq combined 0 (length front)))))
  seq)

(defun knot-hash (vec lengths &optional (i 0) (skip 0))
  (loop for length in lengths
        do (reverse-subseq! vec i (+ i length))
           (setf i (mod (+ length skip i) (length vec)))
           (incf skip))
  (values (* (aref vec 0)
             (aref vec 1))
          i skip))

(defun day-10-part-1 (input-file)
  (let ((lengths (string-to-num-list (uiop:read-file-string input-file))))
    (knot-hash (coerce (loop for i below 256 collect i) 'vector) lengths)))

(defun string-to-ascii-codes (s)
  (concatenate 'list
               (map 'list #'char-code (string-trim '(#\Newline) s))
               (string-to-num-list "17, 31, 73, 47, 23")))

(defun format-knot-hash (vec)
  (apply #'concatenate 'string
         (loop with start = 0
               while (< start 256)
               collect (string-downcase (format nil "~2,'0x" (apply #'logxor (coerce (subseq vec start (+ 16 start)) 'list))))
               do (incf start 16))))

(defun knot-hash-string (s)
  (let ((lengths (string-to-ascii-codes s))
        (vec (coerce (loop for i below 256 collect i) 'vector))
        (i 0)
        (skip 0))
    (loop repeat 64
          for (res new-i new-skip) = (multiple-value-list (knot-hash vec lengths i skip))
          do (setf i new-i skip new-skip))
    (format-knot-hash vec)))

(defun day-10-part-2 (input-file)
  (knot-hash-string (uiop:read-file-string input-file)))

(defun day-10 ()
  (let ((f (fetch-day-input-file 2017 10)))
    (values (day-10-part-1 f)
            (day-10-part-2 f))))
