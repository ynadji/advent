(in-package :aoc2017)

(defun knot-hash-hex-to-binary (hash)
  (apply #'concatenate 'string (loop for c across hash
                                     collect (format nil "~4,'0b" (parse-integer (string c) :radix 16)))))

(defun count-used-squares (hash-input)
  (loop for i below 128
        sum (count #\1 (knot-hash-hex-to-binary (knot-hash-string (format nil "~a-~a" hash-input i))))))

(defun day-14-part-1 (input-file)
  (count-used-squares (string-trim '(#\Newline) (uiop:read-file-string input-file))))

(defun build-disk-grid (hash-input)
  (make-array '(128 128)
              :initial-contents
              (loop for i below 128
                    for row = (knot-hash-hex-to-binary (knot-hash-string (format nil "~a-~a" hash-input i)))
                    collect (coerce row 'list))))

(defun day-14-part-2 (input-file)
  (hash-table-count (flood-fill (build-disk-grid (string-trim '(#\Newline) (uiop:read-file-string input-file)))
                                :include? (equals #\1))))

(defun day-14 ()
  (let ((f (fetch-day-input-file 2017 14)))
    (values (day-14-part-1 f)
            (day-14-part-2 f))))
