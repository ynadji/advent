(in-package :aoc2026)

(defparameter test-input "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3")

(defun 6-path-state= (x y) (equal (path-state x) (path-state y)))

(sb-ext:define-hash-table-test 6-path-state= (lambda (s) (sxhash (path-state s))))

(defun get-path (ht start end)
  (graph-search (list (make-path :state start)) (lambda (s) (string= end (path-state s))) (path-saver (lambda (s) (gethash s ht)) (constantly 1) (constantly 1)) #'prepend #'6-path-state=))

(defun path-midpoint (path)
  (let ((cost (floor (path-total-cost path) 2)))
    (loop until (= cost (path-cost-so-far path))
          do (setf path (path-previous path)))
    (path-state path)))

(defun day-06-part-1 (input-file)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for edges in (mapcar (lambda (s) (uiop:split-string s :separator '(#\, #\-))) (uiop:read-file-lines input-file)) do
      (loop with x = (first edges) for y in (rest edges) do
        (pushnew x (gethash y ht nil) :test #'equal)
        (pushnew y (gethash x ht nil) :test #'equal)))

    (loop for k in (ax:hash-table-keys ht)
          when (ax:length= 4 (gethash k ht))
            do (return k))

    #+or(loop for k in (ax:hash-table-keys ht) when (ax:length= 2 (gethash k ht)) collect k)
    ht))

;; 1 -> 47,30.
;; 2 -> 29,59.
;; 3 -> 56,35.

(defun day-06-part-2 (input-file) (progn input-file -1))

(defun day-06 ()
  (let ((f (fetch-day-input-file 2026 6)))
    (values (day-06-part-1 f)
            (day-06-part-2 f))))
