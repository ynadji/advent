(in-package :aoc2026)

(defparameter test-input "[9] [*9] [/2] [1->9] [oct] [bksp]")

(defun parse-op (op)
  (flet ((swap-digit (old new n)
           (parse-integer (substitute new old (format nil "~a" n)))))
    (cond ((string= "oct" op)      (lambda (n) (parse-integer (format nil "~o" n))))
          ((string= "bksp" op)     (lambda (n) (floor n 10)))
          ((str:contains? "->" op) (lambda (n) (swap-digit (char op 0) (char op 3) n)))
          ((char= #\/ (char op 0)) (lambda (n) (floor n (parse-integer op :start 1))))
          ((char= #\* (char op 0)) (lambda (n) (* n (parse-integer op :start 1))))
          (t                       (lambda (n) (+ (parse-integer op) (* 10 n)))))))

(defun parse-ops (s)
  (mapcar #'parse-op (uiop:split-string (remove #\[ (remove #\] s)))))

(defun run-ops (ops &key (start 0) (limit 10000) max-depth)
  (let ((depth (make-hash-table))
        (frontier (list start)))
    (setf (gethash start depth) 0)
    (loop for d from 1
          while (and frontier (or (null max-depth) (<= d max-depth)))
          do (setf frontier
                   (loop for n in frontier
                         append (loop for op in ops
                                      for new-n = (funcall op n)
                                      when (and (< new-n limit)
                                                (not (gethash new-n depth)))
                                        collect new-n
                                        and do (setf (gethash new-n depth) d)))))
    depth))

(defun day-05% (input-file)
  (let ((depth (run-ops (parse-ops (uiop:stripln (uiop:read-file-string input-file)))))
        (p1 0) (p2 0))
    (maphash (lambda (k v) (when (<= v 3) (incf p1 k)) (incf p2 k))
             depth)
    (values p1 p2)))

(defun day-05 ()
  (let ((f (fetch-day-input-file 2026 5)))
    (day-05% f)))
