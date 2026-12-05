(in-package :aoc2026)

(defparameter test-input "[9] [*9] [/2] [1->9] [oct] [bksp]")

(defun bksp (n)
  (floor n 10))

(defun swap-digit (old new n)
  (parse-integer (substitute (digit-char new) (digit-char old) (format nil "~a" n))))

(defun add-digit (x n)
  (+ x (* 10 n)))

(defun oct (n)
  (parse-integer (format nil "~o" n)))

(defun parse-ops (s)
  (let ((ops (uiop:split-string (remove #\[ (remove #\] s)))))
    (coerce (loop for op in ops
                  collect
                  (cond ((string= "oct" op) #'oct)
                        ((string= "bksp" op) #'bksp)
                        ((str:contains? "->" op)
                         (destructuring-bind (x y) (str:split "->" op)
                           (let ((x (parse-integer x))
                                 (y (parse-integer y)))
                             (lambda (n) (swap-digit x y n)))))
                        ((char= #\/ (char op 0))
                         (let ((divisor (parse-integer op :start 1)))
                           (lambda (n) (floor n divisor))))
                        ((char= #\* (char op 0))
                         (let ((multiple (parse-integer op :start 1)))
                           (lambda (n) (* n multiple))))
                        ((and (ax:length= op 1) (digit-char-p (char op 0)))
                         (let ((digit (parse-integer op)))
                           (lambda (n) (add-digit digit n))))))
            'vector)))

(defun apply-ops (n ops)
  (loop for op in ops
        for new-n = (funcall op n)
        when (< new-n 10000)
          do (setf n (funcall op n)))
  n)

(defun apply-ops-string (n string-ops)
  (apply-ops n (coerce (parse-ops string-ops) 'list)))

(defun day-05-part-1 (input-file)
  (let* ((ops (coerce (parse-ops (uiop:stripln (uiop:read-file-string input-file))) 'list))
         (op-groups (tuples-up-to ops 3)))
    (apply #'+ (remove-duplicates (loop for ops in op-groups collect (apply-ops 0 ops))))))

(defun day-05-part-2 (input-file)
  (let ((new-numbers (make-hash-table))
        (ops (coerce (parse-ops (uiop:stripln (uiop:read-file-string input-file))) 'list)))
    (flet ((goal-p (n) (progn (setf (gethash n new-numbers) t)
                              nil))
           (successors (n) (loop for op in ops collect (apply-ops n (list op)))))
      (graph-search-all (list 0) #'goal-p #'successors #'prepend)
      (apply #'+ (ax:hash-table-keys new-numbers)))))

(defun day-05 ()
  (let ((f (fetch-day-input-file 2026 5)))
    (values (day-05-part-1 f)
            (day-05-part-2 f))))
