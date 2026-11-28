(in-package :aoc2017)

(defparameter test-input
  "pbga (66)
xhth (57)
ebii (61)
havc (66)
ktlj (57)
fwft (72) -> ktlj, cntj, xhth
qoyq (66)
padx (45) -> pbga, havc, qoyq
tknk (41) -> ugml, padx, fwft
jptl (61)
ugml (68) -> gyxo, ebii, jptl
gyxo (61)
cntj (57)")

(defclass program ()
  ((name :accessor program-name :initarg :name)
   (weight :accessor program-weight :initarg :weight)
   (children-weight :accessor program-children-weight :initarg :children-weight :initform 0)
   (parent :accessor program-parent :initarg :parent :initform nil)
   (children :accessor program-children :initarg :children :initform nil)))

(defun parse-program (line)
  (let ((fields (remove-if (lambda (s) (string= s "")) (uiop:split-string (remove-if (lambda (c) (find c "(),->")) line)))))
    (make-instance 'program :name (first fields) :weight (parse-integer (second fields)) :children (cddr fields))))

(defun read-programs (input-file)
  (loop for line in (uiop:read-file-lines input-file)
        collect (parse-program line)))

;; Using a hash-table here would speed things up obv.
(defun find-program (name programs)
  (find name programs :key #'program-name :test #'equal))

(defun set-parents! (programs)
  (loop for program in programs
        when (program-children program)
          do (loop for child-name in (program-children program)
                   for child = (find-program child-name programs)
                   do (setf (program-parent child) (program-name program)))))

(defun set-weights! (programs &optional (program (find nil programs :key #'program-parent)))
  (setf (program-children-weight program)
        (loop for name in (program-children program)
              sum (set-weights! programs (find-program name programs))))
  (+ (program-weight program) (program-children-weight program)))

(defun day-07-part-1 (input-file)
  (let ((programs (read-programs input-file)))
    (set-parents! programs)
    (program-name (find nil programs :key #'program-parent))))

(defun total-program-weight (name programs)
  (let ((program (find-program name programs)))
    (+ (program-children-weight program)
       (program-weight program))))

(defun unbalanced-child? (name programs)
  (when (typep name 'program)
    (setf name (program-name name)))
  (let* ((children (mapcar (lambda (n) (find-program n programs)) (program-children (find-program name programs))))
         (weights (mapcar #'program-weight children))
         (child-weights (mapcar #'program-children-weight children))
         (weights (mapcar #'+ weights child-weights))
         (weight-freqs (frequencies weights)))
    (loop for child in children for weight in weights
          for freq = (ax:assoc-value weight-freqs weight)
          when (= 1 freq)
            collect child into unbalanced-children and
          collect weight into unbalanced-weights
          finally (return (values unbalanced-children unbalanced-weights)))))

(defun children-weights (name programs)
  (let* ((children (mapcar (lambda (n) (find-program n programs)) (program-children (find-program name programs))))
         (weights (mapcar #'program-weight children))
         (child-weights (mapcar #'program-children-weight children))
         (weights (mapcar #'+ weights child-weights)))
    (values weights children)))

(defun find-unbalanced (root programs)
  (let ((odd (first (unbalanced-child? root programs))))
    (when odd
      (or (find-unbalanced (program-name odd) programs)
          (let* ((own (total-program-weight (program-name odd) programs))
                 (target (first (remove own (children-weights root programs)))))
            (+ (program-weight odd) (- target own)))))))

(defun day-07-part-2 (input-file)
  (let ((programs (read-programs input-file)))
    (set-parents! programs)
    (set-weights! programs)
    (program-name (find nil programs :key #'program-parent))
    (find-unbalanced (program-name (find nil programs :key #'program-parent)) programs)))

(defun day-07 ()
  (let ((f (fetch-day-input-file 2017 7)))
    (values (day-07-part-1 f)
            (day-07-part-2 f))))
