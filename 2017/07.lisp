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

(defun find-program (name programs)
  (find name programs :key #'program-name :test #'equal))

(defun set-parents! (programs)
  (loop for program in programs
        when (program-children program)
          do (loop for child-name in (program-children program)
                   for child = (find-program child-name programs)
                   do (setf (program-parent child) (program-name program))
                      ;; TODO: do this recursively, duh.
                      (incf (program-children-weight program) (+ (program-weight child)
                                                                 (program-children-weight child))))))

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

;; TODO: RETURNs aren't quite right.
(defun find-unbalanced (root programs)
  (let ((current-program (find-program root programs)))
    (ax:if-let ((unbalanced-children (unbalanced-child? root programs)))
      ;; either this node is wrong, or it's children are wrong
      (loop for child in unbalanced-children
            if (unbalanced-child? child programs)
              do (loop for child in (unbalanced-child? child programs)
                       for child-name = (program-name child)
                       do (return (find-unbalanced child-name programs)))
            else
              do (let* ((target-weight (first (remove (total-program-weight (program-name child) programs)
                                                      (children-weights (program-parent child) programs))))
                        (delta (- target-weight (total-program-weight (program-name child) programs))))
                   (return (+ delta (program-weight child)))))
      (loop for child-name in (program-children current-program)
            do (return (find-unbalanced child-name programs))))))

;; find mismatch, see if there's children one off that fits, otherwise change
;; the current node to make the math work.
;; 975 is too high
;; 651 is too low
;; 872 is too high
;; 870 nope and doesn't say the direction. ugh.
(defun day-07-part-2 (input-file)
  (let ((programs (read-programs input-file)))
    (set-parents! programs)
    (program-name (find nil programs :key #'program-parent))
    (find-unbalanced (program-name (find nil programs :key #'program-parent)) programs)))

(defun day-07 ()
  (let ((f (fetch-day-input-file 2017 7)))
    (values (day-07-part-1 f)
            (day-07-part-2 f))))
