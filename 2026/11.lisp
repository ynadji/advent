(in-package :aoc2026)

(defparameter test-input "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359")

(defun run-op (line acc)
  (flet ((str-funcall (s &rest args) (apply #'funcall (fdefinition (symb s)) args)))
    (ematch (uiop:split-string line)
      ((list _ _ "acc" _ inc)
       (+ acc (parse-integer inc)))
      ((list _ _ "acc" _ inc _ _ pred val)
       (let ((inc (parse-integer inc))
             (val (parse-integer val)))
         (if (str-funcall pred acc val)
             (+ acc inc)
             acc)))
      ((list _ _ dec _ "acc")
       (- (parse-integer dec) acc))
      ((list _ _ dec _ "acc" _ _ pred val)
       (let ((dec (parse-integer dec))
             (val (parse-integer val)))
         (if (str-funcall pred acc val)
             (- dec acc)
             acc))))))

(defun run-ops (lines &optional (acc 2026))
  (dolist (line lines acc) (setf acc (run-op line acc))))

(defun day-11-part-1 (input-file)
  (run-ops (uiop:read-file-lines input-file)))

(defun day-11-part-2 (input-file) (progn input-file -1))

(defun day-11 ()
  (let ((f (fetch-day-input-file 2026 11)))
    (values (day-11-part-1 f)
            (day-11-part-2 f))))
