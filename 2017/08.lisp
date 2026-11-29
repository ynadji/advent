(in-package :aoc2017)

(defparameter test-input
  "b inc 5 if a > 1
a inc 1 if b < 5
c dec -10 if a >= 1
c inc -20 if c == 10")

(defvar *registers* nil)

(defun parse-instruction (line)
  (let ((fields (uiop:split-string line)))
    (values (first fields)
            (second fields)
            (parse-integer (third fields))
            (fifth fields)
            (fdefinition (intern (sixth fields) :aoc2017))
            (parse-integer (seventh fields)))))

(defun run-program (lines)
  (let ((*registers* (make-hash-table :test #'equal))
        (register-max most-negative-fixnum))
    (setf (fdefinition '==) #'=)
    (setf (fdefinition '!=) #'/=)
    (loop for line in lines
          do (multiple-value-bind (r1 op v1 r2 fun v2) (parse-instruction line)
               (when (funcall fun (gethash r2 *registers* 0) v2)
                 (cond ((string= "inc" op)
                        (incf (gethash r1 *registers* 0) v1))
                       ((string= "dec" op)
                        (decf (gethash r1 *registers* 0) v1))
                       (t (error "Invalid operation")))
                 (when (> (gethash r1 *registers* 0) register-max)
                   (setf register-max (gethash r1 *registers* 0))))))
    (fmakunbound '==)
    (fmakunbound '!=)
    (values (apply #'max (ax:hash-table-values *registers*))
            register-max)))

(defun day-08% (input-file)
  (run-program (uiop:read-file-lines input-file)))

(defun day-08 ()
  (let ((f (fetch-day-input-file 2017 8)))
    (day-08% f)))
