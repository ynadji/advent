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

(defparameter answers-test-input (mapcar #'parse-integer (str:split ", " "412, 415, 416, 421, 422, 423, 424, 429, 430, 433, 438, 441, 442, 447, 448, 449, 450, 455, 456, 459, 460, 463, 464, 469, 470, 471, 472, 477, 478, 481, 486, 489, 490, 495, 496, 497, 498, 503, 504, 507")))

(defun run-op (line acc &optional ignore-pred?)
  (flet ((str-funcall (s &rest args) (apply #'funcall (fdefinition (symb s)) args)))
    (ematch (uiop:split-string line)
      ((list _ _ "acc" op inc) ;; acc = acc + 513
       (str-funcall op acc (parse-integer inc)))
      ((list _ _ "acc" op inc _ _ pred val) ;; acc = acc + -8 if acc > 1554
       (let ((inc (parse-integer inc))
             (val (parse-integer val)))
         (if (or ignore-pred? (str-funcall pred acc val))
             (str-funcall op acc inc)
             acc)))
      ((list _ _ dec _ "acc")
       (- (parse-integer dec) acc))
      ((list _ _ dec _ "acc" _ _ pred val)
       (let ((dec (parse-integer dec))
             (val (parse-integer val)))
         (if (or ignore-pred? (str-funcall pred acc val))
             (- dec acc)
             acc))))))

(defun run-ops (lines &optional (acc 2026) invert?)
  (dolist (line lines acc) (let ((new-acc (run-op (if invert? (invert line) line) acc)))
                             ;;(format t "~a -> ~a ~c~a~%" acc new-acc #\Tab (if invert? (invert line) line))
                             (setf acc new-acc))))

(defun invert (line)
  (str:join " "
            (loop for token in (uiop:split-string line)
                  collect (ax:switch (token :test #'equal)
                            ("+" "-")
                            ("-" "+")
                            (">" "<=")
                            ("<" ">=")
                            ("<=" ">")
                            (">=" "<")
                            (t token)))))

(defun day-11-part-1 (input-file)
  (run-ops (uiop:read-file-lines input-file)))

(defun possible-inversion? (target line)
  (let ((inverted-acc (run-op line target t)))
    (and (= target (run-op (invert line) inverted-acc))
         inverted-acc)))

(defun run-ops-inverted (lines &optional (idx 0) (accs (list 2026)))
  (when (typep lines 'list)
    (setf lines (coerce (reverse (mapcar #'invert lines)) 'vector)))
  (when (typep accs 'list)
    (setf accs (make-hash-set accs)))
  (if (= idx (length lines))
      accs
      (let* ((line (svref lines idx))        ; inverted instruction
             (inv-line (invert line))        ; original instruction
             (new-accs (hash-set)))
        (if (or (find #\< line) (find #\> line))
            (map-hash-set
             (lambda (post)
               ;; "ran": undo the op, keep it only if the original instruction
               ;; really maps that value back to POST
               (ax:when-let ((pre (possible-inversion? post line)))
                 (hash-set-add new-accs pre))
               ;; "skipped": PRE = POST, valid only if the original condition fails
               (when (= (run-op inv-line post) post)
                 (hash-set-add new-accs post)))
             accs)
            (map-hash-set (lambda (post) (hash-set-add new-accs (run-op line post)))
                          accs))
        (run-ops-inverted lines (1+ idx) new-accs))))

;; on test-input
;; (gg:ggshow (plot-vals 375 525))
;; (gg:ggshow (plot-vals 0 900))
;;
;; all 2026
;; (time (gg:ggshow (plot-vals 7620000 7641005)))
;; starts at 7157465 nope, earlier almost certainly. see:
;; (let ((x -130200000157465)) (time (gg:ggshow (plot-vals x 150200000157465 10000000000))))
#+or(defun plot-vals (x y &optional (by 1))
  (let ((lines (uiop:read-file-lines #P"11-input.txt"))
        ;;(lines (uiop:split-string test-input :separator '(#\Newline)))
        )
    (multiple-value-bind (xs ys)
        (loop for v from x upto y by by
              collect v into xs
              ;;collect (run-ops lines v) into ys
              collect (run-ops lines v) into ys
              finally (return (values xs ys)))
      (gg:stack (gg:ggplot `(:xs ,xs
                             :ys ,ys)
                           (gg:aes :x :xs :y :ys))
        (gg:geom-point)
        (gg:labs :title "Day 11" :x "Location ID" :y "Item #")
        (gg:theme-minimal))
      )))

(defun day-11-part-2 (input-file)
  (let ((lines (uiop:read-file-lines input-file)))
    (loop for p in (hash-set-to-list (run-ops-inverted (copy-seq lines)))
          collect p)))

(defun day-11 ()
  (let ((f (fetch-day-input-file 2026 11)))
    (values (day-11-part-1 f)
            (day-11-part-2 f))))
