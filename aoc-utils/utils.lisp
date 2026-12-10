(in-package :cl-user)
(defpackage :aoc-utils
  (:use :cl :arrow-macros)
  (:local-nicknames (:ax :alexandria)
                    (:pq :priority-queue)))

(in-package :aoc-utils)

;; TODO:
;; maybe a general DFS BFS?
;; string of 1,2,3 to (1 2 3) for sure
;; see if other functions should be moved here?
;; export all of these!
;; maybe just use http://quickutil.org/how ?

(declaim (inline manhattan-distance pos+ pos- pos*))

(defun sintern (name)
  "intern to self, i.e., the current AOC package. since this is called from the
tests i need to explicitly specify this (i guess?). using *PACkAGES* doesn't
work. day 6 breaks otherwise."
  (intern name (find-package 'aoc2016)))

(defun group (list n)
  (declare (fixnum n))
  (labels ((aux (list n acc)
             (if (null list)
                 (reverse acc)
                 (aux (nthcdr n list) n (cons (subseq list 0 (min n (length list))) acc)))))
    (when (> n 0)
      (aux list n nil))))

;; let over lambda and on lisp stuff
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mkstr (&rest args)
    (with-output-to-string (s)
      (dolist (a args) (princ a s))))

  (defun symb (&rest args)
    (values (intern (apply #'mkstr args))))

  (defun |#`-reader| (stream sub-char numarg)
    (declare (ignore sub-char))
    (unless numarg (setq numarg 1))
    `(lambda ,(loop for i from 1 to numarg
                    collect (symb 'a i))
       ,(funcall
         (get-macro-character #\`) stream nil)))

  (set-dispatch-macro-character #\# #\` #'|#`-reader|))

(defmacro dis (args &rest body)
  `(disassemble
    (compile nil
             (lambda ,(mapcar (lambda (a)
                                (if (consp a)
                                    (cadr a)
                                    a))
                       args)
               (declare
                ,@(mapcar
                   #`(type ,(car a1) ,(cadr a1))
                   (remove-if-not #'consp args)))
               ,@body))))

(defun circular! (items)
  "Modifies the last cdr of list ITEMS, returning a circular list"
  (setf (cdr (last items)) items))

(defun make-label-encoder ()
  "Returns a function that given any object X differentiable by EQUAL, will return
a unique identifier that maps X to a unique, increasing integer."
  (let ((index -1)
        (symbol->index (make-hash-table :test #'equal)))
    #'(lambda (x)
        (if (gethash x symbol->index)
            (nth-value 0 (gethash x symbol->index))
            (progn
              (setf (gethash x symbol->index) (incf index)))))))

;; AOC utils
(defun make-cookie-jar (session-cookie)
  (make-instance 'drakma:cookie-jar
                 :cookies (list (make-instance 'drakma:cookie :name "session"
                                                              :domain "adventofcode.com"
                                                              :value session-cookie))))

(defun fetch-day-input-file (year day)
  (let ((cached-file (format nil "~a-input.txt" day))
        (url (format nil "https://adventofcode.com/~a/day/~a/input" year day))
        (session-cookie (-> #P"~/.aoc-session-cookie" uiop:read-file-string str:trim)))
    (ax:if-let ((path (probe-file cached-file)))
      path
      (progn
        (with-open-file (out cached-file :if-does-not-exist :create :direction :output)
          (let ((puzzle-input (drakma:http-request url :cookie-jar (make-cookie-jar session-cookie))))
            (if (string/= puzzle-input "Puzzle inputs differ by user.  Please log in to get your puzzle input.
")
                (princ puzzle-input out)
                (error "Not logged in! Update ~~/.aoc-session-cookie with the correct cookie value!"))))
        (probe-file cached-file)))))

(defvar *day-template* "(in-package :aoc~a)

(defun day-~2,'0d-part-1 (input-file) (progn input-file -1))

(defun day-~2,'0d-part-2 (input-file) (progn input-file -1))

(defun day-~2,'0d ()
  (let ((f (fetch-day-input-file ~a ~a)))
    (values (day-~2,'0d-part-1 f)
            (day-~2,'0d-part-2 f))))
")

(defun define-aoc-day (year day)
  (format nil *day-template* year day day day year day day day))

(defun make-aoc-project (year &optional (num-days 12))
  (loop for day from 1 upto num-days do
    (let ((fname (format nil "~2,'0d.lisp" day)))
      (when (-> fname probe-file not)
        (with-open-file (out fname :direction :output :if-does-not-exist :create)
          (princ (define-aoc-day year day) out)))))
  ;; to add:
  ;; * aocYEAR.asd template
  ;; * pkg.list template
  ;; * aocYEAR-tests.lisp template. by default have all but day 1 commented out
  ;; so you don't hammer the site when you run tests.
  )

;; AOC puzzle utils
(defmacro with-input ((var string) &body body)
  `(uiop:with-temporary-file (:pathname ,var)
     (str:to-file ,var ,string)
     ,@body))

(defun print-input (input)
  "Prints input from puzzles after UIOP:READ-FILE-LINES."
  (dolist (x input) (princ x) (terpri)))

(defun make-pos-color-alist (color positions)
  (loop for pos in positions collect (cons pos color)))

(defun print-grid (grid &key (stream t) char-color-alist pos-color-alist)
  "Print GRID to STREAM. Use ANSI colors based on CHAR-COLOR-ALIST and
POS-COLOR-ALIST. While CHAR-COLOR-ALIST implies it's for characters only,
anything that is EQL inside the GRID will work (i.e., integers)."
  (labels ((index-cols-as-row (max-j start end)
             (str:join "" (mapcar (lambda (s) (subseq s start end))
                                  (loop for j below max-j collect (format nil "~3,' d" j))))))
   (let ((max-j (array-dimension grid 1)))
     (format stream "    ~a~%" (index-cols-as-row max-j 0 1))
     (format stream "    ~a~%" (index-cols-as-row max-j 1 2))
     (format stream "    ~a~%" (index-cols-as-row max-j 2 3))))
  (loop for i below (array-dimension grid 0) do
    (format stream "~3,' d " i)
    (loop for j below (array-dimension grid 1)
          for pos = (cons i j)
          for c = (aref grid i j)
          for color = (or (ax:assoc-value char-color-alist c)
                          (ax:assoc-value pos-color-alist pos :test #'equal))
          do (let ((cl-ansi-text:*ENABLED* color))
               (cl-ansi-text:with-color (color :stream stream)
                 (princ c stream))))
    (format stream "~&")))

(defun string-to-chars (string) (coerce string 'list))
(defun chars-to-string (chars) (coerce chars 'string))

(defun transpose-strings (lines)
  "Transposes a list of strings."
  (->> lines
    (mapcar #'string-to-chars)
    (apply #'mapcar 'list)
    (mapcar #'chars-to-string)))

(defun transpose (lines)
  (cond ((null lines) nil)
        ((listp (first lines)) (apply #'mapcar 'list lines))
        ((stringp (first lines)) (transpose-strings lines))))

(defun rotate-90-clockwise (rows)
  "Rotate ROWS of reversable things (like STRINGs or SEQUENCEs)"
  (->> rows transpose (mapcar #'reverse)))

(defun rotate-270-clockwise (rows)
  (-> rows rotate-90-clockwise rotate-90-clockwise rotate-90-clockwise))

(defun zip (&rest lists) (transpose lists))
(defun unzip (list-of-lists) (transpose list-of-lists))

(defun zip-pairs (list1 list2) (mapcar #'cons list1 list2))
(defun unzip-pairs (list-of-cons)
  (loop for (x . y) in list-of-cons
        collect x into cars
        collect y into cdrs
        finally (return (values cars cdrs))))

(defun flatten-once (list)
  (loop for x in list
        if (listp x)
          append x
        else
          collect x))

(defun interleave (&rest lists)
  (flatten-once (apply #'zip lists)))

;; TODO: You could dispatch between UNZIP and UNZIP-PAIRS by seeing if the first
;; list-of-X is a CONS or a LIST.

;;;; Grid functions
(defvar *cardinals* '(:north :east :south :west))
(defvar *cardinals-pos-delta* '((-1 . 0) (0 . 1) (1 . 0) (0 . -1)))
(defvar *inter-cardinals* '(:north-east :south-east :south-west :north-west))
(defvar *inter-cardinals-pos-delta* '((-1 . 1) (1 . 1) (1 . -1) (-1 . -1)))
(defvar *8-winds* (interleave *cardinals* *inter-cardinals*))
(defvar *8-winds-pos-delta* (interleave *cardinals-pos-delta* *inter-cardinals-pos-delta*))
(defvar *8-winds/deltas* (mapcar #'cons *8-winds* *8-winds-pos-delta*))

(defun direction->delta (direction)
  (ax:assoc-value *8-winds/deltas* direction))

(defun directions->deltas (&rest directions)
  (loop for direction in directions collect (cons direction (direction->delta direction))))

(defvar *cardinals/deltas* (apply #'directions->deltas *cardinals*))
(defvar *inter-cardinals/deltas* (apply #'directions->deltas *inter-cardinals*))

(defun advance (direction pos)
  (pos+ pos (direction->delta direction)))

(defun safe-advance (direction pos array)
  (declare (optimize (speed 3)))
  (let ((new-pos (pos+ pos (direction->delta direction))))
    (and (array-in-bounds-p array (car new-pos) (cdr new-pos))
         new-pos)))

(defun peek (direction pos array)
  (let ((new-pos (safe-advance direction pos array)))
    (when new-pos
      (values (aref array (car new-pos) (cdr new-pos))
              new-pos))))

(defun paref (array pos)
  (aref array (car pos) (cdr pos)))

(defun (setf paref) (new-value array pos)
  (setf (aref array (car pos) (cdr pos)) new-value))

(defun peek-to-boundary (direction pos array &optional stop-chars)
  (loop for (c new-pos) = (multiple-value-list (peek direction pos array))
        while c
        collect c into chars collect new-pos into positions
        do (setf pos new-pos)
        while (or (null stop-chars) (not (member c stop-chars)))
        finally (return (values chars positions))))

(defun opposite-direction (direction)
  (nth (mod (+ 4 (position direction *8-winds*)) 8) *8-winds*))

(defun 90-clockwise-direction (direction)
  (nth (mod (+ 2 (position direction *8-winds*)) 8) *8-winds*))

(defun 90-counter-clockwise-direction (direction)
  (nth (mod (+ 6 (position direction *8-winds*)) 8) *8-winds*))

(defun make-inter-cardinal (cardinal-1 cardinal-2)
  (ecase cardinal-1
    ((:north :south) (ecase cardinal-2
                       ((:north :south) nil)
                       ((:east :west) (intern (format nil "~a-~a" cardinal-1 cardinal-2) 'keyword))))
    ((:east :west) (ecase cardinal-2
                     ((:north :south) (make-inter-cardinal cardinal-2 cardinal-1))
                     ((:east :west) nil)))))

(defstruct 2d-index (x 0 :type fixnum) (y 0 :type fixnum))

;; seems much slower than POS+ given the output from DISASSEMBLE
(defun idx+ (p1 p2)
  ;;(declare (optimize (speed 3) (safety 0)))
  (make-2d-index :x (+ (2d-index-x p1) (2d-index-x p2))
                 :y (+ (2d-index-y p1) (2d-index-y p2))))

;; TODO: try declaring these inline to see how much faster it makes
;; it!
(defun pos+ (p1 p2)
  (declare (optimize (speed 3) (safety 0)))
  (cons (the fixnum (+ (the fixnum (car p1)) (the fixnum (car p2))))
        (the fixnum (+ (the fixnum (cdr p1)) (the fixnum (cdr p2))))))

(defun pos- (p1 p2)
  (declare (optimize (speed 3) (safety 0)))
  (cons (the fixnum (- (the fixnum (car p1)) (the fixnum (car p2))))
        (the fixnum (- (the fixnum (cdr p1)) (the fixnum (cdr p2))))))

(defun pos* (p c)
  (declare (optimize (speed 3) (safety 0))
           (type fixnum c))
  (cons (the fixnum (* (the fixnum (car p)) c))
        (the fixnum (* (the fixnum (cdr p)) c))))

;; how can i make it so i can easily do pos or i,j as argument?
;; this will likely be a bottleneck. how can i make it faster?
;; i can probably define a compiler macro for this: https://www.lispworks.com/documentation/HyperSpec/Body/m_define.htm
;;
;; since we typically know the values of WANTED-DIRECTIONS at run-time.
;; WANTED-DIRECTIONS is a bad name since it expects the /DELTAS variant.
(defun 2d-neighbors (M pos &key (reachable? (lambda (M pos dir) (declare (ignorable M pos dir)) t))
                             (wanted-directions *cardinals/deltas*))
  (declare (type (compiled-function) reachable?)
           (optimize (speed 3)))
  (let (valid-indices valid-directions)
    ;; NB: you use i, j notation for matrices, but incorrectly use x, y here.
    ;; i < numrows is y, j is < numcols is x. Might be worth switching to (x, y)
    ;; notation since it's more natural.
    (loop for (direction . delta-pos) in wanted-directions
          for new-pos = (pos+ pos delta-pos)
          for x fixnum = (car new-pos) for y fixnum = (cdr new-pos)
          when (and (array-in-bounds-p M x y)
                    (and (funcall reachable? M new-pos direction)))
            do (push new-pos valid-indices)
               (push direction valid-directions))
    (values valid-indices
            valid-directions)))

(defun flood-fill (M &key (include? (constantly t))
                       (connected? #'eql)
                       (reachable? (lambda (M pos dir) (declare (ignorable M pos dir)) t))
                       (wanted-directions *cardinals/deltas*))
  "Label connected regions of M. INCLUDE? is a predicate on cell values, CONNECTED? compares the current cell's value to a neighbor's, and REACHABLE? has the same (M POS DIR) contract as in 2D-NEIGHBORS. REACHABLE? is ANDed with the built-in checks, so it can only narrow the fill. Returns a hash table of ID -> member positions and the label grid."
  (let ((label-grid (make-array (array-dimensions M) :initial-element nil))
        (regions (make-hash-table))
        (next 0))
    (dotimes (i (array-dimension M 0))
      (dotimes (j (array-dimension M 1))
        (let ((start (cons i j)))
          (when (and (null (paref label-grid start))
                     (funcall include? (paref M start)))
            (let ((id (incf next))
                  (stack (list start))
                  members)
              (setf (paref label-grid start) id)
              (loop while stack
                    do (let* ((pos (pop stack))
                              (val (paref M pos)))
                         (push pos members)
                         (dolist (n (2d-neighbors
                                     M pos
                                     :wanted-directions wanted-directions
                                     :reachable? (lambda (M new-pos dir)
                                                   (and (null (paref label-grid new-pos))
                                                        (funcall include? (paref M new-pos))
                                                        (funcall connected? val (paref M new-pos))
                                                        (funcall reachable? M new-pos dir)))))
                           (setf (paref label-grid n) id)
                           (push n stack))))
              (setf (gethash id regions) members))))))
    (values regions label-grid)))

;; TODO: define a WALK function that operates with 2D-NEIGHBORS. By default,
;; tracks visited nodes and doesn't go back. should prob have DFS vs. BFS
;; options. should really just look at the PAIP functions for tree walks,
;; searching, etc. seems like at a minimum you need:
;; * successors function
;; * tracking the path thus far
;; * everything that 2d-neighbors has

;; TODO: integrate Prolog somehow?
;; what if i just embedded swipl? https://www.swi-prolog.org/pldoc/man?section=embedded

;; this breaks for numbers as low as 9999999
;; AOC2024> (num-digits 999999)
;; 6
;; AOC2024> (num-digits 9999999)
;; 8
;;
;; manually checking in a big COND statement is faster and doesn't have the
;; above problem, but is annoying to write. macro below does it for us.
(defun %num-digits (x)
  (declare (type fixnum x))
  (1+ (floor (log x 10))))

(eval-when (:compile-toplevel)
  (defun %make-num-digits-upto (max-digits)
    (append (cons 'cond
                  (loop for n from 0 below max-digits
                        collect `((< x ,(expt 10 (1+ n))) ,(1+ n))))
            '((t (error "~a too large for NUM-DIGITS. Bump definition value in utils to MAKE-NUM-DIGITS-UPTO." x))))))

(defmacro make-num-digits-upto (max-digits)
  `(defun num-digits (x)
     (declare (type fixnum x)
              (optimize (speed 3)))
     ,(%make-num-digits-upto max-digits)))

(make-num-digits-upto 20)

;; maybe starts makes more sense as just an item to do an EQL or EQUAL
;; comparison to the item? so far it's only FIXNUMs and CHARs.
(defun read-grid (input-file &key (element-type 'standard-char) (starts? (lambda (x) (declare (ignorable x)) nil)))
  (let* ((lines (uiop:read-file-lines input-file))
         (rows (length lines))
         (cols (length (first lines)))
         (grid (make-array (list rows cols) :element-type element-type))
         starts)
    (loop for row in lines for i from 0 do
      (loop for c across row for j from 0
            for x = (ecase element-type
                      (fixnum (digit-char-p c))
                      (standard-char c))
            do
               (setf (aref grid i j) x)
               (when (funcall starts? x)
                 (push (cons i j) starts))))
    (values grid starts)))

(defun parse-grid (string &key (element-type 'standard-char) (starts? (lambda (x) (declare (ignorable x)) nil)))
  (with-input (input-file string)
    (read-grid input-file :element-type element-type :starts? starts?)))

(defun shift-array (arr n &key row col)
  "Shift elements in ROW and/or COL by N indices to the right (left if N is
negative) in ARR. CONSes the total number of elements in the array but modifies
the array ARR in place and returns it."
  (cond ((and (null row) (null col))
         arr)
        ((and row col)
         ;; maybe makes more sense for this to not do anything since the order
         ;; definitely matters. or just make that another keyword argument?
         (shift-array (shift-array arr n :row row) n :col col))
        ;; rather than looping, you might be able to do this with two SUBSEQ
        ;; calls?
        (row (let ((max-col (array-dimension arr 1)))
               (loop for i from 0
                     for x in (loop for i from (mod (- n) max-col) repeat max-col
                                    collect (aref arr row (mod i max-col)))
                     do (setf (aref arr row i) x)))
             arr)
        (col (let ((max-row (array-dimension arr 0)))
               (loop for i from 0
                     for x in (loop for i from (mod (- n) max-row) repeat max-row
                                    collect (aref arr (mod i max-row) col))
                     do (setf (aref arr i col) x)))
             arr)))

;; From https://github.com/bo-tato
(defun string-to-num-list (string)
  "Return a list of all numbers in STRING."
  (mapcar #'parse-integer (ppcre:all-matches-as-strings "[-\\d]+" string)))

#+sbcl
(defun function-size-in-bytes (fun)
  (reduce #'+ (sb-disassem::get-fun-segments fun) :key #'sb-disassem::seg-length))

(defun partition-by (list &key (f #'identity) (test #'eql))
  "Applies F to each car in LIST, splitting it each time F returns a new value
based on TEST."
  (labels ((aux (list test partition acc)
             (if (null list)
                 (rest (nreverse (if (null partition) acc (cons partition acc))))
                 (let ((x (first list)))
                   (if (and partition
                            (funcall test (funcall f x) (funcall f (first partition))))
                       (aux (rest list) test (cons x partition) acc)
                       (aux (rest list) test (list x) (cons partition acc)))))))
    (aux list test nil nil)))

(defun frequencies (list &key (test #'eql))
  (let ((ht (make-hash-table :test test)))
    (loop for x in list do (incf (gethash x ht 0)))
    (ax:hash-table-alist ht)))

(defun manhattan-distance (p1 p2)
  (declare (optimize (speed 3)))
  (destructuring-bind (x . y) (pos- p1 p2)
    (declare (type fixnum x y))
    (the fixnum (+ (the fixnum (abs x)) (the fixnum (abs y))))))

(defun nths (list &rest ns)
  (loop for i from 0 for x in list
        when (member i ns)
          collect x))

(defun prime-factors (n &optional acc)
  (if (> n 1)
      (do ((x 2 (1+ x)))
	  ((zerop (mod n x))
	   (prime-factors (/ n x) (cons x acc))))
      acc))

(defun cartesian-product (&rest lists)
  (if (null lists)
      '(())
      (mapcan (lambda (item)
                (mapcar (lambda (rest-combination)
                          (cons item rest-combination))
                        (apply #'cartesian-product (cdr lists))))
              (car lists))))

(defun combinations-with-replacement (list k)
  (cond ((zerop k) (list nil))
        ((null list) nil)
        (t (append (mapcar (lambda (c) (cons (car list) c))
                           (combinations-with-replacement list (1- k)))
                   (combinations-with-replacement (cdr list) k)))))

(defun powerset (lst)
  (labels ((aux (lst nlst)
	     (if (null lst)
		 nlst
		 (let ((hd (car lst))
		       (tl (cdr lst)))
		   (aux tl (append nlst (mapcar #'(lambda (ll) (cons hd ll)) nlst)))))))
  (aux lst '(()))))

(defun divisors (x)
  (when (plusp x)
    (remove-duplicates
     (loop for y from 1 to (isqrt x)
	   for z = (/ x y)
	   when (integerp z) collect y and collect z))))

(defun factorial (n &optional (acc 1))
  (if (<= n 1)
      acc
      (factorial (- n 1) (* acc n))))

(defun choose (n k)
  (/ (factorial n) (* (factorial (- n k)) (factorial k))))

(defun choose-with-replacement (n k)
  (choose (+ n k -1) k))

(function-cache:defcached stirling-2nd (n k)
  (cond ((and (zerop n) (zerop k)) 1)
        ((or (= k 0) (< k 0) (< n 0)) 0)
        ((= k n) 1)
        ((> k n) 0)
        (t (+ (* k (stirling-2nd (1- n) k))
              (stirling-2nd (1- n) (1- k))))))

(defun combinations (items k)
  (cond ((zerop k) '(()))
        ((null items) '())
        (t (nconc (mapcar (lambda (c) (cons (car items) c))
                          (combinations (cdr items) (1- k)))
                  (combinations (cdr items) k)))))

(defun permutations (list)
  (if (null list)
      '(())
      (mapcan (lambda (x)
                (mapcar (lambda (p) (cons x p))
                        (permutations (remove x list :count 1))))
              list)))

(defun tuples (items k)
  (apply #'cartesian-product (make-list k :initial-element items)))

(defun tuples-up-to (items k)
  (loop for m from 0 to k
        append (tuples items m)))

;; how do i uhh define pack N balls into M bins?
;; for all (combinations M balls) (as balls1)
;; for all (combinations M (set- balls above-balls) (as balls2)
;; yield (balls1 balls2 other-balls)
;;
;; seems like a lot of CONSing.

;; for tasks where i need to hash a POS, would it be faster to use an EQL
;; hash-table and just have two layers? could generalize it to do the same with
;; a (X Y DIR) key as well.

;;; dijkstra stuff
;; just make DIST the 3D array!
#+sbcl
(defun initialize-dist (maze &optional (class 'state) (non-states '(#\#)))
  (let ((dist (make-hash-table :test #'state= :size (array-total-size maze)))
        (arr (make-array (append (array-dimensions maze) '(4)) :initial-element nil)))
    (loop for i below (array-dimension maze 0) do
      (loop for j below (array-dimension maze 1) do
        (loop for k from 0 for dir in *cardinals* do
          (unless (member (aref maze i j) non-states)
            (let ((state (make-instance class :dir dir :pos (cons i j))))
              (setf (gethash state dist) most-positive-fixnum)
              (setf (aref arr i j k) state))))))
    (values dist arr)))

;; TODO: subclass cl-heap:fibonacci-heap to also track HEAP-MAP internally so
;; you can just do decrease-key directly with whatever you're storing.
#+sbcl
(defun make-heap (dist)
  (flet ((my-key (obj &rest values)
           (if values
               (setf (gethash obj dist) (car values))
               (gethash obj dist))))
    (let ((heap (make-instance 'cl-heap:fibonacci-heap :key #'my-key))
          (heap-map (make-hash-table :test #'state= :size (hash-table-size dist))))
      (loop for state being the hash-key of dist
            do (setf (gethash state heap-map)
                     (nth-value 1 (cl-heap:add-to-heap heap state))))
      (values heap heap-map))))

(defun min-score-state (states dist)
  (let ((min-state (first states))
        (min-score most-positive-fixnum))
    (loop for state in states
          for state-score = (gethash state dist)
          when (< state-score min-score)
            do (setf min-state state min-score state-score))
    (values min-state min-score)))

(defun walk-back (prev state start-state)
  (if (state-pos= state start-state)
      (cons start-state nil)
      (let ((next-states (gethash state prev)))
        (loop for next-state in next-states append (cons state (walk-back prev next-state start-state))))))

;; speedup ideas:
;;
;; slowdown is in dijkstra, primarily due to generic dispatch slowdown/hashmaps
;; (i think). we could probably speed that up in general by re-using the
;; hash-tables where possible and just (CLRHASHing) in between. would have to
;; make disjkstra work with empty hash-tables (i.e., gethash on dist default to
;; MOST-POSITIVE-FIXNUM. this would lead to speedups in general and maybe makes
;; sense to do this when you abstract disjktra out.
;;
;; 2024/day-18 details:
;; Al's suggestion of only redoing dijkstras if our path bordered a byte. he
;; claims this reduced the checks from ~500 (bruteforce in reverse) to 5. which
;; took his down from 400ms to 20ms. given i only do 12 in ~450ms this would put
;; me at ~190 if the improvements were the same. as of day 18, that would get me
;; close to the 1s barrier, but probably not below it.
;;
;; TODO: states need to include metadata to solve day 17, 2023
(defclass state ()
  ((pos :accessor pos :initarg :pos)
   (dir :accessor dir :initarg :dir)
   (cost :accessor cost :initarg :cost :initform most-positive-fixnum)))

(defmethod print-object ((state state) out)
  (print-unreadable-object (state out :type t)
    (format out "~a heading ~a" (pos state) (dir state))))

(defun state= (s0 s1)
  (and (eq (dir s0) (dir s1))
       (equal (pos s0) (pos s1))))

(defun state-pos= (s0 s1)
  (equal (pos s0) (pos s1)))

(defun sxhash-state (s)
  (sxhash `(,(dir s) ,(pos s))))

(defun sxhash-pos (s)
  (sxhash (pos s)))

#+sbcl
(sb-ext:define-hash-table-test state= sxhash-state)
#+sbcl
(sb-ext:define-hash-table-test state-pos= sxhash-pos)

;; NB: this is only needed if TEST isn't EQ/EQL/EQUAL since SBCL/LispWorks already do this optimization. If they aren't
;; you'll have to define the hash table tests so idk how useful this is to have anymore.
(defun fast-remove-duplicates (seq &key (test #'eql))
  (let ((ht (make-hash-table :test test :size (length seq))))
    (loop for x in seq do (setf (gethash x ht) t)
          finally (return (ax:hash-table-keys ht)))))

(defgeneric %neighbor-states (grid pos reachable? wanted-directions))

(defmethod %neighbor-states (grid (pos cons) reachable? wanted-directions)
  (multiple-value-bind (poses dirs) (2d-neighbors (grid grid) pos :reachable? reachable? :wanted-directions wanted-directions)
    (loop for pos in poses for dir in dirs
          collect (aref (state-grid grid) (car pos) (cdr pos) (position dir wanted-directions :key #'first)))))

(defmethod %neighbor-states (grid (state state) reachable? wanted-directions)
  (%neighbor-states grid (pos state) reachable? wanted-directions))

(defun neighbor-states (grid pos
                        &key
                          (reachable? (lambda (M pos dir) (declare (ignorable M pos dir)) t))
                          (wanted-directions *cardinals/deltas*))
  (%neighbor-states grid pos reachable? wanted-directions))

(defclass algo-grid ()
  ((grid :accessor grid :initarg :grid :initform (error "Must provide GRID to initialize ALGO-GRID."))
   (state-class :accessor state-class :initarg :state-class :initform (error "Must provide STATE-CLASS to initialize ALGO-GRID."))
   (state-grid :accessor state-grid)
   (non-states :accessor non-states :initarg :non-states :initform '(#\#)
               :documentation "Grid entries that do not need a state represetation."))
  (:documentation "Base class for maintaining state for running algorithms on grids."))

(defmethod initialize-instance :after ((grid algo-grid) &key)
  (with-slots (grid state-class non-states state-grid) grid
    (setf state-grid (make-array (append (array-dimensions grid) '(4)) :initial-element nil))
    (loop for i below (array-dimension grid 0) do
      (loop for j below (array-dimension grid 1) do
        (loop for k from 0 for dir in *cardinals* do
          (unless (member (aref grid i j) non-states)
            (let ((state (make-instance state-class :dir dir :pos (cons i j))))
              (setf (aref state-grid i j k) state)))))))
  grid)

#+sbcl
(defclass dijkstra-grid (algo-grid)
  ((starts :accessor starts :initarg :starts :initform (error "Must provide STARTS to initialize DIJKSTRA-GRID."))
   (dist :accessor dist :initform (make-hash-table :test #'state=))
   (prev :accessor prev :initform (make-hash-table :test #'state=))
   (heap :accessor heap :initform nil)
   (heap-map :accessor heap-map :initform nil))
  (:documentation "Dijkstra algorithm grid."))

#+sbcl
(defmethod initialize-instance :after ((grid dijkstra-grid) &key)
  (with-slots (state-grid dist prev heap heap-map starts) grid
    (loop for i below (array-dimension state-grid 0) do
      (loop for j below (array-dimension state-grid 1) do
        (loop for k below (array-dimension state-grid 2) do
          (ax:when-let ((state (aref state-grid i j k)))
            (setf (gethash state dist) most-positive-fixnum)))))
    (loop for start in starts do (setf (gethash start dist) 0))
    (multiple-value-bind (tmp-heap tmp-heap-map) (make-heap dist)
      (setf heap tmp-heap heap-map tmp-heap-map)))
  grid)

;; REACHABLE? should just take the GRID and STATE. This way. the function isn't so specific to POS and DIR. does this
;; mean we'll be spending a bunch of time making new states? How do we generically make states though??
#+sbcl
(defun dijkstra (starts maze &key
                               (cost-fn (lambda (s0 s1)
                                          (declare (ignore s0 s1))
                                          1))
                               (reachable? (lambda (M pos dir) (declare (ignorable M pos dir)) t))
                               (state-class 'state))
  "Run dijkstra's algorithm on graph represented by MAZE starting at any of the states in STARTS. States are represented as (DIRECTION (I . J)) where DIRECTION is one of the cardinal directions. COST-FN defines the cost based on the previous and current state. REACHABLE? return a truthy value if a state is reachable based on the grid (M) POS and DIR."
  (let ((grid (make-instance 'dijkstra-grid :grid maze :state-class state-class :starts starts)))
    (with-slots (dist prev heap heap-map) grid
      (multiple-value-bind (heap heap-map) (make-heap dist)
        (loop for state = (cl-heap:pop-heap heap)
              while state
              ;; so NEIGHBOR-STATES really needs to return the values in DIST,
              ;; which should be shared with those in HEAP-MAP. this kinda defeats
              ;; the purpose of having a state class though, no? Or like, a func
              ;; GET-OR-MAKE-STATE that returns an existing state obj or creates
              ;; one if it doesn't exist? could be backed by by a 3d array, where
              ;; the dimensions are i, j, k where k in (0 1 2 3) which maps to
              ;; (:north :east :south :west).
              for new-states = (neighbor-states grid state :reachable? reachable?)
              do 
                 (loop for new-state in new-states
                       for new-dir = (dir new-state)
                       for new-cost = (funcall cost-fn state new-state)
                       do (let ((alt (+ (gethash state dist) new-cost)))
                            (when (< alt (gethash new-state dist))
                              (cl-heap:decrease-key heap (gethash new-state heap-map) alt)
                              (setf (gethash new-state dist) alt)
                              (setf (gethash new-state prev) (list state)))
                            (when (= alt (gethash new-state dist))
                              (pushnew state (gethash new-state prev) :test #'state=)))))
        (values dist prev heap)))))

(defun argmax (list &optional (func #'identity))
  (loop for i from 0 for x in list with max = most-negative-fixnum and max-i = nil
        for val = (funcall func x)
        when (> val max)
          do (setf max-i i max val)
        finally (return (values max-i max))))

(defun vrotatef (v n)
  "Rotate vector V right by N positions, in place. Returns V."
  (let ((len (length v)))
    (when (> len 1)
      (let ((k (mod n len)))
        (unless (zerop k)
          (flet ((rev (start end)     ; reverse the half-open range [start, end)
                   (loop for i from start
                         for j downfrom (1- end)
                         while (< i j)
                         do (rotatef (aref v i) (aref v j)))))
            (rev 0 len)
            (rev 0 k)
            (rev k len)))))
    v))
