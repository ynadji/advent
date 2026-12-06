(in-package :aoc-utils)

;;;; simple two-stack queue
(defclass queue ()
  ((input :initform '())
   (output :initform '())))

(defun enqueue (q &rest items)
  (check-type q queue)
  (dolist (it items q) (push it (slot-value q 'input))))

(defun dequeue (q)
  (check-type q queue)
  (with-slots (input output) q
    (when (null output)
      (setf output (reverse input))
      (setf input '()))
    (pop output)))

(defun qpeek (q)
  (check-type q queue)
  (with-slots (input output) q
    (when (null output)
      (setf output (reverse input))
      (setf input '()))
    (first output)))

(defun qlength (q)
  (check-type q queue)
  (with-slots (input output) q
    (+ (length input) (length output))))

(defun make-queue (&rest items)
  (let ((q (make-instance 'queue)))
    (apply #'enqueue q items)
    q))

(defmethod print-object ((q queue) out)
  (print-unreadable-object (q out :type t :identity t)
    (format out ":COUNT ~a" (qlength q))))

(defun make-similar-hash-table (ht)
  (make-hash-table :test (hash-table-test ht)
                   :size (hash-table-size ht)
                   :rehash-size (hash-table-rehash-size ht)
                   #+sbcl :weakness #+sbcl (sb-ext:hash-table-weakness ht)
                   #+sbcl :synchronized #+sbcl (sb-ext:hash-table-synchronized-p ht)))

(defclass hash-set ()
  ((ht :initform nil)
   (max-print-items :initform 10)))

(defun hash-set-add (hs &rest items)
  (with-slots (ht) hs
    (dolist (it items hs)
      (setf (gethash it ht) t))))

(defun hash-set-rem (hs &rest items)
  (with-slots (ht) hs
    (dolist (it items hs)
      (remhash it ht))))

(defun hash-set-union (hs1 hs2)
  (with-slots ((ht1 ht)) hs1
    (with-slots ((ht2 ht)) hs2
      (assert (eq (hash-table-test ht1) (hash-table-test ht2))
              (ht1 ht2) "Hash sets have different :TEST functions (~s vs. ~s)"
              (hash-table-test ht1) (hash-table-test ht2))
      (let ((hs (make-instance 'hash-set))
            (ht (make-similar-hash-table ht1)))
        (flet ((add-key (k v) (declare (ignore v))
                 (setf (gethash k ht) t)))
          (maphash #'add-key ht1)
          (maphash #'add-key ht2))
        (setf (slot-value hs 'ht) ht)
        hs))))

(defun hash-set-intersect (hs1 hs2)
  (with-slots ((ht1 ht)) hs1
    (with-slots ((ht2 ht)) hs2
      (assert (eq (hash-table-test ht1) (hash-table-test ht2))
              (ht1 ht2) "Hash sets have different :TEST functions (~s vs. ~s)"
              (hash-table-test ht1) (hash-table-test ht2))
      (let ((hs (make-instance 'hash-set))
            (ht (make-similar-hash-table ht1)))
        (loop for key being the hash-key of ht1
              when (gethash key ht2) do (setf (gethash key ht) t))
        (setf (slot-value hs 'ht) ht)
        hs))))

(defun hash-set-contains? (hs item &optional default)
  (gethash item (slot-value hs 'ht) default))

(defun hash-set-arb (hs)
  (with-hash-table-iterator (fn (slot-value hs 'ht))
    (multiple-value-bind (more? key value) (fn)
      (declare (ignore more? value))
      key)))

(defun hash-set-count (hs)
  (hash-table-count (slot-value hs 'ht)))

(defun hash-set-empty? (hs)
  (zerop (hash-set-count hs)))

(defun make-hash-set (items &rest hash-table-kwargs)
  (let ((hs (make-instance 'hash-set)))
    (setf (slot-value hs 'ht)
          (apply #'make-hash-table (append hash-table-kwargs '(:test equal))))
    (dolist (item items hs)
      (hash-set-add hs item))))

(defun hash-set (&rest items)
  (make-hash-set items))

(defmethod print-object ((hs hash-set) out)
  (print-unreadable-object (hs out)
    (with-slots (ht max-print-items) hs
      (let ((count (- (hash-table-count ht) (or *print-length* max-print-items))))
        (format out "{ ")
        (with-hash-table-iterator (fn ht)
          (loop for (more? item val) = (multiple-value-list (fn))
                repeat (or *print-length* max-print-items)
                while more?
                do (format out "~a " item)))
        (when (plusp count)
          (format out "... (~a more items) " count))
        (princ "}" out)))))

(defclass ordered-hash-set (hash-set)
  ((hs :initform nil)
   (q :initform (make-queue))))
