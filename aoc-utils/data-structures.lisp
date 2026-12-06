(in-package :aoc-utils)

;;;; simple two-stack queue
(defclass queue ()
  ((input :initform '())
   (output :initform '())))

(defun %queue-shift (q)
  "When OUTPUT is empty, move INPUT onto it so its head is the oldest item."
  (with-slots (input output) q
    (when (null output)
      (setf output (nreverse input)
            input '()))))

(defun enqueue (q &rest items)
  (check-type q queue)
  (dolist (it items q) (push it (slot-value q 'input))))

(defun dequeue (q)
  "Remove and return the oldest item and T, or NIL NIL when Q is empty."
  (check-type q queue)
  (%queue-shift q)
  (with-slots (output) q
    (if output
        (values (pop output) t)
        (values nil nil))))

(defun qpeek (q)
  "Return the oldest item and T without removing it, or NIL NIL when Q is empty."
  (check-type q queue)
  (%queue-shift q)
  (with-slots (output) q
    (if output
        (values (first output) t)
        (values nil nil))))

(defun qempty? (q)
  "O(1), unlike (zerop (qlength q))."
  (check-type q queue)
  (with-slots (input output) q
    (and (null input) (null output))))

(defun qlength (q)
  "O(n). Use QEMPTY? for emptiness checks."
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

;;;; hash sets
;;;;
;;;; ABSTRACT-HASH-SET owns the HT slot and every read-only or derived operation.
;;;; Each concrete class implements the primitives that write to HT
;;;; (HASH-SET-ADD, HASH-SET-REM, HASH-SET-CLEAR) and MAP-HASH-SET. Everything
;;;; else is written in terms of those primitives, so it works on every class.
;;;; Code on ABSTRACT-HASH-SET must never write to HT directly.

(defvar *hash-set-print-limit* 10
  "Maximum number of items PRINT-OBJECT shows when *PRINT-LENGTH* is NIL.")

(defun make-similar-hash-table (ht)
  (make-hash-table :test (hash-table-test ht)
                   :size (hash-table-size ht)
                   :rehash-size (hash-table-rehash-size ht)
                   #+sbcl :weakness #+sbcl (sb-ext:hash-table-weakness ht)
                   #+sbcl :synchronized #+sbcl (sb-ext:hash-table-synchronized-p ht)))

(defclass abstract-hash-set ()
  ((ht :initarg :ht :initform (make-hash-table :test 'equal))))

(defclass hash-set (abstract-hash-set) ()
  (:documentation "Unordered set. HT maps each item to T."))

(defclass ordered-hash-set (abstract-hash-set)
  ((keys :initform (make-array 16 :adjustable t :fill-pointer 0))
   (head :initform 0))
  (:documentation "Set that iterates in insertion order. HT maps each item to its
index in KEYS. Removed items leave +TOMBSTONE+ in KEYS until compaction. HEAD is
the first index that may still hold a live item (it advances on pops)."))

;;; primitives

(defgeneric hash-set-add (hs &rest items)
  (:documentation "Add ITEMS to HS. Return how many were not already present."))

(defgeneric hash-set-rem (hs &rest items)
  (:documentation "Remove ITEMS from HS. Return how many were present."))

(defgeneric hash-set-clear (hs)
  (:documentation "Remove every item from HS. Return HS."))

(defgeneric map-hash-set (fn hs)
  (:documentation "Call FN on each item of HS. As with MAPHASH, FN may remove only
the item it was called on and must not add items."))

(defgeneric hash-set-empty-like (hs)
  (:documentation "Return a new empty set of the same class and hash-table settings as HS."))

(defmethod hash-set-empty-like ((hs abstract-hash-set))
  (make-instance (class-of hs) :ht (make-similar-hash-table (slot-value hs 'ht))))

(defmacro do-hash-set ((var hs &optional result) &body body)
  "Like DOLIST for hash sets: (RETURN ...) exits early."
  `(block nil
     (map-hash-set (lambda (,var) ,@body) ,hs)
     ,result))

;;; read-only operations

(defun hash-set-contains? (hs item)
  (nth-value 1 (gethash item (slot-value hs 'ht))))

(defun hash-set-count (hs)
  (hash-table-count (slot-value hs 'ht)))

(defun hash-set-empty? (hs)
  (zerop (hash-set-count hs)))

(defun hash-set-arb (hs)
  "Return an arbitrary item of HS (the oldest one for an ORDERED-HASH-SET) and T,
or NIL NIL when HS is empty."
  (do-hash-set (k hs (values nil nil))
    (return (values k t))))

(defun hash-set-to-list (hs)
  (let ((acc '()))
    (do-hash-set (k hs (nreverse acc))
      (push k acc))))

(defun hash-set-subset? (hs1 hs2)
  "True when every item of HS1 is also in HS2."
  (and (<= (hash-set-count hs1) (hash-set-count hs2))
       (do-hash-set (k hs1 t)
         (unless (hash-set-contains? hs2 k)
           (return nil)))))

;;; derived operations: the result has HS1's class

(defun %check-same-test (hs1 hs2)
  (let ((t1 (hash-table-test (slot-value hs1 'ht)))
        (t2 (hash-table-test (slot-value hs2 'ht))))
    (unless (eq t1 t2)
      (error "Hash sets have different :TEST functions (~s vs. ~s)" t1 t2))))

(defun hash-set-union (hs1 hs2)
  (%check-same-test hs1 hs2)
  (let ((result (hash-set-empty-like hs1)))
    (do-hash-set (k hs1) (hash-set-add result k))
    (do-hash-set (k hs2) (hash-set-add result k))
    result))

(defun hash-set-intersect (hs1 hs2)
  (%check-same-test hs1 hs2)
  (let ((result (hash-set-empty-like hs1)))
    ;; Iterate over the smaller set, unless the result is ordered: then iterate
    ;; over HS1 so the result keeps HS1's order.
    (multiple-value-bind (iter probe)
        (if (and (typep result 'hash-set)
                 (> (hash-set-count hs1) (hash-set-count hs2)))
            (values hs2 hs1)
            (values hs1 hs2))
      (do-hash-set (k iter)
        (when (hash-set-contains? probe k)
          (hash-set-add result k))))
    result))

(defun hash-set-difference (hs1 hs2)
  "Items of HS1 that are not in HS2."
  (%check-same-test hs1 hs2)
  (let ((result (hash-set-empty-like hs1)))
    (do-hash-set (k hs1)
      (unless (hash-set-contains? hs2 k)
        (hash-set-add result k)))
    result))

(defun hash-set-nunion (hs1 hs2)
  "Destructively add HS2's items to HS1. Return HS1."
  (%check-same-test hs1 hs2)
  (do-hash-set (k hs2) (hash-set-add hs1 k))
  hs1)

(defun hash-set-nintersect (hs1 hs2)
  "Destructively remove from HS1 the items not in HS2. Return HS1."
  (%check-same-test hs1 hs2)
  (let ((doomed '()))
    (do-hash-set (k hs1)
      (unless (hash-set-contains? hs2 k)
        (push k doomed)))
    (dolist (k doomed hs1)
      (hash-set-rem hs1 k))))

;;; constructors and printing

(defun %make-set (class items hash-table-kwargs)
  ;; :TEST EQUAL comes last, so a :TEST in HASH-TABLE-KWARGS takes precedence.
  (let ((hs (make-instance class :ht (apply #'make-hash-table
                                            (append hash-table-kwargs '(:test equal))))))
    (dolist (item items hs)
      (hash-set-add hs item))))

(defun make-hash-set (items &rest hash-table-kwargs)
  (%make-set 'hash-set items hash-table-kwargs))

(defun hash-set (&rest items)
  (make-hash-set items))

(defun make-ordered-hash-set (items &rest hash-table-kwargs)
  (%make-set 'ordered-hash-set items hash-table-kwargs))

(defun ordered-hash-set (&rest items)
  (make-ordered-hash-set items))

(defmethod print-object ((hs abstract-hash-set) out)
  (print-unreadable-object (hs out)
    (let ((limit (or *print-length* *hash-set-print-limit*))
          (shown 0))
      (format out "{ ")
      (do-hash-set (k hs)
        (when (>= shown limit)
          (return))
        (format out "~s " k)
        (incf shown))
      (let ((more (- (hash-set-count hs) shown)))
        (when (plusp more)
          (format out "... (~a more items) " more)))
      (write-char #\} out))))

;;; HASH-SET primitives

(defmethod hash-set-add ((hs hash-set) &rest items)
  (with-slots (ht) hs
    (let ((added 0))
      (dolist (it items added)
        (unless (nth-value 1 (gethash it ht))
          (setf (gethash it ht) t)
          (incf added))))))

(defmethod hash-set-rem ((hs hash-set) &rest items)
  (with-slots (ht) hs
    (count-if (lambda (it) (remhash it ht)) items)))

(defmethod hash-set-clear ((hs hash-set))
  (clrhash (slot-value hs 'ht))
  hs)

(defmethod map-hash-set (fn (hs hash-set))
  (maphash (lambda (k v)
             (declare (ignore v))
             (funcall fn k))
           (slot-value hs 'ht)))

;;; ORDERED-HASH-SET primitives

(defvar +tombstone+ (make-symbol "TOMBSTONE"))

(defun %ordered-hash-set-maybe-compact (hs)
  "Rebuild KEYS without tombstones once at most half of it holds live items."
  (with-slots (ht keys head) hs
    (when (> (fill-pointer keys) (+ 16 (* 2 (hash-table-count ht))))
      (let ((new (make-array (max 16 (hash-table-count ht))
                             :adjustable t :fill-pointer 0)))
        (loop for i from head below (fill-pointer keys)
              for k = (aref keys i)
              unless (eq k +tombstone+)
                do (setf (gethash k ht) (vector-push-extend k new)))
        (setf keys new
              head 0)))))

(defmethod hash-set-add ((hs ordered-hash-set) &rest items)
  (with-slots (ht keys) hs
    (let ((added 0))
      (dolist (it items added)
        (unless (nth-value 1 (gethash it ht))
          ;; VECTOR-PUSH-EXTEND returns the new index, which HT stores.
          (setf (gethash it ht) (vector-push-extend it keys))
          (incf added))))))

(defmethod hash-set-rem ((hs ordered-hash-set) &rest items)
  (with-slots (ht keys) hs
    (let ((removed 0))
      (dolist (it items)
        (multiple-value-bind (idx found?) (gethash it ht)
          (when found?
            (setf (aref keys idx) +tombstone+)
            (remhash it ht)
            (incf removed))))
      (%ordered-hash-set-maybe-compact hs)
      removed)))

(defmethod hash-set-clear ((hs ordered-hash-set))
  (with-slots (ht keys head) hs
    (clrhash ht)
    (setf (fill-pointer keys) 0
          head 0))
  hs)

(defmethod map-hash-set (fn (hs ordered-hash-set))
  ;; Bind KEYS and END locally. If FN removes the current item and that
  ;; triggers compaction, the slot gets a new vector, but this loop keeps
  ;; walking the old one, whose contents stay valid.
  (let ((keys (slot-value hs 'keys)))
    (loop for i from (slot-value hs 'head) below (fill-pointer keys)
          for k = (aref keys i)
          unless (eq k +tombstone+)
            do (funcall fn k))))

(defun ordered-hash-set-pop (hs)
  "Remove and return the oldest item and T, or NIL NIL when HS is empty."
  (check-type hs ordered-hash-set)
  (with-slots (ht keys head) hs
    (loop while (and (< head (fill-pointer keys))
                     (eq (aref keys head) +tombstone+))
          do (incf head))
    (if (< head (fill-pointer keys))
        (let ((k (aref keys head)))
          (setf (aref keys head) +tombstone+)
          (incf head)
          (remhash k ht)
          (%ordered-hash-set-maybe-compact hs)
          (values k t))
        (values nil nil))))
