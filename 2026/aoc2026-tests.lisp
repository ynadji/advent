(in-package :cl-user)
(defpackage test-aoc2026
  (:use #:cl #:aoc2026 #:aoc-utils)
  (:shadowing-import-from #:fiveam
                          #:def-suite
                          #:in-suite
                          #:test
                          #:is)
  (:export #:aoc2026))

(in-package :test-aoc2026)

(def-suite aoc2026)
(in-suite aoc2026)

;; NB: Captures TEST and IS from :FIVEAM. Evaluates DAY multiple times, but we
;; only use it below so it isn't super important. I would rather have this in
;; utils.lisp but it would search for IS/TEST in AOC2026 instead of
;; TEST-AOC2026. Wasn't sure how to fix that. Obviously only makes sense for my
;; inputs d;D
(defmacro make-aoc-tests (test-cases)
  `(progn
     ,@(loop for (day expect1 expect2) in test-cases
             collect `(test ,(symb 'test- day)
                        (time (multiple-value-bind (res1 res2) (,(symb 'day- (format nil "~2,'0d" day)))
                                (is (equal res1 ,expect1))
                                (is (equal res2 ,expect2))))))))

(make-aoc-tests ((1 294403265 27766011)
                 ;;(2 41919 303)
                 ;;(3 552 330785)
                 ;;(4 451 223)
                 ;;(5 391540 30513679)
                 ;;(6 5042 1086)
                 ;;(7 "eqgvf" 757)
                 ;;(8 6611 6619)
                 ;;(9 11347 5404)
                 ;;(10 29240 "4db3799145278dc9f73dcdbc680bd53d")
                 ;;(11 812 1603)
                 ;;(12 128 209)
                 ))
