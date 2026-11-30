(in-package :cl-user)
(defpackage test-aoc2017
  (:use #:cl #:aoc2017 #:aoc-utils)
  (:shadowing-import-from #:fiveam
                          #:def-suite
                          #:in-suite
                          #:test
                          #:is)
  (:export #:aoc2017))

(in-package :test-aoc2017)

(def-suite aoc2017)
(in-suite aoc2017)

;; NB: Captures TEST and IS from :FIVEAM. Evaluates DAY multiple times, but we
;; only use it below so it isn't super important. I would rather have this in
;; utils.lisp but it would search for IS/TEST in AOC2017 instead of
;; TEST-AOC2017. Wasn't sure how to fix that. Obviously only makes sense for my
;; inputs d;D
(defmacro make-aoc-tests (test-cases)
  `(progn
     ,@(loop for (day expect1 expect2) in test-cases
             collect `(test ,(symb 'test- day)
                        (time (multiple-value-bind (res1 res2) (,(symb 'day- (format nil "~2,'0d" day)))
                                (is (equal res1 ,expect1))
                                (is (equal res2 ,expect2))))))))

(make-aoc-tests ((1 1343 1274)
                 (2 41919 303)
                 (3 552 330785)
                 (4 451 223)
                 (5 391540 30513679)
                 (6 5042 1086)
                 (7 "eqgvf" 757)
                 (8 6611 6619)
                 (9 11347 5404)
                 (10 29240 "4db3799145278dc9f73dcdbc680bd53d")
                 (11 812 1603)
                 (12 128 209)
                 (13 1476 3937334)
                 ;;;;(14 15168 20864)
                 ;;(15 121834 3208099)
                 ;;(16 "10010010110011010" "01010100101011100")
                 ;;(17 "RLDRUDRDDR" 498)
                 ;;(18 2005 20008491)
                 ;;(19 1816277 1410967)
                 ;;(20 14975795 101)
                 ;;(21 "agcebfdh" "afhdbegc")
                 ;;(22 955 246)
                 ;;(23 12000 479008560)
                 ;;(24 460 668)
                 ;;(25 198 -1)
                 ))
