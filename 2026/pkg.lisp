(in-package :cl-user)
(defpackage :aoc2026
  (:use :cl :arrow-macros :aoc-utils)
  (:import-from :trivia #:match #:ematch #:cmatch #:defpattern)
  (:local-nicknames (:g :cl-graph)
                    (:ax :alexandria)
                    (:jzon :com.inuoe.jzon)
                    (:lp :linear-programming)
                    (:lp-glpk :linear-programming-glpk))
  (:export :day-01
           :day-02
           :day-03
           :day-04
           :day-05
           :day-06
           :day-07
           :day-08
           :day-09
           :day-10
           :day-11
           :day-12
           :symb
           :group))
