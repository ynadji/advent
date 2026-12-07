(asdf:defsystem aoc2026
  :serial t
  :description "Advent of Code 2026 solutions in Common Lisp"
  :author "Yacin Nadji <ynadji@gmail.com>"
  :license "MIT"
  :depends-on ("aoc-utils" "str" "uiop" "alexandria" "function-cache" "serapeum" "drakma" "arrow-macros" "cl-graph" "lparallel" "magicl" "cl-ansi-text" "cl-heap" "btrie" "md5" "com.inuoe.jzon" "array-operations" "screamer" "disjoint-sets" "linear-programming" "linear-programming-glpk" "trivia")
  :components ((:file "pkg")
               (:file "01")
               (:file "02")
               (:file "03")
               (:file "04")
               (:file "05")
               (:file "06")
               (:file "07")
               (:file "08")
               (:file "09")
               (:file "10")
               (:file "11")
               (:file "12"))
  :in-order-to ((test-op (test-op :aoc2026/test))))

(asdf:defsystem :aoc2026/test
  :author "Yacin Nadji <ynadji@gmail.com>"
  :license "MIT"
  :depends-on ("aoc2026" "aoc-utils" "fiveam")
  :components ((:file "aoc2026-tests"))
  :perform (test-op (o c) (symbol-call :fiveam '#:run!
                                       (uiop:find-symbol* '#:aoc2026
                                                          '#:test-aoc2026))))
