(in-package :aoc-utils)

(let ((pack (find-package *package*)))
  (do-all-symbols (sym pack)
    (when (and (eql (symbol-package sym) pack)
               (not (char= #\% (char (symbol-name sym) 0))))
      (export sym))))
