;;;; disjunct-one.lisp -- the disjuncts of the dictionary written out, for
;;;; tests/disjunct-test.lisp.
;;;;
;;;;   sbcl --script tests/disjunct-one.lisp c|lisp OUT MAX-CLAUSES
;;;;
;;;; Opens the dictionary (data/en) with the disjuncts built by C or by Lisp
;;;; (src/disjuncts.lisp) and writes them to OUT (linkgram:dump-disjuncts),
;;;; the expressions that would make more than MAX-CLAUSES clauses skipped.

(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(destructuring-bind (mode out max-clauses) (rest sb-ext:*posix-argv*)
  (setf *lisp-disjuncts* (string= mode "lisp"))
  (open-dictionary)
  (dump-disjuncts out :max-clauses (coerce (parse-integer max-clauses) 'double-float))
  (format t "~D~%" *disjunct-builds*))
