;;;; ls-merge-sort (src/lisp-sentence.lisp) sorts, keeps the order of equal
;;;; elements, and no sentence falls back to C.  Regression
;;;; sbcl-2.6.11-merge-sort: that compiler made the sort stop after one
;;;; element, and nearly every sentence was silently left to C.
;;;; Run: make && sbcl --script tests/merge-sort-test.lisp
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(let ((checks 0) (state (sb-ext:seed-random-state 1958)))
  (declare (type fixnum checks))
  (dotimes (n 200)
    (let* ((v (make-array n)))
      (dotimes (i n) (setf (svref v i) (cons (random 20 state) i)))
      (let ((mine (ls-merge-sort v (lambda (a b) (- (the fixnum (car a)) (the fixnum (car b))))))
            (theirs (stable-sort (copy-seq v) #'< :key #'car)))
        (unless (and (= (length mine) n) (every #'eq mine theirs))
          (error "Merge sort: ~S gives ~S" v mine))
        (incf checks))))
  (open-dictionary)
  (with-open-file (in (merge-pathnames "tests/judge-sentences.txt" *root*) :external-format :utf-8)
    (loop for line = (read-line in nil) while line do
      (parse line :partial t)
      (when *lisp-sentence-errors* (error "Left to C: ~A" (first *lisp-sentence-errors*)))
      (incf checks)))
  (format t "PASS merge-sort: ~D checks; sorted, stable, no sentence left to C~%" checks))
