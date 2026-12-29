;;;; C's sort (lg_qsort(), c/link-grammar/utilities.c) keeps the order of
;;;; equal elements on every system.  Regression macos-qsort-ties: macOS's
;;;; qsort() does not, and C's constituent tree differed from Lisp's (and
;;;; from C's on Linux) when two domains had the same size.
;;;; Run: make && sbcl --script tests/stable-sort-test.lisp
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(defsap %sst-sort "lg_sort_pairs" sb-alien:void (pairs :sap) (n sb-alien:int))
(let ((checks 0) (state (sb-ext:seed-random-state 1958)))
  (declare (type fixnum checks))
  (dotimes (n 300)
    (let* ((v (make-array (* 2 (max n 1)) :element-type '(signed-byte 32) :initial-element 0))
           (expected (loop for i below n for key = (random 10 state)
                           do (setf (aref v (* 2 i)) key (aref v (1+ (* 2 i))) i)
                           collect (cons key i))))
      (sb-sys:with-pinned-objects (v) (%sst-sort (sb-sys:vector-sap v) n))
      (unless (equal (stable-sort expected #'< :key #'car)
                     (loop for i below n collect (cons (aref v (* 2 i)) (aref v (1+ (* 2 i))))))
        (error "C's sort of ~D pairs is not stable" n))
      (incf checks)))
  (open-dictionary)
  ;; the sentence that showed it: its tree by Lisp and by C's sentence
  (let* ((text "Janet, who is an expert on dogs, helped me choose one")
         (lisp (result-tree (parse text :partial t)))
         (c (let ((*lisp-sentence-parse* nil)) (result-tree (parse text :partial t)))))
    (unless (and lisp (equal lisp c)) (error "Trees differ: ~S and ~S" lisp c))
    (incf checks))
  (format t "PASS stable-sort: ~D checks; equal elements keep their order, the same tree~%" checks))
