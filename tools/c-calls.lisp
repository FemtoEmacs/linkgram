;;;; Which C functions linkgram's Lisp calls while parsing, and from where:
;;;; the map of what is left to port (README, "Convergence").  Loads
;;;; linkgram with every C function wrapped to count its calls (slow), opens
;;;; the dictionary, parses the first N sentences of
;;;; tests/token-sentences.txt (20 by default) and prints, for each C
;;;; function called, its calls and the Lisp functions that made them.
;;;; Run from the linkgram folder: sbcl --script tools/c-calls.lisp [N]
(defvar cl-user::*linkgram-count-c-calls* t)
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(open-dictionary)
(let* ((args (rest sb-ext:*posix-argv*))
       (n (if args (parse-integer (first args)) 20))
       (sentences (with-open-file (in (merge-pathnames "tests/token-sentences.txt" *root*) :external-format :utf-8)
                    (loop for line = (read-line in nil nil) for i below n while line
                          unless (zerop (length line)) collect line)))
       (*c-calls* (make-hash-table :test 'equal))
       (by-function (make-hash-table :test 'equal)))
  (dolist (text sentences) (parse text :partial t))
  (maphash (lambda (k v) (push (cons (cdr k) v) (gethash (car k) by-function))) *c-calls*)
  (let ((rows '()))
    (maphash (lambda (f callers) (push (list (reduce #'+ callers :key #'cdr) f (sort callers #'> :key #'cdr)) rows))
             by-function)
    (setf rows (sort rows #'> :key #'first))
    (format t "~D C functions called from Lisp by ~D parses, ~D calls~%"
            (length rows) (length sentences) (reduce #'+ rows :key #'first))
    (dolist (r rows)
      (format t "~8D ~A~{ ~(~A~):~D~}~%" (first r) (second r)
              (loop for (caller . count) in (third r) collect caller collect count)))))
