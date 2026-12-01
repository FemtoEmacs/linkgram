;;;; judge-test.lisp -- Link Grammar's verdicts through SBCL against C's.
;;;;
;;;; Run from the linkgram folder (make check runs it):
;;;;
;;;;   sbcl --script tests/judge-test.lisp
;;;;
;;;; tests/judge-sentences.txt: 1,340 sentences, the first 10 pairs of each
;;;; of BLiMP's 67 paradigms (Warstadt et al. 2020, CC BY 4.0), a correct and
;;;; a wrong sentence each.  tests/judge-expected.txt: what Link Grammar's C
;;;; program said of each (1: a complete linkage, 0: none), recorded once
;;;; with tests/c/lg-judge.c built against Link Grammar 5.13.2 as its own
;;;; build makes it (with PCRE2), with no time limit to speak of (1000 s).
;;;; This parses them through src/lg.lisp (build/liblinkgram, made by make)
;;;; and compares.  On 30 November 2026 the same comparison on all of
;;;; BLiMP's 134,000 sentences and two papers (134,390) found no difference.
;;;; Since stage 3 the patterns that guess unknown words are matched in Lisp
;;;; (C's verdicts were recorded with C's own regex): a check of those too.
;;;; The exit code is 0 when all agree and Lisp matched the patterns.

(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defparameter *tests* (merge-pathnames "tests/" *root*))

(declaim (ftype (function (string) list) lines))
(defun lines (name)
  (with-open-file (in (merge-pathnames name *tests*) :external-format :utf-8)
    (loop for line = (read-line in nil nil) while line collect line)))

(setf *max-parse-seconds* 1000)
(open-dictionary)
(let* ((sentences (lines "judge-sentences.txt"))
       (expected (mapcar #'parse-integer (lines "judge-expected.txt")))
       (start (get-internal-real-time))
       (differing (loop for s in sentences
                        for want in expected
                        for have = (verdict s)
                        unless (= want have) collect (list s want have))))
  (format t "Link Grammar through SBCL: ~D sentences in ~,1F s, ~D differ from C~%"
          (length sentences)
          (/ (- (get-internal-real-time) start) internal-time-units-per-second)
          (length differing))
  ;; stage 3: the patterns were Lisp's, not the C library's
  (format t "Its patterns in Lisp: ~D compiled, ~D matches asked by C~%"
          (fill-pointer *patterns*) *regex-matches*)
  (dolist (d (subseq differing 0 (min 20 (length differing))))
    (format t "  ~S~%" d))
  (sb-ext:exit :code (if (or differing (zerop *regex-matches*)) 1 0)))
