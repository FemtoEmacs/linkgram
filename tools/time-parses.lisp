;;;; How long linkgram takes to parse: the time measure of the port's
;;;; progress (README, "Convergence"), kept from one version to the next.
;;;; Parses the first N sentences of tests/token-sentences.txt (1,500 by
;;;; default), as linkgram's own API does (complete linkages, then partial
;;;; ones), RUNS times (3 by default), and prints the best time.
;;;; Run from the linkgram folder: sbcl --script tools/time-parses.lisp [N] [RUNS]
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(open-dictionary)
(let* ((args (rest sb-ext:*posix-argv*))
       (n (if args (parse-integer (first args)) 1500))
       (runs (if (rest args) (parse-integer (second args)) 3))
       (sentences (with-open-file (in (merge-pathnames "tests/token-sentences.txt" *root*) :external-format :utf-8)
                    (loop for line = (read-line in nil nil) for i below n while line
                          unless (zerop (length line)) collect line)))
       (best nil) (linkages 0))
  (dotimes (run runs)
    (sb-ext:gc :full t)
    (let ((start (get-internal-real-time)) (found 0))
      (dolist (text sentences) (incf found (result-linkages (parse text :partial t))))
      (let ((seconds (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
        (setf linkages found best (if best (min best seconds) seconds)))))
  (format t "~A: ~D sentences (~D linkages), best of ~D runs: ~,2F s~%"
          (string-trim '(#\Newline #\Space) (with-open-file (in (merge-pathnames "VERSION" *root*)) (read-line in)))
          (length sentences) linkages runs best)
  ;; a parse left to C gives the same result and is not seen otherwise
  (when *lisp-sentence-errors*
    (format t "~D parses fell back to C, for example: ~A~%"
            (length *lisp-sentence-errors*) (first *lisp-sentence-errors*))))
