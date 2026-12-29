;;;; native-pack-test.lisp -- the disjuncts built and packed in Lisp against C's.
;;;;
;;;;   sbcl --script tests/native-pack-test.lisp [SENTENCES]
;;;;
;;;; L-2.14p: src/native-disjuncts.lisp builds each sentence's disjuncts,
;;;; removes the duplicates, sets the connectors' nearest words and packs
;;;; them for pruning, as C does.  This parses every sentence of SENTENCES
;;;; (tests/judge-sentences.txt by default) and, each time C packs a block
;;;; for pruning, compares the Lisp block with it field by field: every
;;;; disjunct (word string, cost, word origins, links), every connector
;;;; (its eight fields, descriptor, next), each word's first disjunct, the
;;;; tracon lists and the per-word connector-type counts.  L-2.14r: each
;;;; block C packs for parsing, after pruning, is compared in the same way
;;;; with the one Lisp packs from its pruned records, and each connector's
;;;; word origins too.  The exit code is 0 when all agree.

(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)

(declaim (optimize (safety 1) (debug 1) (speed 1)))

;; C builds the parser's blocks here, so that each can be compared
(setf *native-pack-hook* #'native-pack-check *lisp-native-pack* nil)
(open-dictionary)
(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/judge-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for line = (read-line in nil) while line
                          when (plusp (length (string-trim " " line))) collect line)))
       (start (get-internal-real-time)))
  (dolist (s sentences) (parse s))
  (format t "Disjuncts packed in Lisp: ~D of ~D blocks the same as C's (~D sentences), in ~,1F s~%"
          (- *native-pack-checks* (length *native-pack-differences*)) *native-pack-checks* (length sentences)
          (/ (- (get-internal-real-time) start) internal-time-units-per-second))
  (loop for (text . difference) in (reverse *native-pack-differences*) repeat 10
        do (format t "  ~S~%    ~A~%" text difference))
  (format t "Disjuncts packed for parsing in Lisp: ~D of ~D blocks the same as C's~%"
          (- *native-parse-checks* (length *native-parse-differences*)) *native-parse-checks*)
  (loop for (text . difference) in (reverse *native-parse-differences*) repeat 10
        do (format t "  ~S~%    ~A~%" text difference))
  (sb-ext:exit :code (if (or *native-pack-differences* *native-parse-differences*
                             (zerop *native-pack-checks*) (zerop *native-parse-checks*))
                         1 0)))
