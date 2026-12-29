;;;; L-2.15b: PARSE reads the best linkage from its Lisp record (words,
;;;; spans, links, constituent tree) instead of C's linkage API.
;;;; Run: make && sbcl --script tests/lisp-result-test.lisp [corpus]
;;;; Every result is compared with the one read through C's API
;;;; (*LISP-RESULT* NIL): complete parses, partial ones (null words, null
;;;; morphemes joined into one word), words with characters beyond ASCII;
;;;; then with the linkages made and shown by C (their records are read
;;;; from C's linkages), and a failure of the constituent tree.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defvar *lrt-checks* 0)
(defun lrt-check (ok message) (incf *lrt-checks*) (unless ok (error "Lisp result: ~S" message)))
(defvar *lrt-native* 0 "Results read from the Lisp record.")
(let ((saved #'native-linkage-result))
  (setf (symbol-function 'native-linkage-result)
        (lambda (&rest args) (let ((r (apply saved args))) (when r (incf *lrt-native*)) r))))
(defun lrt-signature (r)
  (list (result-text r) (result-linkages r) (result-timed-out r) (result-words r) (result-spans r)
        (result-null-count r)
        (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
        (result-tree r) (result-diagnostics r)))
(defun lrt-compare (text)
  (dolist (partial '(nil t))
    (let ((c (let ((*lisp-result* nil)) (lrt-signature (parse text :partial partial :diagnostics t))))
          (lisp (lrt-signature (parse text :partial partial :diagnostics t))))
      (lrt-check (equalp c lisp) (list :differs text partial c lisp)))))

(open-dictionary)
(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/judge-sentences.txt" *root*))))
       (sentences (append (with-open-file (in file :external-format :utf-8)
                            (loop for text = (read-line in nil nil) while text
                                  unless (zerop (length text)) collect text))
                          (with-open-file (in (merge-pathnames "tests/token-sentences.txt" *root*) :external-format :utf-8)
                            (loop for text = (read-line in nil nil) for i from 0 while (and text (< i 1500))
                                  unless (zerop (length text)) collect text))
                          '("The café serves crème brûlée." "Naïve résumés aren't good." "He said “hello” to me."
                            "These tools helps me write." "The qzxyzzles run." "Glorp sings."
                            "John didn't see (a mouse)." "The cats, the dogs, and the birds ran away.")))
       (before *lrt-native*))
  (dolist (text sentences) (lrt-compare text))
  (lrt-check (> *lrt-native* before) "Results read from the Lisp record")
  (format t "~D sentences, complete and partial: the same as through C's API (~D read from the record)~%"
          (length sentences) (- *lrt-native* before))
  ;; linkages made and shown by C: their records are captured from C's
  (let ((before *lrt-native*))
    (let ((*lisp-native-linkages* nil))
      (dolist (text (subseq sentences 0 300)) (lrt-compare text)))
    (lrt-check (> *lrt-native* before) "C's linkages are read from their records")
    (format t "Linkages made and shown by C: the same~%")))
;; a failure of the constituent tree fails the parse, as through C
(let ((saved (symbol-function 'ct-print-tree)) (errors *constituent-errors*))
  (unwind-protect
       (progn
         (setf (symbol-function 'ct-print-tree) (lambda (&rest args) (declare (ignore args)) (error "expected tree failure")))
         (lrt-check (handler-case (progn (parse "The cat sleeps.") nil) (error () t)) "A failed tree fails the parse")
         (lrt-check (not (eq errors *constituent-errors*)) "The failure is recorded"))
    (setf (symbol-function 'ct-print-tree) saved *constituent-errors* errors)))
(lrt-check (equalp (lrt-signature (parse "The cat sleeps." :diagnostics t))
                   (let ((*lisp-result* nil)) (lrt-signature (parse "The cat sleeps." :diagnostics t))))
           "The next parse is right")
(format t "PASS lisp result: ~D checks~%" *lrt-checks*)
