;;;; L-2.15d: the sentence's X nodes and expressions stay in Lisp records.
;;;; sbcl --script tests/sentence-expressions-test.lisp [SENTENCES]
;;;; Compares, with *lisp-sentence-expressions* on and off (C copies of the
;;;; expressions made at once, as before L-2.15d): parse results, the token
;;;; dump (lg_tok_dump) and the pruned-expression dump (lg_ep_dump); checks
;;;; that C copies are made only on demand, and injects failures.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %se-test-split "sentence_split" sb-alien:int (s :sap) (o :sap))
(defsap %se-test-tok-dump "lg_tok_dump" sb-sys:system-area-pointer (s :sap))
(defsap %se-test-ep-dump "lg_ep_dump" sb-sys:system-area-pointer (s :sap))
(defsap %se-test-free "lg_tok_dump_free" sb-alien:void (p :sap))
(defsap %se-test-prepare "lg_exprune_prepare" sb-alien:int (s :sap) (o :sap))
(defsap %se-test-field "lg_so_sentence_raw" (sb-alien:signed 64) (s :sap) (f sb-alien:int))

(defvar *se-test-failures* 0)
(declaim (ftype (function (t string) (values)) se-test-assert))
(defun se-test-assert (ok message)
  (unless ok (incf *se-test-failures*) (format t "FAIL ~A~%" message))
  (values))

(declaim (ftype (function (sb-sys:system-area-pointer) string) se-test-string))
(defun se-test-string (p)
  (unwind-protect (sb-alien::c-string-to-string p :latin-1 'character) (%se-test-free p)))

(declaim (ftype (function (string) list) se-test-signature))
(defun se-test-signature (text)
  (let ((r (parse text :partial t :diagnostics t)))
    (list (result-linkages r) (result-null-count r) (result-words r)
          (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
          (result-tree r) (result-diagnostics r))))

(declaim (ftype (function (string boolean) list) se-test-dumps))
(defun se-test-dumps (text lisp)
  "Split TEXT, then dump its tokens and its pruned expressions. Also
returns the pending flag after the split and after the token dump."
  (let ((*lisp-sentence-expressions* lisp)
        (s (%sentence-create text *dictionary*)))
    (unwind-protect
         (progn
           (assert (zerop (%se-test-split s *options*)))
           (let* ((pending-split (%se-x-pending s))
                  (prunes *se-prunes*)
                  (pruned (%se-test-prepare s *options*))
                  (pruned-in-lisp (- *se-prunes* prunes))
                  (pending-pruned (%se-x-pending s))
                  (tokens (se-test-string (%se-test-tok-dump s)))
                  (pending-dump (%se-x-pending s))
                  (expressions (se-test-string (%se-test-ep-dump s))))
             (list :dumps tokens expressions pruned
                   :flags pending-split pending-pruned pending-dump pruned-in-lisp)))
      (%sentence-delete s))))

(open-dictionary)

;;; 1. The corpus: parse results (the first 1,500) and dumps agree in both modes.
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for line = (read-line in nil nil) while line
                          unless (zerop (length line)) collect line)))
       ;; parsing twice is slow: the first 1,500 sentences are parsed
       (parsed (subseq sentences 0 (min 1500 (length sentences))))
       (lookups *se-lookups*) (prunes *se-prunes*)
       (time-c 0) (time-lisp 0) (differ 0) (dumped 0))
  (dolist (text parsed)
    (let* ((start (get-internal-real-time))
           (c (let ((*lisp-sentence-expressions* nil)) (se-test-signature text)))
           (middle (get-internal-real-time))
           (lisp (se-test-signature text)))
      (incf time-c (- middle start))
      (incf time-lisp (- (get-internal-real-time) middle))
      (unless (equalp c lisp)
        (incf differ)
        (when (< differ 4) (format t "C copies: ~S~%Lisp: ~S~%" c lisp)))))
  (se-test-assert (zerop differ) (format nil "~D parses differ" differ))
  (se-test-assert (plusp (- *se-lookups* lookups)) "The lookup must make Lisp expressions")
  (se-test-assert (plusp (- *se-prunes* prunes)) "Pruning must run on the Lisp records")
  (format t "Parses: ~D sentences agree; C copies ~,2F s, Lisp records ~,2F s~%"
          (length parsed)
          (/ time-c internal-time-units-per-second) (/ time-lisp internal-time-units-per-second))
  (finish-output)
  ;; Quotes: add_empty_word()'s new nodes (SE-WITH-EMPTY) given to C.
  (dolist (text (list* "\"T\" this is a flattening test" "The answer is \"don't\"." sentences))
    (let ((c (se-test-dumps text nil)) (lisp (se-test-dumps text t)))
      (unless (equal (subseq c 0 4) (subseq lisp 0 4))
        (se-test-assert nil (format nil "Token/expression dumps differ: ~S" text)))
      ;; Without the switch, C has its copies from the start.
      (se-test-assert (equal (subseq c 4) '(:flags 0 0 0 0))
                      (format nil "Copies made at once: ~S ~S" text (subseq c 4)))
      ;; With it, the split leaves them pending, pruning runs on the records,
      ;; and the token dump (a C reader) makes the copies.
      (when (equal (subseq lisp 4) '(:flags 1 1 0 1)) (incf dumped))))
  (se-test-assert (plusp dumped) "C copies must be made on demand")
  (format t "Dumps: ~D sentences agree; ~D made their C copies on demand~%"
          (+ 2 (length sentences)) dumped)
  (finish-output))

;;; 2. Failures: making the C copies, and pruning the records.
(let ((s (%sentence-create "The cat chased a mouse." *dictionary*))
      (original (fdefinition 'td-publish-x)))
  (unwind-protect
       (progn
         (assert (zerop (%se-test-split s *options*)))
         (se-test-assert (= 1 (%se-x-pending s)) "Pending after the split")
         (se-test-assert (zerop (%se-test-field s 10)) "No tokenizer error after the split")
         (setf (fdefinition 'td-publish-x)
               (lambda (&rest args) (declare (ignore args)) (error "Injected view failure")))
         (se-test-assert (zerop (%se-x-views-now s)) "A failed copy is reported")
         (se-test-assert (= 1 (%se-x-pending s)) "A failed copy stays pending")
         (se-test-assert (= 1 (%se-test-field s 10)) "A failed copy is a tokenizer error")
         (setf (fdefinition 'td-publish-x) original)
         (se-test-assert (= 1 (%se-x-views-now s)) "The copy is made once the failure is gone")
         (se-test-assert (zerop (%se-x-pending s)) "Nothing pending after the copy")
         (se-test-assert (= 1 (%se-x-views-now s)) "A second request does nothing"))
    (setf (fdefinition 'td-publish-x) original)
    (%sentence-delete s)))
(let ((original (fdefinition 'se-prune-expressions))
      (errors (length *expression-prune-errors*)))
  (unwind-protect
       (progn
         (setf (fdefinition 'se-prune-expressions)
               (lambda (&rest args) (declare (ignore args)) (error "Injected prune failure")))
         (se-test-assert (zerop (result-linkages (parse "The cat chased a mouse.")))
                         "A failed record prune gives no linkage")
         (se-test-assert (> (length *expression-prune-errors*) errors)
                         "A failed record prune is reported"))
    (setf (fdefinition 'se-prune-expressions) original))
  (se-test-assert (plusp (result-linkages (parse "The cat chased a mouse.")))
                  "The next sentence parses again"))
(format t "Failures: copy and prune failures are reported and recovered from~%")

(if (zerop *se-test-failures*)
    (format t "Sentence expressions: all checks passed~%")
    (progn (format t "Sentence expressions: ~D failures~%" *se-test-failures*)
           (sb-ext:exit :code 1)))
