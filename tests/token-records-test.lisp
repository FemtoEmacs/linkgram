;;;; L-2.15f: the tokenizer, the flattening and the lookup make a sentence's
;;;; words, slots and X nodes as Lisp records (src/token-records.lisp,
;;;; src/token-graph.lisp); C gets its copies once, at the end.
;;;; sbcl --script tests/token-records-test.lisp [SENTENCES]
;;;; Compares, with *lisp-token-records* on and off (C's Gwords, read back
;;;; by the tokenizer's import, as before L-2.15f): the split's result, the
;;;; token dump (lg_tok_dump) and the pruned-expression dump (lg_ep_dump)
;;;; of the corpus, and parse results; checks that no C word, slot or X node
;;;; exists before the import, the cases left to C's Gwords, and injected
;;;; failures in each phase.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %trt-split "sentence_split" sb-alien:int (s :sap) (o :sap))
(defsap %trt-tok-dump "lg_tok_dump" sb-sys:system-area-pointer (s :sap))
(defsap %trt-ep-dump "lg_ep_dump" sb-sys:system-area-pointer (s :sap))
(defsap %trt-free "lg_tok_dump_free" sb-alien:void (p :sap))
(defsap %trt-prepare "lg_exprune_prepare" sb-alien:int (s :sap) (o :sap))
(defsap %trt-create "sentence_create" sb-sys:system-area-pointer (text :sap) (d :sap))

(defvar *trt-checks* 0)
(declaim (ftype (function (t t) (values)) trt-check))
(defun trt-check (ok message)
  (incf *trt-checks*)
  (unless ok (error "Token records: ~S" message))
  (values))

(declaim (ftype (function (sb-sys:system-area-pointer) string) trt-string))
(defun trt-string (p)
  (unwind-protect (sb-alien::c-string-to-string p :latin-1 'character) (%trt-free p)))

;; Before the import, C has no words nor slots of a sentence made as records.
(defvar *trt-c-before-import* 0 "Lookups that found C words or slots of a records sentence.")
(let ((saved #'lookup-expressions))
  (setf (symbol-function 'lookup-expressions)
        (lambda (sent opts)
          (when (and (tg-for sent) (or (not (null-sap (%tok-first-word sent))) (plusp (%wg-length sent))))
            (incf *trt-c-before-import*))
          (funcall saved sent opts))))

(declaim (ftype (function (sb-sys:system-area-pointer boolean) list) trt-split))
(defun trt-split (text records)
  "Split TEXT (a C string); the result, the token dump, the pruning's result
and the pruned expressions' dump, and whether the words were records."
  (let ((*lisp-token-records* records)
        (imports *td-record-imports*)
        (s (%trt-create text *dictionary*)))
    (unwind-protect
         (let* ((rc (%trt-split s *options*))
                (made (> *td-record-imports* imports)))
           (if (zerop rc)
               (list rc (trt-string (%trt-tok-dump s)) (%trt-prepare s *options*) (trt-string (%trt-ep-dump s)) made)
               (list rc nil nil nil made)))
      (%sentence-delete s))))

(declaim (ftype (function (string boolean) list) trt-split-text))
(defun trt-split-text (text records)
  (let ((c (sb-alien:make-alien-string text :external-format :utf-8)))
    (unwind-protect (trt-split (sb-alien:alien-sap c) records) (sb-alien:free-alien c))))

(declaim (ftype (function (string) list) trt-result))
(defun trt-result (text)
  (let ((r (parse text :partial t :diagnostics t)))
    (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list) (coerce (result-spans r) 'list)
          (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
          (result-tree r) (result-diagnostics r))))

(open-dictionary)

;;; 1. The corpus: splits, dumps and parses agree; the records are made
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for line = (read-line in nil nil) while line
                          unless (zerop (length line)) collect line)))
       (extra '("" "   " "\"T\" this is a flattening test" "The answer is \"don't\"." "John's dogs can't run..."
                "A (very) small [test]." "The café serves coffee." "Glorp sings." "U.S. economic indicators fell."
                "These tools helps me write." "Kelvin can't read BRCA1-positive." "12ft" "(\"12ft\")"))
       (made 0) (time-c 0) (time-records 0))
  (dolist (text (append extra sentences))
    (let* ((start (get-internal-real-time))
           (c (trt-split-text text nil))
           (middle (get-internal-real-time))
           (records (trt-split-text text t)))
      (incf time-c (- middle start))
      (incf time-records (- (get-internal-real-time) middle))
      (trt-check (not (fifth c)) (list :c-made-records text))
      (when (zerop (first records)) (trt-check (fifth records) (list :records-not-made text)))
      (when (fifth records) (incf made))
      (trt-check (equal (butlast c) (butlast records)) (list :split text))))
  (trt-check (zerop *trt-c-before-import*) (list :c-words-before-import *trt-c-before-import*))
  (format t "Splits: ~D sentences agree (~D made as records, no C word before the import); C's Gwords ~,2F s, records ~,2F s~%"
          (+ (length extra) (length sentences)) made
          (/ time-c internal-time-units-per-second) (/ time-records internal-time-units-per-second))
  (finish-output)
  (let ((parsed (subseq sentences 0 (min 1500 (length sentences)))))
    (dolist (text (append extra parsed))
      (trt-check (equal (let ((*lisp-token-records* nil)) (trt-result text)) (trt-result text)) (list :parse text)))
    (format t "Parses: ~D sentences agree~%" (+ (length extra) (length parsed))))
  (finish-output))

;;; 2. Cases left to C's Gwords
(let ((imports *td-record-imports*))
  ;; C's own expressions: not imported as records
  (let ((*lisp-sentence-expressions* nil))
    (trt-check (equal (butlast (trt-split-text "The cats ran." nil)) (butlast (trt-split-text "The cats ran." t)))
               "Same split without Lisp expressions"))
  (trt-check (= imports *td-record-imports*) "No records without Lisp expressions")
  ;; text that is not UTF-8
  (let* ((bytes #(65 32 98 97 100 32 255 254 32 119 111 114 100 46 0))
         (text (sb-alien:make-alien (sb-alien:unsigned 8) (length bytes))))
    (unwind-protect
         (progn
           (dotimes (i (length bytes)) (setf (sb-alien:deref text i) (aref bytes i)))
           (trt-check (equal (butlast (trt-split (sb-alien:alien-sap text) nil))
                             (butlast (trt-split (sb-alien:alien-sap text) t)))
                      "Same split of invalid UTF-8"))
      (sb-alien:free-alien text)))
  (trt-check (= imports *td-record-imports*) "No records of invalid UTF-8"))
(format t "C's Gwords: without Lisp expressions and for invalid UTF-8, as before~%")

;;; 3. Failures in each phase reject the sentence; the next one is right
(dolist (case '((tg-new-word "tokenizer") (g-slot-append "flattening") (make-td-x "lookup")))
  (destructuring-bind (name phase) case
    (let ((saved (symbol-function name)))
      (unwind-protect
           (progn
             (setf (symbol-function name)
                   (lambda (&rest args) (declare (ignore args)) (error "Injected ~A failure" phase)))
             (trt-check (minusp (first (trt-split-text "The cat chased a mouse." t))) (list :rejected phase))
             (trt-check (zerop (hash-table-count *tg-pending*)) (list :pending-released phase)))
        (setf (symbol-function name) saved))
      (trt-check (equal (trt-split-text "The cat chased a mouse." t) (trt-split-text "The cat chased a mouse." t))
                 (list :next phase))
      (trt-check (zerop (first (trt-split-text "The cat chased a mouse." t))) (list :next-split phase)))))
(trt-check (zerop (hash-table-count *tg-pending*)) "Nothing pending at the end")
(format t "Failures: the tokenizer's, the flattening's and the lookup's reject the sentence~%")
(format t "PASS token records: ~D checks~%" *trt-checks*)
