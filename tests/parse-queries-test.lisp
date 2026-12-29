;;;; L-2.15h: what the parse asks C again and again is answered without a
;;;; call for each question (*lisp-parse-queries*): the count's resource
;;;; check (is_panic()), the extractor's failure, the linkages' places, a
;;;; linkage's fields, the sentence's and the options' fields, what the
;;;; linkages read of the sentence, and each linkage's post-processing
;;;; (called directly, not through C's wrappers).
;;;; sbcl --script tests/parse-queries-test.lisp [SENTENCES]
;;;; Compares, with the switch on and off: parse results (from the records
;;;; and through C's linkage API), the count's memo traces and exhaustion
;;;; under work limits (the counter's checks counted in Lisp as in C), the
;;;; post-processing's results while C verifies it, and failures.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %pqt-test-mode "lg_ct_test_mode" sb-alien:void (on sb-alien:int))
(defsap %pqt-work-limit "lg_ct_work_limit" sb-alien:void (n sb-alien:unsigned-int))
(defsap %pqt-test-exhausted "lg_ct_test_exhausted" sb-alien:int)
(defsap %pqt-trace-file "lg_ct_trace_file" sb-alien:int (name utf8))
(defsap %pqt-trace-ok "lg_ct_trace_ok" sb-alien:int)
(defsap %pqt-pp-verify "lg_pp_verify" sb-alien:void (on sb-alien:int))

(defvar *pqt-checks* 0)
(declaim (ftype (function (t t) (values)) pqt-check))
(defun pqt-check (ok message)
  (incf *pqt-checks*)
  (unless ok (error "Parse queries: ~S" message))
  (values))

(declaim (ftype (function (string) list) pqt-result))
(defun pqt-result (text)
  (let ((r (parse text :partial t :diagnostics t)))
    (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list) (coerce (result-spans r) 'list)
          (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
          (result-tree r) (result-diagnostics r) (result-timed-out r))))

(declaim (ftype (function (pathname) (vector (unsigned-byte 8))) pqt-bytes))
(defun pqt-bytes (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence v in) v)))

(declaim (ftype (function (string boolean fixnum) list) pqt-bounded))
(defun pqt-bounded (text queries limit)
  "Parse TEXT with the count's work limited to LIMIT checks: the parser's
code, whether the count was exhausted, and the count's memo trace (with
its work counter)."
  (let ((*lisp-parse-queries* queries)
        (path (merge-pathnames (format nil "build/linkgram-pqt-~D-~D.txt" (if queries 1 0) (random 1000000000)) *root*))
        (s (%sentence-create text *dictionary*)))
    (%pqt-work-limit limit) (%pqt-test-mode 1)
    (unwind-protect
         (progn
           (pqt-check (plusp (%pqt-trace-file (namestring path))) "Open the memo trace")
           (let ((code (%sentence-parse s *options*)))
             (pqt-check (plusp (%pqt-trace-ok)) "Write the memo trace")
             (list code (%pqt-test-exhausted) (pqt-bytes path))))
      (%sentence-delete s) (%pqt-test-mode 0) (%pqt-work-limit 0)
      (when (probe-file path) (delete-file path)))))

(open-dictionary)
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (corpus (with-open-file (in file :external-format :utf-8)
                 (loop for line = (read-line in nil nil) for i from 0 while (and line (< i 800))
                       unless (zerop (length line)) collect line)))
       (special '("The man who came and the woman who left saw the cats and dogs." "These tools helps me write."
                  "John didn't see (a mouse)." "Kelvin can't read BRCA1-positive." "Glorp sings."
                  "\"T\" this is a flattening test"))
       (texts (append special corpus)))
  ;; 1. parse results
  (let ((time-on 0) (time-off 0))
    (dolist (text texts)
      (let* ((start (get-internal-real-time))
             (on (pqt-result text))
             (middle (get-internal-real-time))
             (off (let ((*lisp-parse-queries* nil)) (pqt-result text))))
        (incf time-on (- middle start)) (incf time-off (- (get-internal-real-time) middle))
        (pqt-check (equal on off) (list :result text))
        (pqt-check (equal on (let ((*lisp-result* nil)) (pqt-result text))) (list :c-api text))))
    (format t "~D results the same with the questions answered in Lisp and asked of C; ~,2F s against ~,2F s~%"
            (length texts) (/ time-on internal-time-units-per-second) (/ time-off internal-time-units-per-second)))
  (finish-output)
  ;; 2. the count under work limits: the same memo, exhaustion and work
  (let ((exhausted 0) (cases 0)
        (long (remove-if (lambda (x) (< (length x) 60)) texts)))
    (dolist (limit '(50 500 5000 50000))
      (dolist (text (subseq long 0 (min 25 (length long))))
        (let ((on (pqt-bounded text t limit)) (off (pqt-bounded text nil limit)))
          (pqt-check (equalp on off) (list :bounded limit text (subseq on 0 2) (subseq off 0 2)))
          (incf cases)
          (when (plusp (second on)) (incf exhausted)))))
    (pqt-check (plusp exhausted) "Some counts were exhausted")
    (format t "Bounded counts: ~D cases (~D exhausted), the same memo, exhaustion and work~%" cases exhausted))
  (finish-output)
  ;; 3. C verifying the post-processing: the C wrappers are used, results the same
  (%pqt-pp-verify 1)
  (unwind-protect
       (dolist (text (subseq texts 0 (min 60 (length texts))))
         (pqt-check (equal (pqt-result text) (let ((*lisp-parse-queries* nil)) (pqt-result text))) (list :verified text)))
    (%pqt-pp-verify 0))
  (format t "Post-processing verified by C: the same results~%"))
(finish-output)

;;; 4. failures in the post-processing called directly fail the sentence
(dolist (name '(post-process-domain score-post-linkage))
  (let ((saved (symbol-function name)) (errors (length *post-process-errors*)))
    (unwind-protect
         (progn
           (setf (symbol-function name) (lambda (&rest args) (declare (ignore args)) (error "Injected ~(~A~) failure" name)))
           (pqt-check (zerop (first (pqt-result "The cat chased a mouse."))) (list :rejected name))
           (pqt-check (> (length *post-process-errors*) errors) (list :recorded name)))
      (setf (symbol-function name) saved))
    (pqt-check (plusp (first (pqt-result "The cat chased a mouse."))) (list :next name))))
(format t "Failures: a failed domain or score rejects the sentence; the next parses~%")
(format t "PASS parse queries: ~D checks~%" *pqt-checks*)
