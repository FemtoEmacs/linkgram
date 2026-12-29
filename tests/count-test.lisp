;;;; L-2.9: every memoized linkage count against the retained C algorithm.
;;;; sbcl --script tests/count-test.lisp [one-sentence-per-line corpus]
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %ct-test-mode "lg_ct_test_mode" sb-alien:void (on sb-alien:int))
(defsap %ct-free "lg_tok_dump_free" sb-alien:void (p :sap))
(defsap %ct-calls "lg_ct_calls" sb-alien:unsigned-int (lisp sb-alien:int))
(defsap %ct-reset-calls "lg_ct_reset_calls" sb-alien:void)
(defsap %ct-trace-file "lg_ct_trace_file" sb-alien:int (name utf8))
(defsap %ct-trace-ok "lg_ct_trace_ok" sb-alien:int)
(defparameter *ct-files*
  (loop for mode in '("c" "lisp") collect
    (namestring (merge-pathnames
      (format nil "linkgram-count-~D-~D-~A.txt" (get-universal-time) (random 1000000000) mode)
      (merge-pathnames "build/" *root*)))))
(defsap %ct-work-limit "lg_ct_work_limit" sb-alien:void (n sb-alien:unsigned-int))
(defsap %ct-test-exhausted "lg_ct_test_exhausted" sb-alien:int)
(defvar *ct-bounded* 0)
;; Compare a deterministic prefix for unusually expensive sentences. Unlike
;; a wall-clock timeout, the same bound stops C and Lisp at the same work.
;; Set LINKGRAM_COUNT_WORK_LIMIT=0 to request unrestricted counting.
(%ct-work-limit (parse-integer (or (sb-ext:posix-getenv "LINKGRAM_COUNT_WORK_LIMIT") "50000")))
(defvar *ct-checks* 0)
(defun ct-check (ok message)
  (incf *ct-checks*) (unless ok (error "Counting test: ~A" message)))
(defun ct-select (lisp)
  (let ((*lisp-count* lisp)) (install-count)))
(defun ct-snapshot (text lisp)
  (ct-select lisp) (%ct-test-mode 1)
  (let ((path (nth (if lisp 1 0) *ct-files*)) (s (%sentence-create text *dictionary*)))
    (unwind-protect
        (progn
          (ct-check (plusp (%ct-trace-file path)) "Open memo trace file")
          (let ((code (%sentence-parse s *options*)))
            (ct-check (plusp (%ct-trace-ok)) "Write complete memo trace")
            (when (and lisp (plusp (%ct-test-exhausted))) (incf *ct-bounded*))
            (list code path)))
      (%sentence-delete s) (%ct-test-mode 0))))
(defun ct-same-files (a b)
  ;; Long sentences can produce millions of memo entries. Compare every
  ;; byte using fixed-size blocks instead of keeping both dumps in memory.
  (with-open-file (x a :element-type '(unsigned-byte 8))
    (with-open-file (y b :element-type '(unsigned-byte 8))
      (let ((bx (make-array 65536 :element-type '(unsigned-byte 8)))
            (by (make-array 65536 :element-type '(unsigned-byte 8))) (offset 0))
        (loop for nx = (read-sequence bx x) for ny = (read-sequence by y) do
          (let ((at (mismatch bx by :end1 nx :end2 ny)))
            (when at (return (values nil (+ offset at)))))
          (when (zerop nx) (return (values t offset)))
          (incf offset nx))))))
(defun ct-equal (a b)
  (and (= (first a) (first b)) (ct-same-files (second a) (second b))))
(defun ct-compare (text)
  (let ((a (ct-snapshot text nil)) (b (ct-snapshot text t)))
    (unless (ct-equal a b)
      (multiple-value-bind (same offset) (ct-same-files (second a) (second b))
        (declare (ignore same))
        (format t "C/Lisp codes ~D/~D, first table difference ~D~%Files: ~A~%       ~A~%"
                (first a) (first b) offset (second a) (second b))))
    (ct-check (ct-equal a b) (format nil "Memoized counts differ: ~S" text))
    (ct-check (or (>= (first b) 0) (and (zerop (length text)) (= (first b) -1))) "No unexpected parser error")))
;; Compare arithmetic and every cache-status boundary directly with C.
(defsap %ct-clamp-oracle "lg_ct_clamp_oracle" sb-alien:int (n sb-alien:long-long))
(defsap %ct-side-oracle "lg_ct_side_oracle" sb-alien:long-long
  (a sb-alien:int) (b sb-alien:int) (c sb-alien:int) (d sb-alien:int) (lm sb-alien:int) (rm sb-alien:int))
(defsap %ct-test-entry "lg_ct_test_entry" sb-sys:system-area-pointer (status sb-alien:int) (old sb-alien:int))
(defsap %ct-cache-oracle "lg_ct_cache_oracle" sb-alien:int (status sb-alien:int) (old sb-alien:int) (nc sb-alien:unsigned-int))
(dolist (n (list 0 1 (1- +count-limit+) +count-limit+ (1+ +count-limit+)
                (* 4 +count-limit+) (+ +count-limit+ (* +count-limit+ +count-limit+))))
  (ct-check (= (count-clamp n) (%ct-clamp-oracle n)) "Overflow clamp"))
(dotimes (lm 2) (dotimes (rm 2)
  (let* ((le (sb-sys:int-sap 1)) (re (sb-sys:int-sap 2))
         (*count-connectors* (make-hash-table :test 'eql)))
    (setf (gethash 1 *count-connectors*) (make-ct-connector :multi (plusp lm) :next +null+)
          (gethash 2 *count-connectors*) (make-ct-connector :multi (plusp rm) :next +null+))
    (dolist (counts (list #(1 2 3 4) (make-array 4 :initial-element +count-limit+)))
      (ct-check (= (count-side +null+ counts 0 1 le re 0)
                   (%ct-side-oracle (aref counts 0) (aref counts 1) (aref counts 2) (aref counts 3) lm rm))
                "All multi-connector reuse combinations")))))
(dolist (status '(-1 0 1))
  (dolist (old '(0 1 2 253 254 255))
    (dolist (nc '(0 1 2 3 253 254 255))
      (let ((v (%ct-test-entry status old)))
        (unwind-protect
            (multiple-value-bind (checked first) (count-cache-check v nc)
              (let ((kind (cond ((eq checked :zero) 2) ((null-sap checked) 1) (t 0))))
                (ct-check (= (+ (* kind 512) first) (%ct-cache-oracle status old nc))
                          (list :cache-boundary status old nc))))
          (%ct-free v))))))
(format t "Overflow, multi reuse and cache boundaries agree with C~%")
(open-dictionary)
(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for text = (read-line in nil nil) while text
                          unless (zerop (length text)) collect text)))
       (start (get-internal-real-time)))
  (%ct-reset-calls)
  (dolist (config '(:complete :nulls :islands))
    (%set-min-null *options* (if (eq config :complete) 0 1))
    (%set-max-null *options* (if (eq config :complete) 0 2))
    (%set-islands *options* (if (eq config :islands) 1 0))
    (loop for text in sentences for i from 1 do
      (ct-compare text)
      (when (zerop (mod i 1000))
        (format t "Counting ~A: ~D/~D~%" config i (length sentences)) (finish-output)))
    (format t "Counting ~A: ~D exact memo-table comparisons~%" config (length sentences)) (finish-output))
  (ct-check (plusp (%ct-calls 0)) "C counter ran")
  (ct-check (plusp (%ct-calls 1)) "Lisp counter ran")
  ;; since L-2.14s the Lisp side counts on the native records
  (ct-check (eq (plusp *np-counts*) *lisp-native-parse*) "The native counter ran")
  (ct-check (= (%ct-calls 0) (%ct-calls 1)) "Same number of counting attempts")
  (format t "Counting: ~D comparisons (~D bounded), C/Lisp calls ~D/~D, ~,1F seconds~%"
          (* 3 (length sentences)) *ct-bounded* (%ct-calls 0) (%ct-calls 1)
          (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
(%set-min-null *options* 0) (%set-max-null *options* 0) (%set-islands *options* 0)
;; Force the exhaustion path at the first recursive call in both counters.
(let ((before *ct-bounded*))
  (unwind-protect
      (progn (%ct-work-limit 1) (ct-compare "The cats ran.")
             (ct-check (= *ct-bounded* (1+ before)) "Identical deterministic exhaustion"))
    (%ct-work-limit (parse-integer (or (sb-ext:posix-getenv "LINKGRAM_COUNT_WORK_LIMIT") "50000")))))
(dolist (text '("" "." "don't" "John didn't see (a mouse)." "I saw [two] cats."
                "Kelvin can't read BRCA1-positive."))
  (ct-compare text))
;; Change a real native memo value after counting. The returned total stays
;; unchanged, so only a test inspecting intermediate state can catch it.
(defsap %ct-test-mutate "lg_ct_test_mutate" sb-alien:int (c :sap))
;; Both Lisp counters: on C's copies (count-linkages) and, since L-2.14s,
;; on the native records (np-count-linkages); AFTER runs after either.
(defun ct-call-wrapped (after thunk)
  (let ((saved (list (symbol-function 'count-linkages) (symbol-function 'np-count-linkages))))
    (unwind-protect
        (progn
          (setf (symbol-function 'count-linkages)
                (let ((f (first saved))) (lambda (c &rest more) (funcall after c (apply f c more))))
                (symbol-function 'np-count-linkages)
                (let ((f (second saved))) (lambda (c &rest more) (funcall after c (apply f c more)))))
          (funcall thunk))
      (setf (symbol-function 'count-linkages) (first saved)
            (symbol-function 'np-count-linkages) (second saved)))))
(let ((changed nil))
  (ct-call-wrapped (lambda (c result) (setf changed (plusp (%ct-test-mutate c))) result)
    (lambda ()
      (ct-check (not (ct-equal (ct-snapshot "The cats ran." nil)
                           (ct-snapshot "The cats ran." t))) "Changed memo value detected")
      (ct-check changed "Mutation actually ran"))))
(format t "Native memo mutation is detected~%")
;; Compare the full result after C extraction and post-processing use the
;; counts supplied by each implementation.
(defun ct-result-signature (r)
  (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list)
        (result-tree r)
        (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r))
        (result-diagnostics r)))
(let ((count 0))
  (with-open-file (in (merge-pathnames "tests/judge-sentences.txt" *root*) :external-format :utf-8)
    (loop for text = (read-line in nil nil) while text do
      (let ((a (progn (ct-select nil) (parse text))) (b (progn (ct-select t) (parse text))))
        (ct-check (= (result-linkages a) (result-linkages b)) (format nil "Final count: ~S" text))
        (ct-check (not (or (result-timed-out a) (result-timed-out b))) "No timeout"))
      (incf count)))
  (format t "Complete linkage counts agree on ~D regression sentences~%" count))
(dolist (text '("The cats ran." "These tools helps me write." "John didn't see (a mouse)."
                "The qzxyzzles run." "The man who came and the woman who left saw the cats and dogs."
                "Kelvin can't read BRCA1-positive."))
  (let ((a (progn (ct-select nil) (parse text :partial t :diagnostics t)))
        (b (progn (ct-select t) (parse text :partial t :diagnostics t))))
    (ct-check (equal (ct-result-signature a) (ct-result-signature b))
              (format nil "Tree, relations and diagnostics: ~S" text))))
(format t "Complete/partial trees, relations and diagnostics agree~%")
;; An error after real native writes must stop before extraction and must
;; not retry C or a partial parse with the partly filled table.
(let ((errors *count-errors*))
  (unwind-protect
      (ct-call-wrapped (lambda (c result) (declare (ignore c result)) (error "expected counting test failure"))
        (lambda ()
          (ct-select t) (%ct-reset-calls)
          (let* ((r (parse "The cats ran." :partial t :diagnostics t))
                 (code (second (assoc "parser-code" (result-diagnostics r) :test #'string=))))
            (ct-check (string= code "-3") "Failed callback returns -3")
            (ct-check (and (= (%ct-calls 1) 1) (zerop (%ct-calls 0))) "No C or partial retry")
            (ct-check (= (length *count-errors*) (1+ (length errors))) "Callback error recorded"))))
    (setf *count-errors* errors)))
(ct-check (null *count-errors*) "No unexpected counting errors")
(ct-select t)
(format t "Counting tests: ~D checks passed~%" *ct-checks*)

(dolist (path *ct-files*) (when (probe-file path) (delete-file path)))
