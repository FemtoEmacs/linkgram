;;;; L-1.6: exact expression-pruning comparisons against the retained C code.
;;;; sbcl --script tests/exprune-test.lisp [SENTENCES]
;;;; Optional SENTENCES is one sentence per line; default: 7,916 corpus cases.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %ep-prepare "lg_exprune_prepare" sb-alien:int (s :sap) (o :sap))
(defsap %ep-dump "lg_ep_dump" sb-sys:system-area-pointer (s :sap))
(defsap %ep-set-dir "lg_ep_set_dir" sb-alien:void (e :sap) (dir sb-alien:int))
(defsap %ep-match-oracle "lg_ep_match_oracle" sb-alien:int (a :sap) (b :sap))
(defc %test-split "sentence_split" sb-alien:int (s sb-sys:system-area-pointer) (o sb-sys:system-area-pointer))
(defsap %test-free "lg_tok_dump_free" sb-alien:void (s :sap))
(defsap %test-short "parse_options_set_short_length" sb-alien:void (o :sap) (n sb-alien:int))
(defsap %test-all-short "parse_options_set_all_short_connectors" sb-alien:void (o :sap) (b sb-alien:int))
(defvar *ep-test-failures* 0)
(defun ep-test-assert (ok message)
  (unless ok (incf *ep-test-failures*) (format t "FAIL ~A~%" message)))
(defun ep-test-dump (s)
  (let ((p (%ep-dump s))) (unwind-protect (c-string p) (%test-free p))))
(defun ep-test-select (lisp)
  (let ((*lisp-expression-prune* lisp)) (install-expression-prune)))
(defun ep-test-one (text lisp &optional fixture)
  (ep-test-select lisp)
  (let ((s (%sentence-create text *dictionary*)))
    (unwind-protect
         (progn
           (assert (zerop (%test-split s *options*)))
           (when fixture (funcall fixture s))
           (assert (= 1 (%ep-prepare s *options*)))
           (list (ep-test-dump s) (%ep-passes) (%ep-deleted)))
      (%sentence-delete s))))
(defun ep-test-compare (text &optional fixture)
  (let ((c (ep-test-one text nil fixture)) (lisp (ep-test-one text t fixture)))
    (unless (equal c lisp)
      (ep-test-assert nil (format nil "Pruned trees/bounds/pass counts differ: ~S" text))
      (when (< *ep-test-failures* 4)
        (let* ((a (first c)) (b (first lisp)) (at (or (mismatch a b) 0)))
          (format t "C counts ~S; Lisp counts ~S; first tree difference at ~D~%C: ~A~%Lisp: ~A~%"
                  (rest c) (rest lisp) at
                  (subseq a (max 0 (- at 60)) (min (length a) (+ at 100)))
                  (subseq b (max 0 (- at 60)) (min (length b) (+ at 100)))))))
    c))
(defun ep-test-empty (s) (%lx-new-exp s +and-type+ +null+))
(defun ep-test-fixture (s kind)
  "Synthetic trees test empty AND/OR, sibling rewrites and cost collapse.
The trees are C's: the sentence's expressions are copied to C first
(L-2.15d), and both prunings then read the C copies."
  (assert (= 1 (%se-x-views-now s)))
  (let* ((*sent* s) (n (%wg-length s)))
    (dotimes (w n)
      (let ((x (%lx-slot s w)))
        (assert (not (null-sap x)))
        (%lx-set-xnext x +null+)
        (%lx-set-xexp x (ep-test-empty s))))
    (flet ((connector (direction)
             (let ((e (%lx-zzz-connector s)))
               (%ep-set-dir e (char-code direction)) e)))
      (let* ((x (%lx-slot s 1))
             (e (case kind
                  (:empty-or (%lx-new-exp s +or-type+ +null+))
                  (:unary-cost
                   (let* ((child (ep-test-empty s)) (parent (%lx-new-exp s +and-type+ child)))
                     (%lx-cost child 0.75f0) (%lx-cost parent 1.25f0) parent))
                  (:and-fails (lx-join +and-type+ (ep-test-empty s) (connector #\-)))
                  (:or-keeps-empty (lx-join +or-type+ (connector #\-) (ep-test-empty s)))
                  (:siblings
                   (let* ((last (ep-test-empty s))
                          (middle (lx-join +or-type+ (connector #\-) (ep-test-empty s)))
                          (first (ep-test-empty s)))
                     (%lx-enext first middle) (%lx-enext middle last)
                     (%lx-new-exp s +and-type+ first)))
                  (:matching
                   (%lx-set-xexp (%lx-slot s 0) (connector #\+))
                   (connector #\-))
                  (:repeated
                   (%lx-set-xexp (%lx-slot s 0) (connector #\+))
                   (%lx-set-xexp (%lx-slot s 2) (connector #\-))
                   (connector #\+))
                  (:same-word (lx-join +or-type+ (connector #\+) (connector #\-)))
                  (:distance
                   (%lx-set-xexp (%lx-slot s 0) (connector #\+))
                   (%lx-set-xexp (%lx-slot s (1- n)) (connector #\-))
                   (ep-test-empty s))
                  (otherwise (ep-test-empty s)))))
        (%lx-set-xexp x e)))))

(open-dictionary)
(let* ((file (or (second sb-ext:*posix-argv*)
                 (namestring (merge-pathnames "tests/token-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for line = (read-line in nil nil) while line
                          unless (zerop (length line)) collect line)))
       (short (%ep-short *options*)) (all (%ep-all-short *options*))
       (start (get-internal-real-time)) (changed 0)
       (calls *expression-prunes*))
  (unwind-protect
       (progn
         (dolist (config '(:default :short))
           (%test-short *options* (if (eq config :short) 2 short))
           (%test-all-short *options* (if (eq config :short) 1 all))
           (dolist (text sentences)
             (let ((result (ep-test-compare text)))
               (when (plusp (third result)) (incf changed))))
           (format t "Expression pruning ~A: ~D sentence comparisons complete~%" config (length sentences))
           (finish-output)))
    (%test-short *options* short) (%test-all-short *options* all))
  (ep-test-assert (= (* 2 (length sentences)) (- *expression-prunes* calls))
                  "Every selected Lisp pruning call must run exactly once")
  (ep-test-assert (plusp changed) "The corpus must actually remove connectors")
  (format t "Pruning: ~D changed cases, ~,1F seconds~%" changed
          (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

(dolist (text '("don't" "The answer is \"don't\"."
                "John doesn't; Mary can't." "I saw (\"12ft\") and [2]."
                "Kelvin can't read BRCA1-positive."))
  (ep-test-compare text))
;; The public parser rejects empty/whitespace input before pruning.
(dolist (text '("" "   "))
  (let ((before *expression-prunes*))
    (dolist (lisp '(nil t))
      (ep-test-select lisp)
      (ep-test-assert (zerop (result-linkages (parse text))) "Empty input is rejected"))
    (ep-test-assert (= before *expression-prunes*) "Empty input must not enter pruning")))
(format t "Boundary sentences: empty input, alternative splits, quotes and UTF-8 agree~%")

(dolist (kind '(:empty-and :empty-or :unary-cost :and-fails :or-keeps-empty :siblings :matching :repeated :same-word :distance))
  (dolist (short '(0 1 2 20))
    (%test-short *options* short) (%test-all-short *options* 1)
    (ep-test-compare "The cat runs." (lambda (s) (ep-test-fixture s kind)))))
(format t "Synthetic trees: 10 cases x 4 distance limits agree with C~%")
(%test-short *options* 6) (%test-all-short *options* 0)

;; Independent checks of the encoded matcher against C on real descriptors.
(let* ((s (%sentence-create "The cats and dogs that we saw may have chased a symbol." *dictionary*))
       (descs nil))
  (labels ((collect-desc (e)
             (if (= (%exp-type e) +connector-type+)
                 (pushnew (%ep-desc e) descs :test (lambda (a b) (= (sb-sys:sap-int a) (sb-sys:sap-int b))))
                 (loop for c = (%exp-first e) then (%exp-next c) until (null-sap c) do (collect-desc c)))))
    (unwind-protect
         (progn
           (assert (zerop (%test-split s *options*)))
           (assert (= 1 (%se-x-views-now s))) ; L-2.15d: C copies to read
           (dotimes (w (%wg-length s))
             (loop for x = (%lx-slot s w) then (%lx-xnext x) until (null-sap x) do (collect-desc (%lx-xexp x))))
           (dolist (a descs) (dolist (b descs)
             (let ((da (cd-from-c a))
                   (db (cd-from-c b)))
               (ep-test-assert (eql (cd-match-p da db) (not (zerop (%ep-match-oracle a b)))) "Encoded connector match"))))
           ;; Mutation control: the dump must detect changed connector bounds.
           (ep-test-select t) (assert (= 1 (%ep-prepare s *options*)))
           (let ((e nil))
             (labels ((leaf (node)
                        (if (= (%exp-type node) +connector-type+) (setf e node)
                            (loop for c = (%exp-first node) then (%exp-next c) until (null-sap c)
                                  while (null e) do (leaf c)))))
               (dotimes (w (%wg-length s))
                 (loop for x = (%lx-slot s w) then (%lx-xnext x) until (null-sap x)
                       while (null e) do (leaf (%lx-xexp x)))))
             (assert e)
             (let ((before (ep-test-dump s)))
               (%ep-set-bound e (1+ (%ep-bound e)))
               (ep-test-assert (not (string= before (ep-test-dump s))) "Bound mutation must change the dump")))
           (format t "Matcher: ~D descriptor pairs agree; changed bound detected~%" (* (length descs) (length descs))))
      (%sentence-delete s))))

;; Compare actual complete-linkage counts, not only accepted/rejected verdicts.
(let ((file (merge-pathnames "tests/judge-sentences.txt" *root*)) (count 0))
  (with-open-file (in file :external-format :utf-8)
    (loop for text = (read-line in nil nil) while text do
      (let ((counts (loop for lisp in '(nil t) collect
                     (progn (ep-test-select lisp)
                       (let ((r (parse text)))
                         (ep-test-assert (not (result-timed-out r)) "Count comparison timed out")
                         (result-linkages r))))))
        (ep-test-assert (= (first counts) (second counts)) (format nil "Linkage counts: ~S ~S" counts text))
        (incf count))))
  (format t "Complete-linkage counts: ~D sentences compared~%" count))

;; A Lisp failure must stop sentence_parse; no C retry on a partly edited tree.
(let ((saved (symbol-function 'prune-expressions)) (errors *expression-prune-errors*)
      (s (%sentence-create "The cat runs." *dictionary*)))
  (unwind-protect
       (progn
         (ep-test-select t)
         (setf (symbol-function 'prune-expressions)
               (lambda (sent opts)
                 (declare (ignore opts))
                 (%lx-set-slot sent 1 +null+)
                 (error "expected pruning test failure")))
         (ep-test-assert (= -3 (%sentence-parse s *options*)) "Callback failure must reject the sentence")
         (ep-test-assert (> (length *expression-prune-errors*) (length errors)) "Callback failure recorded")
         (ep-test-assert (zerop (%ep-passes)) "C must not retry after a Lisp callback failure"))
    (setf (symbol-function 'prune-expressions) saved *expression-prune-errors* errors)
    (%sentence-delete s)))
(ep-test-assert (null *expression-prune-errors*) "Unexpected pruning callback errors")
(format t "Expression pruning: ~D failures~%" *ep-test-failures*)
(sb-ext:exit :code (if (zerop *ep-test-failures*) 0 1))
