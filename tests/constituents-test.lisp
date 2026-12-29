;;;; L-2.13: ordered phrase checkpoints, all printed modes and node spans.
;;;; sbcl --script tests/constituents-test.lisp [one-sentence-per-line corpus]
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(defsap %ct-verify "lg_ct_verify" sb-alien:void (on sb-alien:int))
(defsap %ct-reset-stats "lg_ct_reset_stats" sb-alien:void)
(defsap %ct-stat "lg_ct_stat" sb-alien:unsigned-long-long (i sb-alien:int))
(defsap %ct-seed "lg_ex_test_seed" sb-alien:void (s :sap) (n sb-alien:unsigned-int))
(defsap %ct-test-spans "lg_ct_test_spans" sb-sys:system-area-pointer (flat :sap))
(defvar *ct-checks* 0)
(defvar *ct-trees* 0)
(defun ct-check (ok message) (incf *ct-checks*) (unless ok (error "Constituent test: ~A" message)))
(defun ct-select (on &optional (verify on))
  (let ((*lisp-constituents* on)) (install-constituents)) (%ct-verify (if verify 1 0)))
(defun ct-output (l mode)
  (let ((p (%tree l mode)))
    (unwind-protect (progn (ct-check (not (null-sap p)) (list :tree-failed mode)) (ct-bytes p)) (%free-tree p))))
(defun ct-compare-sentence (text &optional (seed 0))
  (let ((s (%sentence-create text *dictionary*)))
    (unwind-protect
        (progn
          (%ct-seed s seed)
          (let ((code (%sentence-parse s *options*)))
            (ct-check (>= code 0) (list :parser-error text))
            (ct-check (zerop (%timer-expired *options*)) (list :timeout text))
            (dotimes (i (min 3 code))
              (let ((l (%linkage-create i s *options*)))
                (unwind-protect
                    (progn
                      (loop for mode from 1 to 3 do
                        (let ((a (progn (ct-select nil) (ct-output l mode)))
                              (b (progn (ct-select t) (ct-output l mode))))
                          (ct-check (string= a b) (list :output mode text a b)) (incf *ct-trees*)))
                      (let* ((flat (%tree l 2)) (native (%ct-test-spans flat)))
                        (unwind-protect
                            (let ((root (ct-parse-flat (ct-bytes flat))))
                              (ct-assign-spans root 0)
                              (ct-check (string= (ct-span-string root) (ct-bytes native)) (list :node-spans text)))
                          (%free-tree native) (%free-tree flat))))
                  (%linkage-delete l))))))
      (%sentence-delete s)
      (ct-check (zerop (hash-table-count *post-process-states*)) "No retained postprocessor state"))))
(open-dictionary)
(%ct-reset-stats)
(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/judge-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for text = (read-line in nil nil) while text unless (zerop (length text)) collect text)))
       (start (get-internal-real-time)))
  (dolist (config '(:complete :nulls :islands))
    (%set-min-null *options* (if (eq config :complete) 0 1))
    (%set-max-null *options* (if (eq config :complete) 0 2))
    (%set-islands *options* (if (eq config :islands) 1 0))
    (loop for text in sentences for i from 1 do
      (ct-compare-sentence text)
      (when (zerop (mod i 250))
        (format t "Constituents ~A: ~D/~D~%" config i (length sentences)) (finish-output)))
    (format t "Constituents ~A: ~D sentences, three formats and node spans~%" config (length sentences)) (finish-output))
  (ct-check (zerop (%ct-stat 3)) "No output differences")
  (ct-check (zerop (%ct-stat 4)) "No callback failures")
  (dolist (i '(2 5 6 7)) (ct-check (plusp (%ct-stat i)) (list :mode-coverage i)))
  (format t "Constituents: ~D paired trees, ~D oracle comparisons, ~,1F seconds~%" *ct-trees* (%ct-stat 2)
          (/ (- (get-internal-real-time) start) internal-time-units-per-second)))
(%set-min-null *options* 0) (%set-max-null *options* 0) (%set-islands *options* 0)
(ct-check (null *constituent-errors*) "No Lisp tree errors")
(ct-select t nil)
(format t "PASS constituents: ~D checks~%" *ct-checks*)

;; Boundary examples include indirect questions, relative clauses,
;; possessives, openers, amounts, punctuation, conjunction and UTF-8.
(dolist (text '("I wonder which book she read." "When he arrived, she left."
                "The man, who came yesterday, left." "John's dog ran."
                "John ran, he said." "How much is five dollars?"
                "Kicking dogs is fun." "The cat and the dog sleep."
                "John didn't see (a mouse)." "I saw [two] cats."
                "The café serves crème brûlée." "The λ猫😀 runs."
                "The cat sleeps."))
  (ct-compare-sentence text))
;; A word longer than MAX_WORD is truncated in bytes just as in C. Use
;; direct byte outputs so a split UTF-8 character can also be compared.
(ct-compare-sentence (concatenate 'string "The " (make-string 1500 :initial-element #\a) " runs."))
(ct-compare-sentence (concatenate 'string "The " (make-string 600 :initial-element #\猫) " runs."))
;; Sampled analyses at a nonzero seed must keep the same phrase ordering.
(%set-linkage-limit *options* 3)
(ct-compare-sentence "The man who came and the woman who left saw the cats and dogs." 42)
(%set-linkage-limit *options* 100)
;; Use original C post-processing beneath the new Lisp tree builder too.
(let ((*lisp-post-process* nil))
  (install-post-process)
  (unwind-protect (ct-compare-sentence "The man who came left.")
    (let ((*lisp-post-process* t)) (install-post-process))))
(format t "Boundary, UTF-8, long-word, sampled and mixed-backend trees match C~%")
;; Unit checks for empty phrases, nesting, escaping and ordered spans.
(let* ((flat (format nil "[S [NP cat NP] [VP ran VP] . S] ~%")) (root (ct-parse-flat flat)))
  (ct-check (= 3 (ct-assign-spans root 0)) "Tree has three word leaves")
  (ct-check (string= (ct-span-string root) "0,2,3;0,0,1;0,0,0;1,1,1;1,1,0;2,2,0;") "Known node spans")
  (ct-check (string= (ct-print-tree root nil) (format nil "(S (NP cat) (VP ran) .)~%")) "Known single-line tree")
  (ct-check (handler-case (progn (ct-parse-flat "[S cat NP]") nil) (error () t)) "Mismatched brackets rejected")
  (ct-check (handler-case (progn (ct-parse-flat "[S cat") nil) (error () t)) "Unclosed phrase rejected"))
(let ((root (ct-parse-flat "[S [NP NP] . S] ")))
  (ct-check (= 2 (ct-assign-spans root 0)) "C counts an empty phrase as a leaf")
  (ct-check (string= (ct-print-tree root nil) (format nil "(S NP .)~%")) "Empty phrase printing"))
(let* ((ctx (make-ct-context :words #("LEFT-WALL" "(a)[b]" "RIGHT-WALL")
              :phrases (vector (make-ct-phrase :type "S" :left 1 :right 2 :valid t))))
       (flat (ct-flat-output ctx)))
  (ct-check (string= flat (format nil "[S (a){b} S] ~%")) "Bracket escaping in flat output")
  (ct-check (string= (ct-print-tree (ct-parse-flat flat) nil) (format nil "(S {a}{b})~%")) "Parenthesis escaping in tree output"))
;; Inject errors after each stage, including after native output allocation.
(dolist (name '(make-constituent-context ct-word-types ct-read-domains ct-complements ct-subordinates
                ct-repair-nesting ct-merge ct-final-fixes ct-flat-output ct-parse-flat ct-assign-spans
                ct-print-tree build-constituent-output))
  (let ((saved (symbol-function name)) (errors *constituent-errors*) (calls 0)
        (s (%sentence-create "The cat sleeps." *dictionary*)))
    (unwind-protect
        (progn
          (ct-select t) (%ct-reset-stats)
          (ct-check (plusp (%sentence-parse s *options*)) "Parse before tree failure")
          (setf (symbol-function name) (lambda (&rest args) (prog1 (apply saved args) (incf calls) (error "expected constituent failure"))))
          (let* ((l (%linkage-create 0 s *options*)) (out (%tree l 1)))
            (unwind-protect
                (progn
                  (ct-check (null-sap out) (list :no-failed-tree name))
                  (ct-check (= 1 (%pd-failed s)) (list :failure-flag name))
                  (ct-check (= 1 calls) (list :failure-once name))
                  (ct-check (= 1 (%ct-stat 4)) (list :error-recorded name))
                  (ct-check (zerop (%ct-stat 0)) (list :no-c-fallback name))
                  (ct-check (= (%ct-stat 10) (%ct-stat 11)) (list :checkpoint-cleanup name))
                  (when (eq name 'build-constituent-output)
                    (ct-check (and (= 1 (%ct-stat 8)) (= 1 (%ct-stat 9))) "Allocated failed output freed")))
              (%free-tree out) (%linkage-delete l))))
      (setf (symbol-function name) saved *constituent-errors* errors)
      (%sentence-delete s)
      (ct-check (zerop (hash-table-count *post-process-states*)) (list :error-cleanup name)))))
;; Deliberately change hidden phrase metadata, node spans and printed bytes.
;; Each verifier must detect its own mutation before exposing a tree.
(dolist (name '(ct-final-fixes ct-assign-spans ct-print-tree))
  (let ((saved (symbol-function name)) (errors *constituent-errors*) (changed nil)
        (s (%sentence-create "The cat sleeps." *dictionary*)))
    (unwind-protect
        (progn
          (ct-select t) (%ct-reset-stats) (%sentence-parse s *options*)
          (setf (symbol-function name)
                (lambda (&rest args)
                  (let ((value (apply saved args)))
                    (case name
                      (ct-final-fixes (incf (ct-phrase-canon (aref (ct-context-phrases (first args)) 0))) (setf changed t))
                      (ct-assign-spans (unless changed (incf (ct-node-end (first args))) (setf changed t)))
                      (ct-print-tree (setf value (concatenate 'string value "x") changed t))) value)))
          (let* ((l (%linkage-create 0 s *options*)) (out (%tree l 1)))
            (unwind-protect
                (progn (ct-check changed (list :mutation-ran name))
                       (ct-check (null-sap out) (list :mutation-detected name))
                       (ct-check (plusp (%pd-failed s)) (list :mutation-error-flag name))
                       (ct-check (if (eq name 'ct-print-tree) (= 1 (%ct-stat 3)) (= 1 (%ct-stat 4))) (list :mutation-control name)))
              (%free-tree out) (%linkage-delete l))))
      (setf (symbol-function name) saved *constituent-errors* errors)
      (%sentence-delete s))))
(ct-check (zerop (hash-table-count *post-process-states*)) "All tree postprocessors released")
(ct-check (null *constituent-errors*) "No unexpected tree errors")
(ct-select t nil)
(format t "PASS constituent boundaries, mutations and error cleanup: ~D checks~%" *ct-checks*)
