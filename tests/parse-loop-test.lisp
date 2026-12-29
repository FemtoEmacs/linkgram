;;;; L-2.14w, L-2.14z: the parse loop and its linkage loop in Lisp
;;;; (src/parse-loop.lisp) against C's
;;;; classic_parse() (parse/parse.c): the parser's code, counts, null count
;;;; and the first 25 linkages of every sentence, in settings that take each
;;;; of the loop's branches; then ownership and failures.
;;;; sbcl --script tests/parse-loop-test.lisp [one-sentence-per-line corpus]
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %plt-post-processed "sentence_num_linkages_post_processed" sb-alien:int (s :sap))
(defsap %plt-found "sentence_num_linkages_found" sb-alien:int (s :sap))
(defsap %plt-valid "sentence_num_valid_linkages" sb-alien:int (s :sap))
(defsap %plt-null-count "sentence_null_count" sb-alien:int (s :sap))
(defsap %plt-disjunct-cost "linkage_disjunct_cost" sb-alien:single-float (l :sap))
(defvar *plt-checks* 0)
(defun plt-check (ok message)
  (incf *plt-checks*) (unless ok (error "Parse loop test: ~S" message)))
(defun plt-signature (text &optional (limit 25))
  (let ((s (%sentence-create text *dictionary*)))
    (unwind-protect
        (let* ((code (%sentence-parse s *options*))
               (n (if (plusp code) (min limit (%plt-post-processed s)) 0)))
          (list code (%plt-found s) (%plt-valid s) (%plt-post-processed s) (%plt-null-count s)
                (zerop (%timer-expired *options*))
                (loop for k below n
                      collect (let ((l (%linkage-create k s *options*)))
                                (unwind-protect
                                    (list (loop for i below (%num-words l) collect (%word l i))
                                          (loop for i below (%num-links l)
                                                collect (list (%link-label l i) (%link-lword l i) (%link-rword l i)))
                                          (%plt-disjunct-cost l))
                                  (%linkage-delete l))))))
      (%sentence-delete s))))
(defparameter *plt-configs*
  ;; (name min-null max-null islands)
  '((:complete 0 0 0) (:nulls 1 2 0) (:islands 1 2 1) (:zero-to-three 0 3 0)))
(defun plt-configure (config)
  (destructuring-bind (name min max islands) config
    (declare (ignore name))
    (%set-min-null *options* min) (%set-max-null *options* max) (%set-islands *options* islands)))
(defun plt-compare (text)
  (let* ((c (let ((*lisp-parse-loop* nil)) (plt-signature text)))
         (loops *parse-loops*)
         (lisp (plt-signature text)))
    (plt-check (equal c lisp) (list :differs text c lisp))
    (plt-check (or (minusp (first lisp)) (> *parse-loops* loops)) (list :lisp-loop-unused text))))

(open-dictionary)

;;; 1. The same results as C's loop.
(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/judge-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for text = (read-line in nil nil) while text
                          unless (zerop (length text)) collect text)))
       (start (get-internal-real-time)))
  (dolist (config *plt-configs*)
    (plt-configure config)
    (dolist (text sentences) (plt-compare text))
    (format t "Parse loop ~A: ~D sentences the same as C's~%" (first config) (length sentences))
    (finish-output))
  (plt-configure (first *plt-configs*))
  (format t "Parse loop: ~D sentences parsed in Lisp, ~,1F s~%" *parse-loops*
          (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

;;; 2. Long sentences (pruning again for each null count, the disjuncts
;;; saved and restored), and what the Lisp API asks.
(dolist (config *plt-configs*)
  (plt-configure config)
  (dolist (text '("The man who came and the woman who left saw the cats and dogs that ran in the park yesterday evening."
                  "These tools helps me write the papers that the students who came yesterday will read tomorrow morning."
                  "John didn't see (a mouse) because the cat that we saw was hiding it under the table near the door."
                  "Kelvin can't read BRCA1-positive results that the lab sent him last week."))
    (plt-compare text)))
(plt-configure (first *plt-configs*))
(dolist (text '("The cats ran." "These tools helps me write." "The qzxyzzles run."))
  (flet ((sig (r) (list (result-linkages r) (result-null-count r) (coerce (result-words r) 'list) (result-tree r)
                        (mapcar (lambda (l) (list (link-label l) (link-left l) (link-right l))) (result-links r)))))
    (plt-check (equal (let ((*lisp-parse-loop* nil)) (sig (parse text :partial t))) (sig (parse text :partial t)))
               (list :partial text))))
(format t "Long sentences and partial parses: the same~%")

;;; 3. An error in a step (a Lisp callback inside it) or in the loop itself
;;; rejects the parse and frees everything; the next parse is right.
(let ((reference (plt-signature "The man who came left.")))
  (dolist (name '(power-prune np-count-linkages nl-process %cp-print-time))
    (let ((saved (fdefinition name)) (raised 0)
          (errors (list *parse-loop-errors* *power-prune-errors* *count-errors* *nl-errors*)))
      (unwind-protect
          (progn
            (setf (fdefinition name)
                  (lambda (&rest args) (prog1 (apply saved args) (incf raised) (error "expected parse loop failure"))))
            (let ((code (first (plt-signature "The man who came and the woman who left saw the cats and dogs."))))
              (plt-check (plusp raised) (list :error-raised name))
              (plt-check (minusp code) (list :rejected name code))))
        (setf (fdefinition name) saved *parse-loop-errors* (first errors) *power-prune-errors* (second errors)
              *count-errors* (third errors) *nl-errors* (fourth errors)))
      (plt-check (and (zerop (hash-table-count *kd-blocks*)) (zerop (hash-table-count *count-storage*))
                      (zerop (hash-table-count *extraction-states*)) (zerop (hash-table-count *np-matchers*))
                      (zerop (hash-table-count *linkage-records*)))
                 (list :released name))
      (plt-check (equal reference (plt-signature "The man who came left.")) (list :recovers name)))))
(format t "Errors reject the parse and free its workspaces~%")

;;; 4. L-2.14z: the linkage loop (setup_linkages(), process_linkages()) in
;;; Lisp: with few linkages allowed (random picks, rejected morphology),
;;; with the linkages made by C from its copies, and against C's loop.
(let ((sentences (append (with-open-file (in (merge-pathnames "tests/judge-sentences.txt" *root*) :external-format :utf-8)
                           (loop for text = (read-line in nil nil) for i from 0 while (and text (< i 400))
                                 unless (zerop (length text)) collect text))
                         '("The man who came and the woman who left saw the cats and dogs that ran in the park yesterday evening."
                           "I saw the man with the telescope in the park with the dog."
                           "Kelvin can't read BRCA1-positive results that the lab sent him last week.")))
      (loops *linkage-loops*))
  (unwind-protect
       (dolist (limit '(3 1 100))
         (%set-linkage-limit *options* limit)
         (dolist (config (list (first *plt-configs*) (second *plt-configs*)))
           (plt-configure config)
           (dolist (text sentences)
             (let ((c (let ((*lisp-parse-loop* nil)) (plt-signature text)))
                   (c-loop (let ((*lisp-linkage-loop* nil)) (plt-signature text)))
                   (c-made (let ((*lisp-native-linkages* nil)) (plt-signature text))))
               (plt-check (equal c (plt-signature text)) (list :linkage-loop limit text))
               (plt-check (equal c c-loop) (list :c-linkage-loop limit text))
               (plt-check (equal c c-made) (list :c-made-linkages limit text))))))
    (%set-linkage-limit *options* *linkage-limit*)
    (plt-configure (first *plt-configs*)))
  (plt-check (> *linkage-loops* loops) "The Lisp linkage loop ran")
  (format t "Linkage loop: ~D sentences with limits 3, 1 and 100, complete and with nulls, the same as C's~%"
          (length sentences)))
(plt-check (null *parse-loop-errors*) "No unexpected parse loop errors")
(format t "PASS parse loop: ~D checks~%" *plt-checks*)
