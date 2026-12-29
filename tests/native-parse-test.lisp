;;;; L-2.14s: matching, counting and the parse forest on the native records
;;;; (src/native-parse.lisp) against the same algorithms on C's copies
;;;; (src/fast-match.lisp, count.lisp, extract-links.lisp), which
;;;; tests/fast-match-test.lisp, count-test.lisp and extract-links-test.lisp
;;;; compare with C.  tests/count-test.lisp also compares the native memo
;;;; with C's, and tests/oracle-test.lisp whole parses with C alone.
;;;; sbcl --script tests/native-parse-test.lisp [one-sentence-per-line corpus]
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(defsap %np-fm-verify "lg_fm_verify" sb-alien:void (on sb-alien:int))
(defsap %np-ex-verify "lg_ex_verify" sb-alien:void (on sb-alien:int))
(defsap %np-post-processed "sentence_num_linkages_post_processed" sb-alien:int (s :sap))
(defsap %np-found "sentence_num_linkages_found" sb-alien:int (s :sap))
(defsap %np-null-count "sentence_null_count" sb-alien:int (s :sap))
(defvar *np-checks* 0)
(defun np-check (ok message)
  (incf *np-checks*) (unless ok (error "Native parse test: ~S" message)))
(defun np-registries-empty-p ()
  (and (zerop (hash-table-count *np-matchers*)) (zerop (hash-table-count *kd-parse-blocks*))
       (zerop (hash-table-count *count-storage*)) (zerop (hash-table-count *extraction-states*))
       (zerop (hash-table-count *fast-match-states*))))
(defun np-signature (text &optional (limit 25))
  "The parser's code, counts and null count, and the words and links of
the first LIMIT linkages: every linkage is extracted from the forest."
  (let ((s (%sentence-create text *dictionary*)))
    (unwind-protect
        (let* ((code (%sentence-parse s *options*))
               (n (if (plusp code) (min limit (%np-post-processed s)) 0)))
          (np-check (zerop (%timer-expired *options*)) (list :timeout text))
          (list code (%np-found s) (%np-null-count s)
                (loop for k below n
                      collect (let ((l (%linkage-create k s *options*)))
                                (unwind-protect
                                    (list (loop for i below (%num-words l) collect (%word l i))
                                          (loop for i below (%num-links l)
                                                collect (list (%link-label l i) (%link-lword l i) (%link-rword l i))))
                                  (%linkage-delete l))))))
      (%sentence-delete s))))
(defun np-configure (config)
  (%set-min-null *options* (if (eq config :complete) 0 1))
  (%set-max-null *options* (if (eq config :complete) 0 2))
  (%set-islands *options* (if (eq config :islands) 1 0)))
(defun np-compare (text)
  (let* ((off (let ((*lisp-native-parse* nil)) (np-signature text)))
         (counts *np-counts*)
         (on (np-signature text)))
    (np-check (equal off on) (list :differs text off on))
    (np-check (or (<= (first on) 0) (> *np-counts* counts)) (list :native-unused text))
    (np-check (np-registries-empty-p) (list :registries text))))

(open-dictionary)
(%np-fm-verify 0) (%np-ex-verify 0)

;;; 1. The same parses, all linkages, as on C's copies: complete, with
;;; null words, with islands.
(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/judge-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for text = (read-line in nil nil) while text
                          unless (zerop (length text)) collect text)))
       (start (get-internal-real-time)))
  (dolist (config '(:complete :nulls :islands))
    (np-configure config)
    (dolist (text sentences) (np-compare text))
    (format t "Native parse ~A: ~D sentences the same as on C's copies~%" config (length sentences))
    (finish-output))
  (np-configure :complete)
  (format t "Native parse: ~D matchers, ~D counts, ~D forests, ~,1F s~%"
          *np-matcher-builds* *np-counts* *np-forests*
          (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

;;; 2. Blocks C packed (and Lisp captured), and sentences with alternatives.
(dolist (text '("The cats ran." "John didn't see (a mouse)." "I saw [two] cats." "Kelvin can't read BRCA1-positive."
                "The man who came and the woman who left saw the cats and dogs." "These tools helps me write."))
  (let ((*lisp-native-pack* nil)) (np-compare text)))
(format t "Native parse on blocks packed in C: the same~%")

;;; 3. C's comparisons keep the parse on C's copies, and agree.
(let ((reference (np-signature "The man who came left.")))
  (dolist (verify '(%np-fm-verify %np-ex-verify))
    (funcall verify 1)
    (unwind-protect
        (let ((builds *np-matcher-builds*))
          (np-check (equal reference (np-signature "The man who came left.")) (list :verifying verify))
          (np-check (= builds *np-matcher-builds*) (list :no-native-while-verifying verify))
          (np-check (eq *np-builds-blocked* :verifying) (list :blocked verify)))
      (funcall verify 0))))
(let* ((reference (np-signature "The cats ran.")) (builds *np-matcher-builds*))
  (dolist (flag '(*lisp-count* *lisp-extraction*))
    (progv (list flag) '(nil)
      (install-count) (install-extraction)
      (np-check (equal reference (np-signature "The cats ran.")) (list :c-consumer flag))))
  (install-count) (install-extraction)
  (np-check (= builds *np-matcher-builds*) "No native matcher for C's counter or extraction"))
(format t "C's comparisons and C consumers use C's copies~%")

;;; 4. Ownership: nothing stays registered, and everything is collected.
(defun np-ownership-probe ()
  (let ((saved-count (symbol-function 'np-count-linkages)) (saved-forest (symbol-function 'np-build-extraction))
        (weak '()) (seen nil))
    (unwind-protect
        (progn
          (setf (symbol-function 'np-count-linkages)
                (lambda (c m)
                  (prog1 (funcall saved-count c m)
                    (push (sb-ext:make-weak-pointer m) weak)
                    (push (sb-ext:make-weak-pointer (native-count-state-native (count-storage-state c))) weak)))
                (symbol-function 'np-build-extraction)
                (lambda (p m k nc)
                  (prog1 (funcall saved-forest p m k nc)
                    (setf seen t)
                    (let* ((state (ex-state-for p)) (root (ex-state-root state)))
                      (np-check (ex-set-p root) "The forest root is a Lisp record")
                      ;; its choices name native disjuncts and its sets native connectors
                      (np-check (loop for x = (ex-state-head state) then (ex-set-entry-next x) while x
                                      thereis (loop for pc = (ex-set-first x) then (ex-choice-next pc) while pc
                                                    thereis (kd-d-p (ex-choice-md pc))))
                                "The forest's choices hold native disjuncts")
                      (np-check (loop for x = (ex-state-head state) then (ex-set-entry-next x) while x
                                      always (and (typep (ex-set-le x) '(or null kd-c)) (typep (ex-set-re x) '(or null kd-c))))
                                "The forest's sets hold native connectors")
                      (push (sb-ext:make-weak-pointer root) weak)))))
          (np-signature "The man who came and the woman who left saw the cats and dogs.")
          (np-check seen "The native forest was built"))
      (setf (symbol-function 'np-count-linkages) saved-count (symbol-function 'np-build-extraction) saved-forest))
    weak))
(let ((weak (np-ownership-probe)))
  (collect-retired-objects)
  (np-check (every (lambda (p) (null (sb-ext:weak-pointer-value p))) weak) "Matcher, count and forest are collected")
  (np-check (np-registries-empty-p) "Registries empty"))
(format t "Native matcher, count and forest are released and collected~%")

;;; 5. A moving collection during counting changes nothing.
(let ((reference (np-signature "The man who came and the woman who left saw the cats and dogs."))
      (saved (symbol-function 'np-store)) (calls 0))
  (unwind-protect
      (progn
        (setf (symbol-function 'np-store)
              (lambda (&rest args) (prog1 (apply saved args) (when (zerop (mod (incf calls) 31)) (sb-ext:gc :full t)))))
        (np-check (equal reference (np-signature "The man who came and the woman who left saw the cats and dogs."))
                  "Moving collection during counting")
        (np-check (> calls 31) "Collections ran"))
    (setf (symbol-function 'np-store) saved)))
(format t "Moving collection during counting changes nothing~%")

;;; 6. An error in any stage rejects the parse (-3 for count and forest),
;;; releases everything, and the next parse is right.
(let ((reference (np-signature "The man who came left.")))
  (dolist (name '(np-build-matcher np-form np-store np-cache-list np-ex-make-set))
    (let ((saved (symbol-function name)) (raised 0)
          (errors (list *fast-match-errors* *count-errors* *extraction-errors*)))
      (unwind-protect
          (progn
            (setf (symbol-function name)
                  (lambda (&rest args) (prog1 (apply saved args) (incf raised) (error "expected native parse failure"))))
            (let ((code (first (np-signature "The man who came and the woman who left saw the cats and dogs."))))
              (np-check (= raised 1) (list :error-once name))
              (np-check (minusp code) (list :rejected name code))))
        (setf (symbol-function name) saved
              *fast-match-errors* (first errors) *count-errors* (second errors) *extraction-errors* (third errors)))
      (np-check (np-registries-empty-p) (list :released name))
      (np-check (equal reference (np-signature "The man who came left.")) (list :recovers name)))))
(format t "Errors reject the parse and release the native records' workspaces~%")
(np-check (null *storage-errors*) "No unexpected storage errors")
(format t "PASS native parse: ~D checks~%" *np-checks*)
