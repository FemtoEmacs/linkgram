;;;; L-2.14t: linkages made in Lisp from the native records
;;;; (src/native-linkage.lisp) against C making them from its copies
;;;; (extract_links, compute_link_names, sane_linkage_morphism,
;;;; remove_empty_words): every linkage's record as it is first given to C,
;;;; and what C then displays; since L-2.14u also the displayed words made in
;;;; Lisp (compute_chosen_words), with the record as it stands after them.
;;;; sbcl --script tests/native-linkage-test.lisp [one-sentence-per-line corpus]
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
(defsap %nlt-post-processed "sentence_num_linkages_post_processed" sb-alien:int (s :sap))
(defsap %nlt-valid "sentence_num_valid_linkages" sb-alien:int (s :sap))
(defsap %nlt-found "sentence_num_linkages_found" sb-alien:int (s :sap))
(defsap %nlt-dstr "linkage_get_disjunct_str" sb-sys:system-area-pointer (l :sap) (w sb-alien:unsigned-long))
(defsap %nlt-violation "linkage_get_violation_name" sb-sys:system-area-pointer (l :sap))
(defsap %nlt-ex-verify "lg_ex_verify" sb-alien:void (on sb-alien:int))
(defvar *nlt-checks* 0)
(defun nlt-check (ok message)
  (incf *nlt-checks*) (unless ok (error "Native linkage test: ~S" message)))
(defun nlt-text (p) (if (null-sap p) nil (c-string p)))

;;; A record as it is first published: everything compared by value or by
;;; its place in the block (connectors) or the word graph (words).
(defvar *nlt-records* nil)
(defvar *nlt-seen* nil)
(defun nlt-snapshot (r)
  (flet ((con (c) (if (kd-c-p c) (kd-c-index c) c))
         ;; a node C adds for display (null morphemes joined): its text
         (word (w) (if (td-word-p w) (td-word-number w) (list :joined (%tok-subword w)))))
    (list (coerce (lk-record-fields r) 'list) (lk-record-cost r) (lk-record-message r)
          (and (lk-record-words r) (coerce (lk-record-words r) 'list))
          (map 'list (lambda (d) (and d (list (kd-d-text d) (kd-d-cost d) (map 'list #'word (kd-d-origins d)))))
               (lk-record-chosen r))
          (map 'list (lambda (k) (list (lk-link-left k) (lk-link-right k) (con (lk-link-lc k)) (con (lk-link-rc k))
                                       (lk-link-name k)))
               (lk-record-links r))
          (map 'list (lambda (p) (map 'list #'word p)) (lk-record-paths r)))))
(let ((saved (symbol-function 'lk-publish)))
  (setf (symbol-function 'lk-publish)
        (lambda (r l &optional lazy)
          (when (and *nlt-seen* (not (gethash (lk-record-id r) *nlt-seen*)))
            (setf (gethash (lk-record-id r) *nlt-seen*) t)
            (push (nlt-snapshot r) *nlt-records*))
          (funcall saved r l lazy))))

(defun nlt-signature (text &optional (limit 25))
  "The records first published, then the parser's counts and the displayed
words, disjuncts, links and violations of the first LIMIT linkages."
  (let ((*nlt-records* '()) (*nlt-seen* (make-hash-table)) (s (%sentence-create text *dictionary*)))
    (unwind-protect
        (let* ((code (%sentence-parse s *options*)) (records (reverse *nlt-records*))
               (n (if (plusp code) (min limit (%nlt-post-processed s)) 0)))
          (nlt-check (zerop (%timer-expired *options*)) (list :timeout text))
          (setf *nlt-seen* nil)
          (list records code (%nlt-found s) (%nlt-valid s) (%nlt-post-processed s)
                (loop for k below n
                      collect (let ((l (%linkage-create k s *options*)))
                                (if (null-sap l) :no-linkage (unwind-protect
                                    (list (nlt-snapshot (lk-for l))
                                          (loop for i below (%num-words l) collect (list (%word l i) (nlt-text (%nlt-dstr l i))))
                                          (loop for i below (%num-links l)
                                                collect (list (%link-label l i) (%link-lword l i) (%link-rword l i)))
                                          (nlt-text (%nlt-violation l)))
                                  (%linkage-delete l)))))))
      (%sentence-delete s))))
(defun nlt-registries-empty-p ()
  (and (zerop (hash-table-count *linkage-records*)) (zerop (hash-table-count *linkage-sentences*))
       (zerop (hash-table-count *extraction-states*)) (zerop (hash-table-count *kd-parse-blocks*))))
(defun nlt-configure (config)
  (%set-min-null *options* (if (eq config :complete) 0 1))
  (%set-max-null *options* (if (eq config :complete) 0 2))
  (%set-islands *options* (if (eq config :islands) 1 0)))
(defun nlt-compare (text)
  (let* ((off (let ((*lisp-native-linkages* nil)) (nlt-signature text)))
         (made *nl-linkages*) (rejected *nl-rejected*)
         (on (nlt-signature text)))
    (nlt-check (equal off on) (list :differs text off on))
    (nlt-check (or (zerop (length (first on))) (> (+ *nl-linkages* *nl-rejected*) (+ made rejected)))
               (list :native-unused text))
    (nlt-check (nlt-registries-empty-p) (list :registries text))))

(open-dictionary)
(%nlt-ex-verify 0)

;;; 1. The same records and the same output: complete, null words, islands.
(let* ((file (or (second sb-ext:*posix-argv*) (namestring (merge-pathnames "tests/judge-sentences.txt" *root*))))
       (sentences (with-open-file (in file :external-format :utf-8)
                    (loop for text = (read-line in nil nil) while text
                          unless (zerop (length text)) collect text)))
       (start (get-internal-real-time)))
  (dolist (config '(:complete :nulls :islands))
    (nlt-configure config)
    (dolist (text sentences) (nlt-compare text))
    (format t "Native linkages ~A: ~D sentences the same as C's~%" config (length sentences))
    (finish-output))
  (nlt-configure :complete)
  (format t "Native linkages: ~D made, ~D rejected by the morphology check, ~,1F s~%"
          *nl-linkages* *nl-rejected* (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

;;; 2. Alternatives, optional words, unknown words, many linkages.
(dolist (config '(:complete :nulls :islands))
  (nlt-configure config)
  (dolist (text '("I saw [two] cats." "Kelvin can't read BRCA1-positive." "John didn't see (a mouse)."
                  "The qzxyzzles run." "We're done, aren't we?" "He said: \"no\"."
                  "The man who came and the woman who left saw the cats and dogs."))
    (nlt-compare text)))
(nlt-configure :complete)
(format t "Native linkages on alternatives, optional and unknown words: the same~%")

;;; 3. Displayed words with null blocks: a whole null alternative shown as
;;; its sentence word, and null morphemes joined into one node (C makes
;;; it), with the null count forced.
(let ((displays *nl-displays*))
  (dolist (k '(2 3 4))
    (%set-min-null *options* k) (%set-max-null *options* k)
    (dolist (text '("\"John's\" dog ran." "The dog's.)" "He saw 3km/h winds." "John's,mary's cat."
                    "The boys's bedrooms will be enlarged" "I'll show you the house where I met your mother"))
      (nlt-compare text)))
  (nlt-configure :complete)
  (nlt-check (> *nl-displays* displays) "Displayed words made in Lisp"))
(format t "Displayed words with null alternatives and joined null morphemes: the same~%")

;;; 4. C's forest comparison keeps the linkages in C.
(let ((made *nl-linkages*) (reference (nlt-signature "The man who came left.")))
  (nlt-check (> *nl-linkages* made) "Native linkages were made")
  (%nlt-ex-verify 1)
  (unwind-protect
      (let ((made *nl-linkages*))
        (nlt-check (equal (cdr reference) (cdr (nlt-signature "The man who came left."))) "Same output while C compares")
        (nlt-check (= made *nl-linkages*) "No native linkage while C compares forests"))
    (%nlt-ex-verify 0)))
(format t "C's forest comparison keeps the linkages in C~%")

;;; 5. An error rejects the parse, releases everything, and the next parse is right.
(let ((reference (nlt-signature "The man who came left.")))
  (dolist (name '(nl-issue-choice nl-link-name nl-sane-path nl-remove-empty-words nl-adopt nl-display))
    ;; nl-display runs when a linkage is asked for, after the parse: the
    ;; linkage is refused instead
    (let ((saved (symbol-function name)) (raised 0) (errors *nl-errors*))
      (unwind-protect
          (progn
            (setf (symbol-function name)
                  (lambda (&rest args) (prog1 (apply saved args) (incf raised) (error "expected native linkage failure"))))
            (let* ((signature (nlt-signature "The man who came and the woman who left saw the cats and dogs."))
                   (code (second signature)))
              (if (eq name 'nl-display)
                  (progn (nlt-check (plusp raised) (list :error-raised name))
                         (nlt-check (eq :no-linkage (first (sixth signature))) (list :refused name)))
                  (progn (nlt-check (= raised 1) (list :error-once name))
                         (nlt-check (minusp code) (list :rejected name code))))))
        (setf (symbol-function name) saved *nl-errors* errors))
      (nlt-check (nlt-registries-empty-p) (list :released name))
      (nlt-check (equal reference (nlt-signature "The man who came left.")) (list :recovers name)))))
(format t "Errors reject the parse and release the linkages~%")
(nlt-check (null *nl-errors*) "No unexpected native linkage errors")
(format t "PASS native linkages: ~D checks~%" *nlt-checks*)
