;;;; L-2.14m: rule families and dictionary link sets are native owners.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(load (merge-pathnames "platform.lisp" *load-truename*))
(in-package #:linkgram)
(defsap %pr-open "pp_knowledge_open" sb-sys:system-area-pointer (path utf8))
(defsap %pr-close "pp_knowledge_close" sb-alien:void (k :sap))
(defsap %pr-processor "post_process_new" sb-sys:system-area-pointer (k :sap))
(defsap %pr-free-processor "post_process_free" sb-alien:void (p :sap))
(defsap %pr-records "lg_pr_records" sb-alien:unsigned-int (k :sap))
(defsap %pr-materialize "lg_pr_materialize" sb-alien:int (k :sap))
(defsap %pr-raw-set "lg_pr_raw_set" sb-sys:system-area-pointer (k :sap) (g sb-alien:int))
;; C bool returns one byte; SBCL BOOLEAN reads a whole machine word.
(defsap %pr-match "pp_linkset_match" sb-alien:unsigned-char (set :sap) (text utf8))
(defsap %pr-match-bw "pp_linkset_match_bw" sb-alien:unsigned-char (set :sap) (text utf8))
(defsap %pr-delete-dict "dictionary_delete" sb-alien:void (d :sap))
(defsap %pr-delete-options "parse_options_delete" sb-alien:void (o :sap))
(defvar *pr-checks* 0)
(defun pr-check (ok message) (incf *pr-checks*) (unless ok (error "Native rules: ~A" message)))
(defparameter *pr-file* (test-temp-file (format nil "linkgram-rules-~D-~D.txt" (get-universal-time) (random 1000000))))
(defun pr-write (text) (with-open-file (out *pr-file* :direction :output :if-exists :supersede :external-format :utf-8) (write-string text out)))
(defun pr-c-members (set)
  (unless (null-sap set)
    (loop for h below (%ap-ls-size set) append
      (loop for node = (%ap-ls-head set h) then (%ap-ls-next node) until (null-sap node) collect (%ap-ls-string node)))))
(defun pr-c-signature (p)
  (list (loop for g below 8 for set = (%pd-kset p g) collect
          (list (if (null-sap set) 0 (/ (%ap-ls-size set) 2)) (sort (pr-c-members set) #'string<)))
        (loop for g below 4 collect
          (loop for i below (%pd-rule-count p g) collect
            (list (pd-string (%pd-rule-string p g i 0)) (pd-string (%pd-rule-string p g i 1))
                  (%pd-rule-domain p g i)
                  (loop for j from 0 for token = (%pd-rule-pattern p g i j) until (null-sap token) collect (c-string token))
                  (sort (pr-c-members (%pd-rule-set p g i)) #'string<))))))
(defun pr-lisp-signature (state)
  (list (loop for set across (pr-knowledge-sets state) collect
          (list (pr-set-capacity set) (sort (copy-list (pr-set-members set)) #'string<)))
        (loop for rules across (pr-knowledge-rules state) collect
          (loop for rule across rules collect
            (list (pd-rule-selector rule) (pd-rule-message rule) (pd-rule-domain rule)
                  (copy-list (pr-set-members (pd-rule-patterns rule)))
                  (sort (copy-list (pr-set-members (pd-rule-linkset rule))) #'string<))))))
(defun pr-signature (path native)
  (let ((*lisp-storage* native))
    (install-post-process)
    (let ((k (%pr-open path)) (p +null+))
      (pr-check (not (null-sap k)) (list :opened path native))
      (unwind-protect
          (progn
            (setf p (%pr-processor k))
            (if native
                (let* ((state (pr-for k)) (expected (pr-lisp-signature state)) (context (pd-state-for p)))
                  (pr-check (zerop (%pr-records k)) "No C rule arrays, pattern arrays or link-set tables in native construction")
                  (pr-check (eq (pd-state-sets context) (pr-knowledge-sets state)) "Sentences share dictionary link sets")
                  (pr-check (eq (pd-state-rules context) (pr-knowledge-rules state)) "Sentences share dictionary rules")
                  (pr-check (= 0 (%pr-materialize k)) "Explicit C view succeeds")
                  (pr-check (equal expected (pr-c-signature p)) "Export preserves all rule fields and sets")
                  (pr-check (equal (loop for set across (pr-knowledge-sets state) collect (pr-ordered-members set))
                                   (loop for g below 8 collect (pr-c-members (%pd-kset p g)))) "Named-set traversal matches C")
                  (pr-check (equal (loop for rules across (pr-knowledge-rules state) collect
                                    (loop for rule across rules collect (pr-ordered-members (pd-rule-linkset rule))))
                                   (loop for g below 4 collect (loop for i below (%pd-rule-count p g) collect (pr-c-members (%pd-rule-set p g i))))) "Rule-set traversal matches C") expected)
                (pr-c-signature p)))
        (unless (null-sap p) (%pr-free-processor p)) (%pr-close k)))))
(defun pr-empty () (pr-check (zerop (hash-table-count *pp-rules*)) "Rule/set owners released"))
(defun pr-ownership-probe ()
      (let ((k (%pr-open *pr-file*)) (p +null+) (weak nil))
        (unwind-protect
            (progn
              (setf p (%pr-processor k))
              (let* ((state (pr-for k)) (sets (pr-knowledge-sets state)) (rules (pr-knowledge-rules state))
                     (rule (aref (aref rules 0) 0)) (context (pd-state-for p)))
                (dolist (x (list state sets rules (aref sets 0) rule (pd-rule-message rule))) (push (sb-ext:make-weak-pointer x) weak))
                (sb-ext:gc :full t)
                (pr-check (eq rule (aref (aref (pd-state-rules context) 0) 0)) "Moving GC preserves shared rule identity")
                (setf (pd-rule-message rule) "Changed message" (pd-rule-selector rule) "M*")
                (setf (pr-set-members (aref sets 0)) '("M#" "M#a" "dM"))
                (pr-check (pd-in-set "Mx" (aref (pd-state-sets context) 0)) "Native set mutation changes matching")
                (pr-check (not (pd-in-set "S" (aref sets 0))) "Removed native pattern no longer matches")
                (pr-export k)
                (pr-check (string= "Changed message" (c-string (%pd-rule-string p 0 0 1))) "C view reads native message")
                (pr-check (string= "M*" (c-string (%pd-rule-string p 0 0 0))) "C view reads native selector")
                (loop for set across sets for g from 0 for c = (%pr-raw-set k g) do
                  (dolist (name '("M" "Mx" "Mxa" "dM" "S" "Saa" "S#a" "dS" "X" "Xx" "R" "Rz" "C" "I" "L"))
                    (pr-check (eq (not (null (pd-in-set name set))) (not (zerop (%pr-match c name)))) (list :forward g name))
                    (pr-check (eq (not (null (pd-in-set name set t))) (not (zerop (%pr-match-bw c name)))) (list :backward g name))))))
          (%pr-free-processor p) (%pr-close k))
        weak))
(install-post-process)
(dolist (file '("4.0.knowledge" "4.0.constituent-knowledge"))
  (let ((path (namestring (merge-pathnames (concatenate 'string "data/en/" file) *root*))))
    (pr-check (equal (pr-signature path nil) (pr-signature path t)) (list :original-data file)) (pr-empty)))
(unwind-protect
    (progn
      (dotimes (seed 40)
        (pr-write (format nil "TOKENS: S* S#a dS S*~%STARTING_LINK_TYPE_TABLE: S s X x~%DOMAIN_STARTER_LINKS: @TOKENS~%URFL_DOMAIN_STARTER_LINKS: X~%URFL_ONLY_DOMAIN_STARTER_LINKS: X*~%DOMAIN_CONTAINS_LINKS: S#~%MUST_FORM_A_CYCLE_LINKS: C~%RESTRICTED_LINKS: R~%IGNORE_THESE_LINKS: I~%LEFT_DOMAIN_STARTER_LINKS: L~%CONTAINS_ONE_RULES: S~D , @TOKENS , \"one café ~D\" , X , , \"empty\"~%CONTAINS_NONE_RULES: X* , R R# , \"none\"~%FORM_A_CYCLE_RULES: C C C# , \"cycle\"~%BOUNDED_RULES: s , \"bounded\" , β , \"byte domain\"~%" seed seed))
        (pr-check (equal (pr-signature *pr-file* nil) (pr-signature *pr-file* t)) (list :generated seed)) (pr-empty))
      ;; Both pattern directions retain the uppercase-prefix and #/* rules.
(let ((weak (pr-ownership-probe)))
  (pr-empty) (collect-retired-objects)
  (dolist (p weak) (pr-check (not (sb-ext:weak-pointer-value p)) "Native definitions collected")))
      (dolist (text (list
          (format nil "STARTING_LINK_TYPE_TABLE: S s~%CONTAINS_ONE_RULES: , B , \"bad\"")
          (format nil "STARTING_LINK_TYPE_TABLE: S s~%CONTAINS_NONE_RULES: A B , C , \"bad\"")
          (format nil "STARTING_LINK_TYPE_TABLE: S s~%FORM_A_CYCLE_RULES: S ,")
          (format nil "STARTING_LINK_TYPE_TABLE: S s~%BOUNDED_RULES: s t , \"bad\"")))
        (pr-write text)
        (dolist (native '(nil t))
          (let ((*lisp-storage* native) (*pp-rule-errors* nil))
            (install-post-process) (pr-check (null-sap (%pr-open *pr-file*)) "Malformed rule file rejected") (pr-empty))))
      ;; Failure after partial construction/export never falls back to C.
      (pr-write (format nil "STARTING_LINK_TYPE_TABLE: S s~%DOMAIN_STARTER_LINKS: S~%CONTAINS_ONE_RULES: S , X , \"missing\""))
      (install-post-process)
      (dolist (where '(:before :after :view))
        (let ((build (symbol-function 'pr-build)) (export (symbol-function 'pr-export)) (k +null+) (*pp-rule-errors* nil) (calls 0))
          (unwind-protect
              (progn
                (if (eq where :view)
                    (progn
                      (setf k (%pr-open *pr-file*))
                      (setf (symbol-function 'pr-export)
                            (lambda (ptr) (%pr-reset ptr) (%pr-begin-rules ptr 0 1) (incf calls) (error "Injected partial rule-view failure")))
                      (pr-check (= -1 (%pr-materialize k)) "Partial C view rejected"))
                    (progn
                      (setf (symbol-function 'pr-build)
                            (lambda (ptr lexer) (unless (eq where :before) (funcall build ptr lexer)) (incf calls) (error "Injected rule construction failure")))
                      (pr-check (null-sap (%pr-open *pr-file*)) "Failed native rule construction rejected")))
                (pr-check (= calls 1) "No construction/export retry"))
            (setf (symbol-function 'pr-build) build (symbol-function 'pr-export) export)
            (unless (null-sap k) (%pr-close k)))
          (pr-empty)))
      (pr-check (null *pp-rule-errors*) "No unexpected native definition failures"))
  (install-post-process) (when (probe-file *pr-file*) (delete-file *pr-file*)))
;; Exercise actual checking, pruning and constituent output without C views.
(let ((*lisp-storage* t)) (open-dictionary))
(let ((d *dictionary*) (o *options*) (s +null+))
  (unwind-protect
      (progn
        (setf s (%sentence-create "The cats ran." d))
        (pr-check (plusp (%sentence-parse s o)) "Native definitions drive real parsing")
        (pr-check (zerop (%pr-records (%pr-sentence s))) "Ordinary parsing allocates no C rule/set views")
        (linkage-result s "The cats ran." 2 0 nil)
        (pr-check (zerop (%pr-records (%pr-sentence s))) "Output retains native rule definitions")
        (%sentence-delete s) (setf s +null+)
        ;; A failed C compatibility boundary aborts the sentence. It cannot
        ;; continue with a partial view or retry a different rule backend.
        (let ((saved (symbol-function 'pr-export)) (calls 0) (*pp-rule-errors* nil))
          (unwind-protect
              (progn
                (let ((*post-process-domain-in-lisp* nil)) (install-post-process))
                (setf (symbol-function 'pr-export)
                      (lambda (k) (funcall saved k) (incf calls) (error "Injected C rule-boundary failure")))
                (setf s (%sentence-create "The cats ran." d))
                (pr-check (= -3 (%sentence-parse s o)) "C algorithm aborts after failed native export")
                (pr-check (= calls 1) "No rule-view retry after failure"))
            (setf (symbol-function 'pr-export) saved)
            (unless (null-sap s) (%sentence-delete s) (setf s +null+))
            (install-post-process)))
        (setf s (%sentence-create "The cats ran." d))
        (pr-check (plusp (%sentence-parse s o)) "Native parsing recovers after C-view failure"))
    (unless (null-sap s) (%sentence-delete s)) (%pr-delete-dict d) (%pr-delete-options o)
    (setf *dictionary* nil *options* nil)))
(pr-empty)
(format t "PASS pp-rules: ~D checks; native rule families, sets, C views, sharing, mutation, GC and failures~%" *pr-checks*)
