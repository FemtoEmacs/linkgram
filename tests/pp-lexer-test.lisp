;;;; L-2.14g: exact C lexer behavior and native ownership of knowledge tokens.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(load (merge-pathnames "platform.lisp" *load-truename*))
(in-package #:linkgram)
(defsap %pk-test-open "lg_pk_test_open" sb-sys:system-area-pointer (path utf8) (native sb-alien:int))
(defsap %pk-close "pp_lexer_close" sb-alien:void (lt :sap))
(defsap %pk-native "lg_pk_native" sb-alien:int (lt :sap))
(defsap %pk-nodes "lg_pk_c_nodes" sb-alien:unsigned-int (lt :sap))
(defsap %pk-labels "lg_pk_labels" sb-alien:int (lt :sap))
(defsap %pk-label "lg_pk_label" sb-sys:system-area-pointer (lt :sap) (i sb-alien:int))
(defsap %pk-select "pp_lexer_set_label" sb-alien:int (lt :sap) (name utf8))
(defsap %pk-count "pp_lexer_count_tokens_of_label" sb-alien:int (lt :sap))
(defsap %pk-commas "pp_lexer_count_commas_of_label" sb-alien:int (lt :sap))
(defsap %pk-next "pp_lexer_get_next_token_of_label" sb-sys:system-area-pointer (lt :sap))
(defsap %pk-group-size "lg_pk_group_size" sb-alien:int (lt :sap))
(defsap %pk-item "lg_pk_group_item" sb-sys:system-area-pointer (lt :sap) (i sb-alien:int))
(defsap %pk-failed "pp_lexer_failed" sb-alien:unsigned-char (lt :sap))
(defsap %pk-c-rule-reader "lg_pr_c_builder" sb-alien:void (on sb-alien:int))
(defsap %pk-knowledge-open "pp_knowledge_open" sb-sys:system-area-pointer (path utf8))
(defsap %pk-knowledge-close "pp_knowledge_close" sb-alien:void (k :sap))
(defsap %pk-processor-new "post_process_new" sb-sys:system-area-pointer (k :sap))
(defsap %pk-processor-free "post_process_free" sb-alien:void (p :sap))
(defsap %pk-retained "lg_pk_knowledge_retains_lexer" sb-alien:int (k :sap))
(defvar *pk-checks* 0)
(defun pk-check (ok message) (incf *pk-checks*) (unless ok (error "Knowledge lexer: ~A" message)))
(install-post-process)
(defparameter *pk-test-file* (test-temp-file (format nil "linkgram-pk-~D-~D.txt" (get-universal-time) (get-internal-real-time))))
(defun pk-write-case (text)
  (with-open-file (out *pk-test-file* :direction :output :if-exists :supersede :external-format :utf-8) (write-string text out)))
(defun pk-snapshot (path native)
  (let ((lt (%pk-test-open path native)))
    (pk-check (not (null-sap lt)) (list :open path native))
    (unwind-protect
        (progn
          (pk-check (= native (%pk-native lt)) "Selected lexer backend")
          (when (= native 1) (pk-check (zerop (%pk-nodes lt)) "No C label/token nodes"))
          (loop for i below (%pk-labels lt) for name = (c-string (%pk-label lt i)) collect
            (progn
              (pk-check (= 1 (%pk-select lt name)) "Label selected")
              (let* ((count (%pk-count lt)) (commas (%pk-commas lt))
                     (tokens (loop for p = (%pk-next lt) until (null-sap p) collect (c-string p))))
                (%pk-select lt name)
                (let ((groups (loop repeat (1+ commas) collect
                                (let ((n (%pk-group-size lt))) (loop for j below n collect (c-string (%pk-item lt j)))))))
                  (pk-check (zerop (%pk-group-size lt)) "Exhausted group cursor")
                  (list name count commas tokens groups))))))
      (%pk-close lt))))
(defun pk-compare (text)
  (pk-write-case text)
  (pk-check (equal (pk-snapshot *pk-test-file* 0) (pk-snapshot *pk-test-file* 1)) (list :different text))
  (pk-check (zerop (hash-table-count *pp-lexers*)) "Lexer registry released"))
(unwind-protect
    (progn
      (dolist (file '("4.0.knowledge" "4.0.constituent-knowledge"))
        (let ((path (namestring (merge-pathnames (concatenate 'string "data/en/" file) *root*))))
          (pk-check (equal (pk-snapshot path 0) (pk-snapshot path 1)) (list :dictionary file))))
      (dolist (text (list "" "A:" "A: a b , c ," "A: , , ," "A: @" "A: @A" "orphan A: a" "A: a,b c" "A: café,b b"
                         "A: a A: b B: @A c" "A: @MISSING b" "A: a B: @A @A , c"
                         "A: a B: @A C: @B @A" "A: \"quoted words\" , \"café\""
                         "A: \"unterminated text" "A: \"\" b" "A: : b"
                         (format nil "; comment~%A: a~%; next~%B: b")
                         (format nil "A: a~%  ; indented comment~%B: b")
                         (format nil "A: a~C~%B: b" #\Return)
                         (format nil "  ; comment~%A: café 한국어 😀")
                         (format nil "A: a~%B: b ; inline text")))
        (pk-compare text))
      (pk-compare (with-output-to-string (out) (dotimes (i 512) (format out "L~D: w~D~%" i i))))
      ;; Deterministic compositions stress quoting, commas and set expansion.
      (dotimes (seed 100)
        (pk-compare
          (with-output-to-string (out)
            (let ((walk-state (1+ seed)))
              (dotimes (i 6)
                (format out "S~D: " i)
                (dotimes (j 5)
                  (setf walk-state (mod (+ (* walk-state 1664525) 1013904223) 4294967296))
                  (case (mod (ldb (byte 16 8) walk-state) 5)
                    (0 (format out "w~D " (+ seed j)))
                    (1 (write-string ", " out))
                    (2 (format out "\"message ~D\" " j))
                    (3 (if (zerop i) (write-string "café " out) (format out "@S~D " (1- i))))
                    (4 (write-string "A#* " out))))
                (terpri out))))))
      (format t "C/Lisp label, token, comma and group comparisons: ~D checks~%" *pk-checks*))
  (when (probe-file *pk-test-file*) (delete-file *pk-test-file*)))

(defun pk-set-signature (p)
  (sort (unless (null-sap p)
          (loop for h below (%ap-ls-size p) append
            (loop for node = (%ap-ls-head p h) then (%ap-ls-next node) until (null-sap node) collect (%ap-ls-string node)))) #'string<))
(defun pk-knowledge-signature (path native)
  (let ((*lisp-storage* native))
    (install-post-process)
    (let ((k (%pk-knowledge-open path)) (p +null+))
      (pk-check (not (null-sap k)) "Knowledge reader succeeded")
      (unwind-protect
          (progn
            (pk-check (= (%pk-retained k) (if native 0 1)) "Native token tables released after knowledge construction")
            (setf p (%pk-processor-new k))
            (list
              (loop for i below 8 collect (pk-set-signature (%pd-kset p i)))
              (loop for i below (%pd-start-count p) collect (list (%pd-start-name p i) (%pd-start-type p i)))
              (loop for g below 4 collect
                (loop for i below (%pd-rule-count p g) collect
                  (list (pd-string (%pd-rule-string p g i 0)) (pd-string (%pd-rule-string p g i 1))
                        (%pd-rule-domain p g i) (pk-set-signature (%pd-rule-set p g i))
                        (loop for j from 0 for token = (%pd-rule-pattern p g i j) until (null-sap token) collect (c-string token)))))))
        (unless (null-sap p) (%pk-processor-free p)) (%pk-knowledge-close k)))))
(dolist (file '("4.0.knowledge" "4.0.constituent-knowledge"))
  (let ((path (namestring (merge-pathnames (concatenate 'string "data/en/" file) *root*))))
    (pk-check (equal (pk-knowledge-signature path nil) (pk-knowledge-signature path t))
              (list :complete-rule-definitions file))))
(install-post-process)
(defun pk-ownership-probe ()
  (let ((lt (%pk-test-open *pk-test-file* 1)) (weak nil))
    (pk-check (not (null-sap lt)) "Ownership probe opened")
    (unwind-protect
        (let ((state (pk-state lt)))
          (push (sb-ext:make-weak-pointer state) weak)
          (push (sb-ext:make-weak-pointer (pk-lexer-index state)) weak)
          (push (sb-ext:make-weak-pointer (pk-lexer-labels state)) weak)
          (loop for label across (pk-lexer-labels state) do
            (push (sb-ext:make-weak-pointer label) weak)
            (push (sb-ext:make-weak-pointer (pk-label-tokens label)) weak)
            (loop for token across (pk-label-tokens label) do (push (sb-ext:make-weak-pointer token) weak)))
          (pk-check (zerop (%pk-nodes lt)) "Native owner has no C label-list nodes")
          (sb-ext:gc :full t)
          (%pk-select lt "A")
          (pk-check (string= "alpha" (c-string (%pk-next lt))) "C token view survives moving collection")
          (pk-check (= 1 (%pk-group-size lt)) "Mixed token/group cursor advances correctly")
          (%pk-select lt "A") (%pk-next lt)
          (pk-check (zerop (%pk-select lt "MISSING")) "Absent label selection")
          (pk-check (= -1 (%pk-count lt)) "Invalid active-label count")
          (pk-check (string= "beta" (c-string (%pk-next lt))) "Missing selection preserves the previous read cursor")
          (pk-check (zerop (%pk-failed lt)) "Invalid label query is not a callback failure"))
      (%pk-close lt))
    weak))
(unwind-protect
    (progn
      (pk-write-case (format nil "A: alpha beta , café~%B: @A z"))
      (let ((weak (pk-ownership-probe)))
        (collect-retired-objects)
        (pk-check (every (lambda (p) (null (sb-ext:weak-pointer-value p))) weak) "Native label tables and tokens collected"))
      ;; Force moving collection while C is waiting for the open callback.
      (let ((saved (symbol-function 'pk-read-text)) (calls 0))
        (unwind-protect
            (progn
              (setf (symbol-function 'pk-read-text)
                    (lambda (state text) (sb-ext:gc :full t) (incf calls) (funcall saved state text)))
              (let ((lt (%pk-test-open *pk-test-file* 1)))
                (pk-check (not (null-sap lt)) "Open callback survives moving GC") (%pk-close lt))
              (pk-check (= calls 1) "Open callback ran once"))
          (setf (symbol-function 'pk-read-text) saved)))
      ;; Fail after the registry and parsed label vectors have been written.
      (let ((saved (symbol-function 'pk-read-text)) (errors *pp-lexer-errors*) (calls 0))
        (unwind-protect
            (progn
              (setf (symbol-function 'pk-read-text)
                    (lambda (state text) (funcall saved state text) (incf calls) (error "expected lexer open failure")))
              (pk-check (null-sap (%pk-test-open *pk-test-file* 1)) "Failed native open has no C fallback")
              (pk-check (= calls 1) "Failed open is not retried")
              (pk-check (= (length *pp-lexer-errors*) (1+ (length errors))) "Open error recorded")
              (pk-check (zerop (hash-table-count *pp-lexers*)) "Failed open releases native tables"))
          (setf (symbol-function 'pk-read-text) saved *pp-lexer-errors* errors)))
      ;; Mutate the authoritative token vector before the C consumer reads it.
      (let ((lt (%pk-test-open *pk-test-file* 1)))
        (unwind-protect
            (progn
              (setf (aref (pk-label-tokens (gethash "A" (pk-lexer-index (pk-state lt)))) 0) "changed")
              (%pk-select lt "A")
              (pk-check (string= "changed" (c-string (%pk-next lt))) "C reader sees actual native token mutations"))
          (%pk-close lt)))
      ;; Explicitly select the retained C construction oracle for these
      ;; native-lexer/C-consumer boundary failures. Normal rules build in Lisp.
      (%pk-c-rule-reader 1)
      ;; Exercise failures at different stages of C rule construction.
      (pk-write-case (format nil "STARTING_LINK_TYPE_TABLE: S s~%DOMAIN_STARTER_LINKS: S~%CONTAINS_ONE_RULES: A , B , \"message\""))
      (dolist (phase '(:select :count :token :group :set-token))
        (let ((saved (symbol-function 'pk-read)) (errors *pp-lexer-errors*) (calls 0))
          (unwind-protect
              (progn
                (setf (symbol-function 'pk-read)
                      (lambda (lt operation index argument)
                        (let* ((result (funcall saved lt operation index argument))
                               (label (pk-lexer-active (pk-state lt))))
                          (when (if (eq phase :set-token)
                                    (and (= operation 3) label (string= "DOMAIN_STARTER_LINKS" (pk-label-name label)))
                                    (= operation (ecase phase (:select 0) (:count 1) (:token 3) (:group 4))))
                            (incf calls) (error "expected knowledge reader failure"))
                          result)))
                (pk-check (null-sap (%pk-knowledge-open *pk-test-file*)) (list :failed-reader-rejected phase))
                (pk-check (= calls 1) (list :no-reader-retry phase))
                (pk-check (= (length *pp-lexer-errors*) (1+ (length errors))) "Reader failure recorded")
                (pk-check (zerop (hash-table-count *pp-lexers*)) "Failed C reader releases lexer ownership"))
            (setf (symbol-function 'pk-read) saved *pp-lexer-errors* errors))))
      (%pk-c-rule-reader 0)
      ;; The C scanner loops indefinitely for a nonempty self-reference.
      ;; Native expansion rejects it before adding any repeating tokens.
      (pk-write-case "A: a @A")
      (let ((errors *pp-lexer-errors*))
        (unwind-protect
            (pk-check (null-sap (%pk-test-open *pk-test-file* 1)) "Nonempty self-reference rejected")
          (setf *pp-lexer-errors* errors)))
      ;; These malformed rule files must reject safely with either lexer.
      (dolist (text (list "STARTING_LINK_TYPE_TABLE: S"
                         "STARTING_LINK_TYPE_TABLE: S ss"
                         (format nil "STARTING_LINK_TYPE_TABLE: S s~%CONTAINS_ONE_RULES: , B , \"message\"")
                         (format nil "STARTING_LINK_TYPE_TABLE: S s~%FORM_A_CYCLE_RULES: S ,")))
        (pk-write-case text)
        (dolist (native '(nil t))
          (let ((*lisp-storage* native))
            (install-post-process)
            (pk-check (null-sap (%pk-knowledge-open *pk-test-file*)) "Malformed rule file rejected safely")))))
  (%pk-c-rule-reader 0)
  (install-post-process)
  (when (probe-file *pk-test-file*) (delete-file *pk-test-file*)))
(pk-check (zerop (hash-table-count *pp-lexers*)) "All lexer owners released")
(pk-check (null *pp-lexer-errors*) "No unexpected lexer callback errors")
(format t "PASS native knowledge lexer and reader boundaries: ~D checks~%" *pk-checks*)
