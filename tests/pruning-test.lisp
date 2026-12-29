;;;; L-2.8: wildcard semantics, independent switches and failure cleanup.
(load (merge-pathnames "../src/lg.lisp" *load-truename*))
(in-package #:linkgram)
;; L-2.16e: this test checks the parse that a C sentence drives (the
;; components through C's entry points), not PARSE's sentence with no C
;; sentence (tests/lisp-sentence-test.lisp)
(setf *lisp-sentence-parse* nil)
(defsap %ap-match-oracle "lg_ap_match_oracle" sb-alien:int (s utf8) (text utf8))
(defsap %ap-form-oracle "lg_ap_form_oracle" sb-alien:int (s utf8) (text utf8) (position sb-alien:int))
(defsap %ap-calls "lg_ap_calls" sb-alien:unsigned-int (lisp sb-alien:int))
(defsap %ap-reset-calls "lg_dp_reset_calls" sb-alien:void)
(defsap %ap-test-mode "lg_dp_test_mode" sb-alien:int (enabled sb-alien:int))
(defsap %ap-take-trace "lg_dp_take_trace" sb-sys:system-area-pointer)
(defsap %ap-free "lg_tok_dump_free" sb-alien:void (p :sap))
(defvar *ap-checks* 0)
(defun ap-check (condition message)
  (incf *ap-checks*) (unless condition (error "L-2.8 test: ~A" message)))
(defun ap-select (aux power)
  (let ((*lisp-pruning* aux) (*lisp-power-prune* power))
    (install-pruning) (install-power-prune)))
(defun ap-snapshot (text aux power)
  (ap-select aux power) (%ap-test-mode 1)
  (let ((s (%sentence-create text *dictionary*)))
    (unwind-protect
        (let* ((code (%sentence-parse s *options*)) (p (%ap-take-trace)))
          (unwind-protect (list code (c-string p)) (%ap-free p)))
      (%sentence-delete s) (%ap-test-mode 0))))
;; Exhaustive short subscripts cover absent characters, literal stars,
;; wildcard hashes and the head/dependent prefix on the candidate.
(let ((suffixes '("")))
  (dotimes (n 3)
    (setf suffixes (append suffixes
      (loop for s in (copy-list suffixes) when (= (length s) n)
            append (loop for c across "ab*#" collect (concatenate 'string s (string c)))))))
  (dolist (prefix '("S" "SX" "_"))
    (dolist (s suffixes)
      (dolist (head '("" "h" "d"))
        (dolist (text suffixes)
          (let ((pattern (concatenate 'string prefix s))
                (candidate (concatenate 'string head prefix text)))
            (ap-check (eq (not (null (pp-match-p pattern candidate)))
                          (plusp (%ap-match-oracle pattern candidate)))
                      (list :match pattern candidate))
            (loop for pos from (length prefix) to (length pattern) do
              (ap-check (eq (not (null (pp-can-form-p pattern candidate pos)))
                            (plusp (%ap-form-oracle pattern candidate pos)))
                        (list :form pattern candidate pos)))))))))
(format t "PP wildcard primitives: ~D exact C comparisons~%" *ap-checks*)
(open-dictionary)
;; Compare actual dictionary connector intersections, including wildcard
;; combinations that produce a name different from either input.
(defsap %ap-desc-name "lg_ap_desc_name" utf8 (d :sap))
(defsap %ap-intersect "lg_ap_intersect_oracle" utf8 (s :sap) (a :sap) (b :sap))
(defsap %ap-split "sentence_split" sb-alien:int (s :sap) (o :sap))
(let ((s (%sentence-create "The cats and dogs that we saw may have chased a symbol." *dictionary*))
      (descs nil) (count 0))
  (labels ((gather (e)
             (if (= (%exp-type e) +connector-type+)
                 (pushnew (%ep-desc e) descs :test
                   (lambda (a b) (= (sb-sys:sap-int a) (sb-sys:sap-int b))))
                 (loop for c = (%exp-first e) then (%exp-next c) until (null-sap c) do (gather c))))
           (entry (d)
             (make-pp-entry :ptr d :name (%ap-desc-name d)
               :desc (cd-from-c d))))
    (unwind-protect
        (progn
          (assert (zerop (%ap-split s *options*)))
          (assert (= 1 (%se-x-views-now s))) ; L-2.15d: C copies to read
          (dotimes (w (%wg-length s))
            (loop for x = (%lx-slot s w) then (%lx-xnext x) until (null-sap x) do (gather (%lx-xexp x))))
          (dolist (a descs) (dolist (b descs)
            (let ((ea (entry a)) (eb (entry b)))
              (when (cd-match-p (pp-entry-desc ea) (pp-entry-desc eb))
                (incf count)
                (ap-check (string= (pp-intersection ea eb) (%ap-intersect s a b))
                          (list :intersection (pp-entry-name ea) (pp-entry-name eb)))))))
          (ap-check (plusp count) "Dictionary intersections were exercised")
          (format t "Connector intersections: ~D exact C comparisons~%" count))
      (%sentence-delete s))))
(dolist (text '("The cats ran." "They did not know what John wanted."
                "John can't say hello." "These tools helps me write."
                "The man who came and the woman left." "Kelvin can't read BRCA1-positive."))
  (let ((reference (ap-snapshot text nil nil)))
    (dolist (mode '((t nil) (nil t) (t t)))
      (ap-check (equal reference (ap-snapshot text (first mode) (second mode)))
                (list :independent-stages mode text)))))
(format t "Independent C/Lisp pruning combinations agree~%")
;; A wrong mandatory-table entry must be caught before a later pass can
;; discard its effects. Returning no table is also observable.
;; Since L-2.14v native storage runs the stages on the records
;; (src/native-prune.lisp, nr-*); both builders are wrapped.
(let ((saved (symbol-function 'build-mandatory-links)) (saved-native (symbol-function 'nr-build-mandatory-links))
      (baseline (ap-snapshot "The cats ran." nil nil)))
  (unwind-protect
      (progn
        (setf (symbol-function 'build-mandatory-links)
              (lambda (s ml)
                (prog1 (funcall saved s ml) (%ap-mset ml 0 2 0 1)))
              (symbol-function 'nr-build-mandatory-links)
              (lambda (s ml b)
                (prog1 (funcall saved-native s ml b) (%ap-mset ml 0 2 0 1))))
        (ap-check (not (equal baseline (ap-snapshot "The cats ran." t t)))
                  "Mandatory-table mutation is detected"))
    (setf (symbol-function 'build-mandatory-links) saved
          (symbol-function 'nr-build-mandatory-links) saved-native)))
;; Fail each new stage after running it: never continue with changed native
;; objects, retry C, or start a partial parse.
(dolist (name (if *lisp-storage*
                  '(nr-build-mandatory-links nr-mark-mandatory-crossings nr-prune-postprocessing-rules)
                  '(build-mandatory-links mark-mandatory-crossings prune-postprocessing-rules)))
  (let ((saved (symbol-function name)) (errors *pruning-errors*) (calls 0))
    (unwind-protect
        (progn
          (ap-select t t) (%ap-reset-calls)
          (setf (symbol-function name)
                (lambda (&rest args)
                  (incf calls) (apply saved args) (error "expected L-2.8 stage failure")))
          (let* ((r (parse "The cats ran." :partial t :diagnostics t))
                 (code (second (assoc "parser-code" (result-diagnostics r) :test #'string=))))
            (ap-check (= calls 1) (list :stage-ran-once name))
            (ap-check (string= code "-3") (list :error-code name))
            (ap-check (and (= (%ap-calls 1) 1) (zerop (%ap-calls 0)))
                      (list :no-fallback name))
            (ap-check (= (length *pruning-errors*) (1+ (length errors)))
                      (list :recorded-error name))))
      (setf (symbol-function name) saved *pruning-errors* errors))))
(ap-check (null *pruning-errors*) "No unexpected coordinator errors")
(ap-check (null *power-prune-errors*) "No unexpected power errors")
(ap-select t t)
(format t "L-2.8 pruning: ~D checks passed~%" *ap-checks*)
