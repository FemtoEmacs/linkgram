;;;; L-2.14w: the parse loop, classic_parse() (parse/parse.c, LGPL 2.1), in
;;;; Lisp.  It decides what classic_parse() decides: which null counts to
;;;; try, when to prune again and for which null count (the pruning levels),
;;;; when to save and restore the disjuncts, when to pack for parsing and
;;;; build the matcher, when to stop, and what to free.  The steps are C
;;;; functions doing one statement or block of classic_parse() each
;;;; (lg_cp_*, parse/parse.c), most of which call Lisp in turn.
;;;; classic_parse() stays as the oracle (*lisp-parse-loop* NIL).
;;;; Copyright (c) 2004 Daniel Sleator, David Temperley and John Lafferty;
;;;; 2008-2014 Linas Vepstas; 2015-2022 Amir Plivatsky.  See COPYING.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 1)))

(defsap %cp-get "lg_cp_get" sb-alien:long (s :sap) (o :sap) (f sb-alien:int))
(defsap %cp-set "lg_cp_set" sb-alien:void (s :sap) (f sb-alien:int) (v sb-alien:long))
(defsap %cp-build "lg_cp_build" sb-sys:system-area-pointer (s :sap) (o :sap) (status :sap))
(defsap %cp-adopt "lg_cp_adopt" sb-alien:int (s :sap) (ts :sap))
(defsap %cp-has-tracons "lg_cp_has_tracons" sb-alien:int (ts :sap))
(defsap %cp-save "lg_cp_save" sb-sys:system-area-pointer (s :sap) (ts :sap))
(defsap %cp-restore "lg_cp_restore" sb-alien:void (s :sap) (saved :sap) (ts :sap))
(defsap %cp-print-time "lg_cp_print_time" sb-alien:void (o :sap) (text utf8))
(defsap %cp-ncu-new "lg_cp_ncu_new" sb-sys:system-area-pointer (n sb-alien:unsigned-long))
(defsap %cp-ncu-free "lg_cp_ncu_free" sb-alien:void (ncu :sap))
(defsap %cp-prune "lg_cp_prune" sb-alien:long (s :sap) (ts :sap) (level sb-alien:int) (o :sap) (ncu :sap))
(defsap %cp-skip-message "lg_cp_skip_message" sb-alien:void (o :sap) (nl sb-alien:unsigned-int) (expected sb-alien:unsigned-int))
(defsap %cp-notify "lg_cp_notify" sb-alien:void (nl sb-alien:unsigned-int) (max sb-alien:unsigned-int))
(defsap %cp-pack-parse "lg_cp_pack_parse" sb-sys:system-area-pointer (s :sap) (ts :sap) (o :sap) (native :sap))
(defsap %cp-free-tracon-sharing "lg_cp_free_tracon_sharing" sb-alien:void (ts :sap))
(defsap %cp-free-pruning "lg_cp_free_pruning" sb-alien:void (ts :sap))
(defsap %cp-free-saved "lg_cp_free_saved" sb-alien:void (saved :sap))
(defsap %cp-gword-record "lg_cp_gword_record" sb-alien:void (s :sap))
(defsap %cp-matcher "lg_cp_matcher" sb-sys:system-area-pointer (s :sap) (old :sap) (ncu :sap))
(defsap %cp-count-context "lg_cp_count_context" sb-sys:system-area-pointer (s :sap) (old :sap) (ts :sap))
(defsap %cp-do-parse "lg_cp_do_parse" sb-alien:int (s :sap) (m :sap) (c :sap) (o :sap))
(defsap %cp-free-linkages "lg_cp_free_linkages" sb-alien:void (s :sap))
(defsap %cp-linkages "lg_cp_linkages" sb-alien:int (s :sap) (m :sap) (c :sap) (o :sap))
(defsap %cp-post-process "lg_cp_post_process" sb-alien:void (s :sap) (o :sap))
(defsap %cp-info-message "lg_cp_info_message" sb-alien:void (s :sap) (o :sap))
(defsap %cp-unused "lg_cp_unused" sb-alien:void (s :sap))
(defsap %cp-sort "lg_cp_sort" sb-alien:void (s :sap) (o :sap))
(defsap %cp-cleanup "lg_cp_cleanup" sb-alien:void (s :sap) (ts-pruning :sap) (saved :sap) (ts-parsing :sap) (c :sap) (m :sap))
(defsap %cp-extractor-new "lg_cp_extractor_new" sb-sys:system-area-pointer (s :sap))
(defsap %cp-free-extractor "lg_cp_free_extractor" sb-alien:void (p :sap))
(defsap %cp-build-parse-set "lg_cp_build_parse_set" sb-alien:int (p :sap) (s :sap) (m :sap) (c :sap) (o :sap))
(defsap %cp-overflow-warning "lg_cp_overflow_warning" sb-alien:void (s :sap) (o :sap))
(defsap %cp-no-linkages "lg_cp_no_linkages" sb-alien:void (s :sap))
(defsap %cp-linkage-array "lg_cp_linkage_array" sb-alien:void (s :sap) (n sb-alien:int))
(defsap %cp-linkage "lg_cp_linkage" sb-sys:system-area-pointer (s :sap) (i sb-alien:unsigned-long))
(defsap %cp-set-index "lg_cp_set_index" sb-alien:void (l :sap) (index sb-alien:int))
(defsap %cp-init-linkage "lg_cp_init_linkage" sb-alien:void (s :sap) (l :sap))
(defsap %cp-free-linkage "lg_cp_free_linkage" sb-alien:void (l :sap))
(defsap %cp-clear-linkage "lg_cp_clear_linkage" sb-alien:void (s :sap) (l :sap))
(defsap %cp-c-linkage "lg_cp_c_linkage" sb-alien:int (s :sap) (p :sap) (l :sap) (o :sap))
(defsap %cp-morphism-message "lg_cp_morphism_message" sb-alien:void (invalid sb-alien:unsigned-long) (tries sb-alien:int))
(defsap %cp-unused-extracted "lg_cp_unused_extracted" sb-alien:void (s :sap) (p :sap))
(defsap %cp-process-ready "lg_lk_process_ready" sb-alien:int (s :sap))

;; Not inlined: tests/parse-loop-test.lisp replaces it to fail inside the loop.
(declaim (notinline %cp-print-time))

(defconstant +cp-max-sentence+ 254 "MAX_SENTENCE: no null-count optimization.")

(declaim (ftype (function (simple-vector simple-vector fixnum simple-vector) list) ls-linkage-form))
(defun ls-linkage-form (chosen links count path)
  "A linkage as a list, to compare a sentence with no C sentence with C's
(L-2.16d): each word's chosen disjunct (its word, or NIL), its links
(words and name), its path (the words' numbers)."
  (list (map 'list (lambda (d) (and d (kd-d-text d))) chosen)
        (loop for i below count
              collect (let ((link (svref links i)))
                        (list (lk-link-left link) (lk-link-right link) (lk-link-name link))))
        (map 'list (lambda (w) (if (td-word-p w) (td-word-number w) w)) path)))

(declaim (ftype (function (lk-record) list) lk-sorted-form))
(defun lk-sorted-form (r)
  "A sorted linkage of a C sentence, as LS-SORTED-FORM gives one of a
sentence with no C sentence."
  (let ((f (lk-record-fields r)))
    (list (ls-linkage-form (lk-record-chosen r) (lk-record-links r) (aref f 1) (svref (lk-record-paths r) 0))
          (aref f 2) (aref f 3) (aref f 4) (lk-record-cost r) (plusp (aref f 6)) (lk-record-message r))))
(defconstant +cp-max-tries+ 250000 "MAX_TRIES: random picks beyond the linkage limit.")

(defparameter *lisp-linkage-loop* t
  "Run setup_linkages() and process_linkages() in Lisp (LISP-LINKAGES);
NIL: C's (lg_cp_linkages), to compare.  Read for each count.")
(defvar *linkage-loops* 0 "Counts whose linkages the Lisp loop made.")

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer sb-sys:system-area-pointer)
                          (values))
                lisp-process-linkages))
(defun lisp-process-linkages (sent pex opts)
  "process_linkages(): fill the linkage array with linkages whose
morphology is acceptable.  When there are more linkages than the limit
(or the count overflowed), pick them at random (a negative index, whose
value seeds the choice), trying up to 250,000 more than the limit; else
take the first ones.  Lisp makes each linkage from the native records when
it can (NL-PROCESS); C from its copies otherwise."
  (flet ((field (f) (%cp-get sent opts f))
         (field! (f v) (%cp-set sent f v)))
    (let ((found (field 9)) (alloced (field 12)))
      (declare (type fixnum found alloced))
      (when (or (zerop found) (zerop alloced)) (return-from lisp-process-linkages (values)))
      (let* ((limit (field 18))
             (pick-randomly (or (plusp (field 19)) (> found limit)))
             (maxtries (if pick-randomly (min (+ alloced +cp-max-tries+) found) alloced))
             (native-ready (plusp (%cp-process-ready sent)))
             (invalid 0) (in 0) (itry 0) (need-init t))
        (declare (type fixnum limit maxtries invalid in itry))
        (field! 3 0)
        (flet ((fail (lkg)
                 ;; an error: this linkage freed, the array cut to the made ones
                 (%cp-free-linkage lkg) (field! 7 in) (field! 3 0)
                 (return-from lisp-process-linkages (values))))
          (loop while (< itry maxtries) do
            (let ((lkg (%cp-linkage sent in)))
              (%cp-set-index lkg (if pick-randomly (- (1+ itry)) itry))
              (when need-init (%cp-init-linkage sent lkg) (setf need-init nil))
              (let ((native (if native-ready (nl-process-guarded sent pex lkg opts) 2)))
                (declare (type fixnum native))
                (when (minusp native) (field! 8 1) (fail lkg))
                (when (= native 2)
                  (setf native (%cp-c-linkage sent pex lkg opts))
                  (when (minusp native) (fail lkg)))
                (cond ((zerop native)
                       (incf invalid)
                       (%cp-clear-linkage sent lkg))
                      (t (setf need-init t)
                         (incf in)
                         (when (>= in alloced) (return)))))
              (incf itry)))
          ;; the last one was made ready but not used
          (unless need-init (%cp-free-linkage (%cp-linkage sent in)))
          (field! 3 in)
          (field! 7 in)
          (%cp-morphism-message invalid (+ itry (if (/= itry maxtries) 1 0))))))
    (values)))

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer sb-sys:system-area-pointer
                           sb-sys:system-area-pointer)
                          fixnum)
                lisp-linkages))
(defun lisp-linkages (sent mchxt ctxt opts)
  "The linkages of a count (lg_cp_linkages()): setup_linkages() (the parse
set, then the linkage array: as many as were found, up to the limit),
process_linkages() and, in generation mode, find_unused_disjuncts(); 0,
or -1 when the parse ends there."
  (flet ((field (f) (%cp-get sent opts f))
         (field! (f v) (%cp-set sent f v)))
    (let ((pex (%cp-extractor-new sent)))
      (unwind-protect
           (progn
             ;; setup_linkages()
             (field! 2 (%cp-build-parse-set pex sent mchxt ctxt opts))
             (when (or (plusp (field 6)) (plusp (field 7))) (return-from lisp-linkages -1))
             (%cp-print-time opts "Built parse set")
             (when (and (plusp (field 19)) (< 1 (field 17)) (zerop (field 13)))
               (%cp-overflow-warning sent opts))
             (if (zerop (field 9))
                 (%cp-no-linkages sent)
                 (%cp-linkage-array sent (min (field 9) (field 18))))
             (lisp-process-linkages sent pex opts)
             (when *parse-loop-hook*
               (funcall *parse-loop-hook* sent :linkages (field 12)
                        (loop for i below (field 12)
                              collect (let ((r (lk-for (%cp-linkage sent i))))
                                        (and r (ls-linkage-form (lk-record-chosen r) (lk-record-links r)
                                                                (aref (lk-record-fields r) 1)
                                                                (svref (lk-record-paths r) 0)))))))
             (when (plusp (field 7)) (return-from lisp-linkages -1))
             (when (plusp (field 13))
               (%cp-unused-extracted sent pex)
               (when (plusp (field 7)) (return-from lisp-linkages -1)))
             (incf *linkage-loops*)
             0)
        (%cp-free-extractor pex)))))

(defvar *parse-loops* 0 "Sentences parsed by the Lisp loop.")
(defvar *parse-loop-errors* nil)

(declaim (ftype (function (sb-sys:system-area-pointer sb-sys:system-area-pointer) (values)) lisp-classic-parse))
(defun lisp-classic-parse (sent opts)
  "classic_parse(): parse SENT with the fewest null words between the
options' minimum and maximum null counts, pruning again for each null
count when that may remove more (the null-count optimization), and keeping
the disjuncts to restore them when the sentence is long enough for it."
  (flet ((field (f) (%cp-get sent opts f))
         (field! (f v) (%cp-set sent f v)))
    (let* ((mchxt +null+) (ctxt +null+) (ts-parsing +null+) (saved +null+) (ts-pruning +null+)
           (current-prune-level -1)
           (needed-prune-level (field 1))
           (more-pruning-possible nil)
           (n-words (field 0))
           (max-null-count (min (ldb (byte 32 0) (field 2)) n-words))
           (one-step-parse (/= (ldb (byte 32 0) (field 1)) max-null-count))
           (max-prune-level max-null-count)
           (optimize-pruning t)
           (built nil)
           (ncu (%cp-ncu-new n-words)))
      (declare (type fixnum current-prune-level needed-prune-level n-words max-null-count max-prune-level))
      (unwind-protect
          (progn
            ;; Null-count optimization is not implemented for islands_ok, and
            ;; costs more than it saves on short sentences.
            (when (plusp (field 3)) (setf optimize-pruning nil))
            (when (< n-words (field 4)) (setf optimize-pruning nil))
            (unless optimize-pruning
              (if (zerop (field 1))
                  (setf max-prune-level 0)
                  (setf needed-prune-level +cp-max-sentence+ one-step-parse nil)))
            (when *parse-loop-hook*
              (funcall *parse-loop-hook* sent :begin (field 1) (ldb (byte 32 0) (field 2))))
            ;; Build the lists of disjuncts (Lisp builds and packs them when it can).
            (setf ts-pruning
                  (sb-alien:with-alien ((status sb-alien:int 0))
                    (let ((ts (%cp-build sent opts (sb-alien:alien-sap (sb-alien:addr status)))))
                      (when (minusp status) (return-from lisp-classic-parse (values)))
                      ts))
                  built t)
            (block cleanup
              (when (zerop (%cp-adopt sent ts-pruning)) (return-from cleanup))
              (when one-step-parse
                ;; keep the disjuncts for a parse with a higher null count
                (setf saved (%cp-save sent ts-pruning)))
              (%cp-print-time opts (format nil "Encoded for pruning~A~A"
                                           (if (zerop (%cp-has-tracons ts-pruning)) " (skipped)" "")
                                           (if one-step-parse " (one-step)" "")))
              (let ((nl (ldb (byte 32 0) (field 1))))
                (declare (type fixnum nl))
                (loop while (<= nl max-null-count)
                      do (block iteration
                           (field! 0 nl)
                           ;; a timeout must not leave the counts of the
                           ;; previous null count
                           (field! 1 0) (field! 2 0) (field! 3 0) (field! 4 0)
                           (when (> needed-prune-level current-prune-level)
                             (setf current-prune-level needed-prune-level)
                             (if (< needed-prune-level max-prune-level)
                                 (incf needed-prune-level)
                                 (setf needed-prune-level +cp-max-sentence+))
                             (when more-pruning-possible (%cp-restore sent saved ts-pruning))
                             (setf more-pruning-possible
                                   (and one-step-parse (/= current-prune-level +cp-max-sentence+)))
                             (when (plusp (field 5)) (return-from cleanup))
                             (let ((expected (%cp-prune sent ts-pruning current-prune-level opts ncu)))
                               (when *parse-loop-hook*
                                 (funcall *parse-loop-hook* sent :pruned current-prune-level expected))
                               (when (minusp expected) (field! 5 1) (return-from cleanup))
                               (when (plusp (field 15)) (return-from cleanup))
                               (when (> expected nl)
                                 (%cp-skip-message opts nl expected)
                                 (%cp-notify nl max-null-count)
                                 (setf nl (1- expected))
                                 ;; parse with at most one null fewer than
                                 ;; the words (with all null there is no linkage)
                                 (when (= nl (1- n-words)) (decf nl))
                                 (return-from iteration))))
                           (unless (null-sap ts-pruning)
                             (%cp-free-tracon-sharing ts-parsing)
                             (setf ts-parsing +null+)
                             (sb-alien:with-alien ((native sb-alien:int 0))
                               (setf ts-parsing (%cp-pack-parse sent ts-pruning opts (sb-alien:alien-sap (sb-alien:addr native))))
                               (when (minusp native) (setf ts-parsing +null+) (field! 5 1) (return-from cleanup))
                               (unless more-pruning-possible
                                 ;; no more pruning: free its block now
                                 (%cp-free-pruning ts-pruning)
                                 (setf ts-pruning +null+)
                                 (unless (null-sap saved) (%cp-free-saved saved)))
                               (when (zerop native) (%cp-gword-record sent)))
                             (when (zerop (%cp-adopt sent ts-parsing)) (return-from cleanup))
                             (when *parse-loop-hook*
                               (funcall *parse-loop-hook* sent :packed nl (gethash (kd-key sent) *kd-parse-blocks*)))
                             (setf mchxt (%cp-matcher sent mchxt ncu))
                             (when (plusp (field 6)) (return-from cleanup))
                             (%cp-print-time opts "Initialized fast matcher")
                             (when (plusp (field 14)) (return-from cleanup)))
                           (%cp-free-linkages sent)
                           (setf ctxt (%cp-count-context sent ctxt ts-parsing))
                           (let ((counted (%cp-do-parse sent mchxt ctxt opts)))
                             (when (minusp counted) (field! 6 1) (return-from cleanup))
                             (when *parse-loop-hook* (funcall *parse-loop-hook* sent :counted nl counted))
                             (field! 1 counted))
                           (%cp-print-time opts (format nil "Counted parses (~D w/~D null~A)"
                                                        (field 9) nl (if (/= nl 1) "s" "")))
                           ;; a timeout leaves a partial count: none
                           (when (plusp (field 14)) (field! 1 0) (return-from cleanup))
                           (when (plusp (field 16)) (return-from cleanup))
                           (when (plusp (field 9))
                             (when (minusp (if *lisp-linkage-loop*
                                               (lisp-linkages sent mchxt ctxt opts)
                                               (%cp-linkages sent mchxt ctxt opts)))
                               (return-from cleanup))
                             (%cp-post-process sent opts)
                             (when *parse-loop-hook* (funcall *parse-loop-hook* sent :valid nl (field 10)))
                             (when (plusp (field 8)) (return-from cleanup))
                             (when (plusp (field 14)) (field! 1 0) (field! 3 0) (field! 4 0) (return-from cleanup))
                             (when (plusp (field 10)) (loop-finish))
                             (%cp-info-message sent opts))
                           (%cp-notify nl max-null-count))
                         (incf nl)))
              (when (and (zerop (field 9)) (plusp (field 13))) (%cp-unused sent))
              (%cp-sort sent opts)
              (when *parse-loop-hook*
                (let ((owner (lk-sentence-for sent)))
                  (funcall *parse-loop-hook* sent :sorted (field 10)
                           (and owner (plusp (field 9)) (map 'list #'lk-sorted-form (lk-sentence-order owner)))))))
            (incf *parse-loops*))
        ;; parse_end_cleanup, also when a Lisp error leaves the loop
        (when built (%cp-cleanup sent ts-pruning saved ts-parsing ctxt mchxt))
        (%cp-ncu-free ncu))
      (values))))

(defun lisp-parse-loop-guarded (sent opts)
  "LISP-CLASSIC-PARSE, a Lisp error in it rejecting the parse (as a failed
callback does) instead of escaping into C's caller.  The block Lisp packs
for parsing gets C copies only when a C reader asks (L-2.15a)."
  (handler-case (let ((*lazy-parse-views* t)) (lisp-classic-parse sent opts))
    (error (e)
      (push (princ-to-string e) *parse-loop-errors*)
      (ignore-errors (%dict-message (format nil "Error: linkgram: parse loop: ~A~%" e)))
      (%cp-set sent 5 1)))
  (values))
