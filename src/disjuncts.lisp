;;;; disjuncts.lisp -- a word's expression turned into its disjuncts, in Lisp.
;;;;
;;;; Stage L-1.3 of linkgram: a translation of build_clause() and
;;;; build_disjunct() of link-grammar/prepare/build-disjuncts.c (Link Grammar
;;;; 5.13.2, LGPL 2.1).  src/lg.lisp loads this file; when it opens the
;;;; dictionary, C's build_disjuncts_for_exp() calls BUILD-DISJUNCTS below
;;;; for each word of each sentence (and C keeps its own work around it:
;;;; the memory pools, and the random trimming of a word with too many
;;;; disjuncts).
;;;;
;;;; A word's expression says which links it can make: (A- & B+) or C- is
;;;; "an A to its left and a B to its right, or a C to its left".  A
;;;; disjunct is one of those ways: a list of connectors to the left and one
;;;; to the right, and a cost.  Expanding an expression into its disjuncts is
;;;; multiplying it out: an "or" puts its operands' lists of clauses one
;;;; after the other; an "and" combines every clause of one operand with
;;;; every clause of the other; costs add up.  The order of the clauses, of
;;;; the connectors in each and the sharing of connector lists between
;;;; clauses (C's "tracons": a list's tail is built once and shared) are
;;;; those of the C code, step by step, so that the disjuncts are the same
;;;; C structures in the same order; tests/disjunct-test.lisp compares them
;;;; for every expression of the dictionary.  The structures are still C's
;;;; (the parser is C's): the functions lg_dj_*() of build-disjuncts.c make
;;;; them, one a step of build_disjunct().

(in-package #:linkgram)

(declaim (optimize (safety 1) (debug 1) (speed 2)))

(defc %set-disjunct-builder "lg_set_disjunct_builder" sb-alien:void (f sb-sys:system-area-pointer))
(defc %exp-type "lg_dj_exp_type" sb-alien:int (e sb-sys:system-area-pointer))
(defc %exp-cost "lg_dj_exp_cost" sb-alien:single-float (e sb-sys:system-area-pointer))
(defc %exp-first "lg_dj_exp_first" sb-sys:system-area-pointer (e sb-sys:system-area-pointer))
(defc %exp-next "lg_dj_exp_next" sb-sys:system-area-pointer (e sb-sys:system-area-pointer))
(defc %exp-dir "lg_dj_exp_dir" sb-alien:int (e sb-sys:system-area-pointer))
(defc %set-pos "lg_dj_set_pos" sb-alien:void (e sb-sys:system-area-pointer) (pos sb-alien:int))
(defc %dj-new "lg_dj_new" sb-sys:system-area-pointer (sent sb-sys:system-area-pointer))
(defc %dj-connector "lg_dj_connector" sb-sys:system-area-pointer
  (sent sb-sys:system-area-pointer) (e sb-sys:system-area-pointer))
(defc %dj-attach "lg_dj_attach" sb-alien:void
  (dis sb-sys:system-area-pointer) (idir sb-alien:int) (prev sb-sys:system-area-pointer) (c sb-sys:system-area-pointer))
(defc %dj-finish "lg_dj_finish" sb-alien:void
  (sent sb-sys:system-area-pointer) (dis sb-sys:system-area-pointer) (word sb-sys:system-area-pointer)
  (cost sb-alien:single-float) (gs sb-sys:system-area-pointer) (next sb-sys:system-area-pointer))
(defc %dict-dump-disjuncts "lg_dict_dump_disjuncts" sb-alien:int
  (d sb-sys:system-area-pointer) (path utf8) (max-cost sb-alien:single-float)
  (max-written sb-alien:unsigned-int) (max-clauses sb-alien:double))

(defconstant +connector-type+ 3 "CONNECTOR_type in dict-structures.h (OR 1, AND 2).")

;;; C's Tconnector and Clause

(defstruct (tcon (:constructor make-tcon (exp next)))
  "A connector of a clause (Tconnector): its expression node (a connector),
the next one, and the C connector made for it once (its tracon, shared by
every clause that shares this tail)."
  ;; a C node, or a Lisp record (L-2.15d, src/native-disjuncts.lisp)
  (exp (sb-sys:int-sap 0) :type t :read-only t)
  (next nil :type (or null tcon))
  (tracon nil :type (or null sb-sys:system-area-pointer))
  ;; L-2.14q: the native builder's connector record for it, shared as the
  ;; tracon is (src/native-disjuncts.lisp)
  (nx nil))

(defstruct (clause (:constructor make-clause (tcons totcost next)))
  "A clause: its connectors (TCONS, or NIL), their total cost, the next clause."
  (tcons nil :type (or null tcon))
  (totcost 0.0f0 :type single-float)
  (next nil :type (or null clause)))

(declaim (type fixnum *exp-pos*))
(defvar *exp-pos* 0 "build_terminal()'s counter: the next connector's position.")

(declaim (ftype (function ((or null tcon) (or null tcon)) (or null tcon)) catenate))
(defun catenate (e1 e2)
  "catenate(): a copy of the list E1 followed by E2 itself (shared)."
  (let* ((head (make-tcon (sb-sys:int-sap 0) nil)) (prev head))
    (declare (type tcon head prev))
    (loop for e = e1 then (tcon-next e)
          while e
          do (let ((new (make-tcon (tcon-exp e) nil)))
               (setf (tcon-tracon new) (tcon-tracon e) (tcon-nx new) (tcon-nx e)
                     (tcon-next prev) new
                     prev new)))
    (setf (tcon-next prev) e2)
    (tcon-next head)))

(declaim (ftype (function (clause single-float) t) add-cost))
(defun add-cost (c cost)
  (loop for c1 = c then (clause-next c1)
        while c1
        do (setf (clause-totcost c1) (+ (clause-totcost c1) cost))))

(declaim (ftype (function (sb-sys:system-area-pointer) (values (or null clause) (or null clause))) build-clause))
(defun build-clause (e)
  "build_clause(): the clauses of the expression E, and the last of them."
  (let ((type (%exp-type e)))
    (cond
      ((= type +and-type+)
       (let ((c (make-clause nil 0.0f0 nil)) (last nil))
         (declare (type (or null clause) c last))
         (loop for opd = (%exp-first e) then (%exp-next opd)
               until (zerop (sb-sys:sap-int opd))
               do (let ((c2 (build-clause opd)) (head nil))
                    (declare (type (or null clause) c2 head))
                    (loop for c3 = c then (clause-next c3)
                          while c3
                          do (loop for c4 = c2 then (clause-next c4)
                                   while c4
                                   do (let ((c5 (make-clause (catenate (clause-tcons c4) (clause-tcons c3))
                                                             (+ (clause-totcost c3) (clause-totcost c4))
                                                             head)))
                                        ;; the first one made ends up last
                                        (unless head (setf last c5))
                                        (setf head c5))))
                    (setf c head)))
         (when (and c (null (clause-next c))) (setf last c))
         (when c (add-cost c (%exp-cost e)))
         (values c last)))
      ((= type +or-type+)
       (multiple-value-bind (c or-last) (build-clause (%exp-first e))
         (declare (type (or null clause) c or-last))
         (loop for opd = (%exp-next (%exp-first e)) then (%exp-next opd)
               until (zerop (sb-sys:sap-int opd))
               do (multiple-value-bind (more last) (build-clause opd)
                    (setf (clause-next or-last) more
                          or-last last)))
         (when c (add-cost c (%exp-cost e)))
         (values c or-last)))
      ((= type +connector-type+)
       ;; build_terminal()
       (%set-pos e *exp-pos*)
       (incf *exp-pos*)
       (let ((c (make-clause (make-tcon e nil) (%exp-cost e) nil)))
         (values c c)))
      (t (error "linkgram: unknown expression type ~D" type)))))

(declaim (ftype (function (sb-sys:system-area-pointer (or null clause) sb-sys:system-area-pointer
                           sb-sys:system-area-pointer single-float)
                          sb-sys:system-area-pointer)
                make-disjuncts))
(defun make-disjuncts (sent clauses word gs cost-cutoff)
  "build_disjunct(): the C disjuncts of CLAUSES, the last clause first."
  (let ((dis (sb-sys:int-sap 0)) (null (sb-sys:int-sap 0)))
    (loop for cl = clauses then (clause-next cl)
          while cl
          do (when (and (clause-tcons cl) (not (> (clause-totcost cl) cost-cutoff)))
               (let ((ndis (%dj-new sent))
                     ;; per direction: the last connector put, and whether
                     ;; the list is complete (a shared tail was put)
                     (prev (vector nil nil))
                     (complete (vector nil nil)))
                 (declare (type simple-vector prev complete))
                 (loop for tc = (clause-tcons cl) then (tcon-next tc)
                       while tc
                       do (let ((idir (if (= (%exp-dir (tcon-exp tc)) (char-code #\+)) 1 0)))
                            (unless (svref complete idir)
                              (let ((p (or (svref prev idir) null)))
                                (if (tcon-tracon tc)
                                    (progn (%dj-attach ndis idir p (tcon-tracon tc))
                                           (setf (svref complete idir) t))
                                    (let ((n (%dj-connector sent (tcon-exp tc))))
                                      (setf (tcon-tracon tc) n)
                                      (%dj-attach ndis idir p n)
                                      (setf (svref prev idir) n)))))))
                 (%dj-finish sent ndis word (clause-totcost cl) gs dis)
                 (setf dis ndis))))
    dis))

(declaim (type single-float *disjunct-cost-cutoff*))
(defvar *disjunct-cost-cutoff* 0.0f0
  "The disjunct cost limit of the sentence being built (lg-build-disjuncts
records the one C gives).")

(declaim (type fixnum *disjunct-builds*))
(defvar *disjunct-builds* 0 "How many expressions the Lisp builder expanded.")

(sb-alien::define-alien-callable lg-build-disjuncts sb-sys:system-area-pointer
    ((sent sb-sys:system-area-pointer) (exp sb-sys:system-area-pointer) (word sb-sys:system-area-pointer)
     (gs sb-sys:system-area-pointer) (cost-cutoff sb-alien:single-float))
  (handler-case
      (let ((*exp-pos* 0))
        (incf *disjunct-builds*)
        (setf *disjunct-cost-cutoff* cost-cutoff)
        (make-disjuncts sent (values (build-clause exp)) word gs cost-cutoff))
    (error (e)
      ;; nothing must unwind through C: no disjuncts, and the reason
      (ignore-errors (%dict-message (format nil "Error: linkgram: ~A~%" e)))
      (sb-sys:int-sap 0))))

(declaim (ftype (function () t) install-lisp-disjuncts uninstall-lisp-disjuncts))
(defun install-lisp-disjuncts ()
  "From now on, the disjuncts are built here."
  (%set-disjunct-builder (sb-alien:alien-sap (sb-alien::alien-callable-function 'lg-build-disjuncts))))

(defun uninstall-lisp-disjuncts ()
  "C builds the disjuncts again (for the comparison with C)."
  (%set-disjunct-builder (sb-sys:int-sap 0)))
