;;;; Copyright (c) 2004 Daniel Sleator, David Temperley and John Lafferty.
;;;; Copyright (c) 2009, 2013, 2014 Linas Vepstas.
;;;; L-1.6 translation of expression pruning, LGPL 2.1; see COPYING.
;;;; C owns the pooled expressions. Lisp initializes bounds, matches
;;;; connectors, rewrites the trees, and alternates passes to a fixed point.
(in-package #:linkgram)
(declaim (optimize (safety 1) (debug 1) (speed 2)))
(defsap %set-expression-prune "lg_set_expression_prune" sb-alien:void (fn :sap))
(defsap %ep-desc "lg_ep_desc" sb-sys:system-area-pointer (e :sap))
(defsap %ep-uc "lg_ep_uc" sb-alien:unsigned-int (d :sap))
(defsap %ep-letters "lg_ep_letters" sb-alien:unsigned-long-long (d :sap))
(defsap %ep-mask "lg_ep_mask" sb-alien:unsigned-long-long (d :sap))
(defsap %ep-bound "lg_ep_bound" sb-alien:int (e :sap))
(defsap %ep-set-bound "lg_ep_set_bound" sb-alien:void (e :sap) (w sb-alien:int))
(defsap %ep-limit "lg_ep_limit" sb-alien:int (d :sap))
(defsap %ep-short "lg_ep_short" sb-alien:int (o :sap))
(defsap %ep-all-short "lg_ep_all_short" sb-alien:int (o :sap))
(defsap %ep-copy "lg_ep_copy" sb-alien:void (dst :sap) (src :sap))
(defsap %ep-stats "lg_ep_stats" sb-alien:void (passes sb-alien:int) (deleted sb-alien:int))
(defsap %ep-passes "lg_ep_passes" sb-alien:int)
(defsap %ep-deleted "lg_ep_deleted" sb-alien:int)
(defvar *expression-prunes* 0 "Successful Lisp pruning calls.")
(defvar *expression-prune-errors* nil)

;; L-2.14y: a connector's descriptor is its dictionary's record
;; (src/condesc.lisp), found by the number of C's descriptor.
(defstruct ep-context
  (condescs nil :type (or null condesc-table))
  (table (make-hash-table :test 'eql))
  (deleted 1) (total-deleted 0) (passes 0))
(declaim (ftype (function (ep-context sb-sys:system-area-pointer) condesc) ep-descriptor))
(defun ep-descriptor (context exp)
  (condesc-of (ep-context-condescs context) (%ep-desc exp)))
(defun ep-matches-table-p (context w desc)
  (loop for entry in (gethash (condesc-uc desc) (ep-context-table context))
        thereis (and (<= w (cdr entry)) (cd-match-p (car entry) desc))))
(defun ep-insert (context bound desc)
  (let* ((table (ep-context-table context)) (key (condesc-uc desc))
         (entry (find (condesc-id desc) (gethash key table)
                      :key (lambda (e) (condesc-id (car e))) :test #'=)))
    (if entry (setf (cdr entry) (max (cdr entry) bound))
        (push (cons desc bound) (gethash key table)))))
(defun ep-insert-tree (context exp direction)
  (if (= (%exp-type exp) +connector-type+)
      (when (= direction (%exp-dir exp))
        (ep-insert context (if (= direction (char-code #\-))
                               (- (%ep-bound exp)) (%ep-bound exp))
                   (ep-descriptor context exp)))
      (loop for child = (%exp-first exp) then (%exp-next child)
            until (null-sap child) do (ep-insert-tree context child direction))))
(defun ep-purge (context w exp direction)
  "Remove impossible connectors; rewrite AND/OR operands in C's order."
  (let ((type (%exp-type exp)))
    (cond
      ((= type +connector-type+)
       (when (and (= direction (%exp-dir exp))
                  (not (ep-matches-table-p context
                          (if (= direction (char-code #\-)) w (- w))
                          (ep-descriptor context exp))))
         (incf (ep-context-deleted context))
         (incf (ep-context-total-deleted context))
         (return-from ep-purge +null+)))
      (t
       (let ((previous +null+) (child (%exp-first exp)))
         (loop until (null-sap child) do
           (let* ((next (%exp-next child)) (kept (ep-purge context w child direction)))
             (cond ((not (null-sap kept)) (setf previous child))
                   ((= type +and-type+) (return-from ep-purge +null+))
                   ((null-sap previous) (%lx-first exp next))
                   (t (%lx-enext previous next)))
             (setf child next))))
       ;; Empty AND is the valid empty expression; empty OR has no choices.
       (let ((child (%exp-first exp)))
         (when (and (= type +or-type+) (null-sap child))
           (return-from ep-purge +null+))
         (when (and (not (null-sap child)) (null-sap (%exp-next child)))
           ;; Preserve the enclosing sibling chain and single-float cost.
           ;; Copy the whole node, including tags, multi, pos and bounds.
           (%lx-cost child (+ (%exp-cost child) (%exp-cost exp)))
           (%lx-enext child (%exp-next exp))
           (%ep-copy exp child)))))
    exp))
(defun ep-initialize-bounds (condescs exp w n short all-short)
  (if (= (%exp-type exp) +connector-type+)
      (let* ((limit (condesc-length-limit (condesc-of condescs (%ep-desc exp))))
             (limit (if (or (zerop limit) (and all-short (> limit short))) short limit)))
        (%ep-set-bound exp (if (= (%exp-dir exp) (char-code #\-))
                               (max 0 (- w limit)) (min (1- n) (+ w limit)))))
      (loop for child = (%exp-first exp) then (%exp-next child)
            until (null-sap child) do (ep-initialize-bounds condescs child w n short all-short))))
(defun ep-pass (context sent direction)
  (incf (ep-context-passes context))
  (let* ((n (%wg-length sent)) (leftward (= direction (char-code #\-))))
    (dotimes (index n)
      (let ((w (if leftward index (- n index 1))) (previous +null+))
        (loop for x = (%lx-slot sent w) then next until (null-sap x)
              for next = (%lx-xnext x) do
          (let ((exp (ep-purge context w (%lx-xexp x) direction)))
            (%lx-set-xexp x exp)
            (cond ((not (null-sap exp)) (setf previous x))
                  ((null-sap previous) (%lx-set-slot sent w next))
                  (t (%lx-set-xnext previous next)))))
        ;; Insert only after pruning every alternative of this word: a word
        ;; cannot satisfy its own connectors through another alternative.
        (loop for x = (%lx-slot sent w) then (%lx-xnext x) until (null-sap x) do
          (ep-insert-tree context (%lx-xexp x)
                          (char-code (if leftward #\+ #\-))))))))
(defun prune-expressions (sent opts)
  ;; L-2.15d: on the sentence's Lisp records (src/sentence-expressions.lisp)
  ;; when C has no copies of them; else on C's, made first if needed
  (let ((records (funcall 'se-records sent)))
    (when records (return-from prune-expressions (funcall 'se-prune-expressions sent opts records))))
  (funcall 'se-x-views sent)
  (let ((context (make-ep-context :condescs (sentence-condescs sent))) (n (%wg-length sent))
        (short (%ep-short opts)) (all-short (not (zerop (%ep-all-short opts)))))
    (dotimes (w n)
      (loop for x = (%lx-slot sent w) then (%lx-xnext x) until (null-sap x) do
        (ep-initialize-bounds (ep-context-condescs context) (%lx-xexp x) w n short all-short)))
    ;; The initial sentinel forces at least two passes, exactly as in C.
    (loop
      (ep-pass context sent (char-code #\-))
      (when (zerop (ep-context-deleted context)) (return))
      (clrhash (ep-context-table context))
      (setf (ep-context-deleted context) 0)
      (ep-pass context sent (char-code #\+))
      (when (zerop (ep-context-deleted context)) (return))
      (clrhash (ep-context-table context))
      (setf (ep-context-deleted context) 0))
    (%ep-stats (ep-context-passes context) (ep-context-total-deleted context))
    (incf *expression-prunes*)
    t))
(sb-alien::define-alien-callable lg-expression-prune sb-alien:int
    ((sent sb-sys:system-area-pointer) (opts sb-sys:system-area-pointer))
  (handler-case (if (prune-expressions sent opts) 1 0)
    (error (e)
      (push (princ-to-string e) *expression-prune-errors*)
      (%dict-message (format nil "linkgram expression pruning: ~A~%" e))
      0)))
(defun install-expression-prune ()
  (%set-expression-prune
    (if *lisp-expression-prune*
        (sb-alien:alien-sap (sb-alien:alien-callable-function 'lg-expression-prune))
        +null+)))
